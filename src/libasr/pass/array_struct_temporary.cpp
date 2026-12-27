#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/asr_utils.h>
#include <libasr/pass/array_struct_temporary.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <libasr/pass/intrinsic_subroutine_registry.h>
#include <libasr/pass/intrinsic_array_function_registry.h>
#include <libasr/pickle.h>
#include <functional>
#include <type_traits>

#include <vector>
#include <utility>
#include <set>

namespace LCompilers {

// Whether another variable may share the storage of `var` by storage
// association: `var` lives in a common block, as a member or placed there by
// EQUIVALENCE (the view of the same block in another scoping unit, accessible
// by host or use association, is a different variable), or `var` is an
// EQUIVALENCE alias whose initializer is the address of the storage of
// another variable (a module variable, which is not of pointer type; other
// EQUIVALENCE aliases are pointers).
bool is_storage_associated(const ASR::Variable_t* var) {
    if( var->m_common_block != nullptr ) {
        return true;
    }
    ASR::expr_t* init = var->m_symbolic_value;
    if( init && ASR::is_a<ASR::BitCast_t>(*init) ) {
        init = ASR::down_cast<ASR::BitCast_t>(init)->m_source;
    }
    return init && ASR::is_a<ASR::GetPointer_t>(*init);
}

// Whether `x` is a variable, or a component or an element of one, through
// which no pointer can reach its storage and that shares it with no other
// variable: the variable is neither a pointer (which includes an associate
// name), nor a target, nor a named constant, nor storage associated (see
// is_storage_associated), no component on the way is a pointer, every
// component is selected out of a scalar and every subscript is a constant or
// such a scalar integer variable, e.g. `a`, `o%in`, `arr(i)` or `arr(2)%in`.
bool is_unaliased_designator(ASR::expr_t* x) {
    switch( x->type ) {
        case ASR::exprType::Var: {
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(x)->m_v);
            if( !ASR::is_a<ASR::Variable_t>(*sym) ) {
                return false;
            }
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
            return !ASRUtils::is_pointer(var->m_type) && !var->m_target_attr &&
                var->m_storage != ASR::storage_typeType::Parameter &&
                !is_storage_associated(var);
        }
        case ASR::exprType::StructInstanceMember: {
            ASR::StructInstanceMember_t* member =
                ASR::down_cast<ASR::StructInstanceMember_t>(x);
            return !ASRUtils::is_pointer(ASRUtils::symbol_type(
                    ASRUtils::symbol_get_past_external(member->m_m))) &&
                !ASRUtils::is_array(ASRUtils::expr_type(member->m_v)) &&
                is_unaliased_designator(member->m_v);
        }
        case ASR::exprType::ArrayItem: {
            ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(x);
            if( ASRUtils::is_array(item->m_type) ) {
                return false;
            }
            for( size_t i = 0; i < item->n_args; i++ ) {
                ASR::expr_t* index = item->m_args[i].m_right;
                if( item->m_args[i].m_left || item->m_args[i].m_step ||
                    index == nullptr ) {
                    return false;
                }
                if( ASRUtils::is_value_constant(ASRUtils::expr_value(index)) ) {
                    continue;
                }
                if( !ASR::is_a<ASR::Var_t>(*index) ) {
                    return false;
                }
                ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(index)->m_v);
                if( !ASR::is_a<ASR::Variable_t>(*sym) ) {
                    return false;
                }
                ASR::ttype_t* type = ASRUtils::symbol_type(sym);
                if( !ASRUtils::is_integer(*type) || ASRUtils::is_array(type) ||
                    !is_unaliased_designator(index) ) {
                    return false;
                }
            }
            return is_unaliased_designator(item->m_v);
        }
        default: {
            return false;
        }
    }
}

// A defined operation is evaluated as its function call `m_overloaded`.
static ASR::expr_t* get_past_defined_operation(ASR::expr_t* x) {
    switch( x->type ) {
        case ASR::exprType::OverloadedBinOp:
            return ASR::down_cast<ASR::OverloadedBinOp_t>(x)->m_overloaded;
        case ASR::exprType::OverloadedBoolOp:
            return ASR::down_cast<ASR::OverloadedBoolOp_t>(x)->m_overloaded;
        case ASR::exprType::OverloadedCompare:
            return ASR::down_cast<ASR::OverloadedCompare_t>(x)->m_overloaded;
        case ASR::exprType::OverloadedStringConcat:
            return ASR::down_cast<ASR::OverloadedStringConcat_t>(x)->m_overloaded;
        case ASR::exprType::OverloadedUnaryMinus:
            return ASR::down_cast<ASR::OverloadedUnaryMinus_t>(x)->m_overloaded;
        default:
            return x;
    }
}

bool is_vectorise_able(ASR::expr_t* x, bool allow_vector_subscript = false) {
    switch( x->type ) {
        case ASR::exprType::FunctionCall: {
            return ASRUtils::is_elemental(ASR::down_cast<ASR::FunctionCall_t>(x)->m_name);
        }
        case ASR::exprType::OverloadedBinOp:
        case ASR::exprType::OverloadedBoolOp:
        case ASR::exprType::OverloadedCompare:
        case ASR::exprType::OverloadedUnaryMinus:
        case ASR::exprType::OverloadedStringConcat: {
            ASR::expr_t* overloaded = get_past_defined_operation(x);
            return overloaded != x && overloaded != nullptr &&
                is_vectorise_able(overloaded, allow_vector_subscript);
        }
        case ASR::exprType::IntrinsicElementalFunction: {
            return true;
        }
        case ASR::exprType::IntegerBinOp:
        case ASR::exprType::RealBinOp:
        case ASR::exprType::ComplexBinOp:
        case ASR::exprType::LogicalBinOp:
        case ASR::exprType::UnsignedIntegerBinOp:
        case ASR::exprType::IntegerCompare:
        case ASR::exprType::RealCompare:
        case ASR::exprType::ComplexCompare:
        case ASR::exprType::LogicalCompare:
        case ASR::exprType::UnsignedIntegerCompare:
        case ASR::exprType::StringCompare:
        case ASR::exprType::IntegerUnaryMinus:
        case ASR::exprType::RealUnaryMinus:
        case ASR::exprType::ComplexUnaryMinus:
        case ASR::exprType::Var: {
            return true;
        }
        case ASR::exprType::ArrayPhysicalCast: {
            return allow_vector_subscript && is_vectorise_able(
                ASR::down_cast<ASR::ArrayPhysicalCast_t>(x)->m_arg, true);
        }
        case ASR::exprType::ArrayItem:
        case ASR::exprType::ArraySection: {
            return allow_vector_subscript &&
                ASRUtils::is_vector_subscripted_selection(x);
        }
        case ASR::exprType::Cast: {
            // The operand of a Cast is not given a temporary of its own, so
            // the Cast is read in place only if its operand can be: a
            // section, a constant, or an expression read element by element,
            // but not, for example, a call of a function returning an array.
            ASR::Cast_t* c = ASR::down_cast<ASR::Cast_t>(x);
            ASR::expr_t* arg = ASRUtils::get_past_array_physical_cast(c->m_arg);
            return ASRUtils::ElementwiseReduction::has_elementwise_element_type(x) &&
                ASRUtils::ElementwiseReduction::has_elementwise_element_type(c->m_arg) &&
                (ASR::is_a<ASR::ArraySection_t>(*arg) ||
                 ASR::is_a<ASR::ArrayConstant_t>(*arg) ||
                 is_vectorise_able(arg, allow_vector_subscript));
        }
        // An array component, such as `a%x`, `o%in%x` or `arr(i)%x`, that
        // no pointer can reach is read element by element like a variable.
        // Inside WHERE, a scalar component of a vector-subscripted struct
        // base (e.g. `s(idx)%x`) is also indexed element-wise in the loop.
        case ASR::exprType::StructInstanceMember: {
            if (allow_vector_subscript &&
                    ASRUtils::get_vector_subscripted_struct_base(x) != nullptr &&
                    !ASRUtils::is_array(ASRUtils::symbol_type(
                        ASR::down_cast<ASR::StructInstanceMember_t>(x)->m_m))) {
                return true;
            }
            return is_unaliased_designator(x);
        }
        default: {
            return false;
        }
    }
}

bool struct_type_has_character_member(ASR::Struct_t* struct_type,
        std::vector<ASR::Struct_t*> seen = {}) {
    while (struct_type) {
        if (std::find(seen.begin(), seen.end(), struct_type) != seen.end()) {
            return false;
        }
        seen.push_back(struct_type);
        for (size_t i = 0; i < struct_type->n_members; i++) {
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
                struct_type->m_symtab->get_symbol(struct_type->m_members[i]));
            if (!ASR::is_a<ASR::Variable_t>(*sym)) {
                continue;
            }
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
            ASR::ttype_t* member_type = ASRUtils::symbol_type(sym);
            if (ASRUtils::is_character(*member_type)) {
                return true;
            }
            ASR::ttype_t* member_base_type = ASRUtils::type_get_past_array(
                ASRUtils::type_get_past_allocatable_pointer(member_type));
            if (ASR::is_a<ASR::StructType_t>(*member_base_type)
                    && var->m_type_declaration != nullptr) {
                ASR::Struct_t* nested = ASR::down_cast<ASR::Struct_t>(
                    ASRUtils::symbol_get_past_external(var->m_type_declaration));
                if (struct_type_has_character_member(nested, seen)) {
                    return true;
                }
            }
        }
        struct_type = struct_type->m_parent
            ? ASR::down_cast<ASR::Struct_t>(
                ASRUtils::symbol_get_past_external(struct_type->m_parent))
            : nullptr;
    }
    return false;
}

bool struct_type_has_array_member(ASR::Struct_t* struct_type,
        std::vector<ASR::Struct_t*> seen = {}) {
    while (struct_type) {
        if (std::find(seen.begin(), seen.end(), struct_type) != seen.end()) {
            return false;
        }
        seen.push_back(struct_type);
        for (size_t i = 0; i < struct_type->n_members; i++) {
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
                struct_type->m_symtab->get_symbol(struct_type->m_members[i]));
            if (!ASR::is_a<ASR::Variable_t>(*sym)) {
                continue;
            }
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
            ASR::ttype_t* member_type = ASRUtils::symbol_type(sym);
            if (ASRUtils::is_array(member_type)) {
                return true;
            }
            ASR::ttype_t* member_base_type = ASRUtils::type_get_past_array(
                ASRUtils::type_get_past_allocatable_pointer(member_type));
            if (ASR::is_a<ASR::StructType_t>(*member_base_type)
                    && var->m_type_declaration != nullptr) {
                ASR::Struct_t* nested = ASR::down_cast<ASR::Struct_t>(
                    ASRUtils::symbol_get_past_external(var->m_type_declaration));
                if (struct_type_has_array_member(nested, seen)) {
                    return true;
                }
            }
        }
        struct_type = struct_type->m_parent
            ? ASR::down_cast<ASR::Struct_t>(
                ASRUtils::symbol_get_past_external(struct_type->m_parent))
            : nullptr;
    }
    return false;
}

enum targetType {
    GeneratedTarget,
    OriginalTarget,
    GeneratedTargetPointerForArraySection
};

typedef std::map<ASR::expr_t*, std::pair<ASR::expr_t*, targetType>> ExprsWithTargetType;

// The dummy arguments of procedures that a call associates with the same
// variable as another dummy argument of the same call (see
// DummiesSharingActualCollector), and the EQUIVALENCE objects, which share
// storage with each other (see EquivalenceCollector)
typedef std::set<ASR::symbol_t*> DummiesSharingActualType;

struct FunctionCallPreparation {
    // Copies of a prepared reference must retain its entry-time metadata.
    // This records value snapshots, not function references or cached results.
    std::set<ASR::symbol_t*> metadata_values;

    bool is_saved_metadata(ASR::expr_t* expr) const {
        return ASR::is_a<ASR::Var_t>(*expr) &&
            metadata_values.count(ASR::down_cast<ASR::Var_t>(expr)->m_v);
    }

    // The copies of the actual arguments of VALUE dummy arguments. A function
    // reference can be visited again, and they are not copied another time.
    std::set<ASR::symbol_t*> argument_copies;

    void add_argument_copy(ASR::expr_t* copy) {
        ASR::expr_t* base = ASRUtils::get_designator_base(copy);
        if( ASR::is_a<ASR::Var_t>(*base) ) {
            argument_copies.insert(ASR::down_cast<ASR::Var_t>(base)->m_v);
        }
    }

    bool is_argument_copy(ASR::expr_t* expr) const {
        ASR::expr_t* base = ASRUtils::get_designator_base(expr);
        return base != nullptr && ASR::is_a<ASR::Var_t>(*base) &&
            argument_copies.count(ASR::down_cast<ASR::Var_t>(base)->m_v);
    }
};

template <class Derived>
class FunctionResultMetadataReplacer: public ASR::BaseExprReplacer<Derived> {
public:
    // These types describe declarations, not this invocation's result bounds
    // or length. In particular, StructType members can share their types with
    // the declaration and must never acquire a caller's metadata temporaries.
    void replace_StructType(ASR::StructType_t* /*x*/) {}
    void replace_UnionType(ASR::UnionType_t* /*x*/) {}
    void replace_FunctionType(ASR::FunctionType_t* /*x*/) {}
};

ASR::ttype_t* rebind_prepared_array_shape(Allocator& al, ASR::ttype_t* type,
        ASR::expr_t* array) {
    ASR::dimension_t *dims, *array_dims;
    size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, dims);
    [[maybe_unused]] size_t array_rank = ASRUtils::extract_dimensions_from_ttype(
        ASRUtils::expr_type(array), array_dims);
    LCOMPILERS_ASSERT(n_dims == array_rank);
    Vec<ASR::dimension_t> prepared_dims;
    prepared_dims.reserve(al, n_dims);
    bool changed = false;
    for (size_t i = 0; i < n_dims; i++) {
        ASR::dimension_t dim = dims[i];
        if (dim.m_length && !ASRUtils::is_value_constant(
                ASRUtils::expr_value(dim.m_length))) {
            // The operand has already been evaluated. Its shape, not a copy
            // of the original function's specification expression, owns the
            // extent of an elementwise expression or physical conversion.
            dim.m_length = CastingUtil::perform_casting(
                array_dims[i].m_length ? array_dims[i].m_length :
                    ASRUtils::get_size(array, i + 1, al),
                ASRUtils::expr_type(dims[i].m_length), al, dim.loc);
            changed |= dim.m_length != dims[i].m_length;
        }
        prepared_dims.push_back(al, dim);
    }
    return changed ? ASRUtils::duplicate_type(al, type, &prepared_dims,
        ASRUtils::extract_physical_type(type), true) : type;
}

// The array type `type` with the character length of `array_type`
ASR::ttype_t* with_string_length_of(Allocator& al, ASR::ttype_t* type,
        ASR::ttype_t* array_type) {
    ASR::String_t* array_str = ASRUtils::get_string_type(array_type);
    return ASRUtils::with_changed<ASR::String_t>(al, type, [&](ASR::String_t &str) {
        str.m_len = array_str->m_len;
        str.m_len_kind = array_str->m_len_kind;
    });
}

// The array type `type` with all extents of `array`, which has the same rank
ASR::ttype_t* with_extents_of(Allocator& al, ASR::ttype_t* type, ASR::expr_t* array) {
    ASR::dimension_t *dims, *array_dims;
    size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, dims);
    ASRUtils::extract_dimensions_from_ttype(ASRUtils::expr_type(array), array_dims);
    Vec<ASR::dimension_t> new_dims;
    new_dims.reserve(al, n_dims);
    for (size_t i = 0; i < n_dims; i++) {
        ASR::dimension_t dim = dims[i];
        if (dim.m_length) {
            dim.m_length = CastingUtil::perform_casting(
                array_dims[i].m_length ? array_dims[i].m_length :
                    ASRUtils::get_size(array, i + 1, al),
                ASRUtils::expr_type(dims[i].m_length), al, dim.loc);
        }
        new_dims.push_back(al, dim);
    }
    return ASRUtils::duplicate_type(al, type, &new_dims,
        ASRUtils::extract_physical_type(type), true);
}

ASR::expr_t* rebuild_array_physical_cast(Allocator& al,
        ASR::ArrayPhysicalCast_t* cast, ASR::expr_t* prepared_arg=nullptr) {
    ASR::expr_t* arg = prepared_arg ? prepared_arg : cast->m_arg;
    ASR::ttype_t* type = cast->m_type;
    // An assumed-rank conversion can intentionally change the rank.
    if (ASRUtils::extract_n_dims_from_ttype(type) ==
            ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(arg))) {
        ASR::ttype_t* arg_type = ASRUtils::expr_type(arg);
        type = rebind_prepared_array_shape(al, type, arg);
        if (type != cast->m_type) {
            // The shape is the one of the operand now. Its constant extents
            // and its character length must not be left as those of a dummy
            // argument, which can have another shape and another length.
            type = with_extents_of(al, type, arg);
            if (ASRUtils::is_character(*type) && ASRUtils::is_character(*arg_type)) {
                type = with_string_length_of(al, type, arg_type);
            }
        }
    }
    return ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(al,
        cast->base.base.loc, arg,
        ASRUtils::extract_physical_type(ASRUtils::expr_type(arg)),
        cast->m_new, type, prepared_arg ? nullptr : cast->m_value));
}

ASR::ttype_t* rebind_prepared_elemental_shape(Allocator& al, ASR::ttype_t* type,
        ASR::expr_t** args, size_t n_args) {
    if (type && ASRUtils::is_array(type) && !ASRUtils::is_simd_array(type)) {
        for (size_t i = 0; i < n_args; i++) {
            if (args[i] && ASRUtils::is_array(ASRUtils::expr_type(args[i])) &&
                    !ASR::is_a<ASR::ArrayBroadcast_t>(*args[i])) {
                return rebind_prepared_array_shape(al, type, args[i]);
            }
        }
    }
    return type;
}

ASR::ttype_t* rebind_prepared_actuals_in_type(Allocator& al, ASR::ttype_t* type,
        const std::vector<ASR::expr_t*>& original_args, ASR::expr_t** args) {
    class RebindActuals: public ASR::BaseExprStmtDuplicator<RebindActuals> {
    public:
        std::map<ASR::expr_t*, ASR::expr_t*> actuals;

        RebindActuals(Allocator& al): ASR::BaseExprStmtDuplicator<RebindActuals>(al) {}

        ASR::expr_t* duplicate_expr(ASR::expr_t* expr) {
            auto actual = actuals.find(expr);
            if (actual != actuals.end()) {
                return actual->second;
            }
            return ASR::BaseExprStmtDuplicator<RebindActuals>::duplicate_expr(expr);
        }
    } rebind(al);
    bool actuals_changed = false;
    for (size_t i = 0; i < original_args.size(); i++) {
        if (original_args[i] && args[i]) {
            actuals_changed |= original_args[i] != args[i];
            rebind.actuals[original_args[i]] = args[i];
            ASR::expr_t* original = ASRUtils::get_past_array_physical_cast(original_args[i]);
            ASR::expr_t* prepared = ASRUtils::get_past_array_physical_cast(args[i]);
            rebind.actuals[original] = prepared;
        }
    }
    if (!type || !actuals_changed) {
        return type;
    }
    // Intrinsic metadata shares operand occurrences with its data arguments.
    // Preserve unchanged occurrences too: a later preparation may save them.
    // Copy the enclosing type without changing other users of its metadata.
    rebind.success = true;
    ASR::ttype_t* prepared_type = rebind.duplicate_ttype(type);
    LCOMPILERS_ASSERT(rebind.success);
    return prepared_type;
}

const std::vector<ASR::exprType>& exprs_with_no_type = {
};

static inline ASR::asr_t* make_Assignment_t_util(
    Allocator &al, const Location &a_loc, ASR::expr_t* a_target,
    ASR::expr_t* a_value, ASR::stmt_t* a_overloaded,
    ExprsWithTargetType& exprs_with_target, bool a_new_target=false) {
    ASRUtils::ExprStmtDuplicator expr_duplicator(al);
    a_target = expr_duplicator.duplicate_expr(a_target);
    a_value = expr_duplicator.duplicate_expr(a_value);

    exprs_with_target[a_value] = std::make_pair(a_target, targetType::GeneratedTarget);
    return ASRUtils::make_Assignment_t_util(al, a_loc, a_target, a_value, a_overloaded, false, false,
        a_new_target);
}

/*
This pass collector that the BinOp only Var nodes and nothing else.
*/
class ArrayVarCollector: public ASR::BaseWalkVisitor<ArrayVarCollector> {
    private:

    Allocator& al;
    Vec<ASR::expr_t*>& vars;

    public:

    ArrayVarCollector(Allocator& al_, Vec<ASR::expr_t*>& vars_): al(al_), vars(vars_) {}

    // The array that gives an elemental reference its shape comes first
    void visit_FunctionCall(const ASR::FunctionCall_t& x) {
        if (ASR::expr_t* shape_arg = ASRUtils::elemental_call_shape_arg(x)) {
            visit_expr(*shape_arg);
        }
        ASR::BaseWalkVisitor<ArrayVarCollector>::visit_FunctionCall(x);
    }

    void visit_Var(const ASR::Var_t& x) {
        if( ASRUtils::is_array(ASRUtils::expr_type(&x.base)) ) {
            vars.push_back(al, const_cast<ASR::expr_t*>(&(x.base)));
        }
    }

    void visit_StructInstanceMember(const ASR::StructInstanceMember_t& x) {
        if( ASRUtils::is_array(ASRUtils::symbol_type(x.m_m)) ) {
            vars.push_back(al, const_cast<ASR::expr_t*>(&(x.base)));
        } else if( ASRUtils::is_array(x.m_type) ) {
            visit_expr(*x.m_v);
        }
    }

    void visit_ArraySection(const ASR::ArraySection_t& x) {
        vars.push_back(al, const_cast<ASR::expr_t*>(&(x.base)));
    }

    void visit_ArrayItem(const ASR::ArrayItem_t& x) {
        if (ASRUtils::is_array(x.m_type)) {
            vars.push_back(al, const_cast<ASR::expr_t*>(&(x.base)));
        }
    }

    void visit_ArraySize(const ASR::ArraySize_t& /*x*/) {

    }

    // LEN of a character array is a scalar; its argument is not an operand.
    void visit_StringLen(const ASR::StringLen_t& /*x*/) {

    }

};

/**
 * 1) AssumedLength strings, and the ImplicitLength ones of a string with another
 *    physical type, cannot be used as temporaries, hence use to DeferredLength
 * 2) Any DeferredLength string must be allocatable. 
 * 3) A temporary is a local variable, so it holds a descriptor string, also
 *    for a value of C characters (an element of a bind(c) c_char array). An
 *    array of them is then not one flat buffer of characters.
 */
ASR::ttype_t* normalize_string_temporary_type(
    Allocator& al, const Location& loc, ASR::ttype_t* var_type,
    bool capture_length) {
    if (!ASR::is_a<ASR::String_t>(*ASRUtils::extract_type(var_type))) {
        return var_type;
    }
    
    // The length of the copy is set below.
    ASR::ttype_t* type_duplicated = ASRUtils::duplicate_type_mutable(al, var_type);
    ASR::String_t* str_type = ASR::down_cast<ASR::String_t>(ASRUtils::extract_type(type_duplicated));
    // A value's runtime length belongs to this evaluation, not to the
    // declaration of the temporary (e.g. when its length changes in a loop).
    bool runtime_length = capture_length &&
        !ASRUtils::is_pointer(type_duplicated) &&
        str_type->m_len_kind == ASR::string_length_kindType::ExpressionLength &&
        !ASRUtils::is_value_constant(ASRUtils::expr_value(str_type->m_len));
    if (str_type->m_len_kind == ASR::string_length_kindType::AssumedLength ||
            str_type->m_len_kind == ASR::string_length_kindType::ImplicitLength ||
            runtime_length) {
        str_type->m_len = nullptr;
        str_type->m_len_kind = ASR::string_length_kindType::DeferredLength;
    }
    if (str_type->m_physical_type == ASR::string_physical_typeType::CChar &&
            !ASRUtils::is_pointer(type_duplicated)) {
        str_type->m_physical_type = ASR::string_physical_typeType::DescriptorString;
        if (ASRUtils::is_array(type_duplicated) &&
                ASRUtils::extract_physical_type(type_duplicated) ==
                    ASR::array_physical_typeType::StringArraySinglePointer) {
            type_duplicated = ASRUtils::duplicate_type(al, type_duplicated, nullptr,
                ASR::array_physical_typeType::PointerArray, true);
        }
    }
    if (str_type->m_len_kind == ASR::string_length_kindType::DeferredLength &&
            !ASRUtils::is_allocatable(type_duplicated) &&
            !ASRUtils::is_pointer(type_duplicated)) {
        type_duplicated = ASRUtils::TYPE(
            ASRUtils::make_Allocatable_t_util(al, loc, type_duplicated));
    }
    return ASR::intern_ttype_tree(al, type_duplicated);
}

ASR::ttype_t* get_pointer_type_for_target(Allocator& al, ASR::expr_t* target,
    const Location& loc) {
    ASR::ttype_t* target_type = ASRUtils::expr_type(target);
    ASR::ttype_t* array_type = ASRUtils::is_assumed_rank_array(target_type) ?
        ASRUtils::duplicate_type(al, target_type) :
        ASRUtils::create_array_type_with_empty_dims(al,
            ASRUtils::extract_n_dims_from_ttype(target_type), target_type);
    return ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, array_type));
}

ASR::expr_t* create_temporary_variable_for_scalar(Allocator& al,
    ASR::expr_t* value, SymbolTable* scope, std::string name_hint, bool is_pointer_required) {
    ASR::ttype_t* value_type = ASRUtils::expr_type(value);
    if (is_pointer_required && !ASRUtils::is_pointer(value_type)) {
        value_type = ASRUtils::TYPE(ASR::make_Pointer_t(
            al, value->base.loc, value_type));
    }
    LCOMPILERS_ASSERT(!ASRUtils::is_array(value_type));

    ASR::ttype_t* var_type = normalize_string_temporary_type(al,
        value->base.loc, ASRUtils::duplicate_type(al, value_type), true);
    std::string var_name = PassUtils::temporary_name(scope, name_hint);
    ASR::symbol_t* temporary_variable = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
        al, value->base.loc, scope, s2c(al, var_name), nullptr, 0, ASR::intentType::Local,
        nullptr, nullptr, ASR::storage_typeType::Default, var_type, ASRUtils::get_struct_sym_from_struct_expr(value), ASR::abiType::Source,
        ASR::accessType::Public, ASR::presenceType::Required, false));
    scope->add_symbol(var_name, temporary_variable);

    return ASRUtils::EXPR(ASR::make_Var_t(al, temporary_variable->base.loc, temporary_variable));
}

// The type of a temporary that is sized with the lengths `ub - lb + 1`
// that semantics gave the type of an expression, which may be negative.
// Its extents are max(0, length), as those of the explicit-shape arrays
// the lengths were taken from (see function_call_in_declaration).
static ASR::ttype_t* clamp_extents(Allocator& al, ASR::ttype_t* type) {
    ASR::dimension_t* dims = nullptr;
    size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, dims);
    Vec<ASR::dimension_t> clamped;
    clamped.reserve(al, n_dims);
    bool changed = false;
    for (size_t i = 0; i < n_dims; i++) {
        ASR::dimension_t dim = dims[i];
        if (dim.m_length != nullptr) {
            dim.m_length = ASRUtils::Max::create_extent(al, dim.m_length);
            changed = changed || dim.m_length != dims[i].m_length;
        }
        clamped.push_back(al, dim);
    }
    return changed ? ASRUtils::duplicate_type(al, type, &clamped,
        ASRUtils::extract_physical_type(type), true) : type;
}

// Matches LLVMArrUtils::MAX_STACK_ARRAY_SIZE (32 KiB) so small compile-time
// fixed-size expression temporaries stay on the stack without heap allocation.
static constexpr int64_t MAX_STACK_TEMP_ARRAY_BYTES = 32 * 1024;

// The largest derived type that is copied into a variable on the stack. There is a
// variable for each statement that makes a copy, and entering the procedure
// initializes it, so that larger ones are allocated when the copy is made.
static constexpr int64_t MAX_STACK_TEMP_STRUCT_BYTES = 1024;

static bool is_device_scope(SymbolTable* scope) {
    for (SymbolTable* s = scope; s; s = s->parent) {
        if (s->asr_owner && ASR::is_a<ASR::symbol_t>(*s->asr_owner)) {
            ASR::symbol_t* owner = ASR::down_cast<ASR::symbol_t>(s->asr_owner);
            if (ASR::is_a<ASR::Function_t>(*owner) &&
                    ASRUtils::runs_on_device(*ASR::down_cast<ASR::Function_t>(owner))) {
                return true;
            }
        }
    }
    return false;
}

// The innermost scope for a variable that a statement in `scope` needs, which
// is not that of an ASSOCIATE construct, whose variables are the associate
// names
static SymbolTable* get_scope_for_temporaries(SymbolTable* scope) {
    while( scope->asr_owner && ASR::is_a<ASR::symbol_t>(*scope->asr_owner) &&
            ASR::is_a<ASR::AssociateBlock_t>(
                *ASR::down_cast<ASR::symbol_t>(scope->asr_owner)) ) {
        scope = scope->parent;
    }
    return scope;
}

static bool is_primitive_stack_temp_element_type(ASR::ttype_t* t) {
    t = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable(
                ASRUtils::type_get_past_pointer(t)));
    switch (t->type) {
        case ASR::ttypeType::Integer:
        case ASR::ttypeType::UnsignedInteger:
        case ASR::ttypeType::Real:
        case ASR::ttypeType::Complex:
        case ASR::ttypeType::Logical:
            return true;
        default:
            return false;
    }
}

static bool extract_constant_dims_from_expr(
    Allocator& al, ASR::expr_t* expr,
    const ExprsWithTargetType* exprs_with_target,
    Vec<ASR::dimension_t>& out_dims, int depth = 0) {
    if (!expr || depth > 32) {
        return false;
    }
    ASR::ttype_t* expr_t = ASRUtils::expr_type(expr);
    if (!expr_t || !ASRUtils::is_array(expr_t)) {
        return false;
    }
    if (ASRUtils::is_fixed_size_array(expr_t)) {
        ASR::dimension_t* m_dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(expr_t, m_dims);
        out_dims.reserve(al, n_dims);
        ASR::ttype_t* int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, expr->base.loc, 4));
        for (size_t i = 0; i < n_dims; i++) {
            int64_t dim_len = -1;
            if (!m_dims[i].m_length ||
                !ASRUtils::extract_value(ASRUtils::expr_value(m_dims[i].m_length), dim_len) ||
                dim_len <= 0) {
                return false;
            }
            ASR::dimension_t dim;
            dim.loc = expr->base.loc;
            dim.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, expr->base.loc, 1, int32_type));
            dim.m_length = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, expr->base.loc, dim_len, int32_type));
            out_dims.push_back(al, dim);
        }
        return true;
    }
    switch (expr->type) {
        case ASR::exprType::ArrayPhysicalCast: {
            return extract_constant_dims_from_expr(
                al, ASR::down_cast<ASR::ArrayPhysicalCast_t>(expr)->m_arg,
                exprs_with_target, out_dims, depth + 1);
        }
        case ASR::exprType::BufferCast: {
            return extract_constant_dims_from_expr(
                al, ASR::down_cast<ASR::BufferCast_t>(expr)->m_arg,
                exprs_with_target, out_dims, depth + 1);
        }
        case ASR::exprType::ArraySection: {
            ASR::ArraySection_t* sec = ASR::down_cast<ASR::ArraySection_t>(expr);
            size_t expected_rank = ASRUtils::extract_n_dims_from_ttype(expr_t);
            Vec<ASR::dimension_t> dims;
            dims.reserve(al, expected_rank);
            ASR::ttype_t* int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, expr->base.loc, 4));
            for (size_t i = 0; i < sec->n_args; i++) {
                if (sec->m_args[i].m_step != nullptr) {
                    int64_t start = 0, end = 0, step = 1;
                    if (!sec->m_args[i].m_left || !sec->m_args[i].m_right ||
                        !ASRUtils::extract_value(ASRUtils::expr_value(sec->m_args[i].m_left), start) ||
                        !ASRUtils::extract_value(ASRUtils::expr_value(sec->m_args[i].m_right), end) ||
                        !ASRUtils::extract_value(ASRUtils::expr_value(sec->m_args[i].m_step), step) ||
                        step == 0) {
                        return false;
                    }
                    int64_t dim_len = ((step > 0 && start > end) || (step < 0 && start < end))
                        ? 0 : (end - start) / step + 1;
                    if (dim_len <= 0) {
                        return false;
                    }
                    ASR::dimension_t dim;
                    dim.loc = expr->base.loc;
                    dim.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, expr->base.loc, 1, int32_type));
                    dim.m_length = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, expr->base.loc, dim_len, int32_type));
                    dims.push_back(al, dim);
                } else if (sec->m_args[i].m_right != nullptr &&
                           ASRUtils::is_array(ASRUtils::expr_type(sec->m_args[i].m_right))) {
                    int64_t vs_size = ASRUtils::get_fixed_size_of_array(
                        ASRUtils::expr_type(sec->m_args[i].m_right));
                    if (vs_size <= 0) {
                        return false;
                    }
                    ASR::dimension_t dim;
                    dim.loc = expr->base.loc;
                    dim.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, expr->base.loc, 1, int32_type));
                    dim.m_length = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, expr->base.loc, vs_size, int32_type));
                    dims.push_back(al, dim);
                }
            }
            if (dims.size() != expected_rank) {
                return false;
            }
            out_dims = dims;
            return true;
        }
        case ASR::exprType::Var: {
            if (!exprs_with_target) {
                return false;
            }
            ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(expr)->m_v;
            for (const auto& entry : *exprs_with_target) {
                if (entry.second.second == targetType::GeneratedTargetPointerForArraySection &&
                    entry.second.first && ASR::is_a<ASR::Var_t>(*entry.second.first) &&
                    ASR::down_cast<ASR::Var_t>(entry.second.first)->m_v == sym) {
                    return extract_constant_dims_from_expr(
                        al, entry.first, exprs_with_target, out_dims, depth + 1);
                }
            }
            return false;
        }
        case ASR::exprType::ArrayBroadcast: {
            ASR::ArrayBroadcast_t* bc = ASR::down_cast<ASR::ArrayBroadcast_t>(expr);
            if (bc->m_shape && ASR::is_a<ASR::IntrinsicArrayFunction_t>(*bc->m_shape)) {
                ASR::IntrinsicArrayFunction_t* iaf = ASR::down_cast<ASR::IntrinsicArrayFunction_t>(bc->m_shape);
                if (iaf->m_arr_intrinsic_id == static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Shape) &&
                    iaf->n_args >= 1) {
                    return extract_constant_dims_from_expr(
                        al, iaf->m_args[0], exprs_with_target, out_dims, depth + 1);
                }
            }
            return false;
        }
        case ASR::exprType::RealBinOp:
        case ASR::exprType::IntegerBinOp:
        case ASR::exprType::UnsignedIntegerBinOp:
        case ASR::exprType::ComplexBinOp:
        case ASR::exprType::LogicalBinOp:
        case ASR::exprType::RealCompare:
        case ASR::exprType::IntegerCompare:
        case ASR::exprType::UnsignedIntegerCompare:
        case ASR::exprType::ComplexCompare:
        case ASR::exprType::LogicalCompare: {
            ASR::expr_t* left = nullptr;
            ASR::expr_t* right = nullptr;
            switch (expr->type) {
                case ASR::exprType::RealBinOp: { auto* b = ASR::down_cast<ASR::RealBinOp_t>(expr); left = b->m_left; right = b->m_right; break; }
                case ASR::exprType::IntegerBinOp: { auto* b = ASR::down_cast<ASR::IntegerBinOp_t>(expr); left = b->m_left; right = b->m_right; break; }
                case ASR::exprType::UnsignedIntegerBinOp: { auto* b = ASR::down_cast<ASR::UnsignedIntegerBinOp_t>(expr); left = b->m_left; right = b->m_right; break; }
                case ASR::exprType::ComplexBinOp: { auto* b = ASR::down_cast<ASR::ComplexBinOp_t>(expr); left = b->m_left; right = b->m_right; break; }
                case ASR::exprType::LogicalBinOp: { auto* b = ASR::down_cast<ASR::LogicalBinOp_t>(expr); left = b->m_left; right = b->m_right; break; }
                case ASR::exprType::RealCompare: { auto* b = ASR::down_cast<ASR::RealCompare_t>(expr); left = b->m_left; right = b->m_right; break; }
                case ASR::exprType::IntegerCompare: { auto* b = ASR::down_cast<ASR::IntegerCompare_t>(expr); left = b->m_left; right = b->m_right; break; }
                case ASR::exprType::UnsignedIntegerCompare: { auto* b = ASR::down_cast<ASR::UnsignedIntegerCompare_t>(expr); left = b->m_left; right = b->m_right; break; }
                case ASR::exprType::ComplexCompare: { auto* b = ASR::down_cast<ASR::ComplexCompare_t>(expr); left = b->m_left; right = b->m_right; break; }
                case ASR::exprType::LogicalCompare: { auto* b = ASR::down_cast<ASR::LogicalCompare_t>(expr); left = b->m_left; right = b->m_right; break; }
                default: break;
            }
            if (left && ASRUtils::is_array(ASRUtils::expr_type(left)) &&
                extract_constant_dims_from_expr(al, left, exprs_with_target, out_dims, depth + 1)) {
                return true;
            }
            if (right && ASRUtils::is_array(ASRUtils::expr_type(right)) &&
                extract_constant_dims_from_expr(al, right, exprs_with_target, out_dims, depth + 1)) {
                return true;
            }
            return false;
        }
        case ASR::exprType::RealUnaryMinus:
            return extract_constant_dims_from_expr(al, ASR::down_cast<ASR::RealUnaryMinus_t>(expr)->m_arg, exprs_with_target, out_dims, depth + 1);
        case ASR::exprType::IntegerUnaryMinus:
            return extract_constant_dims_from_expr(al, ASR::down_cast<ASR::IntegerUnaryMinus_t>(expr)->m_arg, exprs_with_target, out_dims, depth + 1);
        case ASR::exprType::ComplexUnaryMinus:
            return extract_constant_dims_from_expr(al, ASR::down_cast<ASR::ComplexUnaryMinus_t>(expr)->m_arg, exprs_with_target, out_dims, depth + 1);
        case ASR::exprType::LogicalNot:
            return extract_constant_dims_from_expr(al, ASR::down_cast<ASR::LogicalNot_t>(expr)->m_arg, exprs_with_target, out_dims, depth + 1);
        case ASR::exprType::Cast:
            return extract_constant_dims_from_expr(al, ASR::down_cast<ASR::Cast_t>(expr)->m_arg, exprs_with_target, out_dims, depth + 1);
        case ASR::exprType::IntrinsicElementalFunction: {
            ASR::IntrinsicElementalFunction_t* ief = ASR::down_cast<ASR::IntrinsicElementalFunction_t>(expr);
            for (size_t i = 0; i < ief->n_args; i++) {
                if (ief->m_args[i] && ASRUtils::is_array(ASRUtils::expr_type(ief->m_args[i])) &&
                    extract_constant_dims_from_expr(al, ief->m_args[i], exprs_with_target, out_dims, depth + 1)) {
                    return true;
                }
            }
            return false;
        }
        case ASR::exprType::FunctionCall: {
            ASR::FunctionCall_t* fc = ASR::down_cast<ASR::FunctionCall_t>(expr);
            if (ASRUtils::is_elemental(fc->m_name)) {
                for (size_t i = 0; i < fc->n_args; i++) {
                    if (fc->m_args[i].m_value && ASRUtils::is_array(ASRUtils::expr_type(fc->m_args[i].m_value)) &&
                        extract_constant_dims_from_expr(al, fc->m_args[i].m_value, exprs_with_target, out_dims, depth + 1)) {
                        return true;
                    }
                }
            }
            return false;
        }
        default:
            return false;
    }
}

static ASR::expr_t* create_temporary_variable_for_array_impl(Allocator& al,
    ASR::expr_t* value, SymbolTable* scope, std::string name_hint,
    bool is_pointer_required, bool override_physical_type,
    const ExprsWithTargetType* exprs_with_target) {
    ASR::ttype_t* value_type = ASRUtils::expr_type(value);
    LCOMPILERS_ASSERT(ASRUtils::is_array(value_type));

    /* Figure out the type of the temporary array variable */
    ASR::dimension_t* value_m_dims = nullptr;
    size_t value_n_dims = ASRUtils::extract_dimensions_from_ttype(value_type, value_m_dims);

    if (ASR::is_a<ASR::IntegerCompare_t>(*value)) {
        ASR::IntegerCompare_t* integer_compare = ASR::down_cast<ASR::IntegerCompare_t>(value);
        ASR::ttype_t* logical_type = ASRUtils::extract_type(value_type);

        ASR::ttype_t* left_type = ASRUtils::expr_type(integer_compare->m_left);
        ASR::ttype_t* right_type = ASRUtils::expr_type(integer_compare->m_right);

        if (ASR::is_a<ASR::Array_t>(*left_type)) {
            ASR::Array_t* left_array_type = ASR::down_cast<ASR::Array_t>(left_type);
            ASR::dimension_t* left_m_dims = nullptr;
            size_t left_n_dims = ASRUtils::extract_dimensions_from_ttype(left_type, left_m_dims);
            value_m_dims = left_m_dims;
            value_n_dims = left_n_dims;

            if (left_array_type->m_physical_type == ASR::array_physical_typeType::FixedSizeArray) {
                ASR::ttype_t* logical_array_type = ASRUtils::TYPE(ASR::make_Array_t(al, value->base.loc, logical_type, left_m_dims, left_n_dims, ASR::array_physical_typeType::FixedSizeArray, ASR::memory_spaceType::Global));
                value_type = logical_array_type;
            } else {
                ASR::ttype_t* logical_array_type = ASRUtils::TYPE(ASR::make_Array_t(al, value->base.loc, logical_type, left_m_dims, left_n_dims, ASR::array_physical_typeType::PointerArray, ASR::memory_spaceType::Global));
                value_type = logical_array_type;
            }
        } else if (ASR::is_a<ASR::Array_t>(*right_type)) {
            ASR::Array_t* right_array_type = ASR::down_cast<ASR::Array_t>(right_type);
            ASR::dimension_t* right_m_dims = nullptr;
            size_t right_n_dims = ASRUtils::extract_dimensions_from_ttype(right_type, right_m_dims);
            value_m_dims = right_m_dims;
            value_n_dims = right_n_dims;

            if (right_array_type->m_physical_type == ASR::array_physical_typeType::FixedSizeArray) {
                ASR::ttype_t* logical_array_type = ASRUtils::TYPE(ASR::make_Array_t(al, value->base.loc, logical_type, right_m_dims, right_n_dims, ASR::array_physical_typeType::FixedSizeArray, ASR::memory_spaceType::Global));
                value_type = logical_array_type;
            } else {
                ASR::ttype_t* logical_array_type = ASRUtils::TYPE(ASR::make_Array_t(al, value->base.loc, logical_type, right_m_dims, right_n_dims, ASR::array_physical_typeType::PointerArray, ASR::memory_spaceType::Global));
                value_type = logical_array_type;
            }
        }
    }
    // dimensions can be different for an ArrayConstructor e.g. [1, a], where `a` is an
    // ArrayConstructor like [5, 2, 1]
    if (ASR::is_a<ASR::ArrayConstructor_t>(*value) &&
           !PassUtils::is_args_contains_allocatable(value)) {
        ASR::ArrayConstructor_t* arr_constructor = ASR::down_cast<ASR::ArrayConstructor_t>(value);
        ASR::expr_t* constructor_size = ASRUtils::get_ArrayConstructor_size(al, arr_constructor);
        if( constructor_size != nullptr ) {
            value_type = ASRUtils::with_changed<ASR::Array_t>(al, value_type,
                [&](ASR::Array_t &a) { a.m_dims[0].m_length = constructor_size; });
            arr_constructor->m_type = value_type;
            value_n_dims = ASRUtils::extract_dimensions_from_ttype(value_type, value_m_dims);
        }
    }
    bool is_fixed_sized_array = ASRUtils::is_fixed_size_array(value_type);
    bool is_size_only_dependent_on_arguments = ASRUtils::is_dimension_dependent_only_on_arguments(
        value_m_dims, value_n_dims);
    bool is_allocatable = ASRUtils::is_allocatable(value_type);
    // Only preserve pointer type for function calls returning pointers.
    // For Var expressions (e.g., pass-generated _array_section_pointer_),
    // we need an allocatable deep-copy temporary, not a pointer alias.
    bool is_pointer_func = ASRUtils::is_pointer(value_type) &&
        ASR::is_a<ASR::FunctionCall_t>(*value);
    bool is_compile_time = ASRUtils::is_value_constant(ASRUtils::expr_value(value));
    ASR::ttype_t* var_type = nullptr;
    if( (is_fixed_sized_array || is_size_only_dependent_on_arguments || is_allocatable || is_pointer_func) &&
        !is_pointer_required ) {
        if( is_fixed_sized_array && override_physical_type ) {
            value_type = ASRUtils::duplicate_type(al, value_type, nullptr,
                ASR::array_physical_typeType::FixedSizeArray, true);
        }
        var_type = is_size_only_dependent_on_arguments && !is_allocatable
            && !is_pointer_func ? clamp_extents(al, value_type) : value_type;
        if( !is_allocatable && !is_pointer_func &&
            ASRUtils::can_be_fixed_size_local_array(var_type) ) {
            var_type = ASRUtils::duplicate_type(al, var_type, nullptr,
                ASR::array_physical_typeType::FixedSizeArray, true);
        }
    } else {
        bool promoted_to_fixed_size = false;
        if (!is_pointer_required && !is_compile_time && value_n_dims > 0 &&
            !is_device_scope(scope) &&
            is_primitive_stack_temp_element_type(value_type)) {
            Vec<ASR::dimension_t> const_dims;
            if (extract_constant_dims_from_expr(al, value, exprs_with_target, const_dims) &&
                const_dims.size() == value_n_dims) {
                ASR::ttype_t* elem_type = ASRUtils::type_get_past_array(
                    ASRUtils::type_get_past_allocatable(
                        ASRUtils::type_get_past_pointer(value_type)));
                ASR::ttype_t* fixed_type = ASRUtils::TYPE(ASR::make_Array_t(
                    al, value->base.loc, elem_type, const_dims.p, const_dims.size(),
                    ASR::array_physical_typeType::FixedSizeArray, ASR::memory_spaceType::Global));
                auto [type_bytes, _align] = ASRUtils::compute_type_size_align(fixed_type);
                if (type_bytes > 0 && type_bytes <= MAX_STACK_TEMP_ARRAY_BYTES) {
                    var_type = fixed_type;
                    promoted_to_fixed_size = true;
                }
            }
        }
        if (!promoted_to_fixed_size) {
            var_type = ASRUtils::create_array_type_with_empty_dims(al, value_n_dims, value_type);
            if( is_pointer_required &&
                ((ASR::is_a<ASR::ArraySection_t>(*value) &&
                  !ASRUtils::is_array_indexed_with_array_indices(ASR::down_cast<ASR::ArraySection_t>(value))) ||
                 ASRUtils::is_pointer(value_type)) ) {
                if( ASRUtils::is_simd_array(value) ) {
                    var_type = ASRUtils::expr_type(value);
                } else {
                    var_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, var_type->base.loc, var_type));
                }
            } else {
                var_type = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(al, var_type->base.loc, var_type));
            }
        }
    }
    var_type = normalize_string_temporary_type(al, value->base.loc, var_type, true);
    if (ASR::is_a<ASR::FunctionCall_t>(*value)) {
        ASR::FunctionCall_t* func_call = ASR::down_cast<ASR::FunctionCall_t>(value);
        ASRUtils::ReplaceFunctionParamWithArg replacer(al, func_call->m_args, func_call->n_args);
        var_type = replacer.replace_type(var_type);
    }

    std::string var_name = PassUtils::temporary_name(scope, name_hint);
    if (is_compile_time) {
        ASR::expr_t* const_value = ASRUtils::expr_value(value);
        ASR::ttype_t* const_type = ASRUtils::expr_type(const_value);
        ASR::ttype_t* var_type_for_param = value_type;
        if( ASRUtils::is_array(const_type) &&
            ASRUtils::extract_physical_type(const_type) !=
            ASRUtils::extract_physical_type(value_type) ) {
            var_type_for_param = const_type;
        }
        ASR::symbol_t* temporary_variable = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
            al, value->base.loc, scope, s2c(al, var_name), nullptr, 0, ASR::intentType::Local,
            const_value, const_value, ASR::storage_typeType::Parameter,
            var_type_for_param, ASRUtils::get_struct_sym_from_struct_expr(value), ASR::abiType::Source,
            ASR::accessType::Public, ASR::presenceType::Required, false));
        scope->add_symbol(var_name, temporary_variable);
        return ASRUtils::EXPR(ASR::make_Var_t(al, temporary_variable->base.loc, temporary_variable));
    }
    ASR::symbol_t* temporary_variable = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
        al, value->base.loc, scope, s2c(al, var_name), nullptr, 0, ASR::intentType::Local,
        nullptr, nullptr, ASR::storage_typeType::Default, var_type, ASRUtils::get_struct_sym_from_struct_expr(value), ASR::abiType::Source,
        ASR::accessType::Public, ASR::presenceType::Required, false));
    scope->add_symbol(var_name, temporary_variable);

    return ASRUtils::EXPR(ASR::make_Var_t(al, temporary_variable->base.loc, temporary_variable));
}

ASR::expr_t* create_temporary_variable_for_array(Allocator& al,
    ASR::expr_t* value, SymbolTable* scope, std::string name_hint,
    bool is_pointer_required, bool override_physical_type) {
    return create_temporary_variable_for_array_impl(
        al, value, scope, std::move(name_hint), is_pointer_required,
        override_physical_type, nullptr);
}

ASR::expr_t* create_temporary_variable_for_array(Allocator& al, const Location& loc,
    SymbolTable* scope, std::string name_hint, ASR::ttype_t* value_type,
    ASR::expr_t* value = nullptr, ASR::symbol_t* type_declaration = nullptr) {
    ASR::symbol_t* type_decl = type_declaration;
    if (type_decl == nullptr && value) {
        type_decl = ASRUtils::get_struct_sym_from_struct_expr(value);
    }

    std::string var_name = PassUtils::temporary_name(scope, name_hint);
    ASR::symbol_t* temporary_variable = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
        al, loc, scope, s2c(al, var_name), nullptr, 0, ASR::intentType::Local,
        nullptr, nullptr, ASR::storage_typeType::Default, value_type, type_decl, ASR::abiType::Source,
        ASR::accessType::Public, ASR::presenceType::Required, false));
    if( value != nullptr && ASRUtils::is_pointer(value_type) ) {
        ASR::down_cast<ASR::Variable_t>(temporary_variable)->m_contiguous_attr =
            ASRUtils::is_simply_contiguous(value);
    }
    scope->add_symbol(var_name, temporary_variable);

    return ASRUtils::EXPR(ASR::make_Var_t(al, temporary_variable->base.loc, temporary_variable));
}

ASR::expr_t* create_temporary_variable_for_struct(Allocator& al,
    ASR::expr_t* value, SymbolTable* scope, std::string name_hint) {
    ASR::ttype_t* value_type = ASRUtils::expr_type(value);
    LCOMPILERS_ASSERT(ASRUtils::is_struct(*value_type));

    std::string var_name = PassUtils::temporary_name(scope, name_hint);
    ASR::symbol_t* temporary_variable = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
        al, value->base.loc, scope, s2c(al, var_name), nullptr, 0, ASR::intentType::Local,
        nullptr, nullptr, ASR::storage_typeType::Default, value_type, ASRUtils::get_struct_sym_from_struct_expr(value), ASR::abiType::Source,
        ASR::accessType::Public, ASR::presenceType::Required, false));
    scope->add_symbol(var_name, temporary_variable);

    return ASRUtils::EXPR(ASR::make_Var_t(al, temporary_variable->base.loc, temporary_variable));
}

template <typename T>
ASR::expr_t* get_first_array_function_args(T* func) {
    int64_t first_array_arg_idx = -1;
    ASR::expr_t* first_array_arg = nullptr;
    if constexpr (std::is_same_v<T, ASR::FunctionCall_t>) {
        // Self is already in args at the PASS position; no special
        // m_dt handling needed.
        if (ASR::expr_t* shape_arg = ASRUtils::elemental_call_shape_arg(*func)) {
            return shape_arg;
        }
    }
    for (int64_t i = 0; i < (int64_t)func->n_args; i++) {
        ASR::ttype_t* func_arg_type;
        if constexpr (std::is_same_v<T, ASR::FunctionCall_t>) {
            func_arg_type = ASRUtils::expr_type(func->m_args[i].m_value);
        } else {
            func_arg_type = ASRUtils::expr_type(func->m_args[i]);
        }
        if (ASRUtils::is_array(func_arg_type)) {
            first_array_arg_idx = i;
            break;
        }
    }
    LCOMPILERS_ASSERT(first_array_arg_idx != -1)
    if constexpr (std::is_same_v<T, ASR::FunctionCall_t>) {
        first_array_arg = func->m_args[first_array_arg_idx].m_value;
    } else {
        first_array_arg = func->m_args[first_array_arg_idx];
    }
    return first_array_arg;
}

ASR::symbol_t* extract_symbol(ASR::expr_t* expr);

/*
    sets allocation dimensions of an elemental function, which can be
    either an intrinsic elemental function or a user-defined
*/
template <typename T>
void set_allocation_dims_elemental_function(
    Allocator& al, const Location& loc,
    T* elemental_function,
    Vec<ASR::dimension_t>& allocate_dims
) {
    ASR::expr_t* int32_one = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                al, loc, 1, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4))));
    size_t n_dims = ASRUtils::extract_n_dims_from_ttype(elemental_function->m_type);
    allocate_dims.reserve(al, n_dims);
    ASR::expr_t* first_array_arg = get_first_array_function_args(elemental_function);
    // A fused argument is scalarized later; size its array operand, not
    // the elemental expression that will become a scalar function call.
    ASR::expr_t* shape_arg = ASRUtils::get_expr_size_expr(
        ASRUtils::get_past_array_physical_cast(first_array_arg));
    if (shape_arg != nullptr) {
        first_array_arg = shape_arg;
    }
    // Set allocate_dims
    for( size_t i = 0; i < n_dims; i++ ) {
        ASR::dimension_t allocate_dim;
        allocate_dim.loc = loc;
        allocate_dim.m_start = int32_one;
        ASR::expr_t* size_i_1 = ASRUtils::EXPR(ASR::make_ArraySize_t(
            al, loc, ASRUtils::get_past_array_physical_cast(first_array_arg),
            ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                al, loc, i + 1, ASRUtils::expr_type(int32_one))),
            ASRUtils::expr_type(int32_one), nullptr));
        allocate_dim.m_length = size_i_1;
        allocate_dims.push_back(al, allocate_dim);
    }
}

// The character length of the result of these intrinsics is that of their
// first argument. Taking it from that argument avoids evaluating the
// intrinsic itself, which is later implemented by a subroutine.
static ASR::expr_t* intrinsic_array_result_len(Allocator& al,
        const Location& loc, ASR::expr_t* value) {
    if( ASR::is_a<ASR::ArrayReshape_t>(*value) &&
            ASRUtils::is_character(*ASRUtils::expr_type(value)) ) {
        ASRUtils::ASRBuilder b(al, loc);
        return b.StringLen(ASR::down_cast<ASR::ArrayReshape_t>(value)->m_array);
    }
    if( !ASR::is_a<ASR::IntrinsicArrayFunction_t>(*value) ||
            !ASRUtils::is_character(*ASRUtils::expr_type(value)) ) {
        return nullptr;
    }
    ASR::IntrinsicArrayFunction_t* intrinsic_array_function =
        ASR::down_cast<ASR::IntrinsicArrayFunction_t>(value);
    switch( intrinsic_array_function->m_arr_intrinsic_id ) {
        case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Cshift):
        case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Eoshift):
        case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Pack):
        case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Spread):
        case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Transpose):
        case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Unpack): {
            ASRUtils::ASRBuilder b(al, loc);
            return b.StringLen(intrinsic_array_function->m_args[0]);
        }
        default:
            return nullptr;
    }
}

// The array whose shape an elemental operand has. An operand such as an
// elemental intrinsic is scalarized later, so the temporary is sized from
// the array it is applied to rather than from the operand itself.
static ASR::expr_t* elemental_shape_source(ASR::expr_t* arg) {
    ASR::expr_t* shape_arg = ASRUtils::get_expr_size_expr(
        ASRUtils::get_past_array_physical_cast(arg));
    return shape_arg != nullptr ? shape_arg : arg;
}

// Element `i`, counted from zero, of the `shape` argument of `reshape`. Its
// size is constant, but its lower bound need not be one.
static ASR::expr_t* get_reshape_extent(ASRUtils::ASRBuilder& b,
        ASR::expr_t* shape, int i) {
    ASR::dimension_t* dims = nullptr;
    ASRUtils::extract_dimensions_from_ttype(ASRUtils::expr_type(
        ASRUtils::get_past_array_physical_cast(shape)), dims);
    int64_t start = 1;
    if( dims[0].m_start == nullptr || !ASRUtils::extract_value(
            ASRUtils::expr_value(dims[0].m_start), start) ) {
        start = 1;
    }
    return b.ArrayItem_01(shape, {b.i32(start + i)});
}

bool set_allocation_size(
    Allocator& al, ASR::expr_t* value,
    ASR::expr_t* temporary_var,
    Vec<ASR::dimension_t>& allocate_dims,
    size_t target_n_dims, bool& add_allocated_check,
    ASR::expr_t* &len_allocte_expr /*Strings Allocation*/,
    ASRUtils::ArraySizeStatements* size_stmts = nullptr
) {
    if ( !ASRUtils::is_array(ASRUtils::expr_type(value)) ) {
        return false;
    }
    const Location& loc = value->base.loc;
    ASR::expr_t* int32_one = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                al, loc, 1, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4))));
    ASR::expr_t* int64_one = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
        al, loc, 1, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8))));
    if( ASRUtils::is_fixed_size_array(ASRUtils::expr_type(value)) ) {
        ASR::dimension_t* m_dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(
            ASRUtils::expr_type(value), m_dims);
        allocate_dims.reserve(al, n_dims);
        for( size_t i = 0; i < n_dims; i++ ) {
            ASR::dimension_t allocate_dim;
            allocate_dim.loc = value->base.loc;
            allocate_dim.m_start = int32_one;
            allocate_dim.m_length = m_dims[i].m_length;
            allocate_dims.push_back(al, allocate_dim);
        }
        // Set len_allocte_expr for deferred-length character arrays
        if( ASRUtils::is_character(*ASRUtils::expr_type(value)) ) {
            ASR::String_t* str_type = ASRUtils::get_string_type(
                ASRUtils::expr_type(value));
            if( str_type->m_len ) {
                len_allocte_expr = str_type->m_len;
            } else if( ASR::expr_t* len = intrinsic_array_result_len(al, loc, value) ) {
                len_allocte_expr = len;
            } else {
                ASRUtils::ASRBuilder b(al, loc);
                len_allocte_expr = ASRUtils::StringConcat::get_safe_string_len(al, loc, value, ASRUtils::expr_type(value), b);
            }
        }
        return true;
    }
    switch( value->type ) {
        case ASR::exprType::FunctionCall: {
            ASR::FunctionCall_t* function_call = ASR::down_cast<ASR::FunctionCall_t>(value);
            ASR::ttype_t* type = function_call->m_type;
            if( ASRUtils::is_allocatable(type) || ASRUtils::is_pointer(type) ) {
                return false;
            }
            if (ASRUtils::is_character(*type)) {
                len_allocte_expr = ASRUtils::get_string_type(type)->m_len;
            }
            if (ASRUtils::is_elemental(function_call->m_name)) {
                set_allocation_dims_elemental_function(al, loc, function_call, allocate_dims);
                break;
            }
            ASRUtils::ExprStmtDuplicator duplicator(al);
            ASR::dimension_t* dims = nullptr;
            size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, dims);
            allocate_dims.reserve(al, n_dims);
            for( size_t i = 0; i < n_dims; i++ ) {
                ASR::dimension_t dim = dims[i];
                ASR::dimension_t dim_copy;
                dim_copy.loc = dim.loc;
                dim_copy.m_start = !dim.m_start ? nullptr : duplicator.duplicate_expr(dim.m_start);
                dim_copy.m_length = !dim.m_length ? nullptr : duplicator.duplicate_expr(dim.m_length);
                LCOMPILERS_ASSERT(dim_copy.m_start);
                LCOMPILERS_ASSERT(dim_copy.m_length);
                allocate_dims.push_back(al, dim_copy);
            }
            break ;
        }
        case ASR::exprType::IntegerBinOp:
        case ASR::exprType::RealBinOp:
        case ASR::exprType::ComplexBinOp:
        case ASR::exprType::LogicalBinOp:
        case ASR::exprType::UnsignedIntegerBinOp:
        case ASR::exprType::IntegerCompare:
        case ASR::exprType::RealCompare:
        case ASR::exprType::ComplexCompare:
        case ASR::exprType::LogicalCompare:
        case ASR::exprType::UnsignedIntegerCompare:
        case ASR::exprType::StringCompare:
        case ASR::exprType::IntegerUnaryMinus:
        case ASR::exprType::RealUnaryMinus:
        case ASR::exprType::ComplexUnaryMinus: {
            /*
                Collect all the variables from these expressions,
                then take the size of one of the arrays having
                maximum dimensions for now. For now LFortran will
                assume that broadcasting is doable for arrays with lesser
                dimensions and the array having maximum dimensions
                has compatible size of each dimension with other arrays.
            */

            Vec<ASR::expr_t*> array_vars; array_vars.reserve(al, 1);
            ArrayVarCollector array_var_collector(al, array_vars);
            array_var_collector.visit_expr(*value);
            Vec<ASR::expr_t*> arrays_with_maximum_rank;
            arrays_with_maximum_rank.reserve(al, 1);
            LCOMPILERS_ASSERT(target_n_dims > 0);
            for( size_t i = 0; i < array_vars.size(); i++ ) {
                if( (size_t) ASRUtils::extract_n_dims_from_ttype(
                        ASRUtils::expr_type(array_vars[i])) == target_n_dims ) {
                    arrays_with_maximum_rank.push_back(al, array_vars[i]);
                }
            }

            LCOMPILERS_ASSERT(arrays_with_maximum_rank.size() > 0);
            ASR::expr_t* selected_array = arrays_with_maximum_rank[0];
            allocate_dims.reserve(al, target_n_dims);
            for( size_t i = 0; i < target_n_dims; i++ ) {
                ASR::dimension_t allocate_dim;
                Location loc; loc.first = 1, loc.last = 1;
                allocate_dim.loc = loc;
                // Assume 1 for Fortran.
                allocate_dim.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                    al, loc, 1, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4))));
                ASR::expr_t* dim = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                    al, loc, i + 1, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4))));
                allocate_dim.m_length = ASRUtils::EXPR(ASR::make_ArraySize_t(
                    al, loc, ASRUtils::get_past_array_physical_cast(selected_array),
                    dim, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), nullptr));
                allocate_dims.push_back(al, allocate_dim);
            }
            break;
        }
        case ASR::exprType::LogicalNot: {
            ASR::LogicalNot_t* logical_not = ASR::down_cast<ASR::LogicalNot_t>(value);
            if ( ASRUtils::is_array(ASRUtils::expr_type(logical_not->m_arg)) ) {
                size_t rank = ASRUtils::extract_n_dims_from_ttype(
                    ASRUtils::expr_type(logical_not->m_arg));
                ASR::expr_t* selected_array = elemental_shape_source(logical_not->m_arg);
                allocate_dims.reserve(al, rank);
                for( size_t i = 0; i < rank; i++ ) {
                    ASR::dimension_t allocate_dim;
                    allocate_dim.loc = loc;
                    // Assume 1 for Fortran.
                    allocate_dim.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                        al, loc, 1, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4))));
                    ASR::expr_t* dim = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                        al, loc, i + 1, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4))));
                    allocate_dim.m_length = ASRUtils::EXPR(ASR::make_ArraySize_t(
                        al, loc, ASRUtils::get_past_array_physical_cast(selected_array),
                        dim, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), nullptr));
                    allocate_dims.push_back(al, allocate_dim);
                }
            }
            break;
        }
        case ASR::exprType::Cast: {
            ASR::Cast_t* cast = ASR::down_cast<ASR::Cast_t>(value);
            if ( ASRUtils::is_array(ASRUtils::expr_type(cast->m_arg)) ) {
                size_t rank = ASRUtils::extract_n_dims_from_ttype(
                    ASRUtils::expr_type(cast->m_arg));
                ASR::expr_t* selected_array = elemental_shape_source(cast->m_arg);
                allocate_dims.reserve(al, rank);
                for( size_t i = 0; i < rank; i++ ) {
                    ASR::dimension_t allocate_dim;
                    allocate_dim.loc = loc;
                    // Assume 1 for Fortran.
                    allocate_dim.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                        al, loc, 1, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4))));
                    ASR::expr_t* dim = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                        al, loc, i + 1, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4))));
                    allocate_dim.m_length = ASRUtils::EXPR(ASR::make_ArraySize_t(
                        al, loc, ASRUtils::get_past_array_physical_cast(selected_array),
                        dim, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), nullptr));
                    allocate_dims.push_back(al, allocate_dim);
                }
            }
            break;
        }
        case ASR::exprType::ArraySection: {
            ASR::ArraySection_t* array_section_t = ASR::down_cast<ASR::ArraySection_t>(value);
            allocate_dims.reserve(al, array_section_t->n_args);
            ASR::expr_t* int_one;
            for( size_t i = 0; i < array_section_t->n_args; i++ ) {
                ASR::expr_t* start = array_section_t->m_args[i].m_left;
                ASR::expr_t* end = array_section_t->m_args[i].m_right;
                ASR::expr_t* step = array_section_t->m_args[i].m_step;
                if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(end)) == 8) {
                    int_one = int64_one;
                } else {
                    int_one = int32_one;
                }
                ASR::dimension_t allocate_dim;
                allocate_dim.loc = loc;
                allocate_dim.m_start = int_one;
                if( start == nullptr && step == nullptr && end != nullptr ) {
                    if( ASRUtils::is_array(ASRUtils::expr_type(end)) ) {
                        allocate_dim.m_length = ASRUtils::EXPR(ASRUtils::make_ArraySize_t_util(
                            al, loc, end, nullptr, ASRUtils::expr_type(int32_one), nullptr, false));
                        allocate_dims.push_back(al, allocate_dim);
                    }
                } else {
                    // A section holds `(end - start + step)/step` elements.
                    // Written as `(end - start)/step + 1`, an empty section
                    // such as `2:1:2` is counted as one element, because
                    // integer division truncates towards zero. A unit stride
                    // is never counted wrong that way, and keeps the
                    // expression it has always had: the folded extent the
                    // other form gives it turns the temporary into a fixed
                    // size array, whose size the GPU backend cannot read back.
                    ASR::expr_t* step_value = step != nullptr ?
                        ASRUtils::expr_value(step) : nullptr;
                    int64_t step_int = 0;
                    bool is_unit_step = step_value != nullptr &&
                        ASRUtils::extract_value(step_value, step_int) &&
                        step_int == 1;
                    if( is_unit_step ) {
                        ASR::expr_t* end_minus_start = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, loc,
                            end, ASR::binopType::Sub, start, ASRUtils::expr_type(end), nullptr));
                        ASR::expr_t* by_step = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, loc,
                            end_minus_start, ASR::binopType::Div, step, ASRUtils::expr_type(end_minus_start),
                            nullptr));
                        allocate_dim.m_length = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, loc,
                            by_step, ASR::binopType::Add, int_one, ASRUtils::expr_type(by_step), nullptr));
                    } else {
                        allocate_dim.m_length =
                            ASRUtils::compute_length_from_start_end_step(
                                al, start, end, step);
                    }
                    allocate_dims.push_back(al, allocate_dim);
                }
            }
            // Set len_allocte_expr for deferred-length character arrays
            if( ASRUtils::is_character(*ASRUtils::expr_type(value)) ) {
                ASRUtils::ASRBuilder b(al, loc);
                len_allocte_expr = b.StringLen(array_section_t->m_v);
            }
            break;
        }
        case ASR::exprType::ArrayItem: {
            ASR::ArrayItem_t* array_item_t = ASR::down_cast<ASR::ArrayItem_t>(value);
            // `w%u(2)` with `w` an array is shaped like `w`, not like the
            // subscripts, which select one element of the component.
            if( ASRUtils::struct_base_lending_shape(array_item_t) != nullptr ) {
                if( ASR::expr_t* vector_base =
                        ASRUtils::get_vector_subscripted_struct_base(value) ) {
                    ASR::expr_t* base_len_expr = nullptr;
                    set_allocation_size(al, vector_base, temporary_var,
                        allocate_dims, target_n_dims, add_allocated_check,
                        base_len_expr, size_stmts);
                    if( ASRUtils::is_character(*ASRUtils::expr_type(value)) ) {
                        len_allocte_expr = ASRUtils::ASRBuilder(al, loc).StringLen(
                            array_item_t->m_v);
                    }
                    break;
                }
                size_t n_dims = ASRUtils::extract_n_dims_from_ttype(
                    array_item_t->m_type);
                allocate_dims.reserve(al, n_dims);
                for( size_t i = 0; i < n_dims; i++ ) {
                    ASR::dimension_t allocate_dim;
                    allocate_dim.loc = loc;
                    allocate_dim.m_start = int32_one;
                    allocate_dim.m_length = ASRUtils::EXPR(ASRUtils::make_ArraySize_t_util(
                        al, loc, value, ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                            al, loc, i + 1, ASRUtils::expr_type(int32_one))),
                        ASRUtils::expr_type(int32_one), nullptr, false));
                    allocate_dims.push_back(al, allocate_dim);
                }
                if( ASRUtils::is_character(*ASRUtils::expr_type(value)) ) {
                    len_allocte_expr = ASRUtils::ASRBuilder(al, loc).StringLen(array_item_t->m_v);
                }
                break;
            }
            allocate_dims.reserve(al, array_item_t->n_args);
            for( size_t i = 0; i < array_item_t->n_args; i++ ) {
                ASR::expr_t* start = array_item_t->m_args[i].m_left;
                ASR::expr_t* end = array_item_t->m_args[i].m_right;
                ASR::expr_t* step = array_item_t->m_args[i].m_step;
                if( !(start == nullptr && step == nullptr && end != nullptr) ) {
                    continue ;
                }
                if( !ASRUtils::is_array(ASRUtils::expr_type(end)) ) {
                    continue ;
                }
                ASR::dimension_t allocate_dim;
                allocate_dim.loc = loc;
                allocate_dim.m_start = int32_one;
                allocate_dim.m_length = ASRUtils::EXPR(ASRUtils::make_ArraySize_t_util(
                    al, loc, end, nullptr, ASRUtils::expr_type(int32_one), nullptr, false));
                allocate_dims.push_back(al, allocate_dim);
            }
            if( ASRUtils::is_character(*ASRUtils::expr_type(value)) ) {
                len_allocte_expr = ASRUtils::ASRBuilder(al, loc).StringLen(array_item_t->m_v);
            }
            break;
        }
        case ASR::exprType::Var: {
            ASR::dimension_t* m_dims;
            size_t n_dims = ASRUtils::extract_dimensions_from_ttype(ASRUtils::expr_type(value), m_dims);
            m_dims = ASRUtils::duplicate_dimensions(al, m_dims, n_dims);
            allocate_dims.reserve(al, n_dims);
            for (size_t i = 0; i < n_dims; i++) {
                if ( !m_dims[i].m_length || !m_dims[i].m_start ) {
                    m_dims[i].loc = loc;
                    m_dims[i].m_start = int32_one;
                    // The extent of this dimension, not the size of the array
                    ASR::expr_t* dim = n_dims == 1 ? nullptr : ASRUtils::EXPR(
                        ASR::make_IntegerConstant_t(al, loc, i + 1,
                            ASRUtils::expr_type(int32_one),
                            ASR::integerbozType::Decimal));
                    m_dims[i].m_length = ASRUtils::EXPR(ASRUtils::make_ArraySize_t_util(
                        al, loc, value, dim, ASRUtils::expr_type(int32_one), nullptr, false));
                }
                allocate_dims.push_back(al, m_dims[i]);
            }
            // Set len_allocte_expr for deferred-length character arrays
            if( ASRUtils::is_character(*ASRUtils::expr_type(value)) ) {
                ASRUtils::ASRBuilder b(al, loc);
                len_allocte_expr = b.StringLen(value);
            }
            break;
        }
        case ASR::exprType::CoarrayRef: {
            ASR::CoarrayRef_t* coarray_ref = ASR::down_cast<ASR::CoarrayRef_t>(value);
            return set_allocation_size(al, coarray_ref->m_var, temporary_var, allocate_dims, target_n_dims, add_allocated_check, len_allocte_expr, size_stmts);
        }
        case ASR::exprType::IntrinsicElementalFunction: {
            ASR::IntrinsicElementalFunction_t* intrinsic_elemental_function =
                ASR::down_cast<ASR::IntrinsicElementalFunction_t>(value);
            set_allocation_dims_elemental_function(al, loc, intrinsic_elemental_function,
                        allocate_dims);
            if( ASRUtils::is_character(*intrinsic_elemental_function->m_type) ) {
                ASRUtils::ASRBuilder b(al, loc);
                if( ASRUtils::get_string_type(intrinsic_elemental_function->m_type)->m_len ||
                    intrinsic_elemental_function->m_intrinsic_id == static_cast<int64_t>(
                        ASRUtils::IntrinsicElementalFunctions::StringConcat) ) {
                    len_allocte_expr = ASRUtils::StringConcat::get_safe_string_len(al, loc,
                        value, intrinsic_elemental_function->m_type, b);
                } else {
                    len_allocte_expr = b.StringLen(
                        get_first_array_function_args(intrinsic_elemental_function));
                }
            }
            break;
        }
        case ASR::exprType::IntrinsicArrayFunction: {
            // The size gets its own copy of the arguments: the later passes
            // replace function calls in place, which would also change the
            // call that computes the value.
            value = ASRUtils::ExprStmtDuplicator(al).duplicate_expr(value);
            ASR::IntrinsicArrayFunction_t* intrinsic_array_function =
                ASR::down_cast<ASR::IntrinsicArrayFunction_t>(value);
            len_allocte_expr = intrinsic_array_result_len(al, loc, value);
            switch (intrinsic_array_function->m_arr_intrinsic_id) {
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::All):
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Any):
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Count):
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Parity):
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Sum):
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Product):
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::MaxVal):
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::MinVal):
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Norm2):
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::MaxLoc):
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::MinLoc):
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::FindLoc):
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Reduce): {
                    size_t n_dims = ASRUtils::extract_n_dims_from_ttype(
                        intrinsic_array_function->m_type);
                    ASR::expr_t* dim = nullptr;
                    if( n_dims > 0 ) {
                        int dim_index = ASRUtils::IntrinsicArrayFunctionRegistry::get_dim_arg_index(
                            static_cast<ASRUtils::IntrinsicArrayFunctions>(
                                intrinsic_array_function->m_arr_intrinsic_id));
                        // Not listed there: `dim` is the third argument of FindLoc, the second of the others
                        if( dim_index < 0 ) {
                            dim_index = intrinsic_array_function->m_arr_intrinsic_id ==
                                static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::FindLoc) ? 2 : 1;
                        }
                        LCOMPILERS_ASSERT((size_t) dim_index < intrinsic_array_function->n_args);
                        dim = intrinsic_array_function->m_args[dim_index];
                    }
                    allocate_dims.reserve(al, n_dims);
                    for( size_t i = 0; i < n_dims; i++ ) {
                        ASR::dimension_t allocate_dim;
                        allocate_dim.loc = loc;
                        allocate_dim.m_start = int32_one;
                        ASR::expr_t* size_i_1 = ASRUtils::EXPR(ASR::make_ArraySize_t(
                            al, loc, ASRUtils::get_past_array_physical_cast(intrinsic_array_function->m_args[0]),
                            ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                                al, loc, i + 1, ASRUtils::expr_type(int32_one))),
                            ASRUtils::expr_type(int32_one), nullptr));
                        ASR::expr_t* size_i_2 = ASRUtils::EXPR(ASR::make_ArraySize_t(
                            al, loc, ASRUtils::get_past_array_physical_cast(intrinsic_array_function->m_args[0]),
                            ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                                al, loc, i + 2, ASRUtils::expr_type(int32_one))),
                            ASRUtils::expr_type(int32_one), nullptr));
                        Vec<ASR::expr_t*> merge_i_args; merge_i_args.reserve(al, 3);
                        merge_i_args.push_back(al, size_i_1); merge_i_args.push_back(al, size_i_2);
                        merge_i_args.push_back(al, ASRUtils::EXPR(ASR::make_IntegerCompare_t(al, loc,
                            ASRUtils::make_IntegerConstant_util(
                                al, loc, i + 1, ASRUtils::expr_type(dim)), ASR::cmpopType::Lt,
                                dim,
                                ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr)));
                        ASR::expr_t* merge_i = ASRUtils::EXPR(ASRUtils::make_IntrinsicElementalFunction_t_util(
                            al, loc, static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::Merge),
                            merge_i_args.p, merge_i_args.size(), 0, ASRUtils::expr_type(int32_one), nullptr));
                        allocate_dim.m_length = merge_i;
                        allocate_dims.push_back(al, allocate_dim);
                    }
                    break;
                }
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Pack): {
                    size_t n_dims = ASRUtils::extract_n_dims_from_ttype(
                        intrinsic_array_function->m_type);
                    allocate_dims.reserve(al, n_dims);
                    for ( size_t i = 0; i < n_dims; i++ ) {
                        ASR::dimension_t allocate_dim;
                        allocate_dim.loc = loc;
                        allocate_dim.m_start = int32_one;
                        ASR::expr_t* size_i_1 = nullptr;
                        if (intrinsic_array_function->n_args == 3) {
                            size_i_1 = ASRUtils::EXPR(ASR::make_ArraySize_t(
                                al, loc, ASRUtils::get_past_array_physical_cast(intrinsic_array_function->m_args[2]),
                                ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                                    al, loc, i + 1, ASRUtils::expr_type(int32_one))),
                                ASRUtils::expr_type(int32_one), nullptr));
                        } else {
                            ASR::expr_t* mask = intrinsic_array_function->m_args[1];
                            ASR::expr_t* array = intrinsic_array_function->m_args[0];
                            int mask_n_dims = ASRUtils::extract_n_dims_from_ttype(
                                ASRUtils::expr_type(mask));
                            if (mask_n_dims == 0) {
                                Vec<ASR::expr_t*> merge_args; merge_args.reserve(al, 3);
                                ASR::expr_t* tsource = PassUtils::create_array_size_pack(al, loc, array, ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(array)));
                                ASR::expr_t* fsource = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0, int32));
                                merge_args.push_back(al, tsource);
                                merge_args.push_back(al, fsource);
                                merge_args.push_back(al, mask);
                                size_i_1 = ASRUtils::EXPR(ASRUtils::make_IntrinsicElementalFunction_t_util(
                                    al, loc, static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::Merge),
                                    merge_args.p, merge_args.size(), 0, ASRUtils::expr_type(int32_one), nullptr));
                            } else {
                                Vec<ASR::expr_t*> count_i_args; count_i_args.reserve(al, 1);
                                count_i_args.push_back(al, mask);
                                size_i_1 = ASRUtils::EXPR(ASRUtils::make_IntrinsicArrayFunction_t_util(
                                    al, loc, static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Count),
                                    count_i_args.p, count_i_args.size(), 0, ASRUtils::expr_type(int32_one), nullptr));
                            }
                        }
                        allocate_dim.m_length = size_i_1;
                        allocate_dims.push_back(al, allocate_dim);
                    }
                    break;
                }
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Shape): {
                    ASR::expr_t* source_arg = intrinsic_array_function->m_args[0];
                    bool is_source_assumed_rank =
                        ASR::is_a<ASR::ArrayPhysicalCast_t>(*source_arg) &&
                        ASR::down_cast<ASR::ArrayPhysicalCast_t>(source_arg)->m_old ==
                            ASR::array_physical_typeType::AssumedRankArray;
                    if (is_source_assumed_rank) {
                        ASR::expr_t* source_orig =
                            ASRUtils::get_past_array_physical_cast(source_arg);
                        allocate_dims.reserve(al, 1);
                        ASR::dimension_t allocate_dim;
                        allocate_dim.loc = loc;
                        allocate_dim.m_start = int32_one;
                        allocate_dim.m_length = ASRUtils::EXPR(ASR::make_ArrayRank_t(
                            al, loc, source_orig,
                            ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), nullptr));
                        allocate_dims.push_back(al, allocate_dim);
                    } else {
                        size_t n_dims = ASRUtils::extract_n_dims_from_ttype(
                            intrinsic_array_function->m_type);
                        allocate_dims.reserve(al, n_dims);
                        for( size_t i = 0; i < n_dims; i++ ) {
                            ASR::dimension_t allocate_dim;
                            allocate_dim.loc = loc;
                            allocate_dim.m_start = int32_one;
                            allocate_dim.m_length = int32_one;
                            allocate_dims.push_back(al, allocate_dim);
                        }
                    }
                    break;
                }
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Transpose): {
                    size_t n_dims = ASRUtils::extract_n_dims_from_ttype(intrinsic_array_function->m_type);
                    LCOMPILERS_ASSERT(n_dims == 2);
                    allocate_dims.reserve(al, n_dims);
                    // Transpose swaps the dimensions
                    for (size_t i = 0; i < n_dims; i++) {
                        ASR::dimension_t allocate_dim;
                        allocate_dim.loc = loc;
                        allocate_dim.m_start = int32_one;
                        ASR::expr_t* size_i = ASRUtils::EXPR(ASR::make_ArraySize_t(
                            al, loc, intrinsic_array_function->m_args[0],
                            ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                                al, loc, n_dims - i, ASRUtils::expr_type(int32_one))),
                            ASRUtils::expr_type(int32_one), nullptr));

                        allocate_dim.m_length = size_i;
                        allocate_dims.push_back(al, allocate_dim);
                    }
                    break;
                }
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Cshift): 
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Eoshift): {
                    size_t n_dims = ASRUtils::extract_n_dims_from_ttype(intrinsic_array_function->m_type);
                    allocate_dims.reserve(al, n_dims);
                    for (size_t i = 0; i < n_dims; i++) {
                        ASR::dimension_t allocate_dim;
                        allocate_dim.loc = loc;
                        allocate_dim.m_start = int32_one;

                        ASR::expr_t* size_i = ASRUtils::EXPR(ASR::make_ArraySize_t(
                            al, loc, intrinsic_array_function->m_args[0],
                            ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                                al, loc, i + 1, ASRUtils::expr_type(int32_one))),
                            ASRUtils::expr_type(int32_one), nullptr));

                        allocate_dim.m_length = size_i;
                        allocate_dims.push_back(al, allocate_dim);
                    }
                    break;
                }
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Spread): {
                    size_t n_dims = ASRUtils::extract_n_dims_from_ttype(intrinsic_array_function->m_type);
                    ASR::expr_t* dim_arg = intrinsic_array_function->m_args[1];
                    allocate_dims.reserve(al, n_dims);
                    if (dim_arg && (ASRUtils::expr_value(dim_arg) != nullptr)) {
                        // Compile time value of `dim`
                        ASRUtils::ASRBuilder b(al, intrinsic_array_function->base.base.loc);
                        int64_t dim_val_i64 = 0;
                        ASRUtils::extract_int64_from_constant(ASRUtils::expr_value(dim_arg), dim_val_i64);
                        size_t dim_index = static_cast<size_t>(dim_val_i64);
                        ASR::expr_t* ncopies = intrinsic_array_function->m_args[2];
                        int ncopies_inserted = 0;
                        for (size_t i = 0; i < n_dims; i++) {
                            ASR::dimension_t allocate_dim;
                            allocate_dim.loc = loc;
                            allocate_dim.m_start = int32_one;
                            if ( i == dim_index - 1 ) {
                                allocate_dim.m_length = ncopies;
                                ncopies_inserted = 1;
                            } else {
                                allocate_dim.m_length = b.ArraySize(intrinsic_array_function->m_args[0],
                                        b.i32(i + 1 - ncopies_inserted), ASRUtils::expr_type(int32_one));
                            }
                            allocate_dims.push_back(al, allocate_dim);
                        }
                    } else {
                        // Here `dim` is runtime so can't decide where to insert ncopies
                        // Just copy original dimensions
                        ASR::dimension_t* dims;
                        ASRUtils::extract_dimensions_from_ttype(intrinsic_array_function->m_type, dims);
                        for (size_t i = 0; i < n_dims; i++) {
                            allocate_dims.push_back(al, dims[i]);
                        }
                    }
                    break;
                }
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::MatMul): {
                    ASRUtils::ASRBuilder b(al, intrinsic_array_function->base.base.loc);

                    size_t n_dims_a = ASRUtils::extract_n_dims_from_ttype(
                        ASRUtils::expr_type(intrinsic_array_function->m_args[0])
                    );
                    size_t n_dims_b = ASRUtils::extract_n_dims_from_ttype(
                        ASRUtils::expr_type(intrinsic_array_function->m_args[1])
                    );

                    // matrix multiplication of a matrix and a vector is a vector
                    if (n_dims_a == 2 && n_dims_b == 1) {
                        allocate_dims.reserve(al, 1);
                        ASR::dimension_t allocate_dim;
                        allocate_dim.loc = loc;
                        allocate_dim.m_start = int32_one;
                        allocate_dim.m_length = b.ArraySize(intrinsic_array_function->m_args[0], b.i32(1), ASRUtils::expr_type(int32_one));
                        allocate_dims.push_back(al, allocate_dim);
                    } else if (n_dims_a == 1 && n_dims_b == 2) {
                        // matrix multiplication of a vector and a matrix is a vector
                        allocate_dims.reserve(al, 1);
                        ASR::dimension_t allocate_dim;
                        allocate_dim.loc = loc;
                        allocate_dim.m_start = int32_one;
                        allocate_dim.m_length = b.ArraySize(intrinsic_array_function->m_args[1], b.i32(2), ASRUtils::expr_type(int32_one));
                        allocate_dims.push_back(al, allocate_dim);
                    } else if (n_dims_a == 2 && n_dims_b == 2) {
                        // matrix multiplication of a matrix and a matrix is a matrix
                        // overload_id: 3 = A*B, 4 = A*B^T, 5 = A^T*B, 6 = A^T*B^T
                        int64_t oid = intrinsic_array_function->m_overload_id;
                        int64_t dim_a = (oid == 5 || oid == 6) ? 2 : 1;
                        int64_t dim_b = (oid == 4 || oid == 6) ? 1 : 2;
                        allocate_dims.reserve(al, 2);
                        ASR::dimension_t allocate_dim1, allocate_dim2;
                        allocate_dim1.loc = loc;
                        allocate_dim1.m_start = int32_one;
                        allocate_dim1.m_length = b.ArraySize(intrinsic_array_function->m_args[0], b.i32(dim_a), ASRUtils::expr_type(int32_one));
                        allocate_dim2.loc = loc;
                        allocate_dim2.m_start = int32_one;
                        allocate_dim2.m_length = b.ArraySize(intrinsic_array_function->m_args[1], b.i32(dim_b), ASRUtils::expr_type(int32_one));
                        allocate_dims.push_back(al, allocate_dim1);
                        allocate_dims.push_back(al, allocate_dim2);
                    }
                    break;
                }
                case static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Unpack): {
                    // The result has the shape of `mask`
                    ASR::expr_t* mask = ASRUtils::get_past_array_physical_cast(
                        intrinsic_array_function->m_args[1]);
                    size_t n_dims = ASRUtils::extract_n_dims_from_ttype(intrinsic_array_function->m_type);
                    allocate_dims.reserve(al, n_dims);
                    for (size_t i = 0; i < n_dims; i++) {
                        ASR::dimension_t allocate_dim;
                        allocate_dim.loc = loc;
                        allocate_dim.m_start = int32_one;
                        allocate_dim.m_length = ASRUtils::EXPR(ASR::make_ArraySize_t(
                            al, loc, mask,
                            ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                                al, loc, i + 1, ASRUtils::expr_type(int32_one))),
                            ASRUtils::expr_type(int32_one), nullptr));
                        allocate_dims.push_back(al, allocate_dim);
                    }
                    break;
                }

                default: {
                    LCOMPILERS_ASSERT_MSG(false, "ASR::IntrinsicArrayFunctions::" +
                        ASRUtils::get_array_intrinsic_name(intrinsic_array_function->m_arr_intrinsic_id)
                        + " not handled yet in set_allocation_size");
                }
            }
            break;
        }
        case ASR::exprType::StructInstanceMember: {
            ASR::StructInstanceMember_t* struct_instance_member_t =
                ASR::down_cast<ASR::StructInstanceMember_t>(value);
            size_t n_dims = ASRUtils::extract_n_dims_from_ttype(struct_instance_member_t->m_type);
            allocate_dims.reserve(al, n_dims);
            // A component of a scalar is a whole array, so the temporary
            // keeps its bounds (F2018 10.2.1.3: an allocatable variable
            // allocated by intrinsic assignment takes the bounds of the
            // expression).
            bool is_whole_array = true;
            while( ASR::is_a<ASR::StructInstanceMember_t>(*value) &&
                   ASRUtils::is_array(ASRUtils::expr_type(
                       ASR::down_cast<ASR::StructInstanceMember_t>(value)->m_v)) ) {
                value = ASR::down_cast<ASR::StructInstanceMember_t>(value)->m_v;
                is_whole_array = false;
            }
            if( ASRUtils::is_vector_subscripted_selection(value) ) {
                ASR::expr_t* base_len_expr = nullptr;
                set_allocation_size(al, value, temporary_var, allocate_dims,
                    target_n_dims, add_allocated_check, base_len_expr, size_stmts);
                if( ASRUtils::is_character(*struct_instance_member_t->m_type) ) {
                    ASRUtils::ASRBuilder b(al, loc);
                    len_allocte_expr = b.StringLen(ASRUtils::EXPR(
                        (ASR::asr_t*) struct_instance_member_t));
                }
                break;
            }
            ASRUtils::ExprStmtDuplicator expr_duplicator(al);
            for( size_t i = 0; i < n_dims; i++ ) {
                ASR::dimension_t allocate_dim;
                allocate_dim.loc = loc;
                allocate_dim.m_start = int32_one;
                if( is_whole_array ) {
                    allocate_dim.m_start = PassUtils::get_bound(
                        expr_duplicator.duplicate_expr(value), i + 1, "lbound", al);
                }
                allocate_dim.m_length = ASRUtils::EXPR(ASRUtils::make_ArraySize_t_util(
                    al, loc, expr_duplicator.duplicate_expr(
                        ASRUtils::get_past_array_physical_cast(value)),
                    ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                        al, loc, i + 1, ASRUtils::expr_type(int32_one))),
                    ASRUtils::expr_type(int32_one), nullptr, false));
                allocate_dims.push_back(al, allocate_dim);
            }
            if( ASRUtils::is_character(*struct_instance_member_t->m_type) ) {
                ASRUtils::ASRBuilder b(al, loc);
                len_allocte_expr = b.StringLen(ASRUtils::EXPR(
                    (ASR::asr_t*) struct_instance_member_t));
            }
            break;
        }
        case ASR::exprType::StringSection: {
            // The substrings of the elements of an array of strings, such
            // as of a component of an array of derived-type objects, have
            // the shape of that array.
            ASR::StringSection_t* section = ASR::down_cast<ASR::StringSection_t>(value);
            ASR::expr_t* arg = section->m_arg;
            if( ASR::is_a<ASR::StructInstanceMember_t>(*arg) &&
                    ASRUtils::is_array(ASRUtils::expr_type(
                        ASR::down_cast<ASR::StructInstanceMember_t>(arg)->m_v)) ) {
                arg = ASR::down_cast<ASR::StructInstanceMember_t>(arg)->m_v;
            }
            size_t n_dims = ASRUtils::extract_n_dims_from_ttype(section->m_type);
            allocate_dims.reserve(al, n_dims);
            ASRUtils::ExprStmtDuplicator expr_duplicator(al);
            for( size_t i = 0; i < n_dims; i++ ) {
                ASR::dimension_t allocate_dim;
                allocate_dim.loc = loc;
                allocate_dim.m_start = int32_one;
                allocate_dim.m_length = ASRUtils::EXPR(ASRUtils::make_ArraySize_t_util(
                    al, loc, expr_duplicator.duplicate_expr(
                        ASRUtils::get_past_array_physical_cast(arg)),
                    ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                        al, loc, i + 1, ASRUtils::expr_type(int32_one))),
                    ASRUtils::expr_type(int32_one), nullptr, false));
                allocate_dims.push_back(al, allocate_dim);
            }
            len_allocte_expr = expr_duplicator.duplicate_expr(
                ASRUtils::get_string_type(section->m_type)->m_len);
            break;
        }
        case ASR::exprType::ArrayReshape: {
            ASR::ArrayReshape_t* array_reshape_t = ASR::down_cast<ASR::ArrayReshape_t>(value);
            Vec<ASR::expr_t*> array_vars; array_vars.reserve(al, 1);
            ArrayVarCollector array_var_collector(al, array_vars);
            array_var_collector.visit_expr(*array_reshape_t->m_shape);
            bool set_length_to_zero = false;
            for( size_t i = 0; i < array_vars.size(); i++ ) {
                ASR::symbol_t* shape_sym = extract_symbol(array_vars.p[i]);
                ASR::symbol_t* temp_sym = extract_symbol(temporary_var);
                if( shape_sym && temp_sym && shape_sym == temp_sym ) {
                    add_allocated_check = true;
                    set_length_to_zero = true;
                    break;
                }
            }
            size_t n_dims = ASRUtils::extract_n_dims_from_ttype(
                array_reshape_t->m_type);
            allocate_dims.reserve(al, n_dims);
            ASRUtils::ASRBuilder b(al, array_reshape_t->base.base.loc);
            for( size_t i = 0; i < n_dims; i++ ) {
                ASR::dimension_t allocate_dim;
                allocate_dim.loc = loc;
                allocate_dim.m_start = int32_one;
                if( set_length_to_zero ) {
                    allocate_dim.m_length = b.i32(0);
                } else {
                    allocate_dim.m_length = get_reshape_extent(b, array_reshape_t->m_shape, i);
                }
                allocate_dims.push_back(al, allocate_dim);
            }
            // Set len_allocte_expr for deferred-length character arrays
            if( ASRUtils::is_character(*ASRUtils::expr_type(value)) ) {
                ASRUtils::ASRBuilder b(al, loc);
                len_allocte_expr = b.StringLen(array_reshape_t->m_array);
            }
            break;
        }
        case ASR::exprType::ArrayConstructor: {
            allocate_dims.reserve(al, 1);
            ASR::dimension_t allocate_dim;
            allocate_dim.loc = loc;
            allocate_dim.m_start = int32_one;
            allocate_dim.m_length = ASRUtils::get_ArrayConstructor_size(al,
                ASR::down_cast<ASR::ArrayConstructor_t>(value), size_stmts);
            if( allocate_dim.m_length == nullptr ) {
                return false;
            }
            allocate_dims.push_back(al, allocate_dim);
            break;
        }
        case ASR::exprType::ArrayConstant: {
            allocate_dims.reserve(al, 1);
            ASR::dimension_t allocate_dim;
            allocate_dim.loc = loc;
            allocate_dim.m_start = int32_one;
            allocate_dim.m_length = ASRUtils::get_ArrayConstant_size(al,
                ASR::down_cast<ASR::ArrayConstant_t>(value));
            allocate_dims.push_back(al, allocate_dim);
            break;
        }
        case ASR::exprType::BitCast: {
            ASR::BitCast_t* bit_cast = ASR::down_cast<ASR::BitCast_t>(value);
            ASRUtils::ASRBuilder b(al, loc);
            allocate_dims.reserve(al, 1);
            ASR::dimension_t allocate_dim;
            allocate_dim.loc = loc;
            allocate_dim.m_start = int32_one;
            ASR::ttype_t* bc_source_type = ASRUtils::expr_type(bit_cast->m_source);
            ASR::ttype_t* bc_source_elem = ASRUtils::extract_type(bc_source_type);
            ASR::ttype_t* bc_result_elem = ASRUtils::extract_type(bit_cast->m_type);
            int64_t source_elem_bytes = ASRUtils::get_type_byte_size(bc_source_elem);
            if (ASR::is_a<ASR::StructType_t>(*bc_source_elem)) {
                int64_t struct_bytes =
                    ASRUtils::get_struct_expr_byte_size(bit_cast->m_source);
                if (struct_bytes > 0) {
                    source_elem_bytes = struct_bytes;
                }
            }
            int64_t result_elem_bytes = ASRUtils::get_type_byte_size(bc_result_elem);
            if (ASR::is_a<ASR::StructType_t>(*bc_result_elem)) {
                int64_t struct_bytes =
                    ASRUtils::get_struct_expr_byte_size(bit_cast->m_mold);
                if (struct_bytes > 0) {
                    result_elem_bytes = struct_bytes;
                }
            }
            ASR::expr_t* source_elem_bytes_expr = nullptr;
            if (source_elem_bytes >= 0) {
                source_elem_bytes_expr = b.i32(source_elem_bytes);
            } else if (ASR::is_a<ASR::String_t>(*bc_source_elem)) {
                int64_t char_kind = ASR::down_cast<ASR::String_t>(bc_source_elem)->m_kind;
                source_elem_bytes_expr = b.StringLen(bit_cast->m_source);
                if (char_kind != 1) {
                    source_elem_bytes_expr = b.Mul(source_elem_bytes_expr, b.i32(char_kind));
                }
            }
            ASR::expr_t* result_elem_bytes_expr = nullptr;
            if (result_elem_bytes > 0) {
                result_elem_bytes_expr = b.i32(result_elem_bytes);
            } else if (result_elem_bytes < 0 && ASR::is_a<ASR::String_t>(*bc_result_elem)) {
                int64_t char_kind = ASR::down_cast<ASR::String_t>(bc_result_elem)->m_kind;
                ASR::expr_t* result_len =
                    ASR::down_cast<ASR::String_t>(bc_result_elem)->m_len;
                result_elem_bytes_expr = result_len ? b.i2i_t(
                    ASRUtils::ExprStmtDuplicator(al).duplicate_expr(result_len),
                    int32) : b.StringLen(bit_cast->m_mold);
                if (char_kind != 1) {
                    result_elem_bytes_expr = b.Mul(result_elem_bytes_expr, b.i32(char_kind));
                }
                // The size is not defined for a length of 0
                result_elem_bytes_expr = b.Max(result_elem_bytes_expr, b.i32(1));
            }
            ASR::dimension_t* type_dims = nullptr;
            size_t type_n_dims = ASRUtils::extract_dimensions_from_ttype(
                bit_cast->m_type, type_dims);
            if (bit_cast->m_size) {
                allocate_dim.m_length = bit_cast->m_size;
                allocate_dims.push_back(al, allocate_dim);
            } else if (type_n_dims == 1 &&
                    source_elem_bytes_expr && result_elem_bytes_expr) {
                // ceiling(bytes of the source / bytes of one result element)
                ASR::ttype_t* size_type = ASRUtils::expr_type(int32_one);
                ASR::expr_t* source_bytes = source_elem_bytes_expr;
                if (ASRUtils::is_array(bc_source_type)) {
                    source_bytes = b.Mul(b.ArraySize(bit_cast->m_source, nullptr, size_type),
                        source_bytes);
                }
                ASR::expr_t* result_minus_one = (result_elem_bytes > 0)
                    ? b.i32(result_elem_bytes - 1)
                    : b.Sub(ASRUtils::ExprStmtDuplicator(al).duplicate_expr(result_elem_bytes_expr),
                        b.i32(1));
                allocate_dim.m_length = b.Div(b.Add(source_bytes,
                    result_minus_one), result_elem_bytes_expr);
                allocate_dims.push_back(al, allocate_dim);
            } else if (type_n_dims == 1 && type_dims[0].m_length) {
                // The extent computed from the size of the source
                allocate_dim.m_length = type_dims[0].m_length;
                allocate_dims.push_back(al, allocate_dim);
            } else {
                ASR::dimension_t* bc_dims = nullptr;
                size_t mold_dims = ASRUtils::extract_dimensions_from_ttype(
                    bit_cast->m_type, bc_dims);
                if (mold_dims != 0) {
                    if (bc_dims != nullptr && bc_dims[0].m_length != nullptr) {
                        ASRUtils::ExprStmtDuplicator duplicator(al);
                        allocate_dim.m_length = duplicator.duplicate_expr(bc_dims[0].m_length);
                        allocate_dims.push_back(al, allocate_dim);
                    } else {
                        ASR::ttype_t* source_unwrapped =
                            ASRUtils::type_get_past_allocatable_pointer(
                                ASRUtils::expr_type(bit_cast->m_source));
                        int64_t source_bytes =
                            ASRUtils::get_expr_element_byte_size(bit_cast->m_source);
                        if (ASRUtils::is_array(source_unwrapped)) {
                            int64_t n_source = ASRUtils::get_fixed_size_of_array(
                                source_unwrapped);
                            source_bytes = (n_source > 0 && source_bytes > 0)
                                ? n_source * source_bytes : -1;
                        }
                        int64_t mold_bytes =
                            ASRUtils::get_expr_element_byte_size(bit_cast->m_mold);
                        if (source_bytes <= 0 || mold_bytes <= 0) {
                            return false;
                        }
                        int64_t n_elems = (source_bytes + mold_bytes - 1) / mold_bytes;
                        allocate_dim.m_length = b.i32(n_elems);
                        allocate_dims.push_back(al, allocate_dim);
                    }
                }
            }
            if (ASRUtils::is_character(*bit_cast->m_type)) {
                ASR::String_t* str_type = ASRUtils::get_string_type(bit_cast->m_type);
                if (str_type->m_len) {
                    len_allocte_expr = str_type->m_len;
                } else {
                    len_allocte_expr = b.StringLen(bit_cast->m_mold);
                }
            }
            break;
        }
        case ASR::exprType::ArrayPhysicalCast: {
            // Control Flow would reach here only for assumed rank arrays
            // where we don't have dimensions info at compile time
            ASR::ArrayPhysicalCast_t* array_physical_cast =
                ASR::down_cast<ASR::ArrayPhysicalCast_t>(value);
            size_t n_dims = ASRUtils::extract_n_dims_from_ttype(array_physical_cast->m_type);
            allocate_dims.reserve(al, n_dims);
            for( size_t i = 0; i < n_dims; i++ ) {
                ASR::dimension_t allocate_dim;
                allocate_dim.loc = loc;
                allocate_dim.m_start = int32_one;
                allocate_dim.m_length = ASRUtils::EXPR(ASR::make_ArraySize_t(
                    al, loc, ASRUtils::get_past_array_physical_cast(array_physical_cast->m_arg),
                    ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                        al, loc, i + 1, ASRUtils::expr_type(int32_one))),
                    ASRUtils::expr_type(int32_one), nullptr));
                allocate_dims.push_back(al, allocate_dim);
            }
            if( ASRUtils::is_character(*array_physical_cast->m_type) ) {
                len_allocte_expr = ASRUtils::ASRBuilder(al, loc).StringLen(
                    array_physical_cast->m_arg);
            }
            break;
        }
        case ASR::exprType::OverloadedCompare: {
            ASR::OverloadedCompare_t* overloaded_compare =
                ASR::down_cast<ASR::OverloadedCompare_t>(value);
            set_allocation_size(al, overloaded_compare->m_overloaded, temporary_var,
                                allocate_dims, target_n_dims,
                                add_allocated_check, len_allocte_expr, size_stmts);
            break;
        }
        case ASR::exprType::ComplexRe:
        case ASR::exprType::ComplexIm: {
            ASR::expr_t* arg;
            if (value->type == ASR::exprType::ComplexRe) {
                arg = ASR::down_cast<ASR::ComplexRe_t>(value)->m_arg;
            } else {
                arg = ASR::down_cast<ASR::ComplexIm_t>(value)->m_arg;
            }
            if (ASRUtils::is_array(ASRUtils::expr_type(arg))) {
                size_t rank = ASRUtils::extract_n_dims_from_ttype(
                    ASRUtils::expr_type(arg));
                allocate_dims.reserve(al, rank);
                for (size_t i = 0; i < rank; i++) {
                    ASR::dimension_t allocate_dim;
                    allocate_dim.loc = loc;
                    allocate_dim.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                        al, loc, 1, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4))));
                    ASR::expr_t* dim = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                        al, loc, i + 1, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4))));
                    allocate_dim.m_length = ASRUtils::EXPR(ASR::make_ArraySize_t(
                        al, loc, ASRUtils::get_past_array_physical_cast(arg),
                        dim, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), nullptr));
                    allocate_dims.push_back(al, allocate_dim);
                }
            }
            break;
        }
        case ASR::exprType::ImpliedDoLoop: {
            ASR::ImpliedDoLoop_t* implied_do_loop =
                ASR::down_cast<ASR::ImpliedDoLoop_t>(value);
            allocate_dims.reserve(al, 1);
            ASR::dimension_t allocate_dim;
            allocate_dim.loc = loc;
            allocate_dim.m_start = int32_one;
            allocate_dim.m_length = ASRUtils::get_ImpliedDoLoop_size(al,
                implied_do_loop, size_stmts);
            if( allocate_dim.m_length == nullptr ) {
                return false;
            }
            allocate_dims.push_back(al, allocate_dim);
            break;
        }
        case ASR::exprType::FunctionParam: {
            return false;
        }
        default: {
            LCOMPILERS_ASSERT_MSG(false, "ASR::exprType::" + std::to_string(value->type)
                + " not handled yet in set_allocation_size");
        }
    }
    return true;
}

void insert_allocate_stmt_for_array(Allocator& al, ASR::expr_t* temporary_var,
    ASR::expr_t* value, Vec<ASR::stmt_t*>* current_body,
    ASR::expr_t* rank_source, bool is_target, ASR::expr_t* mold) {
    if( !ASRUtils::is_allocatable(temporary_var) ) {
        return ;
    }
    Vec<ASR::dimension_t> allocate_dims;
    ASR::expr_t* dim_source = rank_source ? rank_source : temporary_var;
    size_t target_n_dims = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(dim_source));
    bool add_allocated_check = false;
    ASR::expr_t* len_allocate_expr {};
    // The statements that count the elements of an array constructor go
    // before the allocation, with their variables in the scope of the
    // temporary.
    ASRUtils::ArraySizeStatements size_stmts{current_body, nullptr};
    if( ASR::is_a<ASR::Var_t>(*temporary_var) ) {
        size_stmts.scope = ASRUtils::symbol_parent_symtab(
            ASR::down_cast<ASR::Var_t>(temporary_var)->m_v);
    }
    if( !set_allocation_size(al, value, temporary_var, allocate_dims,
                             target_n_dims, add_allocated_check, len_allocate_expr,
                             size_stmts.scope ? &size_stmts : nullptr) ) {
        return ;
    }
    LCOMPILERS_ASSERT(target_n_dims == allocate_dims.size());
    Vec<ASR::alloc_arg_t> alloc_args; alloc_args.reserve(al, 1);
    ASR::alloc_arg_t alloc_arg;
    alloc_arg.loc = value->base.loc;
    alloc_arg.m_a = temporary_var;
    alloc_arg.m_dims = allocate_dims.p;
    alloc_arg.n_dims = allocate_dims.size();
    alloc_arg.m_len_expr = len_allocate_expr
        ? ASRUtils::Max::create_extent(al, len_allocate_expr) : nullptr;
    // The declared type of the mold marks the allocation as one with MOLD=
    alloc_arg.m_type = mold ? ASRUtils::duplicate_type(al,
        ASRUtils::extract_type(ASRUtils::expr_type(mold))) : nullptr;
    alloc_arg.m_sym_subclass = nullptr;
    alloc_arg.m_codims = nullptr;
    alloc_arg.n_codims = 0;
    alloc_args.push_back(al, alloc_arg);

    Vec<ASR::expr_t*> dealloc_args; dealloc_args.reserve(al, 1);
    dealloc_args.push_back(al, temporary_var);
    // A polymorphic target can also take another dynamic type, which
    // array_op gives it, so it is allocated again
    if( !add_allocated_check && is_target &&
        !ASRUtils::is_class_type(ASRUtils::extract_type(
            ASRUtils::expr_type(temporary_var))) ) {
        current_body->push_back(al, ASRUtils::STMT(ASR::make_ReAlloc_t(al,
            temporary_var->base.loc, alloc_args.p, alloc_args.size(),
            PassUtils::make_shape_differs(al, temporary_var->base.loc,
                alloc_arg, ASRUtils::TYPE(ASR::make_Integer_t(al,
                    temporary_var->base.loc, 4))))));
    } else if( !add_allocated_check ) {
        current_body->push_back(al, ASRUtils::STMT(ASR::make_ExplicitDeallocate_t(al,
            temporary_var->base.loc, dealloc_args.p, dealloc_args.size(), nullptr, nullptr)));
        current_body->push_back(al, ASRUtils::STMT(ASR::make_Allocate_t(al,
            temporary_var->base.loc, alloc_args.p, alloc_args.size(),
            nullptr, nullptr, mold)));
    } else {
        ASRUtils::ASRBuilder b(al, value->base.loc);
        Vec<ASR::expr_t*> allocated_args; allocated_args.reserve(al, 1);
        allocated_args.push_back(al, temporary_var);
        current_body->push_back(al,
            b.If(b.Not(ASRUtils::EXPR(ASR::make_IntrinsicImpureFunction_t(al, value->base.loc,
                static_cast<int64_t>(ASRUtils::IntrinsicImpureFunctions::Allocated),
                allocated_args.p, allocated_args.size(), 0,
                ASRUtils::TYPE(ASR::make_Logical_t(al, value->base.loc, 4)), nullptr))),
            {ASRUtils::STMT(ASR::make_ExplicitDeallocate_t(al,
                temporary_var->base.loc, dealloc_args.p, dealloc_args.size(), nullptr, nullptr)),
             ASRUtils::STMT(ASR::make_Allocate_t(al,
                temporary_var->base.loc, alloc_args.p, alloc_args.size(),
                nullptr, nullptr, mold))},
            {})
        );
    }
}

// Only new, private numeric result temporaries of this statement are
// candidates. Their allocation is replaced at its original position, not at
// procedure entry: preceding argument/metadata evaluations must happen first.
static void scope_stack_result_temporaries(Allocator& al, SymbolTable* scope,
        Vec<ASR::stmt_t*>& body, size_t begin, size_t statement_pos,
        const std::set<ASR::symbol_t*>& old_symbols,
        const ExprsWithTargetType& exprs_with_target) {
    for (SymbolTable* s = scope; s; s = s->parent) {
        if (s->asr_owner && ASR::is_a<ASR::symbol_t>(*s->asr_owner)) {
            ASR::symbol_t* owner = ASR::down_cast<ASR::symbol_t>(s->asr_owner);
            if (ASR::is_a<ASR::Function_t>(*owner) &&
                    ASRUtils::runs_on_device(*ASR::down_cast<ASR::Function_t>(owner))) {
                return;
            }
        }
    }
    bool scope_argument_expressions =
        ASR::is_a<ASR::SubroutineCall_t>(*body[statement_pos]);
    std::set<ASR::symbol_t*> candidates;
    for (size_t i = begin; i < statement_pos; i++) {
        if (!ASR::is_a<ASR::Assignment_t>(*body[i])) continue;
        auto* assignment = ASR::down_cast<ASR::Assignment_t>(body[i]);
        ASR::expr_t* value = assignment->m_value;
        bool function_result = ASR::is_a<ASR::FunctionCall_t>(*value);
        bool result_expression = function_result ||
            (scope_argument_expressions &&
             ASRUtils::ElementwiseReduction::is_elementwise_operation_of(value,
                [](ASR::expr_t*) { return true; }, false));
        if (!result_expression ||
                !ASR::is_a<ASR::Var_t>(*assignment->m_target)) continue;
        auto entry = exprs_with_target.find(value);
        if (entry == exprs_with_target.end() ||
                entry->second.second != targetType::GeneratedTarget) continue;
        ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(
            assignment->m_target)->m_v;
        ASR::ttype_t* type = ASRUtils::expr_type(value);
        ASR::ttype_t* element = ASRUtils::extract_type(type);
        // Arithmetic can retain an operand's pointer type, but computes a
        // value rather than returning a pointer to borrowed storage.
        if (old_symbols.count(sym) || !ASR::is_a<ASR::Variable_t>(*sym) ||
                ASRUtils::symbol_parent_symtab(sym) != scope ||
                !ASRUtils::is_array(type) ||
                (function_result && ASRUtils::is_allocatable_or_pointer(type)) ||
                !ASRUtils::is_allocatable(ASRUtils::symbol_type(sym)) ||
                !(ASRUtils::is_integer(*element) || ASRUtils::is_real(*element) ||
                  ASRUtils::is_complex(*element) || ASRUtils::is_logical(*element))) continue;
        candidates.insert(sym);
    }
    std::map<ASR::symbol_t*, ASR::Allocate_t*> allocations;
    for (size_t i = begin; i < statement_pos; i++) {
        if (!ASR::is_a<ASR::Allocate_t>(*body[i])) continue;
        auto* allocation = ASR::down_cast<ASR::Allocate_t>(body[i]);
        if (allocation->n_args != 1 || allocation->m_source ||
                allocation->m_stat || allocation->m_errmsg) continue;
        ASR::alloc_arg_t& arg = allocation->m_args[0];
        if (!ASR::is_a<ASR::Var_t>(*arg.m_a) || arg.m_type ||
                arg.m_len_expr || arg.n_codims || !arg.n_dims) continue;
        ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(arg.m_a)->m_v;
        if (!candidates.count(sym)) continue;
        if (allocations.count(sym)) {
            candidates.erase(sym);
        } else {
            allocations[sym] = allocation;
        }
    }
    for (auto it = candidates.begin(); it != candidates.end();) {
        if (!allocations.count(*it)) {
            it = candidates.erase(it);
        } else {
            ++it;
        }
    }
    if (candidates.empty()) return;

    // Each BLOCK contains the original statement and its copy-out. Nested BLOCKs retain
    // allocation order and reclaim dynamic storage before any loop backedge.
    // Snapshot bounds once here, so a call cannot change the allocated shape.
    std::function<Vec<ASR::stmt_t*>(size_t, SymbolTable*)> scoped_body;
    scoped_body = [&](size_t start, SymbolTable* parent) {
        Vec<ASR::stmt_t*> out;
        out.reserve(al, body.size() - start);
        for (size_t i = start; i < body.size(); i++) {
            ASR::stmt_t* stmt = body[i];
            ASR::expr_t** deallocated = nullptr;
            size_t n_deallocated = 0;
            if (ASR::is_a<ASR::ExplicitDeallocate_t>(*stmt)) {
                auto* d = ASR::down_cast<ASR::ExplicitDeallocate_t>(stmt);
                if (!d->m_stat && !d->m_errmsg) {
                    deallocated = d->m_vars;
                    n_deallocated = d->n_vars;
                }
            } else if (ASR::is_a<ASR::ImplicitDeallocate_t>(*stmt)) {
                auto* d = ASR::down_cast<ASR::ImplicitDeallocate_t>(stmt);
                deallocated = d->m_vars;
                n_deallocated = d->n_vars;
            }
            if (n_deallocated == 1 && ASR::is_a<ASR::Var_t>(*deallocated[0]) &&
                    candidates.count(ASR::down_cast<ASR::Var_t>(
                        deallocated[0])->m_v)) continue;
            if (!ASR::is_a<ASR::Allocate_t>(*stmt)) {
                out.push_back(al, stmt);
                continue;
            }
            auto* allocation = ASR::down_cast<ASR::Allocate_t>(stmt);
            if (allocation->n_args != 1 ||
                    !ASR::is_a<ASR::Var_t>(*allocation->m_args[0].m_a)) {
                out.push_back(al, stmt);
                continue;
            }
            ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(
                allocation->m_args[0].m_a)->m_v;
            if (!candidates.count(sym)) {
                out.push_back(al, stmt);
                continue;
            }
            const Location& loc = stmt->base.loc;
            ASRUtils::ASRBuilder b(al, loc);
            Vec<ASR::dimension_t> dims;
            const ASR::alloc_arg_t& arg = allocation->m_args[0];
            dims.reserve(al, arg.n_dims);
            for (size_t d = 0; d < arg.n_dims; d++) {
                ASR::dimension_t dim = arg.m_dims[d];
                for (ASR::expr_t** part: {&dim.m_start, &dim.m_length}) {
                    if (!*part || ASRUtils::is_value_constant(
                            ASRUtils::expr_value(*part))) continue;
                    // Keep snapshot names unique across the nested blocks:
                    // later procedure specialization resolves dependencies by name.
                    ASR::expr_t* snapshot = b.Variable(scope,
                        scope->get_unique_name("__libasr_result_bound"),
                        ASRUtils::expr_type(*part), ASR::intentType::Local);
                    out.push_back(al, b.Assignment(snapshot, *part));
                    *part = snapshot;
                }
                dims.push_back(al, dim);
            }
            SymbolTable* block_scope = al.make_new<SymbolTable>(parent);
            auto* var = ASR::down_cast<ASR::Variable_t>(sym);
            var->m_type = ASRUtils::duplicate_type(al,
                ASRUtils::type_get_past_allocatable(var->m_type), &dims,
                ASR::array_physical_typeType::DescriptorArray, true);
            scope->erase_symbol(var->m_name);
            var->m_parent_symtab = block_scope;
            block_scope->add_symbol(var->m_name, sym);
            Vec<ASR::stmt_t*> tail = scoped_body(i + 1, block_scope);
            std::string name = parent->get_unique_name("__libasr_result_storage");
            ASR::asr_t* block = ASR::make_Block_t(al, loc, block_scope,
                s2c(al, name), tail.p, tail.size());
            block_scope->asr_owner = block;
            ASR::symbol_t* block_sym = ASR::down_cast<ASR::symbol_t>(block);
            parent->add_symbol(name, block_sym);
            out.push_back(al, ASRUtils::STMT(ASR::make_BlockCall_t(
                al, loc, -1, block_sym)));
            break;
        }
        return out;
    };
    Vec<ASR::stmt_t*> replacement = scoped_body(begin, scope);
    body.n = begin;
    for (size_t i = 0; i < replacement.size(); i++) {
        body.push_back(al, replacement[i]);
    }
}

// `body_after_curr_stmt`, when given, collects the statements a visitor wants
// emitted right after the statement it is visiting (the copy-out of an
// argument temporary, for example). They are appended once that statement has
// been added to the body being built.
void transform_stmts_impl(Allocator& al, ASR::stmt_t**& m_body, size_t& n_body,
    Vec<ASR::stmt_t*>*& current_body, bool inside_where,
    std::function<void(const ASR::stmt_t&)> visit_stmt,
    Vec<ASR::stmt_t*>** body_after_curr_stmt = nullptr,
    SymbolTable* stack_scope = nullptr,
    const ExprsWithTargetType* exprs_with_target = nullptr) {
    if( inside_where ) {
        for (size_t i = 0; i < n_body; i++) {
            visit_stmt(*m_body[i]);
        }
    } else {
        Vec<ASR::stmt_t*>* current_body_copy = current_body;
        Vec<ASR::stmt_t*> current_body_vec; current_body_vec.reserve(al, 1);
        current_body_vec.reserve(al, n_body);
        current_body = &current_body_vec;
        for (size_t i = 0; i < n_body; i++) {
            size_t statement_start = current_body->size();
            bool scope_results = stack_scope &&
                (ASR::is_a<ASR::Assignment_t>(*m_body[i]) ||
                 ASR::is_a<ASR::SubroutineCall_t>(*m_body[i]));
            std::set<ASR::symbol_t*> old_symbols;
            if (scope_results) {
                for (const auto& entry: stack_scope->get_scope()) {
                    old_symbols.insert(entry.second);
                }
            }
            Vec<ASR::stmt_t*>* body_after_curr_stmt_copy = nullptr;
            Vec<ASR::stmt_t*> body_after_curr_stmt_vec;
            if( body_after_curr_stmt != nullptr ) {
                body_after_curr_stmt_vec.reserve(al, 1);
                body_after_curr_stmt_copy = *body_after_curr_stmt;
                *body_after_curr_stmt = &body_after_curr_stmt_vec;
            }
            visit_stmt(*m_body[i]);
            size_t statement_pos = current_body->size();
            current_body->push_back(al, m_body[i]);
            if( body_after_curr_stmt != nullptr ) {
                for (size_t j = 0; j < body_after_curr_stmt_vec.size(); j++) {
                    current_body->push_back(al, body_after_curr_stmt_vec[j]);
                }
                *body_after_curr_stmt = body_after_curr_stmt_copy;
            }
            if (scope_results) {
                scope_stack_result_temporaries(al, stack_scope, *current_body,
                    statement_start, statement_pos, old_symbols, *exprs_with_target);
            }
        }
        m_body = current_body_vec.p; n_body = current_body_vec.size();
        current_body = current_body_copy;
    }
}

ASR::expr_t* create_and_declare_temporary_variable_for_scalar(
    ASR::expr_t* scalar_expr, const std::string& name_hint, Allocator& al,
    Vec<ASR::stmt_t*>*& current_body, SymbolTable* current_scope,
    ExprsWithTargetType& exprs_with_target) {
    const Location& loc = scalar_expr->base.loc;
    ASR::expr_t* scalar_var_temporary = create_temporary_variable_for_scalar(
        al, scalar_expr, current_scope, name_hint);
    // The temporary is assigned the value of `scalar_expr`, which for a
    // pointer function result is the value of its target.
    ASR::Variable_t* temporary = ASRUtils::EXPR2VAR(scalar_var_temporary);
    if (ASRUtils::is_pointer(temporary->m_type)) {
        temporary->m_type = normalize_string_temporary_type(al, loc,
            ASRUtils::type_get_past_pointer(temporary->m_type), true);
    }
    current_body->push_back(al, ASRUtils::STMT(make_Assignment_t_util(
        al, loc, scalar_var_temporary, scalar_expr, nullptr, exprs_with_target)));
    return scalar_var_temporary;
}

// The length of the temporary for a concatenation of arrays is computed from
// its operands. Evaluates a scalar operand whose length references a function,
// as in `a // s(1:f())`, before the current statement, so that the function is
// not referenced again for the length.
static void evaluate_scalar_operands_of_concatenation_once(ASR::expr_t* expr,
    Allocator& al, Vec<ASR::stmt_t*>*& current_body, SymbolTable* current_scope,
    ExprsWithTargetType& exprs_with_target) {
    if (!ASR::is_a<ASR::IntrinsicElementalFunction_t>(*expr)) {
        return;
    }
    ASR::IntrinsicElementalFunction_t* concat =
        ASR::down_cast<ASR::IntrinsicElementalFunction_t>(expr);
    if (concat->m_intrinsic_id != static_cast<int64_t>(
            ASRUtils::IntrinsicElementalFunctions::StringConcat)) {
        return;
    }
    for (size_t i = 0; i < concat->n_args; i++) {
        ASR::expr_t* operand = concat->m_args[i];
        if (ASRUtils::is_array(ASRUtils::expr_type(operand))) {
            evaluate_scalar_operands_of_concatenation_once(operand, al,
                current_body, current_scope, exprs_with_target);
            continue;
        }
        ASR::expr_t* length = ASRUtils::get_string_type(operand)->m_len;
        if (ASRUtils::contains_function_reference(length ? length : operand)) {
            concat->m_args[i] = create_and_declare_temporary_variable_for_scalar(
                operand, "_scalar_operand_", al, current_body, current_scope,
                exprs_with_target);
        }
    }
}

ASR::expr_t* create_and_allocate_temporary_variable_for_array(
    ASR::expr_t* array_expr, const std::string& name_hint, Allocator& al,
    Vec<ASR::stmt_t*>*& current_body, SymbolTable* current_scope,
    ExprsWithTargetType& exprs_with_target, bool is_pointer_required=false,
    ASR::expr_t* allocate_size_reference=nullptr, bool override_physical_type=false,
    bool is_copy_of_variable=false) {
    array_expr = get_past_defined_operation(array_expr);
    evaluate_scalar_operands_of_concatenation_once(array_expr, al, current_body,
        current_scope, exprs_with_target);
    const Location& loc = array_expr->base.loc;
    // The temporary is allocated with the shape of an elementwise operation,
    // a selection with vector subscripts or a variable that is copied, so the
    // assignment only defines it and need not reallocate it.
    ASR::expr_t* value = ASRUtils::get_past_array_physical_cast(array_expr);
    bool new_target = allocate_size_reference == nullptr &&
        ASRUtils::ElementwiseReduction::has_elementwise_element_type(value) &&
        (is_copy_of_variable ||
         ASRUtils::ElementwiseReduction::is_elementwise_operation(value) ||
         ASRUtils::is_vector_subscripted_selection(value));
    if( allocate_size_reference == nullptr ) {
        allocate_size_reference = array_expr;
    }
    std::string scoped_name_hint = name_hint;
    if( new_target ) {
        // The code generator considers the variables of a procedure, but not
        // those of an ASSOCIATE construct, for storage on the stack
        SymbolTable* procedure_scope = get_scope_for_temporaries(current_scope);
        if( procedure_scope != current_scope ) {
            // No temporary of the construct has this name, which would hide it
            scoped_name_hint += "_outside_associate_";
            current_scope = procedure_scope;
        }
    }
    ASR::expr_t* array_var_temporary = create_temporary_variable_for_array_impl(
        al, allocate_size_reference, current_scope, scoped_name_hint,
        is_pointer_required, override_physical_type, &exprs_with_target);
    if (ASRUtils::is_value_constant(ASRUtils::expr_value(allocate_size_reference))) {
        return array_var_temporary;
    }
    if( ASRUtils::is_pointer(ASRUtils::expr_type(array_var_temporary)) ) {
        ASRUtils::EXPR2VAR(array_var_temporary)->m_contiguous_attr =
            ASRUtils::is_simply_contiguous(array_expr);
        exprs_with_target[array_expr] = std::make_pair(array_var_temporary, targetType::GeneratedTargetPointerForArraySection);
        current_body->push_back(al, ASRUtils::STMT(ASR::make_Associate_t(
            al, loc, array_var_temporary, array_expr, ASR::pointer_bounds_formType::NoPointerBounds)));
    } else {
        // An unlimited polymorphic temporary has no declared type to be
        // allocated with, so it takes the dynamic type of a value that is a
        // variable or a section of one (F2018 10.2.1.3).
        ASR::expr_t* mold = nullptr;
        if( ASRUtils::is_unlimited_polymorphic_type(
                ASRUtils::expr_type(array_var_temporary)) ) {
            mold = PassUtils::get_polymorphic_array_mold(al, array_expr);
        }
        insert_allocate_stmt_for_array(al, array_var_temporary,
            allocate_size_reference, current_body, nullptr, false, mold);
        bool is_array_assumed_rank = ASR::is_a<ASR::ArrayPhysicalCast_t>(*array_expr) && ASR::down_cast<ASR::ArrayPhysicalCast_t>(array_expr)->m_old == ASR::array_physical_typeType::AssumedRankArray;
        if (!is_array_assumed_rank) {
            array_expr = ASRUtils::get_past_array_physical_cast(array_expr);
        }
        if( !is_pointer_required &&
            !ASRUtils::is_simd_array(array_expr) &&
            ( (ASR::is_a<ASR::ArraySection_t>(*array_expr) &&
            !ASRUtils::is_array_indexed_with_array_indices(ASR::down_cast<ASR::ArraySection_t>(array_expr))) ||
            (ASR::is_a<ASR::ArrayItem_t>(*array_expr) &&
            !ASRUtils::is_array_indexed_with_array_indices(ASR::down_cast<ASR::ArrayItem_t>(array_expr)) &&
            // `w%u(2)` is a view of its base `w` strided by the size of an
            // element of `w`, which a pointer to the component's element
            // type cannot describe. Copy it element-wise instead of
            // aliasing it.
            ASRUtils::struct_base_lending_shape(
                ASR::down_cast<ASR::ArrayItem_t>(array_expr)) == nullptr) ) ) {
            size_t value_n_dims = ASRUtils::extract_n_dims_from_ttype(
                ASRUtils::expr_type(array_expr));
            ASR::ttype_t* tmp_type = ASRUtils::create_array_type_with_empty_dims(
                al, value_n_dims, ASRUtils::expr_type(array_expr));
            tmp_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, tmp_type));
            ASR::expr_t* array_expr_ptr = create_temporary_variable_for_array(
                al, array_expr->base.loc, current_scope,
                "_array_section_pointer_", tmp_type, array_expr);
            current_body->push_back(al, ASRUtils::STMT(ASR::make_Associate_t(
                al, loc, array_expr_ptr, array_expr, ASR::pointer_bounds_formType::NoPointerBounds)));
            exprs_with_target[array_expr] = std::make_pair(array_expr_ptr, targetType::GeneratedTarget);
            array_expr = array_expr_ptr;
        }
        current_body->push_back(al, ASRUtils::STMT(make_Assignment_t_util(
            al, loc, array_var_temporary, array_expr, nullptr, exprs_with_target,
            new_target)));
    }
    return array_var_temporary;
}

ASR::stmt_t* allocate_struct_expr(Allocator& al, ASR::expr_t* struct_expr) {
    Vec<ASR::alloc_arg_t> alloc_args;
    alloc_args.reserve(al, 1);
    ASR::alloc_arg_t alloc_arg;
    alloc_arg.loc = struct_expr->base.loc;
    alloc_arg.m_a = struct_expr;
    alloc_arg.m_dims = nullptr;
    alloc_arg.n_dims = 0;
    alloc_arg.m_type = ASRUtils::expr_type(struct_expr);
    alloc_arg.m_sym_subclass = ASRUtils::symbol_get_past_external(
        ASRUtils::get_struct_sym_from_struct_expr(struct_expr));
    alloc_arg.m_len_expr = nullptr;
    alloc_arg.m_codims = nullptr;
    alloc_arg.n_codims = 0;
    alloc_args.push_back(al, alloc_arg);

    return ASRUtils::STMT(ASR::make_Allocate_t(
        al, struct_expr->base.loc, alloc_args.p, 1, nullptr, nullptr, nullptr));
}

// `copy_only_if_allocated` is set for the data source of an allocatable
// component in a structure constructor. F2018 7.5.10 allows it to be an
// unallocated allocatable object, and then the component is unallocated.
// The temporary is then left unallocated instead of being copied from the
// source.
ASR::expr_t* create_and_allocate_temporary_variable_for_struct(
    ASR::expr_t* struct_expr, const std::string& name_hint, Allocator& al,
    Vec<ASR::stmt_t*>*& current_body, SymbolTable* current_scope,
    ExprsWithTargetType& exprs_with_target, bool realloc_lhs,
    bool copy_only_if_allocated=false) {
    const Location& loc = struct_expr->base.loc;
    ASR::expr_t* struct_var_temporary = create_temporary_variable_for_struct(
        al, struct_expr, current_scope, name_hint);
    if( ASRUtils::is_pointer(ASRUtils::expr_type(struct_var_temporary)) ) {
        exprs_with_target[struct_expr] = std::make_pair(struct_var_temporary, targetType::GeneratedTarget);
        current_body->push_back(al, ASRUtils::STMT(ASR::make_Associate_t(
            al, loc, struct_var_temporary, struct_expr, ASR::pointer_bounds_formType::NoPointerBounds)));
    } else {
        ASR::ttype_t* temporary_type = ASRUtils::expr_type(struct_var_temporary);
        bool is_allocatable_temporary = ASRUtils::is_allocatable(temporary_type);
        // The temporary is a new object that the assignment only defines
        // with the value: it is not finalized first, and its components,
        // the parent component included, are not assigned by defined
        // assignment (F2018 10.2.1.3, 7.5.6.3), e.g. by an assignment(=)
        // that an extended type inherits. A finalizable result is returned
        // into a variable that is finalized after the statement
        // (subroutine_from_function). A polymorphic or array allocatable
        // temporary, and a constructor component source, keep the
        // intrinsic assignment, which allocates them with the dynamic type
        // or shape of the value, or leaves them unallocated.
        bool new_target =
            !ASRUtils::is_finalizable_function_reference(struct_expr) &&
            (!is_allocatable_temporary ||
             (!copy_only_if_allocated && !ASRUtils::is_array(temporary_type) &&
              !ASRUtils::is_class_type(ASRUtils::extract_type(temporary_type))));
        if ((realloc_lhs || copy_only_if_allocated) && is_allocatable_temporary &&
                !new_target) {
            ASRUtils::ASRBuilder builder(al, loc);
            Vec<ASR::expr_t*> allocated_args; allocated_args.reserve(al, 1);
            std::vector<ASR::stmt_t*> allocate_stmts;
            if (realloc_lhs && !ASRUtils::is_array(ASRUtils::expr_type(struct_var_temporary))) {
                // Allocate the temporary struct type variable before assigning any value.
                allocate_stmts.push_back(allocate_struct_expr(al, struct_var_temporary));
            }
            allocate_stmts.push_back(ASRUtils::STMT(make_Assignment_t_util(
                al, loc, struct_var_temporary, struct_expr, nullptr, exprs_with_target)));
            std::vector<ASR::stmt_t*> unallocated_stmts;
            if (copy_only_if_allocated) {
                // Release a value left from an earlier execution, e.g. in a loop.
                Vec<ASR::expr_t*> dealloc_args; dealloc_args.reserve(al, 1);
                dealloc_args.push_back(al, struct_var_temporary);
                unallocated_stmts.push_back(ASRUtils::STMT(ASR::make_ImplicitDeallocate_t(
                    al, loc, dealloc_args.p, dealloc_args.n)));
            }
            allocated_args.push_back(al, struct_expr);
            ASR::stmt_t* assign_stmt = builder.If(ASRUtils::EXPR(ASR::make_IntrinsicImpureFunction_t(al, loc,
                static_cast<int64_t>(ASRUtils::IntrinsicImpureFunctions::Allocated),
                allocated_args.p, allocated_args.n, 0, ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr)),
            allocate_stmts, unallocated_stmts);
            current_body->push_back(al, assign_stmt);
        } else {
            // A new target is not allocated by the assignment. A function
            // result (including a defined operation) is returned into the
            // temporary itself, or allocates it only when it is copied
            // (subroutine_from_function); allocated here, it would be a
            // default-initialised object that is deallocated, and finalized,
            // before the call.
            if (is_allocatable_temporary && new_target &&
                    !ASR::is_a<ASR::FunctionCall_t>(
                        *get_past_defined_operation(struct_expr))) {
                ASRUtils::ASRBuilder builder(al, loc);
                Vec<ASR::expr_t*> allocated_args; allocated_args.reserve(al, 1);
                allocated_args.push_back(al, struct_var_temporary);
                ASR::expr_t* is_allocated = ASRUtils::EXPR(
                    ASR::make_IntrinsicImpureFunction_t(al, loc,
                    static_cast<int64_t>(ASRUtils::IntrinsicImpureFunctions::Allocated),
                    allocated_args.p, allocated_args.n, 0,
                    ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
                current_body->push_back(al, builder.If(builder.Not(is_allocated),
                    {allocate_struct_expr(al, struct_var_temporary)}, {}));
            }
            current_body->push_back(al, ASRUtils::STMT(make_Assignment_t_util(
                al, loc, struct_var_temporary, struct_expr, nullptr, exprs_with_target,
                new_target)));
        }
    } 
    return struct_var_temporary;
}

// Returns true if `value` is a direct reference to existing memory (e.g., a variable
// or a pointer to an array element) and does NOT require a temporary variable to be allocated.
bool is_directly_addressable_expr(ASR::expr_t* value) {
    value = ASRUtils::get_past_array_physical_cast(value);
    switch( value->type ) {
        case ASR::exprType::Var: {
            return true;
        }
        case ASR::exprType::Cast: {
            auto *cast = ASR::down_cast<ASR::Cast_t>(value);
            return cast->m_kind == ASR::cast_kindType::ClassToStruct &&
                is_directly_addressable_expr(cast->m_arg);
        }
        case ASR::exprType::ArrayItem: {
            return !ASRUtils::is_array(ASRUtils::expr_type(value)) &&
                   !ASRUtils::is_allocatable(ASRUtils::expr_type(value)) &&
                   !ASRUtils::is_pointer(ASRUtils::expr_type(value));
        }
        case ASR::exprType::StructInstanceMember: {
            ASR::StructInstanceMember_t* struct_instance_member = ASR::down_cast<ASR::StructInstanceMember_t>(value);
            return !ASRUtils::is_array(ASRUtils::expr_type(struct_instance_member->m_v));
        }
        case ASR::exprType::GetPointer: {
            // GetPointer is just an address into existing expr,
            // so no temporary variable needed.
            return true;
        }
        case ASR::exprType::ComplexRe: {
            return is_directly_addressable_expr(
                ASR::down_cast<ASR::ComplexRe_t>(value)->m_arg);
        }
        case ASR::exprType::ComplexIm: {
            return is_directly_addressable_expr(
                ASR::down_cast<ASR::ComplexIm_t>(value)->m_arg);
        }
        default: {
            return false;
        }
    }
}

// Returns the variable a designator is rooted at, or nullptr when `value` is
// not a designator (so it denotes no storage that can be assigned back to).
ASR::Variable_t* designator_root_variable(ASR::expr_t* value) {
    while( value != nullptr ) {
        switch( value->type ) {
            case ASR::exprType::Var: {
                ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(value)->m_v);
                if( !ASR::is_a<ASR::Variable_t>(*sym) ) {
                    return nullptr;
                }
                return ASR::down_cast<ASR::Variable_t>(sym);
            }
            case ASR::exprType::ArraySection: {
                value = ASR::down_cast<ASR::ArraySection_t>(value)->m_v;
                break;
            }
            case ASR::exprType::ArrayItem: {
                value = ASR::down_cast<ASR::ArrayItem_t>(value)->m_v;
                break;
            }
            case ASR::exprType::StructInstanceMember: {
                value = ASR::down_cast<ASR::StructInstanceMember_t>(value)->m_v;
                break;
            }
            default: {
                return nullptr;
            }
        }
    }
    return nullptr;
}

// The passed-object actual of a type-bound call is the same expression as the
// dispatch expression `m_dt`, e.g. `mk(3.)` in `mk(3.) - mk(1.)` with a
// type-bound operator. Once the actual `original` has been replaced by
// `prepared`, the dispatch uses `prepared` too, so that the operand is
// evaluated only once. A designator has no side effects and is kept.
ASR::expr_t* passed_object_dispatch(ASR::expr_t* dt, ASR::expr_t* original,
        ASR::expr_t* prepared) {
    if( dt == nullptr || dt != original || prepared == original ) {
        return dt;
    }
    ASR::expr_t* value = ASRUtils::get_past_array_physical_cast(dt);
    if( ASR::is_a<ASR::Var_t>(*value) ||
        ASR::is_a<ASR::ArrayItem_t>(*value) ||
        ASR::is_a<ASR::ArraySection_t>(*value) ||
        ASR::is_a<ASR::StructInstanceMember_t>(*value) ) {
        return dt;
    }
    return prepared;
}

// Whether `m_dt` of the type-bound `call` is its actual argument `i`, `actual`. It is
// another node if a pass or a module file has duplicated the call.
template <typename T>
bool is_passed_object(const T& call, size_t i, ASR::expr_t* actual) {
    if( call.m_dt == nullptr || actual == nullptr || call.m_dt == actual ) {
        return call.m_dt != nullptr && call.m_dt == actual;
    }
    ASR::symbol_t* symbol = ASRUtils::symbol_get_past_external(call.m_name);
    if( !ASR::is_a<ASR::StructMethodDeclaration_t>(*symbol) ) {
        return false;
    }
    ASR::StructMethodDeclaration_t* method =
        ASR::down_cast<ASR::StructMethodDeclaration_t>(symbol);
    return !method->m_is_nopass && ASR::is_a<ASR::Function_t>(
            *ASRUtils::symbol_get_past_external(method->m_proc)) &&
        ASRUtils::get_pass_arg_index(symbol) == i &&
        ASRUtils::types_equal(ASRUtils::expr_type(call.m_dt),
            ASRUtils::expr_type(actual), call.m_dt, actual);
}

// A component of an array of derived type, such as `ps%x` or `ps(1::2)%y`, is
// a strided section of `ps`: its elements are one struct apart, not one
// element apart. It therefore has to be gathered into a contiguous temporary
// before it is handed to a dummy argument, and, when the callee may define the
// dummy, scattered back into `ps` afterwards. `value` is such a designator.
bool is_array_struct_member_designator(ASR::expr_t* value) {
    if( value == nullptr ) {
        return false;
    }
    value = ASRUtils::get_past_array_physical_cast(value);
    if( !ASR::is_a<ASR::StructInstanceMember_t>(*value) ) {
        return false;
    }
    ASR::ttype_t* member_type = ASRUtils::expr_type(value);
    if( !ASRUtils::is_array(member_type) ||
        ASRUtils::is_allocatable(member_type) ||
        ASRUtils::is_pointer(member_type) ) {
        return false;
    }
    ASR::StructInstanceMember_t* member =
        ASR::down_cast<ASR::StructInstanceMember_t>(value);
    if( !ASRUtils::is_array(ASRUtils::expr_type(member->m_v)) ) {
        return false;
    }
    ASR::Variable_t* root = designator_root_variable(member->m_v);
    return root != nullptr &&
        root->m_storage != ASR::storage_typeType::Parameter;
}

// Whether the actual argument bound to `dummy` is copied for the call. A
// VALUE dummy is a copy of the actual, which the callee makes itself, except
// for a procedure with the bind(c) ABI: its VALUE dummies are passed by value,
// so the caller passes a copy of an actual that may be redefined during the
// call.
bool is_caller_copied_value_dummy(ASR::Variable_t* dummy) {
    if( dummy == nullptr || !dummy->m_value_attr ) {
        return false;
    }
    ASR::symbol_t* owner = ASRUtils::get_asr_owner(&dummy->base);
    return owner != nullptr && ASR::is_a<ASR::Function_t>(*owner) &&
        ASRUtils::get_FunctionType(ASR::down_cast<ASR::Function_t>(owner))->m_abi
            == ASR::abiType::BindC;
}

// Inside a TYPE IS block, a reference to the selector `x` (no associate
// name) is `Cast(x, ClassToStruct)`: it designates the dynamic value of `x`
// with the guard type, the same object as `x` itself. It is passed as it is to
// a procedure, like `x`, which may define the dummy, and a copy of it would be
// finalized although no new entity was created (F2018 7.5.6.3).
bool is_class_to_struct_view_of_variable(ASR::expr_t* value) {
    if( value == nullptr ) {
        return false;
    }
    value = ASRUtils::get_past_array_physical_cast(value);
    if( !ASR::is_a<ASR::Cast_t>(*value) ) {
        return false;
    }
    ASR::Cast_t* cast = ASR::down_cast<ASR::Cast_t>(value);
    if( cast->m_kind != ASR::cast_kindType::ClassToStruct ) {
        return false;
    }
    return ASR::is_a<ASR::Var_t>(
        *ASRUtils::get_past_array_physical_cast(cast->m_arg));
}

// `w%y` or `w%u(1)`, with `w` an array of derived type: a designator whose
// elements are strided by the size of an element of `w`.
bool is_strided_struct_designator(ASR::expr_t* value) {
    if( is_array_struct_member_designator(value) ) {
        return true;
    }
    if( value == nullptr ) {
        return false;
    }
    value = ASRUtils::get_past_array_physical_cast(value);
    if( !ASR::is_a<ASR::ArrayItem_t>(*value) ||
        ASRUtils::struct_base_lending_shape(
            ASR::down_cast<ASR::ArrayItem_t>(value)) == nullptr ) {
        return false;
    }
    ASR::Variable_t* root = designator_root_variable(value);
    return root != nullptr &&
        root->m_storage != ASR::storage_typeType::Parameter;
}

// `w%c(2:3)`: the substrings of a character component of an array of derived
// type that is a variable, or a part of one, and has no vector subscript. Such
// a designator may be defined by a procedure or by a READ statement.
bool is_definable_array_substring(ASR::expr_t* value) {
    if( value == nullptr ) {
        return false;
    }
    value = ASRUtils::get_past_array_physical_cast(value);
    if( !ASR::is_a<ASR::StringSection_t>(*value) ||
        !ASRUtils::is_array(ASRUtils::expr_type(value)) ) {
        return false;
    }
    ASR::expr_t* array = ASRUtils::get_past_array_physical_cast(
        ASR::down_cast<ASR::StringSection_t>(value)->m_arg);
    if( ASRUtils::is_vector_subscripted_selection(array) ||
        ASRUtils::get_vector_subscripted_struct_base(array) != nullptr ) {
        return false;
    }
    ASR::Variable_t* root = designator_root_variable(array);
    return root != nullptr &&
        root->m_storage != ASR::storage_typeType::Parameter;
}

// The dummy arguments of the procedure `name`, of the type-bound one, or
// of the interface of a procedure pointer or a dummy procedure; nullptr if they
// are unknown
ASR::expr_t** get_dummy_args(ASR::symbol_t* name) {
    ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(name);
    if (ASR::is_a<ASR::Function_t>(*sym) ||
        ASR::is_a<ASR::StructMethodDeclaration_t>(*sym) ||
        ASR::is_a<ASR::Variable_t>(*sym)) {
        ASR::Function_t* func = ASRUtils::get_function(sym);
        if (func) {
            return func->m_args;
        }
    }
    return nullptr;
}

// Whether the callee may define the actual argument through `dummy`,
// which is nullptr without an explicit interface. A `value` dummy is the
// callee's own copy, so nothing it does to the dummy reaches the actual.
bool may_define_actual(ASR::Variable_t* dummy) {
    return dummy == nullptr || (dummy->m_intent != ASRUtils::intent_in &&
        !dummy->m_value_attr);
}

// Whether the temporary for `actual`, a strided designator (see
// `is_strided_struct_designator`), is copied back after the call. A
// vector-subscripted actual is not definable (F2018 15.5.2.4), so it is
// never copied back out.
bool is_copied_back(ASR::expr_t* actual, ASR::Variable_t* dummy) {
    return may_define_actual(dummy) &&
        ASRUtils::get_vector_subscripted_struct_base(
            ASRUtils::get_past_array_physical_cast(actual)) == nullptr;
}

bool reads_elementwise_operands_in_place(ASR::exprType op) {
    switch (op) {
        case ASR::exprType::IntegerBinOp:
        case ASR::exprType::RealBinOp:
        case ASR::exprType::ComplexBinOp:
        case ASR::exprType::LogicalBinOp:
        case ASR::exprType::LogicalNot:
        case ASR::exprType::RealUnaryMinus:
        case ASR::exprType::IntegerCompare:
        case ASR::exprType::RealCompare:
        case ASR::exprType::ComplexCompare:
        case ASR::exprType::StringCompare:
        case ASR::exprType::Cast:
            return true;
        default:
            return false;
    }
}

bool is_temporary_needed(ASR::expr_t* value) {
    if(!value) { return false; }
    bool is_expr_with_no_type = (std::find(exprs_with_no_type.begin(), exprs_with_no_type.end(),
        value->type) == exprs_with_no_type.end()) && ASRUtils::is_array(ASRUtils::expr_type(value));
    // A null pointer value carries no array data, so copying it into an array
    // temporary is meaningless: the temporary would be read as a descriptor and
    // dereferenced. Leave it as is so that the null value reaches its
    // consumer (e.g. `Associate`) unchanged.
    bool is_null_pointer = ASR::is_a<ASR::PointerNullConstant_t>(
        *ASRUtils::get_past_array_physical_cast(value));
    return is_expr_with_no_type 
        && !ASRUtils::is_stringToArray_cast(value)
        && !is_directly_addressable_expr(value)
        && !is_null_pointer;
}

// Whether the reduction `x` is the value of an assignment to a scalar that
// array_op lowers into a loop accumulating the elements of its elementwise
// operand (see ElementwiseReduction::is_assigned_by_loop), so that the
// operand needs no array temporary.
bool is_reduction_lowered_to_loop(ASR::expr_t* x,
        ExprsWithTargetType& exprs_with_target) {
    auto target = exprs_with_target.find(x);
    return target != exprs_with_target.end() &&
        ASRUtils::ElementwiseReduction::is_assigned_by_loop(target->second.first, x, nullptr);
}

// Collects the sections that are array operands of an elementwise
// operation, and the operations that are array arguments of its elemental
// intrinsic functions. Scalar operands, which are evaluated once, are not
// entered.
class ElementwiseSectionCollector:
    public ASR::BaseWalkVisitor<ElementwiseSectionCollector> {

    public:

    std::set<ASR::expr_t*>& sections;
    std::set<ASR::expr_t*>& operations;

    ElementwiseSectionCollector(std::set<ASR::expr_t*>& sections_,
            std::set<ASR::expr_t*>& operations_):
        sections(sections_), operations(operations_) {
        visit_compile_time_value = false;
    }

    void visit_ttype(const ASR::ttype_t& /*x*/) {
    }

    void visit_expr(const ASR::expr_t& x) {
        ASR::expr_t* expr = const_cast<ASR::expr_t*>(&x);
        if (!ASRUtils::is_array(ASRUtils::expr_type(expr))) {
            return;
        }
        if (ASR::is_a<ASR::ArraySection_t>(x) ||
                (ASR::is_a<ASR::ArrayItem_t>(x) &&
                 ASRUtils::is_vector_subscripted_selection(expr))) {
            sections.insert(expr);
            return;
        }
        if (ASR::is_a<ASR::IntrinsicElementalFunction_t>(x)) {
            ASR::IntrinsicElementalFunction_t* f =
                ASR::down_cast<ASR::IntrinsicElementalFunction_t>(expr);
            // The loop reads the elements whatever the physical type of the
            // argument, so it is the operation that is read in place
            for (size_t i = 0; i < f->n_args; i++) {
                if (f->m_args[i] != nullptr &&
                        ASRUtils::ElementwiseReduction::is_elementwise_operation(f->m_args[i])) {
                    operations.insert(ASRUtils::get_past_array_physical_cast(f->m_args[i]));
                }
            }
        }
        if (ASRUtils::ElementwiseReduction::is_elemental_function_reference(expr)) {
            ASR::FunctionCall_t* call = ASR::down_cast<ASR::FunctionCall_t>(expr);
            // A pure elemental function is invoked once per element, so its
            // arguments are read in place as well
            for (size_t i = 0; i < call->n_args; i++) {
                if (call->m_args[i].m_value != nullptr &&
                        ASRUtils::ElementwiseReduction::is_elementwise_operation(
                            call->m_args[i].m_value)) {
                    operations.insert(ASRUtils::get_past_array_physical_cast(
                        call->m_args[i].m_value));
                }
            }
        }
        ASR::BaseWalkVisitor<ElementwiseSectionCollector>::visit_expr(x);
    }

};

// Adds to `sections` each section operand of `value` that array_op can
// index through its base array
// rather than through a pointer to the section, which would need a
// descriptor of its own built on every evaluation. The base array must be a
// variable or a component of a scalar one, and the subscripts must be
// expressions that can be evaluated again. The caller establishes that
// writing the loop's target cannot affect them. Adds to `operations` each operation that is an array
// argument of an elemental intrinsic function in those operands, which the
// loop evaluates element by element too, rather than into an array
// temporary.
void get_elementwise_sections_read_in_place(ASR::expr_t* value,
        std::set<ASR::expr_t*>& sections, std::set<ASR::expr_t*>& operations,
        bool whole_dimension = false) {
    std::set<ASR::expr_t*> operands;
    ElementwiseSectionCollector collector(operands, operations);
    collector.visit_expr(*value);
    for (ASR::expr_t* operand: operands) {
        if (ASR::is_a<ASR::ArrayItem_t>(*operand)) {
            // The loop of an assignment writes elements that a subscript or
            // the selection itself may read, so only a reduction operand
            // is read in place.
            if (whole_dimension && ASRUtils::ElementwiseReduction::
                    is_vector_subscripted_designator(operand)) {
                sections.insert(operand);
            }
            continue;
        }
        ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(operand);
        if (!ASRUtils::ElementwiseReduction::is_designator(operand) ||
                ASRUtils::is_simd_array(operand)) {
            continue;
        }
        bool is_read_in_place = true;
        for (size_t i = 0; i < section->n_args && is_read_in_place; i++) {
            ASR::array_index_t& index = section->m_args[i];
            if (index.m_left == nullptr && index.m_step == nullptr) {
                // A whole dimension keeps the bounds of its base array, so
                // the loop reads it at the same subscripts as the elementwise
                // expression does; only a reduction operand may, since the
                // loop writes none of its elements.
                is_read_in_place = index.m_right != nullptr ?
                    PassUtils::is_reevaluable_integer_expr(index.m_right,
                        whole_dimension, whole_dimension) :
                    whole_dimension;
                continue;
            }
            // array_op converts a triplet to the loop index kind, which is
            // integer(4) by default, as for a section target
            for (ASR::expr_t* subscript: {index.m_left, index.m_right, index.m_step}) {
                if (subscript == nullptr ||
                        !PassUtils::is_reevaluable_integer_expr(subscript,
                            whole_dimension, whole_dimension) ||
                        ASRUtils::extract_kind_from_ttype_t(
                            ASRUtils::expr_type(subscript)) > 4) {
                    is_read_in_place = false;
                    break;
                }
            }
        }
        if (is_read_in_place) {
            sections.insert(operand);
        }
    }
}

void get_sections_read_in_place(ASR::IntrinsicArrayFunction_t* x,
        std::set<ASR::expr_t*>& sections, std::set<ASR::expr_t*>& operations,
        bool whole_dimension = false) {
    ASR::expr_t *array = nullptr, *vector_b = nullptr, *mask = nullptr;
    ASRUtils::ElementwiseReduction::get_operands(x, array, vector_b, mask);
    for (ASR::expr_t* operand: {array, vector_b, mask}) {
        if (operand != nullptr) {
            get_elementwise_sections_read_in_place(operand, sections, operations,
                whole_dimension);
        }
    }
}

// Records the elementwise arguments of an elemental function that the
// assignment evaluates once per element, so that they are read in place
// rather than copied into an array temporary.
void add_elementwise_call_arguments_read_in_place(ASR::expr_t* value,
        std::set<ASR::expr_t*>& operations) {
    auto add = [&](ASR::expr_t* argument) {
        if (argument != nullptr &&
                ASRUtils::ElementwiseReduction::is_elementwise_operation(argument)) {
            operations.insert(ASRUtils::get_past_array_physical_cast(argument));
        }
    };
    if (ASR::is_a<ASR::IntrinsicElementalFunction_t>(*value)) {
        ASR::IntrinsicElementalFunction_t* f =
            ASR::down_cast<ASR::IntrinsicElementalFunction_t>(value);
        for (size_t i = 0; i < f->n_args; i++) {
            add(f->m_args[i]);
        }
    } else if (ASRUtils::ElementwiseReduction::is_elemental_function_reference(value)) {
        ASR::FunctionCall_t* call = ASR::down_cast<ASR::FunctionCall_t>(value);
        for (size_t i = 0; i < call->n_args; i++) {
            add(call->m_args[i].m_value);
        }
    }
}

// Adds to `operations` `value`, if it is an elementwise operation, and the
// elementwise operations among its operands, recursively. The loop of a
// WHERE construct evaluates them element by element (see
// WhereArrayCallOrderer::is_evaluated_in_place), rather than into array
// temporaries before the construct.
void add_elementwise_operations(ASR::expr_t* value,
        std::set<ASR::expr_t*>& operations) {
    ASR::expr_t* operation = ASRUtils::get_past_array_physical_cast(value);
    ASR::expr_t* unwrapped = get_past_defined_operation(operation);
    if (unwrapped != operation && unwrapped != nullptr) {
        add_elementwise_operations(unwrapped, operations);
        if (operations.count(ASRUtils::get_past_array_physical_cast(unwrapped)) > 0) {
            operations.insert(operation);
        }
        return;
    }
    if (ASRUtils::ElementwiseReduction::is_elemental_function_reference(operation) &&
            !ASRUtils::is_simd_array(operation)) {
        ASR::FunctionCall_t* call = ASR::down_cast<ASR::FunctionCall_t>(operation);
        for (size_t i = 0; i < call->n_args; i++) {
            if (call->m_args[i].m_value != nullptr) {
                add_elementwise_operations(call->m_args[i].m_value, operations);
            }
        }
        operations.insert(operation);
        return;
    }
    if (ASRUtils::ElementwiseReduction::is_elementwise_operation_of(operation,
            [&](ASR::expr_t* operand) {
                add_elementwise_operations(operand, operations);
                return true;
            }, true, true)) {
        operations.insert(operation);
    }
}

// Collects the sections and the elementwise operations of the value of an
// assignment that reads its target in place (see reads_target_only_in_place),
// so that they are read element by element instead of being copied. A
// disjoint whole-array operation still prepares its own arguments normally.
// With `include_vector_subscripts`, selections with vector subscripts are
// read in place too: they do not read the target.
void get_assignment_sections_read_in_place(ASR::expr_t* value,
        std::set<ASR::expr_t*>& sections, std::set<ASR::expr_t*>& operations,
        bool include_rank1_sections = false,
        bool include_vector_subscripts = false) {
    // Keep rank-one sections on the existing descriptor path unless explicitly
    // requested, since it can expose contiguous columns more effectively than
    // direct strided indexing.
    bool keep_sections = include_rank1_sections ||
        ASRUtils::extract_n_dims_from_ttype(
            ASRUtils::expr_type(value)) >= 2;
    value = ASRUtils::get_past_array_physical_cast(value);
    if (ASR::is_a<ASR::ArraySection_t>(*value)) {
        std::set<ASR::expr_t*> found_sections;
        get_elementwise_sections_read_in_place(value, found_sections, operations);
        if (keep_sections) {
            sections.insert(found_sections.begin(), found_sections.end());
        }
        return;
    }
    if (include_vector_subscripts && ASRUtils::ElementwiseReduction::
            is_vector_subscripted_designator(value)) {
        sections.insert(value);
        return;
    }
    add_elementwise_call_arguments_read_in_place(value, operations);
    ASRUtils::ElementwiseReduction::is_elementwise_operation_of(value,
        [&](ASR::expr_t* operand) {
            get_assignment_sections_read_in_place(operand, sections, operations,
                include_rank1_sections, include_vector_subscripts);
            return true;
        }, true, true);
}

bool is_scalar_reduction_actual(const ASR::FunctionCall_t& call,
    SymbolTable* scope);
bool has_only_scalar_reduction_calls(ASR::expr_t* expression,
    SymbolTable* scope);
bool contains_impure_function_reference(ASR::expr_t* value);

// Whether the operand of the reduction `x` reads only stable storage through
// sections the loop can index in place, so that it may be evaluated element
// by element. A volatile or asynchronous variable, or one with a scoped
// attribute, is not stable.
bool reduction_operand_is_stable(ASR::IntrinsicArrayFunction_t* x,
        SymbolTable* scope) {
    class Reads: public ASR::BaseWalkVisitor<Reads> {
        SymbolTable* scope;
        void check_symbol(ASR::symbol_t* symbol) {
            symbol = ASRUtils::symbol_get_past_external(symbol);
            if (!ASR::is_a<ASR::Variable_t>(*symbol)) {
                return;
            }
            auto* variable = ASR::down_cast<ASR::Variable_t>(symbol);
            stable &= !variable->m_is_volatile && !variable->m_is_asynchronous;
            for (auto* s = scope; s && stable; s = s->parent) {
                stable &= !ASRUtils::has_scoped_variable_attribute(
                    *variable, s, false);
            }
        }
    public:
        bool stable = true;
        std::set<ASR::expr_t*> sections;
        Reads(SymbolTable* scope): scope(scope) { visit_compile_time_value = false; }
        void visit_Var(const ASR::Var_t& x) {
            check_symbol(x.m_v);
        }
        void visit_ArraySection(const ASR::ArraySection_t& x) {
            sections.insert(const_cast<ASR::expr_t*>(&x.base));
            ASR::BaseWalkVisitor<Reads>::visit_ArraySection(x);
        }
        void visit_ArrayItem(const ASR::ArrayItem_t& x) {
            ASR::expr_t* item = const_cast<ASR::expr_t*>(&x.base);
            if (ASRUtils::is_vector_subscripted_selection(item)) {
                sections.insert(item);
            }
            ASR::BaseWalkVisitor<Reads>::visit_ArrayItem(x);
        }
        void visit_StructInstanceMember(const ASR::StructInstanceMember_t& x) {
            check_symbol(x.m_m);
            ASR::BaseWalkVisitor<Reads>::visit_StructInstanceMember(x);
        }
        void visit_ttype(const ASR::ttype_t& /*x*/) {}
    } reads(scope);
    reads.visit_expr(x->base);
    std::set<ASR::expr_t*> sections, operations;
    get_sections_read_in_place(x, sections, operations, true);
    return reads.stable && reads.sections == sections;
}

// Replaces each reduction that array_op lowers into a loop, and that is an
// operand of an expression evaluated once, using `hoist`. Only operands of
// intrinsic operations, elemental intrinsic functions and eligible scalar
// call actuals are replaced, at their original evaluation site.
class ReductionOperandReplacer:
    public ASR::BaseExprReplacer<ReductionOperandReplacer> {

    public:

    std::function<void(ASR::expr_t**)> hoist;
    SymbolTable* scope;
    bool scalar_actuals_safe;
    // Whether the expression being replaced references no effectful function,
    // so that a reduction in a pure call's argument may be evaluated first.
    bool expression_is_side_effect_free = false;

    ReductionOperandReplacer(std::function<void(ASR::expr_t**)> hoist_,
            SymbolTable* scope_, bool scalar_actuals_safe_):
        hoist(hoist_), scope(scope_), scalar_actuals_safe(scalar_actuals_safe_) {}

    void replace_expr(ASR::expr_t* x) {
        if (x == nullptr) {
            return;
        }
        switch (x->type) {
            case ASR::exprType::FunctionCall: {
                auto* call = ASR::down_cast<ASR::FunctionCall_t>(x);
                if (scalar_actuals_safe && is_scalar_reduction_actual(*call, scope)) {
                    ASR::expr_t* old_base = ASRUtils::get_designator_base(
                        call->m_args[0].m_value);
                    hoist(&call->m_args[0].m_value);
                    ASRUtils::update_by_reference(call->m_args[0], old_base);
                    ASRUtils::set_by_reference(call->m_args, call->n_args,
                        call->m_name);
                    return;
                }
                // A reduction nested in an argument of a side-effect free
                // call is evaluated once, like one in an intrinsic operation,
                // as long as the expression has no other effect that the
                // earlier evaluation could reorder against.
                if (expression_is_side_effect_free) {
                    ASR::BaseExprReplacer<ReductionOperandReplacer>::
                        replace_FunctionCall(call);
                }
                return;
            }
            case ASR::exprType::IntrinsicArrayFunction: {
                if (ASRUtils::ElementwiseReduction::is_lowered_to_loop(x) &&
                        reduction_operand_is_stable(
                            ASR::down_cast<ASR::IntrinsicArrayFunction_t>(x), scope)) {
                    hoist(current_expr);
                }
                return;
            }
            case ASR::exprType::IntegerBinOp:
            case ASR::exprType::RealBinOp:
            case ASR::exprType::ComplexBinOp:
            case ASR::exprType::LogicalBinOp:
            case ASR::exprType::IntegerCompare:
            case ASR::exprType::RealCompare:
            case ASR::exprType::ComplexCompare:
            case ASR::exprType::LogicalCompare:
            case ASR::exprType::IntegerUnaryMinus:
            case ASR::exprType::RealUnaryMinus:
            case ASR::exprType::ComplexUnaryMinus:
            case ASR::exprType::LogicalNot:
            case ASR::exprType::Cast:
            case ASR::exprType::ArrayPhysicalCast:
            case ASR::exprType::IntrinsicElementalFunction: {
                ASR::BaseExprReplacer<ReductionOperandReplacer>::replace_expr(x);
                return;
            }
            default: {
                return;
            }
        }
    }

};

class ContainsFunctionReference:
    public ASR::BaseWalkVisitor<ContainsFunctionReference> {
    public:

    bool found = false;
    // Whether a reference to a function that is known to be side-effect
    // free is not a reference at all: such a call has no effect and its
    // value is the same wherever it is evaluated.
    bool ignore_side_effect_free = false;

    ContainsFunctionReference() {
        visit_compile_time_value = false;
    }

    void visit_FunctionCall(const ASR::FunctionCall_t& x) {
        if (x.m_value != nullptr) {
            return;
        }
        if (ignore_side_effect_free) {
            ASR::symbol_t* symbol = ASRUtils::symbol_get_past_external(x.m_name);
            if (ASR::is_a<ASR::Function_t>(*symbol) &&
                    ASRUtils::is_side_effect_free_function(
                        *ASR::down_cast<ASR::Function_t>(symbol))) {
                return;
            }
        }
        found = true;
    }

    void visit_IntrinsicImpureFunction(const ASR::IntrinsicImpureFunction_t& x) {
        if (x.m_value == nullptr &&
                ASRUtils::IntrinsicImpureFunctionRegistry::has_side_effects(
                    x.m_impure_intrinsic_id)) {
            found = true;
            return;
        }
        ASR::BaseWalkVisitor<ContainsFunctionReference>::visit_IntrinsicImpureFunction(x);
    }

    // Not skipped with compile-time values, which share its field name
    void visit_call_arg(const ASR::call_arg_t& x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
        }
    }

    void visit_ttype(const ASR::ttype_t& /*x*/) {}
};

// Whether evaluating `value` references a function at run time.
bool contains_function_reference(ASR::expr_t* value) {
    if (value == nullptr) {
        return false;
    }
    ContainsFunctionReference check;
    check.visit_expr(*value);
    return check.found;
}

// Whether evaluating `value` references a function at run time that is not
// known to be side-effect free.
bool contains_impure_function_reference(ASR::expr_t* value) {
    if (value == nullptr) {
        return false;
    }
    ContainsFunctionReference check;
    check.ignore_side_effect_free = true;
    check.visit_expr(*value);
    return check.found;
}

bool is_scalar_reduction_actual(const ASR::FunctionCall_t& call,
        SymbolTable* scope) {
    // A single scalar actual has no sibling evaluations to reorder, and is
    // not an array-valued elemental invocation or result metadata.
    if (call.n_args != 1 || call.m_dt != nullptr || call.m_value != nullptr ||
            ASRUtils::is_array(call.m_type) ||
            !call.m_args[0].m_value ||
            !ASRUtils::ElementwiseReduction::is_lowered_to_loop(
                call.m_args[0].m_value)) {
        return false;
    }
    ASR::symbol_t* symbol = ASRUtils::symbol_get_past_external(call.m_name);
    if (!ASR::is_a<ASR::Function_t>(*symbol)) {
        return false;
    }
    auto* function = ASR::down_cast<ASR::Function_t>(symbol);
    if (!ASRUtils::is_side_effect_free_function(*function) ||
            contains_impure_function_reference(call.m_args[0].m_value)) {
        return false;
    }
    return reduction_operand_is_stable(ASR::down_cast<ASR::IntrinsicArrayFunction_t>(
        call.m_args[0].m_value), scope);
}

bool has_only_scalar_reduction_calls(ASR::expr_t* expression,
        SymbolTable* scope) {
    class Calls: public ASR::BaseWalkVisitor<Calls> {
        SymbolTable* scope;
    public:
        bool safe = true;
        Calls(SymbolTable* scope): scope(scope) { visit_compile_time_value = false; }
        void visit_FunctionCall(const ASR::FunctionCall_t& x) {
            safe &= is_scalar_reduction_actual(x, scope);
        }
        void visit_ttype(const ASR::ttype_t& /*x*/) {}
    } calls(scope);
    calls.visit_expr(*expression);
    return calls.safe;
}

void prepare_function_actuals(Allocator& al, ASR::FunctionCall_t* call,
    Vec<ASR::stmt_t*>* current_body, SymbolTable* current_scope,
    ExprsWithTargetType& exprs_with_target, bool realloc_lhs,
    FunctionCallPreparation& call_preparation,
    const DummiesSharingActualType& dummies_sharing_actual);

// Returns true if `value` is the null pointer constant and its type is an
// array of rank >= 1, i.e. a value which is represented by an array
// descriptor rather than by a plain address.
bool is_array_null_pointer_constant(ASR::expr_t* value) {
    if( !value ) { return false; }
    ASR::expr_t* value_no_cast = ASRUtils::get_past_array_physical_cast(value);
    return ASR::is_a<ASR::PointerNullConstant_t>(*value_no_cast) &&
        ASRUtils::is_array(ASRUtils::expr_type(value_no_cast));
}

ASR::symbol_t* extract_symbol(ASR::expr_t* expr) {
    switch( expr->type ) {
        case ASR::exprType::Var: {
            return ASR::down_cast<ASR::Var_t>(expr)->m_v;
        }
        case ASR::exprType::StructInstanceMember: {
            return ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::StructInstanceMember_t>(expr)->m_m);
        }
        case ASR::exprType::ArraySection: {
            return extract_symbol(ASR::down_cast<ASR::ArraySection_t>(expr)->m_v);
        }
        case ASR::exprType::ArrayItem: {
            return extract_symbol(ASR::down_cast<ASR::ArrayItem_t>(expr)->m_v);
        }
        default: {
            return nullptr;
        }
    }
}

// The variable that `e` (a variable, or a component, element or section of
// one) is part of, e.g. `u` for `u(i)%arr`
ASR::symbol_t* get_root_var(ASR::expr_t* e) {
    if (e == nullptr) return nullptr;
    switch (e->type) {
        case ASR::exprType::Var:
            return ASR::down_cast<ASR::Var_t>(e)->m_v;
        case ASR::exprType::StructInstanceMember:
            return get_root_var(
                ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_v);
        case ASR::exprType::ArrayItem:
            return get_root_var(
                ASR::down_cast<ASR::ArrayItem_t>(e)->m_v);
        case ASR::exprType::ArraySection:
            return get_root_var(
                ASR::down_cast<ASR::ArraySection_t>(e)->m_v);
        default:
            return nullptr;
    }
}

// Whether `var` is an associate name of an ASSOCIATE construct
bool is_associate_name(const ASR::Variable_t* var) {
    ASR::asr_t* owner = var->m_parent_symtab->asr_owner;
    return owner && ASR::is_a<ASR::symbol_t>(*owner) &&
        ASR::is_a<ASR::AssociateBlock_t>(*ASR::down_cast<ASR::symbol_t>(owner));
}

// The selector of the associate name `sym` of an ASSOCIATE construct, e.g.
// `a(2:6)` for `b` in `associate (b => a(2:6))`, otherwise nullptr.
// `sym` may also be a pointer that this pass created in the scope of an
// ASSOCIATE construct for a section, which it associates once, right before
// the statement that reads the section.
ASR::expr_t* get_selector(ASR::symbol_t* sym) {
    class SelectorFinder: public ASR::BaseWalkVisitor<SelectorFinder> {
        ASR::symbol_t* name;
        public:
        ASR::expr_t* selector = nullptr;
        SelectorFinder(ASR::symbol_t* name_): name(name_) {}
        void visit_Associate(const ASR::Associate_t& x) {
            if( selector == nullptr && ASR::is_a<ASR::Var_t>(*x.m_target) &&
                ASR::down_cast<ASR::Var_t>(x.m_target)->m_v == name ) {
                // A whole-array selector that is not a descriptor array is
                // bound through an ArrayPhysicalCast.
                selector = ASRUtils::get_past_array_physical_cast(x.m_value);
            }
        }
        void visit_expr(const ASR::expr_t& /*x*/) {}
        void visit_ttype(const ASR::ttype_t& /*x*/) {}
    };
    sym = ASRUtils::symbol_get_past_external(sym);
    if (!ASR::is_a<ASR::Variable_t>(*sym) ||
            !is_associate_name(ASR::down_cast<ASR::Variable_t>(sym))) {
        return nullptr;
    }
    ASR::AssociateBlock_t* block = ASR::down_cast<ASR::AssociateBlock_t>(
        ASR::down_cast<ASR::symbol_t>(ASR::down_cast<ASR::Variable_t>(
            sym)->m_parent_symtab->asr_owner));
    SelectorFinder finder(sym);
    for (size_t i = 0; i < block->n_body && finder.selector == nullptr; i++) {
        finder.visit_stmt(*block->m_body[i]);
    }
    return finder.selector;
}

// The symbol whose storage `sym` names: for an associate name of an
// ASSOCIATE construct, that of its selector, e.g. `a` for `b` in
// `associate (b => a(2:6))`, otherwise `sym` itself.
ASR::symbol_t* get_associated_symbol(ASR::symbol_t* sym) {
    while (sym && ASR::is_a<ASR::Variable_t>(*sym)) {
        ASR::expr_t* selector = get_selector(sym);
        ASR::symbol_t* selector_sym = selector ? extract_symbol(selector) : nullptr;
        if (selector_sym == nullptr || selector_sym == sym) {
            break;
        }
        sym = selector_sym;
    }
    return sym;
}

// The variable that the storage named by `sym` is a part of: for an associate
// name, that of its selector, e.g. `o` for `b` in `associate (b => o%c(2:6))`,
// otherwise `sym` itself
ASR::symbol_t* get_storage_root(ASR::symbol_t* sym) {
    ASR::expr_t* selector = get_selector(sym);
    while( selector != nullptr ) {
        ASR::symbol_t* root = get_root_var(selector);
        if( root == nullptr ) {
            break;
        }
        sym = ASRUtils::symbol_get_past_external(root);
        selector = get_selector(sym);
    }
    return sym;
}

// The components on the way from the root variable of the designator `x` to
// `x`, e.g. `in` and `c` for `o%in(2)%c(1:3)`. The components of an associate
// name start with those of its selector.
std::vector<ASR::symbol_t*> get_component_path(ASR::expr_t* x) {
    std::vector<ASR::symbol_t*> path;
    while( x ) {
        x = ASRUtils::get_past_array_physical_cast(x);
        if( ASR::is_a<ASR::StructInstanceMember_t>(*x) ) {
            ASR::StructInstanceMember_t* member =
                ASR::down_cast<ASR::StructInstanceMember_t>(x);
            path.push_back(ASRUtils::symbol_get_past_external(member->m_m));
            x = member->m_v;
        } else if( ASR::is_a<ASR::ArrayItem_t>(*x) ) {
            x = ASR::down_cast<ASR::ArrayItem_t>(x)->m_v;
        } else if( ASR::is_a<ASR::ArraySection_t>(*x) ) {
            x = ASR::down_cast<ASR::ArraySection_t>(x)->m_v;
        } else if( ASR::is_a<ASR::Var_t>(*x) ) {
            x = get_selector(ASR::down_cast<ASR::Var_t>(x)->m_v);
        } else {
            break;
        }
    }
    std::reverse(path.begin(), path.end());
    return path;
}

// Whether two designators of parts of one variable, with the component paths
// `a` and `b`, are parts of two different components of the same structure
bool are_distinct_components(const std::vector<ASR::symbol_t*>& a,
        const std::vector<ASR::symbol_t*>& b) {
    for( size_t i = 0; i < std::min(a.size(), b.size()); i++ ) {
        if( a[i] == b[i] ) {
            continue;
        }
        // Components of different types are those of a type and of a type
        // it extends, whose parent component contains the inherited ones
        SymbolTable* scope = ASRUtils::symbol_parent_symtab(a[i]);
        return scope == ASRUtils::symbol_parent_symtab(b[i]) &&
            ASR::is_a<ASR::symbol_t>(*scope->asr_owner) &&
            ASR::is_a<ASR::Struct_t>(
                *ASR::down_cast<ASR::symbol_t>(scope->asr_owner));
    }
    return false;
}

// Whether `x` may read the storage of the assignment target `target`, a part
// of the variable or associate name `name`, through another name that an
// ASSOCIATE construct gives it: the selector of `name`, or another associate
// name of the same variable. The selector needs neither the POINTER nor the
// TARGET attribute (Fortran 2018 11.1.3.3), so it can be an unaliased
// designator. References to `name` itself are not considered.
bool may_read_target_through_other_name(ASR::Variable_t* name,
        ASR::expr_t* target, ASR::expr_t* x) {
    class SelectorReadFinder: public ASR::BaseWalkVisitor<SelectorReadFinder> {
        ASR::symbol_t* name;
        ASR::symbol_t* selector_root;
        std::vector<ASR::symbol_t*> target_path;

        void check(ASR::expr_t* x) {
            ASR::symbol_t* root = get_root_var(x);
            if( root == nullptr ) {
                return;
            }
            root = ASRUtils::symbol_get_past_external(root);
            found = found || (root != name &&
                get_storage_root(root) == selector_root &&
                !are_distinct_components(get_component_path(x), target_path));
        }

        public:

        bool found = false;

        SelectorReadFinder(ASR::symbol_t* name_, ASR::expr_t* target):
            name(name_), selector_root(get_storage_root(name_)),
            target_path(get_component_path(target)) {
            visit_compile_time_value = false;
        }

        void visit_Var(const ASR::Var_t& x) {
            check(const_cast<ASR::expr_t*>(&x.base));
        }

        void visit_StructInstanceMember(const ASR::StructInstanceMember_t& x) {
            check(const_cast<ASR::expr_t*>(&x.base));
            // Only the subscripts on the way to the root are left to visit
            ASR::expr_t* base = x.m_v;
            while( !ASR::is_a<ASR::Var_t>(*base) ) {
                if( ASR::is_a<ASR::StructInstanceMember_t>(*base) ) {
                    base = ASR::down_cast<ASR::StructInstanceMember_t>(base)->m_v;
                } else if( ASR::is_a<ASR::ArrayItem_t>(*base) ) {
                    ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(base);
                    for( size_t i = 0; i < item->n_args; i++ ) {
                        visit_array_index(item->m_args[i]);
                    }
                    base = item->m_v;
                } else {
                    visit_expr(*base);
                    return;
                }
            }
        }

        // Not skipped with compile-time values, which share its field name
        void visit_call_arg(const ASR::call_arg_t& x) {
            if( x.m_value ) {
                visit_expr(*x.m_value);
            }
        }

        void visit_ttype(const ASR::ttype_t& /*x*/) {}
    };
    ASR::symbol_t* selector_root = get_storage_root(&name->base);
    if( ASR::is_a<ASR::Variable_t>(*selector_root) &&
        is_associate_name(ASR::down_cast<ASR::Variable_t>(selector_root)) ) {
        // The selector is not a designator of a variable
        return true;
    }
    SelectorReadFinder finder(&name->base, target);
    finder.visit_expr(*x);
    return finder.found;
}

// The component that `x` (a component, or an element or a section of one)
// is part of, e.g. `a%x` for `a%x(1:n)`, if no pointer can reach it (see
// is_unaliased_designator), otherwise nullptr.
ASR::expr_t* get_unaliased_component(ASR::expr_t* x) {
    x = ASRUtils::get_past_array_physical_cast(x);
    if( ASR::is_a<ASR::ArraySection_t>(*x) ) {
        x = ASR::down_cast<ASR::ArraySection_t>(x)->m_v;
    } else if( ASR::is_a<ASR::ArrayItem_t>(*x) ) {
        x = ASR::down_cast<ASR::ArrayItem_t>(x)->m_v;
    }
    if( !ASR::is_a<ASR::StructInstanceMember_t>(*x) ||
            !is_unaliased_designator(x) ) {
        return nullptr;
    }
    return x;
}

// Collects DummiesSharingActualType. A function with an ENTRY statement
// becomes one procedure that takes the result variables of the function and
// of every entry as dummy arguments, and each of them passes its own result
// variable for all of them, because they are the same variable (F2018
// 15.6.2.6). So these dummy arguments share storage although neither is a
// pointer or a target.
class DummiesSharingActualCollector:
    public ASR::BaseWalkVisitor<DummiesSharingActualCollector> {

    private:

    DummiesSharingActualType& dummies;

    template <typename T>
    void collect(const T& x) {
        ASR::symbol_t* callee = ASRUtils::symbol_get_past_external(x.m_name);
        if( !ASR::is_a<ASR::Function_t>(*callee) ) {
            return;
        }
        ASR::Function_t* function = ASR::down_cast<ASR::Function_t>(callee);
        std::vector<ASR::symbol_t*> roots;
        for( size_t i = 0; i < x.n_args; i++ ) {
            ASR::symbol_t* root = x.m_args[i].m_value ? get_root_var(
                ASRUtils::get_past_array_physical_cast(x.m_args[i].m_value)) : nullptr;
            roots.push_back(root ? ASRUtils::symbol_get_past_external(root) : nullptr);
        }
        // Without a passed object, the actual arguments correspond to the
        // dummy arguments in order; otherwise every dummy argument may be
        // the one that shares the variable.
        bool in_order = x.m_dt == nullptr && x.n_args == function->n_args;
        if( x.m_dt ) {
            ASR::symbol_t* root = get_root_var(
                ASRUtils::get_past_array_physical_cast(x.m_dt));
            roots.push_back(root ? ASRUtils::symbol_get_past_external(root) : nullptr);
        }
        for( size_t i = 0; i < roots.size(); i++ ) {
            for( size_t j = i + 1; j < roots.size(); j++ ) {
                if( roots[i] == nullptr || roots[i] != roots[j] ) {
                    continue;
                }
                for( size_t k = 0; k < function->n_args; k++ ) {
                    if( (!in_order || k == i || k == j) &&
                            ASR::is_a<ASR::Var_t>(*function->m_args[k]) ) {
                        dummies.insert(ASR::down_cast<ASR::Var_t>(
                            function->m_args[k])->m_v);
                    }
                }
            }
        }
    }

    public:

    DummiesSharingActualCollector(DummiesSharingActualType& dummies_):
        dummies(dummies_) {}

    void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
        collect(x);
        ASR::BaseWalkVisitor<DummiesSharingActualCollector>::visit_SubroutineCall(x);
    }

    void visit_FunctionCall(const ASR::FunctionCall_t& x) {
        collect(x);
        ASR::BaseWalkVisitor<DummiesSharingActualCollector>::visit_FunctionCall(x);
    }
};

ASR::symbol_t* get_unaliased_assignment_root(ASR::expr_t* target,
    ASR::symbol_t*& component, bool resolve_associate_names);

// Whether `a` and `b` are parts of the same component of two different
// variables that cannot share storage, e.g. `c%x(1:n)` and `a%x`: each
// component is an unaliased designator (see is_unaliased_designator), or
// is reached through associate names of one, so each variable is neither a
// pointer, nor a target, nor in a common block, nor an EQUIVALENCE alias, and
// neither is a dummy argument that a call associates with the same
// variable as another one (see DummiesSharingActualCollector). Such a dummy
// argument may still be associated with the other variable, but then
// neither may be modified while the other is referenced (Fortran 2018
// 15.5.2.13), so the target of an assignment does not overlap the other
// one.
bool are_components_of_distinct_variables(ASR::expr_t* a, ASR::expr_t* b,
        const DummiesSharingActualType& dummies_sharing_actual) {
    auto get_component_root = [](ASR::expr_t* x) -> ASR::symbol_t* {
        ASR::symbol_t* root = nullptr;
        if( ASR::expr_t* unaliased_component = get_unaliased_component(x) ) {
            root = get_root_var(unaliased_component);
        } else {
            ASR::symbol_t* component = nullptr;
            root = get_unaliased_assignment_root(x, component, true);
            if( root == nullptr || component == nullptr ||
                ASR::down_cast<ASR::Variable_t>(root)->m_target_attr ) {
                return nullptr;
            }
        }
        return root ? ASRUtils::symbol_get_past_external(root) : nullptr;
    };
    ASR::symbol_t* a_root = get_component_root(a);
    ASR::symbol_t* b_root = get_component_root(b);
    if( a_root == nullptr || b_root == nullptr ) {
        return false;
    }
    return a_root != b_root && dummies_sharing_actual.count(a_root) == 0 &&
        dummies_sharing_actual.count(b_root) == 0;
}

bool is_intrinsic_numeric_or_logical(ASR::ttype_t* t) {
    return ASR::is_a<ASR::Integer_t>(*t) ||
        ASR::is_a<ASR::UnsignedInteger_t>(*t) ||
        ASR::is_a<ASR::Real_t>(*t) ||
        ASR::is_a<ASR::Complex_t>(*t) ||
        ASR::is_a<ASR::Logical_t>(*t);
}

// Fortran 2018 10.2.2.3: a non-polymorphic data pointer can only be
// associated with a target of the same type and kind parameters (except
// that a REAL(k) pointer may associate with the %RE/%IM part of a
// COMPLEX(k) target of the same kind).
bool are_pointer_element_types_disjoint(ASR::ttype_t* a, ASR::ttype_t* b) {
    ASR::ttype_t* ea = ASRUtils::extract_type(a);
    ASR::ttype_t* eb = ASRUtils::extract_type(b);
    if( !is_intrinsic_numeric_or_logical(ea) ||
        !is_intrinsic_numeric_or_logical(eb) ) {
        return false;
    }
    int ka = ASRUtils::extract_kind_from_ttype_t(ea);
    int kb = ASRUtils::extract_kind_from_ttype_t(eb);
    if( ea->type == eb->type ) {
        return ka != kb;
    }
    if( ka == kb &&
        ((ASR::is_a<ASR::Real_t>(*ea) && ASR::is_a<ASR::Complex_t>(*eb)) ||
         (ASR::is_a<ASR::Complex_t>(*ea) && ASR::is_a<ASR::Real_t>(*eb))) ) {
        return false;
    }
    return true;
}

// Whether the types of the designators `a` and `b` imply that they are not
// associated with the same storage through a pointer. The views of an
// EQUIVALENCE set are pointers here too, but can have different types.
bool are_pointer_targets_disjoint_by_type(ASR::expr_t* a, ASR::expr_t* b,
        const DummiesSharingActualType& dummies_sharing_actual) {
    auto is_equivalence_object = [&](ASR::expr_t* x) {
        ASR::symbol_t* root = get_root_var(ASRUtils::get_past_array_physical_cast(x));
        return root != nullptr && dummies_sharing_actual.count(
            ASRUtils::symbol_get_past_external(root)) > 0;
    };
    return are_pointer_element_types_disjoint(ASRUtils::expr_type(a),
            ASRUtils::expr_type(b)) &&
        !(is_equivalence_object(a) && is_equivalence_object(b));
}

// Walk a designator `e` to determine whether it is a pointer (or accessed
// through a pointer component/base) and whether it has the TARGET attribute
// (directly or as a subobject of a TARGET object, F2018 8.5.14). ASSOCIATE
// names are resolved to their selector so an associate name bound to a
// non-target, non-pointer entity is not treated as an arbitrary pointer.
void get_pointer_target_flags(ASR::expr_t* e, bool& is_ptr, bool& is_target,
        int depth = 0) {
    if (e == nullptr || depth > 16) {
        return;
    }
    e = ASRUtils::get_past_array_physical_cast(e);
    switch (e->type) {
        case ASR::exprType::Var: {
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(e)->m_v);
            if (!ASR::is_a<ASR::Variable_t>(*sym)) {
                return;
            }
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
            if (is_associate_name(var)) {
                ASR::AssociateBlock_t* block = ASR::down_cast<ASR::AssociateBlock_t>(
                    ASR::down_cast<ASR::symbol_t>(var->m_parent_symtab->asr_owner));
                for (size_t i = 0; i < block->n_body; i++) {
                    if (!ASR::is_a<ASR::Associate_t>(*block->m_body[i])) {
                        continue;
                    }
                    ASR::Associate_t* assoc = ASR::down_cast<ASR::Associate_t>(block->m_body[i]);
                    if (ASR::is_a<ASR::Var_t>(*assoc->m_target) &&
                            ASRUtils::symbol_get_past_external(
                                ASR::down_cast<ASR::Var_t>(assoc->m_target)->m_v) == sym) {
                        get_pointer_target_flags(assoc->m_value, is_ptr, is_target, depth + 1);
                        return;
                    }
                }
            }
            if (ASRUtils::is_pointer(var->m_type)) {
                is_ptr = true;
            }
            if (var->m_target_attr) {
                is_target = true;
            }
            return;
        }
        case ASR::exprType::StructInstanceMember: {
            ASR::StructInstanceMember_t* member =
                ASR::down_cast<ASR::StructInstanceMember_t>(e);
            ASR::symbol_t* mem_sym = ASRUtils::symbol_get_past_external(member->m_m);
            if (ASRUtils::is_pointer(ASRUtils::symbol_type(mem_sym))) {
                is_ptr = true;
            }
            if (ASR::is_a<ASR::Variable_t>(*mem_sym) &&
                    ASR::down_cast<ASR::Variable_t>(mem_sym)->m_target_attr) {
                is_target = true;
            }
            get_pointer_target_flags(member->m_v, is_ptr, is_target, depth + 1);
            return;
        }
        case ASR::exprType::ArraySection: {
            get_pointer_target_flags(
                ASR::down_cast<ASR::ArraySection_t>(e)->m_v, is_ptr, is_target, depth + 1);
            return;
        }
        case ASR::exprType::ArrayItem: {
            get_pointer_target_flags(
                ASR::down_cast<ASR::ArrayItem_t>(e)->m_v, is_ptr, is_target, depth + 1);
            return;
        }
        default: {
            return;
        }
    }
}

// Whether non-polymorphic `struct_type` contains any non-pointer,
// non-allocatable subobject whose element type is not disjoint from `other`
// (Fortran 2018 10.2.2.3). Pointer and allocatable components live in
// separate storage, so a pointer to their target cannot alias the enclosing
// struct's own storage.
bool struct_may_alias_element_type(ASR::Struct_t* struct_type,
        ASR::ttype_t* other, std::vector<ASR::Struct_t*>& seen) {
    while (struct_type) {
        if (std::find(seen.begin(), seen.end(), struct_type) != seen.end()) {
            return false;
        }
        seen.push_back(struct_type);
        for (size_t i = 0; i < struct_type->n_members; i++) {
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
                struct_type->m_symtab->get_symbol(struct_type->m_members[i]));
            if (!ASR::is_a<ASR::Variable_t>(*sym)) {
                continue;
            }
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
            ASR::ttype_t* member_type = var->m_type;
            if (ASRUtils::is_pointer(member_type) ||
                    ASRUtils::is_allocatable(member_type)) {
                continue;
            }
            ASR::ttype_t* elem_type = ASRUtils::extract_type(member_type);
            if (ASRUtils::is_struct(*elem_type)) {
                if (var->m_type_declaration == nullptr) {
                    return true;
                }
                ASR::symbol_t* nested_sym = ASRUtils::symbol_get_past_external(
                    var->m_type_declaration);
                if (!ASR::is_a<ASR::Struct_t>(*nested_sym)) {
                    return true;
                }
                if (struct_may_alias_element_type(
                        ASR::down_cast<ASR::Struct_t>(nested_sym), other, seen)) {
                    return true;
                }
            } else if (!are_pointer_element_types_disjoint(elem_type, other)) {
                return true;
            }
        }
        struct_type = struct_type->m_parent
            ? ASR::down_cast<ASR::Struct_t>(
                ASRUtils::symbol_get_past_external(struct_type->m_parent))
            : nullptr;
    }
    return false;
}

// The storage that the EQUIVALENCE view `var` is initialized to the
// address of, if it is one: a pointer, or, in a module, a scalar of
// non-pointer type
ASR::expr_t* get_equivalenced_storage(const ASR::Variable_t* var) {
    ASR::expr_t* init = var->m_symbolic_value;
    if( init && ASR::is_a<ASR::BitCast_t>(*init) ) {
        init = ASR::down_cast<ASR::BitCast_t>(init)->m_source;
    }
    return init && ASR::is_a<ASR::GetPointer_t>(*init) ?
        ASR::down_cast<ASR::GetPointer_t>(init)->m_arg : nullptr;
}

// Whether `a` and `b` are parts of different objects of one EQUIVALENCE set of
// a module. The views of such a set are not pointers: each is a variable whose
// initial value is the address of the storage (see get_equivalenced_storage).
bool are_views_of_same_module_storage(ASR::expr_t* a, ASR::expr_t* b) {
    auto get_storage = [](ASR::expr_t* x) -> ASR::symbol_t* {
        ASR::symbol_t* root = get_root_var(ASRUtils::get_past_array_physical_cast(x));
        while (root != nullptr) {
            root = ASRUtils::symbol_get_past_external(root);
            ASR::expr_t* storage = ASR::is_a<ASR::Variable_t>(*root) ?
                get_equivalenced_storage(ASR::down_cast<ASR::Variable_t>(root)) : nullptr;
            if (storage == nullptr) {
                break;
            }
            root = get_root_var(storage);
        }
        return root;
    };
    ASR::symbol_t* a_root = get_root_var(ASRUtils::get_past_array_physical_cast(a));
    ASR::symbol_t* b_root = get_root_var(ASRUtils::get_past_array_physical_cast(b));
    return a_root != nullptr && b_root != nullptr &&
        ASRUtils::symbol_get_past_external(a_root) !=
            ASRUtils::symbol_get_past_external(b_root) &&
        get_storage(a) == get_storage(b);
}

// Whether two designators `a` and `b` may designate overlapping storage via a
// Fortran pointer: at least one is a pointer (or accessed through one) and the
// other is a pointer or has the TARGET attribute, and their element types are
// not statically disjoint (Fortran 2018 10.2.2.3).
bool may_alias_via_pointer(ASR::expr_t* a, ASR::expr_t* b,
        const DummiesSharingActualType& dummies_sharing_actual) {
    if (are_views_of_same_module_storage(a, b)) {
        return true;
    }
    bool a_ptr = false, a_target = false;
    bool b_ptr = false, b_target = false;
    get_pointer_target_flags(a, a_ptr, a_target);
    get_pointer_target_flags(b, b_ptr, b_target);
    if (!((a_ptr && (b_ptr || b_target)) || (b_ptr && a_target))) {
        return false;
    }
    ASR::ttype_t* ta = ASRUtils::expr_type(a);
    ASR::ttype_t* tb = ASRUtils::expr_type(b);
    if (are_pointer_targets_disjoint_by_type(a, b, dummies_sharing_actual)) {
        return false;
    }
    ASR::ttype_t* ea = ASRUtils::extract_type(ta);
    ASR::ttype_t* eb = ASRUtils::extract_type(tb);
    if (ASRUtils::is_struct(*ea) && is_intrinsic_numeric_or_logical(eb)) {
        ASR::symbol_t* sym = ASRUtils::get_struct_sym_from_struct_expr(a);
        if (sym != nullptr) {
            sym = ASRUtils::symbol_get_past_external(sym);
            if (ASR::is_a<ASR::Struct_t>(*sym)) {
                std::vector<ASR::Struct_t*> seen;
                return struct_may_alias_element_type(
                    ASR::down_cast<ASR::Struct_t>(sym), eb, seen);
            }
        }
    } else if (ASRUtils::is_struct(*eb) && is_intrinsic_numeric_or_logical(ea)) {
        ASR::symbol_t* sym = ASRUtils::get_struct_sym_from_struct_expr(b);
        if (sym != nullptr) {
            sym = ASRUtils::symbol_get_past_external(sym);
            if (ASR::is_a<ASR::Struct_t>(*sym)) {
                std::vector<ASR::Struct_t*> seen;
                return struct_may_alias_element_type(
                    ASR::down_cast<ASR::Struct_t>(sym), ea, seen);
            }
        }
    }
    return true;
}

bool has_pointer_target_alias(Allocator &al, ASR::expr_t* lhs, ASR::expr_t* rhs,
        const DummiesSharingActualType& dummies_sharing_actual) {
    if (lhs == nullptr || rhs == nullptr) {
        return false;
    }
    Vec<ASR::expr_t*> lhs_vars, rhs_vars;
    lhs_vars.reserve(al, 1); rhs_vars.reserve(al, 1);
    ArrayVarCollector lhs_collector(al, lhs_vars);
    ArrayVarCollector rhs_collector(al, rhs_vars);
    lhs_collector.visit_expr(*lhs);
    rhs_collector.visit_expr(*rhs);
    for (size_t i = 0; i < lhs_vars.size(); i++) {
        for (size_t j = 0; j < rhs_vars.size(); j++) {
            if (may_alias_via_pointer(lhs_vars[i], rhs_vars[j], dummies_sharing_actual)) {
                return true;
            }
        }
    }
    return false;
}

bool is_common_symbol_present_in_lhs_and_rhs(Allocator &al, ASR::expr_t* lhs, ASR::expr_t* rhs,
        const DummiesSharingActualType& dummies_sharing_actual) {
    if (lhs == nullptr) {
        return false;
    }
    Vec<ASR::expr_t*> lhs_vars, rhs_vars;
    lhs_vars.reserve(al, 1); rhs_vars.reserve(al, 1);
    ArrayVarCollector lhs_collector(al, lhs_vars);
    ArrayVarCollector rhs_collector(al, rhs_vars);
    lhs_collector.visit_expr(*lhs);
    rhs_collector.visit_expr(*rhs);
    // A function referenced in `rhs` may access the variable of `lhs` too,
    // e.g. by use association, so the variables are only told apart without
    // one.
    bool distinguish_variables = !contains_function_reference(rhs);

    for( size_t i = 0; i < lhs_vars.size(); i++ ) {
        ASR::symbol_t* lhs_sym = get_associated_symbol(extract_symbol(lhs_vars[i]));
        for( size_t j = 0; j < rhs_vars.size(); j++ ) {
            if( (get_associated_symbol(extract_symbol(rhs_vars[j])) == lhs_sym &&
                    !(distinguish_variables &&
                      are_components_of_distinct_variables(lhs_vars[i], rhs_vars[j],
                          dummies_sharing_actual))) ||
                may_alias_via_pointer(lhs_vars[i], rhs_vars[j], dummies_sharing_actual) ) {
                return true;
            }
        }
    }

    return false;
}

// Whether `rhs` can refer to the storage of `lhs`: it names an array of
// `lhs`, or an array pointer, which includes an array associate name such as
// `q` in `select type (q => u)`.
bool can_rhs_refer_to_lhs(Allocator &al, ASR::expr_t* lhs, ASR::expr_t* rhs,
        const DummiesSharingActualType& dummies_sharing_actual) {
    if (is_common_symbol_present_in_lhs_and_rhs(al, lhs, rhs, dummies_sharing_actual)) {
        return true;
    }
    Vec<ASR::expr_t*> rhs_vars;
    rhs_vars.reserve(al, 1);
    ArrayVarCollector rhs_collector(al, rhs_vars);
    rhs_collector.visit_expr(*rhs);
    for( size_t i = 0; i < rhs_vars.size(); i++ ) {
        ASR::symbol_t* sym = extract_symbol(rhs_vars[i]);
        if( sym && ASRUtils::is_pointer(ASRUtils::symbol_type(sym)) ) {
            return true;
        }
    }
    return false;
}

// The designator that `x`, a substring or a complex part designator
// (`%re`, `%im`) of a designator, is a part of, e.g. `b%s` for `b%s(1:2)`.
// Any other expression is returned as it is.
static ASR::expr_t* get_past_substring_and_complex_part(ASR::expr_t* x) {
    while( true ) {
        switch( x->type ) {
            case ASR::exprType::StringSection:
                x = ASR::down_cast<ASR::StringSection_t>(x)->m_arg;
                break;
            case ASR::exprType::StringItem:
                x = ASR::down_cast<ASR::StringItem_t>(x)->m_arg;
                break;
            case ASR::exprType::StringPhysicalCast:
                x = ASR::down_cast<ASR::StringPhysicalCast_t>(x)->m_arg;
                break;
            case ASR::exprType::ComplexRe:
                x = ASR::down_cast<ASR::ComplexRe_t>(x)->m_arg;
                break;
            case ASR::exprType::ComplexIm:
                x = ASR::down_cast<ASR::ComplexIm_t>(x)->m_arg;
                break;
            default:
                return x;
        }
    }
}

// Whether the second actual argument `value` of a defined assignment may
// share storage with the first one, `target`. Only a variable, or a
// component, element, section, substring or complex part of one, can; the
// result of an operation or of a function reference is a value of its own.
// They do not share storage if both are unaliased designators (see
// is_unaliased_designator) of two different variables, neither of them a
// dummy argument that a call associates with the same variable as another
// one (see DummiesSharingActualCollector).
bool may_defined_assignment_value_share_target(ASR::expr_t* target,
        ASR::expr_t* value, const DummiesSharingActualType& dummies_sharing_actual) {
    if( is_class_to_struct_view_of_variable(value) ) {
        value = ASR::down_cast<ASR::Cast_t>(
            ASRUtils::get_past_array_physical_cast(value))->m_arg;
    }
    value = get_past_substring_and_complex_part(
        ASRUtils::get_past_array_physical_cast(value));
    switch( value->type ) {
        case ASR::exprType::Var:
        case ASR::exprType::StructInstanceMember:
        case ASR::exprType::ArrayItem:
        case ASR::exprType::ArraySection:
            break;
        default:
            return false;
    }
    if( is_class_to_struct_view_of_variable(target) ) {
        target = ASR::down_cast<ASR::Cast_t>(
            ASRUtils::get_past_array_physical_cast(target))->m_arg;
    }
    target = get_past_substring_and_complex_part(
        ASRUtils::get_past_array_physical_cast(target));
    ASR::symbol_t* value_root = get_root_var(value);
    ASR::symbol_t* target_root = get_root_var(target);
    if( value_root == nullptr || target_root == nullptr ||
            !is_unaliased_designator(value) || !is_unaliased_designator(target) ) {
        return true;
    }
    value_root = get_associated_symbol(ASRUtils::symbol_get_past_external(value_root));
    target_root = get_associated_symbol(ASRUtils::symbol_get_past_external(target_root));
    return value_root == target_root ||
        dummies_sharing_actual.count(value_root) > 0 ||
        dummies_sharing_actual.count(target_root) > 0;
}

// Whether `x` or a part of it is a pointer
static bool contains_pointer(ASR::expr_t* x) {
    class PointerFinder: public ASR::BaseWalkVisitor<PointerFinder> {
    public:
        bool found = false;
        PointerFinder() { visit_compile_time_value = false; }
        void visit_ttype(const ASR::ttype_t& /*x*/) {}
        void visit_expr(const ASR::expr_t& x) {
            found = found || ASRUtils::is_pointer(
                ASRUtils::expr_type(const_cast<ASR::expr_t*>(&x)));
            ASR::BaseWalkVisitor<PointerFinder>::visit_expr(x);
        }
    } finder;
    finder.visit_expr(*x);
    return finder.found;
}

// The variable whose storage the designator `x` is a part of, or nullptr if
// another variable or a pointer may refer to that storage, too
static ASR::symbol_t* get_root_of_unaliased_storage(ASR::expr_t* x,
        const DummiesSharingActualType& dummies_sharing_actual) {
    ASR::expr_t* base = ASRUtils::get_designator_base(x);
    if( !ASR::is_a<ASR::Var_t>(*base) || !is_unaliased_designator(base) ||
            contains_pointer(x) ) {
        return nullptr;
    }
    ASR::symbol_t* root = get_associated_symbol(ASRUtils::symbol_get_past_external(
        ASR::down_cast<ASR::Var_t>(base)->m_v));
    return dummies_sharing_actual.count(root) > 0 ? nullptr : root;
}

// Whether an object of the type of `declaration`, a variable or a component,
// holds the address of a target: a C address or a pointer component. A
// polymorphic object can have a dynamic type that does.
static bool may_hold_address(const ASR::Variable_t* declaration,
        std::set<ASR::symbol_t*>& visited) {
    ASR::ttype_t* type = ASRUtils::extract_type(declaration->m_type);
    if( ASR::is_a<ASR::CPtr_t>(*type) || ASRUtils::is_class_type(type) ) {
        return true;
    }
    if( !ASR::is_a<ASR::StructType_t>(*type) ) {
        return false;
    }
    ASR::symbol_t* struct_sym = ASRUtils::symbol_get_past_external(
        declaration->m_type_declaration);
    while( struct_sym != nullptr && ASR::is_a<ASR::Struct_t>(*struct_sym) ) {
        if( !visited.insert(struct_sym).second ) {
            return false;
        }
        ASR::Struct_t* struct_type = ASR::down_cast<ASR::Struct_t>(struct_sym);
        for( size_t i = 0; i < struct_type->n_members; i++ ) {
            ASR::symbol_t* member = ASRUtils::symbol_get_past_external(
                struct_type->m_symtab->get_symbol(struct_type->m_members[i]));
            if( ASR::is_a<ASR::Variable_t>(*member) &&
                    (ASRUtils::is_pointer(ASRUtils::symbol_type(member)) ||
                     may_hold_address(ASR::down_cast<ASR::Variable_t>(member),
                        visited)) ) {
                return true;
            }
        }
        struct_sym = struct_type->m_parent == nullptr ? nullptr :
            ASRUtils::symbol_get_past_external(struct_type->m_parent);
    }
    return false;
}

// Whether the pure procedure `procedure` may define a variable that is not an
// actual argument: a target whose address a VALUE dummy argument holds, or any
// dummy argument that is a C address (F2023 15.7). The dummy argument `skipped`
// is not taken into account.
static bool may_pure_procedure_define_target(const ASR::Function_t& procedure,
        size_t skipped) {
    for( size_t i = 0; i < procedure.n_args; i++ ) {
        if( i == skipped ) {
            continue;
        }
        ASR::Variable_t* dummy = ASRUtils::expr_to_variable_or_null(procedure.m_args[i]);
        std::set<ASR::symbol_t*> visited;
        if( dummy != nullptr && (dummy->m_value_attr ||
                    ASR::is_a<ASR::CPtr_t>(*ASRUtils::extract_type(dummy->m_type))) &&
                may_hold_address(dummy, visited) ) {
            return true;
        }
    }
    return false;
}

// Whether a reference to the pure procedure `procedure` may change the variable
// that is its actual argument `i`, which the dummy argument has a copy of:
// through another argument that it may define and that may share storage with it
// or with a variable in one of its subscripts, or through an address that it gets.
static bool may_pure_procedure_change_value(const ASR::call_arg_t* args,
        size_t n_args, size_t i, const ASR::Function_t& procedure,
        const DummiesSharingActualType& dummies_sharing_actual) {
    ASR::symbol_t* root = get_root_of_unaliased_storage(args[i].m_value,
        dummies_sharing_actual);
    if( root == nullptr && may_pure_procedure_define_target(procedure, i) ) {
        return true;
    }
    for( size_t j = 0; j < n_args; j++ ) {
        ASR::Variable_t* dummy = j < procedure.n_args ?
            ASRUtils::expr_to_variable_or_null(procedure.m_args[j]) : nullptr;
        bool is_defined = dummy == nullptr || (!dummy->m_value_attr &&
            dummy->m_intent != ASR::intentType::In);
        if( j == i || args[j].m_value == nullptr || !is_defined ) {
            continue;
        }
        ASR::symbol_t* other_root = get_root_of_unaliased_storage(args[j].m_value,
            dummies_sharing_actual);
        if( root == nullptr || other_root == nullptr || root == other_root ||
                ASRUtils::expr_references_symbol(args[i].m_value, other_root) ) {
            return true;
        }
    }
    return false;
}

// Whether `procedure` may define the variable `value`, which is not one of its
// actual arguments. A pure procedure defines no other variable. No procedure
// can access a local variable that is not associated with any other variable
// (see is_unaliased_designator), except for the internal procedures of its
// scoping unit and, if it is saved, a recursive call. The same holds for a dummy
// argument: what is associated with it, such as a variable of a module, may only
// be changed through the dummy argument (F2023 15.5.2.14).
bool may_be_defined_by_procedure(ASR::expr_t* value, ASR::symbol_t* procedure) {
    ASR::Function_t* function = ASRUtils::get_function(procedure);
    if( function != nullptr && ASRUtils::get_FunctionType(function)->m_pure ) {
        return false;
    }
    ASR::symbol_t* root = get_root_var(get_past_substring_and_complex_part(
        ASRUtils::get_past_array_physical_cast(value)));
    if( root == nullptr || !ASR::is_a<ASR::Variable_t>(*root) ) {
        return true;
    }
    ASR::Variable_t* variable = ASR::down_cast<ASR::Variable_t>(root);
    ASR::asr_t* owner = variable->m_parent_symtab->asr_owner;
    if( owner == nullptr || !ASR::is_a<ASR::symbol_t>(*owner) ||
            variable->m_intent == ASR::intentType::ReturnVar ||
            !is_unaliased_designator(ASRUtils::get_past_array_physical_cast(value)) ) {
        return true;
    }
    ASR::symbol_t* scope = ASR::down_cast<ASR::symbol_t>(owner);
    bool is_program = ASR::is_a<ASR::Program_t>(*scope);
    if( !is_program && !ASR::is_a<ASR::Function_t>(*scope) &&
            !ASR::is_a<ASR::Block_t>(*scope) ) {
        return true;
    }
    if( variable->m_storage != ASR::storage_typeType::Default &&
            variable->m_storage != ASR::storage_typeType::TemporaryValue &&
            !(is_program && variable->m_storage == ASR::storage_typeType::Save) ) {
        return true;
    }
    for( const auto& item: variable->m_parent_symtab->get_scope() ) {
        if( ASR::is_a<ASR::Function_t>(*item.second) &&
            ASRUtils::get_FunctionType(ASR::down_cast<ASR::Function_t>(
                item.second))->m_deftype == ASR::deftypeType::Implementation ) {
            return true;
        }
    }
    return false;
}

// Whether `x` is an array of integer, real or complex numbers whose element
// type is that of `y`.
bool is_numeric_array_of_element_type(ASR::ttype_t* x, ASR::ttype_t* y) {
    ASR::ttype_t* x_element = ASRUtils::extract_type(x);
    ASR::ttype_t* y_element = ASRUtils::extract_type(y);
    return ASRUtils::is_array(x) &&
        (ASR::is_a<ASR::Integer_t>(*x_element) ||
         ASR::is_a<ASR::Real_t>(*x_element) ||
         ASR::is_a<ASR::Complex_t>(*x_element)) &&
        x_element->type == y_element->type &&
        ASRUtils::extract_kind_from_ttype_t(x_element) ==
            ASRUtils::extract_kind_from_ttype_t(y_element);
}

// Whether another variable may name the storage of `var` by storage
// association: `var` is in a common block (a view of the same block in
// another scoping unit, accessible by host or use association, is a different
// variable), or it is an EQUIVALENCE alias of a module variable, initialized
// to the address of that variable's storage (other EQUIVALENCE aliases are
// pointers). The same test is `is_storage_associated` in PR #16215; whichever
// lands second should merge the two.
bool may_share_storage_by_association(const ASR::Variable_t* var) {
    if( var->m_common_block != nullptr ) {
        return true;
    }
    ASR::expr_t* init = var->m_symbolic_value;
    if( init && ASR::is_a<ASR::BitCast_t>(*init) ) {
        init = ASR::down_cast<ASR::BitCast_t>(init)->m_source;
    }
    return init && ASR::is_a<ASR::GetPointer_t>(*init);
}

// A variable that no pointer can point at and that does not name the
// storage of another variable.
bool is_unaliased_variable(ASR::symbol_t* sym) {
    sym = ASRUtils::symbol_get_past_external(sym);
    if( !ASR::is_a<ASR::Variable_t>(*sym) ) {
        return false;
    }
    ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
    ASR::asr_t* owner = var->m_parent_symtab->asr_owner;
    return !var->m_target_attr && !ASRUtils::is_pointer(var->m_type) &&
        !may_share_storage_by_association(var) &&
        !(owner && ASR::is_a<ASR::symbol_t>(*owner) &&
          ASR::is_a<ASR::AssociateBlock_t>(*ASR::down_cast<ASR::symbol_t>(owner)));
}

// Whether evaluating an expression may read the storage of an assignment
// target `v` or `s%c` (`root` is `v` or `s`, `component` is `c`), under the
// conservative assumption that any pointer, any storage associated variable
// (which includes a subscript such as `k` in `b(k:k+1)`) and any function
// referenced at run time may do so.
class MayReadAssignmentTarget:
    public ASR::BaseWalkVisitor<MayReadAssignmentTarget> {
    public:

    ASR::symbol_t* root;
    ASR::symbol_t* component;
    bool found = false;

    MayReadAssignmentTarget(ASR::symbol_t* root_, ASR::symbol_t* component_):
        root(root_), component(component_) {
        visit_compile_time_value = false;
    }

    void visit_Var(const ASR::Var_t& x) {
        ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(x.m_v);
        if( get_associated_symbol(sym) == root ||
            (ASR::is_a<ASR::Variable_t>(*sym) &&
             (ASRUtils::is_pointer(ASRUtils::symbol_type(sym)) ||
              may_share_storage_by_association(
                  ASR::down_cast<ASR::Variable_t>(sym)))) ) {
            found = true;
        }
    }

    void visit_StructInstanceMember(const ASR::StructInstanceMember_t& x) {
        ASR::symbol_t* member = ASRUtils::symbol_get_past_external(x.m_m);
        if( member == component ||
            ASRUtils::is_pointer(ASRUtils::symbol_type(member)) ) {
            found = true;
            return;
        }
        // Another component of the target's root, e.g. `s%b` for `s%c`.
        if( component != nullptr && ASR::is_a<ASR::Var_t>(*x.m_v) &&
            ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(x.m_v)->m_v) == root ) {
            return;
        }
        visit_expr(*x.m_v);
    }

    void visit_FunctionCall(const ASR::FunctionCall_t& x) {
        if( x.m_value == nullptr ) {
            found = true;
        }
    }

    // Not skipped with compile-time values, which share its field name
    void visit_call_arg(const ASR::call_arg_t& x) {
        if( x.m_value ) {
            visit_expr(*x.m_value);
        }
    }

    void visit_ttype(const ASR::ttype_t& /*x*/) {}
};

// Collects the EQUIVALENCE objects that are not in a common block: the views,
// which are pointers that a CPtrToPointer statement or their initial value
// associates with the storage of another object, and these other objects.
// EQUIVALENCE objects have neither the POINTER nor the TARGET attribute, so
// the storage is given the TARGET attribute here: like the target of any
// other pointer, it can then be accessed through the views.
class EquivalenceCollector: public ASR::BaseWalkVisitor<EquivalenceCollector> {
    DummiesSharingActualType& objects;

    void add(ASR::symbol_t* view, ASR::expr_t* storage) {
        ASR::symbol_t* storage_root = get_root_var(storage);
        if( view == nullptr || storage_root == nullptr ) {
            return;
        }
        storage_root = ASRUtils::symbol_get_past_external(storage_root);
        if( !ASR::is_a<ASR::Variable_t>(*storage_root) ) {
            return;
        }
        ASR::Variable_t* variable = ASR::down_cast<ASR::Variable_t>(storage_root);
        if( objects.count(storage_root) == 0 && (variable->m_target_attr ||
                ASRUtils::is_pointer(variable->m_type)) ) {
            // `call c_f_pointer(c_loc(x), p)` in the source
            return;
        }
        variable->m_target_attr = true;
        objects.insert(storage_root);
        objects.insert(ASRUtils::symbol_get_past_external(view));
    }

    public:

    EquivalenceCollector(DummiesSharingActualType& objects_): objects(objects_) {}

    void visit_CPtrToPointer(const ASR::CPtrToPointer_t& x) {
        if( !ASR::is_a<ASR::PointerToCPtr_t>(*x.m_cptr) ) {
            return;
        }
        ASR::expr_t* pointer = ASR::down_cast<ASR::PointerToCPtr_t>(x.m_cptr)->m_arg;
        if( ASR::is_a<ASR::GetPointer_t>(*pointer) ) {
            add(get_root_var(x.m_ptr), ASR::down_cast<ASR::GetPointer_t>(pointer)->m_arg);
        }
    }

    void visit_Variable(const ASR::Variable_t& x) {
        ASR::expr_t* storage = get_equivalenced_storage(&x);
        if( storage != nullptr ) {
            add(const_cast<ASR::symbol_t*>(&x.base), storage);
        }
    }

    void visit_ttype(const ASR::ttype_t& /*x*/) {}
};

// Whether another variable may share the storage of `var` by storage
// association: `var` is in a common block, as a member or placed there by
// EQUIVALENCE (the view of the same block in another scoping unit,
// accessible by host or use association, is a different variable), it is
// an EQUIVALENCE view of the storage of another variable (see
// get_equivalenced_storage), or a variable of its scoping unit is such a
// view of the storage of `var`. The first two cases are what
// is_storage_associated checks in the fix of #16215.
bool may_be_storage_associated(const ASR::Variable_t* var) {
    if( var->m_common_block != nullptr || get_equivalenced_storage(var) ) {
        return true;
    }
    for( auto& item: var->m_parent_symtab->get_scope() ) {
        if( !ASR::is_a<ASR::Variable_t>(*item.second) ) {
            continue;
        }
        ASR::expr_t* storage = get_equivalenced_storage(
            ASR::down_cast<ASR::Variable_t>(item.second));
        ASR::symbol_t* storage_root = storage ? get_root_var(storage) : nullptr;
        if( storage_root &&
            ASRUtils::symbol_get_past_external(storage_root) == &var->base ) {
            return true;
        }
    }
    return false;
}

// Whether `x` is a scalar variable or a scalar component of one, possibly
// reached through pointers, e.g. `n` or `this%mesh%n`
bool is_scalar_variable_or_component(ASR::expr_t* x) {
    while( !ASRUtils::is_array(ASRUtils::expr_type(x)) ) {
        x = PassUtils::get_past_type_guard(x);
        if( ASR::is_a<ASR::Var_t>(*x) ) {
            return ASR::is_a<ASR::Variable_t>(*ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(x)->m_v));
        }
        if( !ASR::is_a<ASR::StructInstanceMember_t>(*x) ) {
            return false;
        }
        x = ASR::down_cast<ASR::StructInstanceMember_t>(x)->m_v;
    }
    return false;
}

// The variable whose storage the array assignment target `target` (`v`,
// `v(...)`, `s%c`, `s%c(...)`, `s%t(k)%c(...)`) is part of, with
// `component` set to its last component, if any. It is nullptr unless every
// element of the target is reached through that variable without pointer
// indirection or storage association: the variable is neither a pointer,
// nor an associate name, nor storage associated (see
// may_be_storage_associated), no component on the way is a pointer, only
// the last component is an array and every subscript is reevaluable (see
// PassUtils::is_reevaluable_integer_expr), so there are no vector
// subscripts. A non-pointer TARGET variable is allowed here because
// TargetStorageReadFinder rejects any pointer reference (and any TARGET
// dummy aliasing) in the RHS. The assignment then defines no variable or
// component that a subscript references: those are not elements of an
// array of intrinsic type and are reached through no pointer.
// A subscript of the target may also be a scalar integer reached through
// pointers or associate names, e.g. `n` in `associate (n => mesh%n)`, if the
// elements of the target have another type, so that the assignment does not
// define it.
// With `resolve_associate_names`, an associate name stands for its selector,
// whose subscripts were evaluated when the construct was entered.
ASR::symbol_t* get_unaliased_assignment_root(ASR::expr_t* target,
        ASR::symbol_t*& component, bool resolve_associate_names=false) {
    component = nullptr;
    bool in_selector = false;
    auto is_reevaluable = [&in_selector, target](ASR::expr_t* subscript) {
        return in_selector || subscript == nullptr ||
            PassUtils::is_reevaluable_integer_expr(subscript, true) ||
            (is_scalar_variable_or_component(subscript) &&
             are_pointer_element_types_disjoint(ASRUtils::expr_type(target),
                 ASRUtils::expr_type(subscript)));
    };
    ASR::expr_t* e = ASRUtils::get_past_array_physical_cast(target);
    if( ASR::is_a<ASR::ArraySection_t>(*e) ) {
        ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(e);
        for( size_t i = 0; i < section->n_args; i++ ) {
            if( !is_reevaluable(section->m_args[i].m_left) ||
                !is_reevaluable(section->m_args[i].m_right) ||
                !is_reevaluable(section->m_args[i].m_step) ) {
                return nullptr;
            }
        }
        e = ASRUtils::get_past_array_physical_cast(section->m_v);
    } else if( !ASR::is_a<ASR::Var_t>(*e) &&
               !ASR::is_a<ASR::StructInstanceMember_t>(*e) ) {
        return nullptr;
    }
    while( true ) {
        e = PassUtils::get_past_type_guard(e);
        switch( e->type ) {
            case ASR::exprType::Var: {
                ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(e)->m_v);
                if( !ASR::is_a<ASR::Variable_t>(*sym) ) {
                    return nullptr;
                }
                ASR::Variable_t* variable = ASR::down_cast<ASR::Variable_t>(sym);
                if( resolve_associate_names && is_associate_name(variable) ) {
                    e = get_selector(&variable->base);
                    if( e == nullptr ) {
                        return nullptr;
                    }
                    in_selector = true;
                    break;
                }
                if( ASRUtils::is_pointer(variable->m_type) ||
                    is_associate_name(variable) ||
                    may_be_storage_associated(variable) ) {
                    return nullptr;
                }
                return sym;
            }
            case ASR::exprType::ArraySection: {
                if( !in_selector ) {
                    return nullptr;
                }
                e = ASRUtils::get_past_array_physical_cast(
                    ASR::down_cast<ASR::ArraySection_t>(e)->m_v);
                break;
            }
            case ASR::exprType::StructInstanceMember: {
                ASR::StructInstanceMember_t* member =
                    ASR::down_cast<ASR::StructInstanceMember_t>(e);
                ASR::symbol_t* member_sym =
                    ASRUtils::symbol_get_past_external(member->m_m);
                if( ASRUtils::is_pointer(ASRUtils::symbol_type(member_sym)) ) {
                    return nullptr;
                }
                if( component == nullptr ) {
                    component = member_sym;
                }
                e = ASRUtils::get_past_array_physical_cast(member->m_v);
                if( ASRUtils::is_array(ASRUtils::expr_type(e)) ) {
                    return nullptr;
                }
                break;
            }
            case ASR::exprType::ArrayItem: {
                // A scalar element, the base of a component
                ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(e);
                if( ASRUtils::is_array(item->m_type) ) {
                    return nullptr;
                }
                for( size_t i = 0; i < item->n_args; i++ ) {
                    if( item->m_args[i].m_left || item->m_args[i].m_step ||
                        !item->m_args[i].m_right ||
                        !is_reevaluable(item->m_args[i].m_right) ) {
                        return nullptr;
                    }
                }
                e = ASRUtils::get_past_array_physical_cast(item->m_v);
                break;
            }
            default: {
                return nullptr;
            }
        }
    }
}

// The array `a` for its section `a(:)`, `a(:,:)`, ..., otherwise `x` itself
ASR::expr_t* get_past_section_of_all_elements(ASR::expr_t* x) {
    x = ASRUtils::get_past_array_physical_cast(x);
    if( !ASR::is_a<ASR::ArraySection_t>(*x) ) {
        return x;
    }
    ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(x);
    ASR::expr_t* array = ASRUtils::get_past_array_physical_cast(section->m_v);
    auto is_bound = [&](ASR::expr_t* e, size_t dim, ASR::arrayboundType kind) {
        int64_t bound_dim = 0;
        if( e == nullptr || !ASR::is_a<ASR::ArrayBound_t>(*e) ) {
            return false;
        }
        ASR::ArrayBound_t* bound = ASR::down_cast<ASR::ArrayBound_t>(e);
        return bound->m_bound == kind && bound->m_dim != nullptr &&
            ASRUtils::extract_value(ASRUtils::expr_value(bound->m_dim), bound_dim) &&
            bound_dim == static_cast<int64_t>(dim) &&
            PassUtils::same_expression(
                ASRUtils::get_past_array_physical_cast(bound->m_v), array);
    };
    for( size_t i = 0; i < section->n_args; i++ ) {
        ASR::array_index_t& index = section->m_args[i];
        int64_t step = 0;
        if( !is_bound(index.m_left, i + 1, ASR::arrayboundType::LBound) ||
            !is_bound(index.m_right, i + 1, ASR::arrayboundType::UBound) ||
            index.m_step == nullptr ||
            !ASRUtils::extract_value(ASRUtils::expr_value(index.m_step), step) ||
            step != 1 ) {
            return x;
        }
    }
    return array;
}

// Whether `x` designates exactly the elements of the assignment target
// `target`: the same variable or component, or the same section of it with
// the same subscripts.
bool is_same_designator_as_target(ASR::expr_t* x, ASR::expr_t* target) {
    x = get_past_section_of_all_elements(x);
    target = get_past_section_of_all_elements(target);
    if( x->type != target->type ) {
        return false;
    }
    if( ASRUtils::ElementwiseReduction::is_vector_subscripted_designator(target) ) {
        // `b(idx)` in `b(idx) = b(idx) + a`. No two elements of `idx` have
        // the same value (Fortran 2018 9.5.3.3.3), so no element is read
        // after it is defined.
        ASR::ArrayItem_t* x_item = ASR::down_cast<ASR::ArrayItem_t>(x);
        ASR::ArrayItem_t* target_item = ASR::down_cast<ASR::ArrayItem_t>(target);
        if( x_item->n_args != target_item->n_args ||
            !PassUtils::same_expression(
                ASRUtils::get_past_array_physical_cast(x_item->m_v),
                ASRUtils::get_past_array_physical_cast(target_item->m_v)) ) {
            return false;
        }
        for( size_t i = 0; i < x_item->n_args; i++ ) {
            if( x_item->m_args[i].m_left || x_item->m_args[i].m_step ||
                !PassUtils::same_expression(x_item->m_args[i].m_right,
                    target_item->m_args[i].m_right) ) {
                return false;
            }
        }
        return true;
    }
    if( !ASR::is_a<ASR::ArraySection_t>(*x) ) {
        return (ASR::is_a<ASR::Var_t>(*x) ||
                ASR::is_a<ASR::StructInstanceMember_t>(*x)) &&
            PassUtils::same_expression(x, target);
    }
    ASR::ArraySection_t* x_section = ASR::down_cast<ASR::ArraySection_t>(x);
    ASR::ArraySection_t* target_section = ASR::down_cast<ASR::ArraySection_t>(target);
    if( x_section->n_args != target_section->n_args ||
        !PassUtils::same_expression(
            ASRUtils::get_past_array_physical_cast(x_section->m_v),
            ASRUtils::get_past_array_physical_cast(target_section->m_v)) ) {
        return false;
    }
    for( size_t i = 0; i < x_section->n_args; i++ ) {
        ASR::array_index_t& a = x_section->m_args[i];
        ASR::array_index_t& b = target_section->m_args[i];
        if( !PassUtils::same_expression(a.m_left, b.m_left) ||
            !PassUtils::same_expression(a.m_right, b.m_right) ||
            !PassUtils::same_expression(a.m_step, b.m_step) ) {
            return false;
        }
    }
    return true;
}

// Finds a reference in the value of a character assignment that reads the
// target other than in place. The target itself as an operand, as in
// `s = s // "x"`, is read in place: only the element that is defined next is
// read. An element of it, as in `s = s(1)(3:3) // s`, or the whole target as
// an argument of a function is not. If the length of the target changes
// before the value is evaluated, no reference is in place.
class CharacterTargetReadFinder: public ASR::BaseWalkVisitor<CharacterTargetReadFinder> {
    private:

    ASR::expr_t* target;
    ASR::symbol_t* root;
    ASR::symbol_t* component;
    bool in_place_allowed;

    static ASR::symbol_t* get_component(ASR::expr_t* e) {
        while( true ) {
            e = ASRUtils::get_past_array_physical_cast(e);
            if( ASR::is_a<ASR::ArraySection_t>(*e) ) {
                e = ASR::down_cast<ASR::ArraySection_t>(e)->m_v;
            } else if( ASR::is_a<ASR::ArrayItem_t>(*e) ) {
                e = ASR::down_cast<ASR::ArrayItem_t>(e)->m_v;
            } else if( ASR::is_a<ASR::StructInstanceMember_t>(*e) ) {
                return ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_m);
            } else {
                return nullptr;
            }
        }
    }

    bool is_read_in_place(const ASR::expr_t& e) {
        return in_place_allowed &&
            is_same_designator_as_target(const_cast<ASR::expr_t*>(&e), target);
    }

    void visit_subscripts(ASR::array_index_t* args, size_t n_args) {
        for( size_t i = 0; i < n_args; i++ ) {
            for( ASR::expr_t* e: {args[i].m_left, args[i].m_right, args[i].m_step} ) {
                if( e != nullptr ) {
                    visit_expr(*e);
                }
            }
        }
    }

    // Visits the parts of an expression that is not evaluated element by
    // element with the target, such as `s` in `s(1)`
    template <typename Visit>
    void visit_not_in_place(Visit visit) {
        bool in_place_allowed_copy = in_place_allowed;
        in_place_allowed = false;
        visit();
        in_place_allowed = in_place_allowed_copy;
    }

    using Base = ASR::BaseWalkVisitor<CharacterTargetReadFinder>;

    public:

    bool found = false;

    CharacterTargetReadFinder(ASR::expr_t* target_, ASR::symbol_t* root_,
        bool in_place_allowed_): target(target_),
        root(ASRUtils::symbol_get_past_external(root_)),
        component(get_component(target_)), in_place_allowed(in_place_allowed_) {}

    void visit_ttype(const ASR::ttype_t& /*x*/) {}

    void visit_Var(const ASR::Var_t& x) {
        if( ASRUtils::symbol_get_past_external(x.m_v) == root &&
                !is_read_in_place(x.base) ) {
            found = true;
        }
    }

    void visit_ArrayItem(const ASR::ArrayItem_t& x) {
        visit_not_in_place([&]() { Base::visit_ArrayItem(x); });
    }

    void visit_ArraySection(const ASR::ArraySection_t& x) {
        if( !is_read_in_place(x.base) ) {
            visit_not_in_place([&]() { Base::visit_ArraySection(x); });
        }
    }

    void visit_StructInstanceMember(const ASR::StructInstanceMember_t& x) {
        if( is_read_in_place(x.base) ) {
            return;
        }
        if( component == nullptr ||
            ASRUtils::symbol_get_past_external(x.m_m) == component ||
            !ASRUtils::is_character(*x.m_type) ) {
            visit_not_in_place([&]() { Base::visit_StructInstanceMember(x); });
            return;
        }
        // Another character component is not part of the target, but the
        // subscripts on the way to it may read the target.
        ASR::expr_t* e = x.m_v;
        while( true ) {
            e = ASRUtils::get_past_array_physical_cast(e);
            if( ASR::is_a<ASR::ArrayItem_t>(*e) ) {
                ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(e);
                visit_subscripts(item->m_args, item->n_args);
                e = item->m_v;
            } else if( ASR::is_a<ASR::ArraySection_t>(*e) ) {
                ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(e);
                visit_subscripts(section->m_args, section->n_args);
                e = section->m_v;
            } else if( ASR::is_a<ASR::StructInstanceMember_t>(*e) ) {
                e = ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_v;
            } else {
                return;
            }
        }
    }

    void visit_FunctionCall(const ASR::FunctionCall_t& x) {
        if( ASRUtils::is_elemental(x.m_name) ) {
            Base::visit_FunctionCall(x);
        } else {
            visit_not_in_place([&]() { Base::visit_FunctionCall(x); });
        }
    }

    void visit_IntrinsicArrayFunction(const ASR::IntrinsicArrayFunction_t& x) {
        visit_not_in_place([&]() { Base::visit_IntrinsicArrayFunction(x); });
    }
};

// Finds a reference that may read the storage of an assignment target
// whose elements are reached only through `root` (see
// get_unaliased_assignment_root): `root` itself or an associate name of it,
// the target component `component` of any variable, or any pointer when
// `root` (or `component`) may be a pointer target. Another component of
// `root` is not part of the target. Function references, which may read
// anything, are rejected before.
class TargetStorageReadFinder: public ASR::BaseWalkVisitor<TargetStorageReadFinder> {
    private:

    ASR::symbol_t* root;
    ASR::symbol_t* component;
    const DummiesSharingActualType* dummies_sharing_actual;
    bool root_is_target = false;
    bool root_is_dummy = false;
    bool root_is_pointer = false;
    bool component_is_pointer = false;
    bool component_is_composite = false;

    static bool is_composite_type(ASR::ttype_t* type) {
        if( type == nullptr ) {
            return false;
        }
        type = ASRUtils::extract_type(type);
        return ASR::is_a<ASR::StructType_t>(*type) ||
            ASR::is_a<ASR::UnionType_t>(*type) ||
            ASR::is_a<ASR::Reference_t>(*type);
    }

    bool is_pointer_variable(ASR::symbol_t* sym) {
        return ASR::is_a<ASR::Variable_t>(*sym) &&
            ASRUtils::is_pointer(ASRUtils::symbol_type(sym));
    }

    // ASSOCIATE names are lowered to pointer variables in an AssociateBlock
    // and can legally alias non-TARGET objects and subobjects (F2018 11.1.3.3),
    // so they are resolved to their selectors, independently of
    // root_may_be_pointer_target().
    bool is_associate_variable(ASR::symbol_t* sym) {
        return ASR::is_a<ASR::Variable_t>(*sym) &&
            is_associate_name(ASR::down_cast<ASR::Variable_t>(sym));
    }

    // A reference to an associate name reads its selector
    void visit_associate_name(ASR::symbol_t* sym) {
        ASR::expr_t* selector = get_selector(sym);
        if( selector == nullptr ) {
            found = true;
            return;
        }
        visit_expr(*selector);
    }

    // By Fortran 2018 8.5.17, 10.2.2.3, and 15.5.2.13(3)(b), a pointer
    // variable or pointer component can alias the target storage only if
    // the target object has the TARGET or POINTER attribute (or is reached
    // through a POINTER component).
    bool root_may_be_pointer_target() const {
        return root == nullptr || root_is_target || root_is_pointer ||
            component_is_pointer;
    }

    // Two distinct non-pointer TARGET variables can alias only through
    // argument association (Fortran 2018 15.5.2.13(3)(b)), which requires
    // at least one of them to be a dummy argument.
    bool may_alias_target_variable(ASR::symbol_t* sym) {
        if( !root_is_target || !ASR::is_a<ASR::Variable_t>(*sym) ) {
            return false;
        }
        ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
        if( !var->m_target_attr ) {
            return false;
        }
        return root_is_dummy || var->m_intent != ASR::intentType::Local;
    }

    // Such as the result variables of a function and of its ENTRY
    bool may_share_actual_with_root(ASR::symbol_t* sym) const {
        return dummies_sharing_actual != nullptr &&
            dummies_sharing_actual->count(root) > 0 &&
            dummies_sharing_actual->count(sym) > 0;
    }

    public:

    bool found = false;

    TargetStorageReadFinder(ASR::symbol_t* root_, ASR::symbol_t* component_,
            const DummiesSharingActualType* dummies_sharing_actual_ = nullptr):
        root(root_), component(component_),
        dummies_sharing_actual(dummies_sharing_actual_) {
        visit_compile_time_value = false;
        if( root != nullptr && ASR::is_a<ASR::Variable_t>(*root) ) {
            ASR::Variable_t* root_var = ASR::down_cast<ASR::Variable_t>(root);
            root_is_target = root_var->m_target_attr;
            root_is_dummy = root_var->m_intent != ASR::intentType::Local;
            root_is_pointer = ASRUtils::is_pointer(root_var->m_type);
        }
        if( component != nullptr ) {
            component_is_pointer = is_pointer_variable(component);
            component_is_composite = is_composite_type(
                ASRUtils::symbol_type(component));
        }
    }

    void visit_Var(const ASR::Var_t& x) {
        ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(x.m_v);
        if( sym != root && is_associate_variable(sym) ) {
            visit_associate_name(sym);
            return;
        }
        if( sym == root ||
            (root_may_be_pointer_target() && is_pointer_variable(sym)) ||
            may_alias_target_variable(sym) || may_share_actual_with_root(sym) ) {
            found = true;
        }
    }

    void visit_StructInstanceMember(const ASR::StructInstanceMember_t& x) {
        ASR::symbol_t* member = ASRUtils::symbol_get_past_external(x.m_m);
        if( (component != nullptr && member == component) ||
            (root_may_be_pointer_target() && is_pointer_variable(member)) ) {
            found = true;
            return;
        }
        // If the target is a whole object (`component == nullptr`) or a
        // composite component, or if `member` is a composite subobject that
        // may contain `component` (e.g. `o%in` for `o%in%a`), reading `x`
        // may read the target through its base.
        if( component == nullptr || component_is_composite ||
            is_composite_type(ASRUtils::symbol_type(member)) ) {
            visit_expr(*x.m_v);
            return;
        }
        // `member` is a non-composite component distinct from non-composite
        // `component`. Only a base reached through an associate name or
        // pointer, a pointer component along the base chain, or a subscript
        // reading the target can alias it.
        ASR::expr_t* base = ASRUtils::get_past_array_physical_cast(x.m_v);
        while( true ) {
            if( ASR::is_a<ASR::Var_t>(*base) ) {
                ASR::symbol_t* base_sym = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(base)->m_v);
                if( is_associate_variable(base_sym) ||
                    (root_may_be_pointer_target() && is_pointer_variable(base_sym)) ) {
                    found = true;
                }
                return;
            }
            if( ASR::is_a<ASR::StructInstanceMember_t>(*base) ) {
                ASR::StructInstanceMember_t* m =
                    ASR::down_cast<ASR::StructInstanceMember_t>(base);
                ASR::symbol_t* m_sym = ASRUtils::symbol_get_past_external(m->m_m);
                if( m_sym == component ||
                    (root_may_be_pointer_target() && is_pointer_variable(m_sym)) ) {
                    found = true;
                    return;
                }
                base = ASRUtils::get_past_array_physical_cast(m->m_v);
                continue;
            }
            if( ASR::is_a<ASR::ArrayItem_t>(*base) ) {
                ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(base);
                for( size_t i = 0; i < item->n_args; i++ ) {
                    visit_array_index(item->m_args[i]);
                }
                base = ASRUtils::get_past_array_physical_cast(item->m_v);
                continue;
            }
            if( ASR::is_a<ASR::ArraySection_t>(*base) ) {
                ASR::ArraySection_t* sec = ASR::down_cast<ASR::ArraySection_t>(base);
                for( size_t i = 0; i < sec->n_args; i++ ) {
                    visit_array_index(sec->m_args[i]);
                }
                base = ASRUtils::get_past_array_physical_cast(sec->m_v);
                continue;
            }
            visit_expr(*base);
            return;
        }
    }

    // Not skipped with compile-time values, which share its field name
    void visit_call_arg(const ASR::call_arg_t& x) {
        if( x.m_value ) {
            visit_expr(*x.m_value);
        }
    }

    void visit_ttype(const ASR::ttype_t& /*x*/) {}
};

// Finds an array result of TRANSFER that is not a constant
class ArrayBitCastFinder: public ASR::BaseWalkVisitor<ArrayBitCastFinder> {
public:
    bool found = false;

    void visit_BitCast(const ASR::BitCast_t& x) {
        if( ASRUtils::is_array(x.m_type) && x.m_value == nullptr ) {
            found = true;
        }
        ASR::BaseWalkVisitor<ArrayBitCastFinder>::visit_BitCast(x);
    }

    void visit_ttype(const ASR::ttype_t& /*x*/) {}
};

bool contains_array_bitcast(ASR::expr_t* expr) {
    ArrayBitCastFinder finder;
    finder.visit_expr(*expr);
    return finder.found;
}

// Whether `value` is an array result of TRANSFER whose source or size may read
// the storage of `target`, e.g. in `arr = transfer(arr(1), mold)`. The
// assignment may reallocate `target` before it reads them.
bool is_bitcast_reading_target(ASR::expr_t* value, ASR::expr_t* target) {
    if( !ASR::is_a<ASR::BitCast_t>(*value) ||
        !ASRUtils::is_array(ASRUtils::expr_type(value)) ) {
        return false;
    }
    ASR::symbol_t* component = nullptr;
    ASR::symbol_t* root = get_unaliased_assignment_root(target, component);
    if( root == nullptr ) {
        return true;
    }
    TargetStorageReadFinder finder(root, component);
    ASR::BitCast_t* bit_cast = ASR::down_cast<ASR::BitCast_t>(value);
    finder.visit_expr(*bit_cast->m_source);
    if( bit_cast->m_size ) {
        finder.visit_expr(*bit_cast->m_size);
    }
    return finder.found;
}

// In `z = matmul(x, w) + b`, the matmul result has the shape of the value
// and is read once per element, at the position of that element, so it can be
// computed into `z` itself (`z = matmul(x, w); z = z + b`) instead of into a
// temporary, unless the value may read `z`. Returns the MatMul operand of the
// element-wise operations of `value` that can be computed into `target`, or
// nullptr. `target` is a whole numeric array `v` or `s%c`, where `s` is a
// scalar, neither of them a pointer, target, associate name or storage
// associated variable (COMMON, EQUIVALENCE). The variables among the other
// operands, which have the shape of `value`, are appended to
// `shape_operands`.
ASR::expr_t* find_matmul_computable_into_target(ASR::expr_t* target,
        ASR::expr_t* value, std::vector<ASR::expr_t*>& shape_operands) {
    ASR::ttype_t* target_type = ASRUtils::expr_type(target);
    if( !is_numeric_array_of_element_type(target_type, target_type) ||
        ASRUtils::is_simd_array(target) ) {
        return nullptr;
    }
    ASR::symbol_t* root = nullptr;
    ASR::symbol_t* component = nullptr;
    if( ASR::is_a<ASR::Var_t>(*target) ) {
        root = ASR::down_cast<ASR::Var_t>(target)->m_v;
    } else if( ASR::is_a<ASR::StructInstanceMember_t>(*target) ) {
        ASR::StructInstanceMember_t* member =
            ASR::down_cast<ASR::StructInstanceMember_t>(target);
        component = ASRUtils::symbol_get_past_external(member->m_m);
        if( !ASR::is_a<ASR::Var_t>(*member->m_v) ||
            ASRUtils::is_array(ASRUtils::expr_type(member->m_v)) ||
            ASRUtils::is_pointer(ASRUtils::symbol_type(component)) ) {
            return nullptr;
        }
        root = ASR::down_cast<ASR::Var_t>(member->m_v)->m_v;
    } else {
        return nullptr;
    }
    if( !is_unaliased_variable(root) ) {
        return nullptr;
    }
    root = ASRUtils::symbol_get_past_external(root);
    int rank = ASRUtils::extract_n_dims_from_ttype(target_type);
    ASR::expr_t* matmul = nullptr;
    std::vector<ASR::expr_t*> operands = {value};
    while( !operands.empty() ) {
        ASR::expr_t* operand = operands.back();
        operands.pop_back();
        if( !is_numeric_array_of_element_type(ASRUtils::expr_type(operand),
                target_type) ||
            ASRUtils::extract_n_dims_from_ttype(
                ASRUtils::expr_type(operand)) != rank ||
            ASRUtils::expr_value(operand) != nullptr ) {
            continue;
        }
        switch( operand->type ) {
            case ASR::exprType::IntegerBinOp: {
                ASR::IntegerBinOp_t* binop = ASR::down_cast<ASR::IntegerBinOp_t>(operand);
                operands.push_back(binop->m_right);
                operands.push_back(binop->m_left);
                break;
            }
            case ASR::exprType::RealBinOp: {
                ASR::RealBinOp_t* binop = ASR::down_cast<ASR::RealBinOp_t>(operand);
                operands.push_back(binop->m_right);
                operands.push_back(binop->m_left);
                break;
            }
            case ASR::exprType::ComplexBinOp: {
                ASR::ComplexBinOp_t* binop = ASR::down_cast<ASR::ComplexBinOp_t>(operand);
                operands.push_back(binop->m_right);
                operands.push_back(binop->m_left);
                break;
            }
            case ASR::exprType::IntrinsicArrayFunction: {
                if( matmul == nullptr && operand != value &&
                    ASR::down_cast<ASR::IntrinsicArrayFunction_t>(operand)->m_arr_intrinsic_id ==
                        static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::MatMul) ) {
                    matmul = operand;
                }
                break;
            }
            case ASR::exprType::Var: {
                shape_operands.push_back(operand);
                break;
            }
            case ASR::exprType::StructInstanceMember: {
                ASR::expr_t* base = ASR::down_cast<ASR::StructInstanceMember_t>(operand)->m_v;
                if( ASR::is_a<ASR::Var_t>(*base) &&
                    !ASRUtils::is_array(ASRUtils::expr_type(base)) ) {
                    shape_operands.push_back(operand);
                }
                break;
            }
            default: {
                break;
            }
        }
    }
    if( matmul == nullptr ) {
        return nullptr;
    }
    MayReadAssignmentTarget may_read(root, component);
    may_read.visit_expr(*value);
    return may_read.found ? nullptr : matmul;
}

bool may_read_target_storage(ASR::expr_t* x, ASR::symbol_t* root,
        ASR::symbol_t* component,
        const DummiesSharingActualType* dummies_sharing_actual = nullptr) {
    TargetStorageReadFinder finder(root, component, dummies_sharing_actual);
    finder.visit_expr(*x);
    return finder.found;
}

// Whether a subscript of the section `x` may read the target storage
bool subscripts_may_read_target_storage(ASR::expr_t* x, ASR::symbol_t* root,
        ASR::symbol_t* component) {
    if( !ASR::is_a<ASR::ArraySection_t>(*x) ) {
        return false;
    }
    ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(x);
    for( size_t i = 0; i < section->n_args; i++ ) {
        for( ASR::expr_t* subscript: {section->m_args[i].m_left,
                section->m_args[i].m_right, section->m_args[i].m_step} ) {
            // An array bound reads the descriptor and not the elements
            if( subscript != nullptr && !ASR::is_a<ASR::ArrayBound_t>(*subscript) &&
                may_read_target_storage(subscript, root, component) ) {
                return true;
            }
        }
    }
    return false;
}

// Whether a call of `fn` may read the storage of the assignment target
// whose elements are reached only through `root` (see
// get_unaliased_assignment_root). A dummy argument is checked by the caller
// through its actual; a module variable, an associate name or a pointer that
// the body reads is not, including through the functions and subroutines it
// calls and the BLOCK and ASSOCIATE constructs it contains. A procedure
// whose body is not known, such as one declared by an interface, a dummy
// procedure or a type-bound procedure, may read anything.
bool function_may_read_target(ASR::Function_t* fn, ASR::symbol_t* root,
        ASR::symbol_t* component, std::set<ASR::Function_t*>& visiting);

void collect_type_spec_exprs(ASR::ttype_t* type,
        std::vector<ASR::expr_t*>& exprs) {
    while (type != nullptr) {
        if (ASR::is_a<ASR::Array_t>(*type)) {
            ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(type);
            for (size_t i = 0; i < arr->n_dims; i++) {
                if (arr->m_dims[i].m_start) {
                    exprs.push_back(arr->m_dims[i].m_start);
                }
                if (arr->m_dims[i].m_length) {
                    exprs.push_back(arr->m_dims[i].m_length);
                }
            }
            type = arr->m_type;
        } else if (ASR::is_a<ASR::Allocatable_t>(*type)) {
            type = ASR::down_cast<ASR::Allocatable_t>(type)->m_type;
        } else if (ASR::is_a<ASR::Pointer_t>(*type)) {
            type = ASR::down_cast<ASR::Pointer_t>(type)->m_type;
        } else if (ASR::is_a<ASR::String_t>(*type)) {
            ASR::String_t* str = ASR::down_cast<ASR::String_t>(type);
            if (str->m_len) {
                exprs.push_back(str->m_len);
            }
            return;
        } else {
            return;
        }
    }
}

bool statements_may_read_target(SymbolTable* symtab, ASR::stmt_t** body,
        size_t n_body, ASR::symbol_t* root, ASR::symbol_t* component,
        std::set<ASR::Function_t*>& visiting) {
    std::vector<ASR::expr_t*> spec_exprs;
    if (symtab != nullptr) {
        for (auto& item: symtab->get_scope()) {
            if (!ASR::is_a<ASR::Variable_t>(*item.second)) {
                continue;
            }
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(item.second);
            collect_type_spec_exprs(var->m_type, spec_exprs);
            for (size_t i = 0; i < var->n_codims; i++) {
                if (var->m_codims[i].m_start) {
                    spec_exprs.push_back(var->m_codims[i].m_start);
                }
                if (var->m_codims[i].m_end) {
                    spec_exprs.push_back(var->m_codims[i].m_end);
                }
            }
            if (var->m_value == nullptr && var->m_symbolic_value != nullptr &&
                    var->m_storage == ASR::storage_typeType::Default) {
                spec_exprs.push_back(var->m_symbolic_value);
            }
        }
    }
    for (ASR::expr_t* expr: spec_exprs) {
        TargetStorageReadFinder finder(root, component);
        finder.visit_expr(*expr);
        if (finder.found) {
            return true;
        }
    }
    for (size_t i = 0; i < n_body; i++) {
        TargetStorageReadFinder finder(root, component);
        finder.visit_stmt(*body[i]);
        if (finder.found) {
            return true;
        }
    }
    // The procedures and the bodies of the BLOCK and ASSOCIATE constructs
    // that the statements reach, which the walk above does not enter
    class Reached: public ASR::BaseWalkVisitor<Reached> {
    public:
        std::vector<ASR::symbol_t*> procedures;
        std::vector<ASR::symbol_t*> blocks;
        void visit_ttype(const ASR::ttype_t& /*x*/) {}
        void visit_FunctionCall(const ASR::FunctionCall_t& x) {
            procedures.push_back(x.m_name);
            ASR::BaseWalkVisitor<Reached>::visit_FunctionCall(x);
        }
        void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
            procedures.push_back(x.m_name);
            ASR::BaseWalkVisitor<Reached>::visit_SubroutineCall(x);
        }
        void visit_BlockCall(const ASR::BlockCall_t& x) {
            blocks.push_back(x.m_m);
        }
        void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t& x) {
            blocks.push_back(x.m_m);
        }
    } reached;
    for (ASR::expr_t* expr: spec_exprs) {
        reached.visit_expr(*expr);
    }
    for (size_t i = 0; i < n_body; i++) {
        reached.visit_stmt(*body[i]);
    }
    for (ASR::symbol_t* block: reached.blocks) {
        block = ASRUtils::symbol_get_past_external(block);
        if (ASR::is_a<ASR::Block_t>(*block)) {
            ASR::Block_t* b = ASR::down_cast<ASR::Block_t>(block);
            if (statements_may_read_target(b->m_symtab, b->m_body, b->n_body,
                    root, component, visiting)) {
                return true;
            }
        } else if (ASR::is_a<ASR::AssociateBlock_t>(*block)) {
            ASR::AssociateBlock_t* b = ASR::down_cast<ASR::AssociateBlock_t>(block);
            if (statements_may_read_target(b->m_symtab, b->m_body, b->n_body,
                    root, component, visiting)) {
                return true;
            }
        } else {
            return true;
        }
    }
    for (ASR::symbol_t* procedure: reached.procedures) {
        procedure = ASRUtils::symbol_get_past_external(procedure);
        if (!ASR::is_a<ASR::Function_t>(*procedure) ||
                function_may_read_target(
                    ASR::down_cast<ASR::Function_t>(procedure), root,
                    component, visiting)) {
            return true;
        }
    }
    return false;
}

bool function_may_read_target(ASR::Function_t* fn, ASR::symbol_t* root,
        ASR::symbol_t* component, std::set<ASR::Function_t*>& visiting) {
    if (ASRUtils::get_FunctionType(fn)->m_deftype ==
            ASR::deftypeType::Interface ||
            !visiting.insert(fn).second) {
        return true;
    }
    bool reads = statements_may_read_target(fn->m_symtab, fn->m_body,
        fn->n_body, root, component, visiting);
    visiting.erase(fn);
    return reads;
}

ASR::Variable_t* get_reevaluable_base_root(ASR::expr_t* x);

// Whether `x` designates a whole array component of a scalar structure, such
// as `s%p` or `a(i)%b%p`, that an elementwise operation can read element by
// element: its elements have an intrinsic type, and evaluating the
// designator again for each element is safe. Unlike for
// is_unaliased_designator, a pointer may be involved, so the caller must
// establish that the elements do not change in the meantime.
bool is_reevaluable_array_component(ASR::expr_t* x) {
    return ASR::is_a<ASR::StructInstanceMember_t>(*x) &&
        !ASRUtils::is_array(ASRUtils::expr_type(
            ASR::down_cast<ASR::StructInstanceMember_t>(x)->m_v)) &&
        ASRUtils::ElementwiseReduction::has_elementwise_element_type(x) &&
        get_reevaluable_base_root(x) != nullptr;
}

// See reads_target_only_in_place. The components that do not overlap the
// target, but that a pointer can reach, are collected into
// `disjoint_components`: the assignment cannot change their elements, so
// they can be read in place too.
bool reads_target_in_place_operands_only(Allocator& al, ASR::expr_t* e,
        ASR::expr_t* target, ASR::expr_t* lhs_array_var, ASR::symbol_t* root,
        ASR::symbol_t* component, std::set<ASR::expr_t*>& operands,
        std::set<ASR::expr_t*>& disjoint_components,
        const DummiesSharingActualType& dummies_sharing_actual) {
    ASR::expr_t* d = ASRUtils::get_past_array_physical_cast(e);
    // A scalar broadcast to the shape of the target is a scalar operand
    if( ASR::is_a<ASR::ArrayBroadcast_t>(*d) &&
        !ASRUtils::is_array(ASRUtils::expr_type(
            ASR::down_cast<ASR::ArrayBroadcast_t>(d)->m_array)) ) {
        d = ASR::down_cast<ASR::ArrayBroadcast_t>(d)->m_array;
    }
    if( ASR::is_a<ASR::FunctionCall_t>(*d) ) {
        // A pure elemental call is evaluated per element, so its result
        // defines only the element it is assigned to as long as the callee
        // reads no target storage and every actual reads the target only in
        // place. Any other reference to a function may read anything.
        if( !ASRUtils::ElementwiseReduction::is_elemental_function_reference(d) ) {
            return false;
        }
        ASR::FunctionCall_t* call = ASR::down_cast<ASR::FunctionCall_t>(d);
        ASR::symbol_t* symbol = ASRUtils::symbol_get_past_external(call->m_name);
        std::set<ASR::Function_t*> visiting;
        if( function_may_read_target(ASR::down_cast<ASR::Function_t>(symbol),
                root, component, visiting) ) {
            return false;
        }
        for( size_t i = 0; i < call->n_args; i++ ) {
            ASR::expr_t* actual = call->m_args[i].m_value;
            if( actual != nullptr &&
                    !reads_target_in_place_operands_only(al, actual, target,
                        lhs_array_var, root, component, operands,
                        disjoint_components, dummies_sharing_actual) ) {
                return false;
            }
        }
        return true;
    }
    if( !ASRUtils::is_array(ASRUtils::expr_type(d)) ) {
        // A scalar operand is evaluated for every element, or once before
        // the assignment, and must not read any element of the target.
        return !may_read_target_storage(d, root, component, &dummies_sharing_actual);
    }
    if( is_same_designator_as_target(d, target) ) {
        operands.insert(e);
        operands.insert(d);
        return true;
    }
    // The operands of an intrinsic elementwise operation are read element
    // by element as well. Any other array operand, e.g. another array, a
    // section of the target shifted against it, an elemental function
    // reference or `matmul(m, v)`, must not read the target at all.
    auto operand = [&](ASR::expr_t* x) {
        return reads_target_in_place_operands_only(al, x, target,
            lhs_array_var, root, component, operands, disjoint_components,
            dummies_sharing_actual);
    };
    // An elemental intrinsic function is evaluated per element as well, so
    // each of its operands must read the target only in place, exactly as an
    // intrinsic operation's operands must. A reference to a function is not:
    // a pure function may still read the target through a module variable.
    if( ASRUtils::ElementwiseReduction::is_elementwise_operation_of(
            d, operand, true, false) ) {
        return true;
    }
    if( contains_function_reference(d) ||
        (may_read_target_storage(d, root, component, &dummies_sharing_actual) &&
         !(are_components_of_distinct_variables(d, target,
               dummies_sharing_actual) &&
           !subscripts_may_read_target_storage(d, root, component))) ||
        is_common_symbol_present_in_lhs_and_rhs(al, lhs_array_var, d,
            dummies_sharing_actual) ) {
        return false;
    }
    if( is_reevaluable_array_component(d) ) {
        disjoint_components.insert(e);
        disjoint_components.insert(d);
    }
    return true;
}

// Walks a re-evaluable designator base (`v`, scalar `s%c`, scalar `a(i)`),
// allowing `POINTER` variables and `POINTER` struct components along the path,
// and returns the non-Parameter, non-storage-associated root Variable_t* or
// nullptr.
ASR::Variable_t* get_reevaluable_base_root(ASR::expr_t* x) {
    if( x == nullptr ) {
        return nullptr;
    }
    x = ASRUtils::get_past_array_physical_cast(x);
    switch( x->type ) {
        case ASR::exprType::Var: {
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(x)->m_v);
            if( !ASR::is_a<ASR::Variable_t>(*sym) ) {
                return nullptr;
            }
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
            if( var->m_storage == ASR::storage_typeType::Parameter ||
                may_be_storage_associated(var) ) {
                return nullptr;
            }
            return var;
        }
        case ASR::exprType::StructInstanceMember: {
            ASR::StructInstanceMember_t* member =
                ASR::down_cast<ASR::StructInstanceMember_t>(x);
            if( ASRUtils::is_array(ASRUtils::expr_type(member->m_v)) ) {
                return nullptr;
            }
            return get_reevaluable_base_root(member->m_v);
        }
        case ASR::exprType::ArrayItem: {
            ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(x);
            if( ASRUtils::is_array(item->m_type) ) {
                return nullptr;
            }
            for( size_t i = 0; i < item->n_args; i++ ) {
                ASR::expr_t* index = item->m_args[i].m_right;
                if( item->m_args[i].m_left || item->m_args[i].m_step ||
                    index == nullptr ) {
                    return nullptr;
                }
                if( ASRUtils::is_value_constant(ASRUtils::expr_value(index)) ) {
                    continue;
                }
                ASR::ttype_t* type = ASRUtils::expr_type(index);
                if( !ASRUtils::is_integer(*type) || ASRUtils::is_array(type) ||
                    !is_unaliased_designator(index) ) {
                    return nullptr;
                }
            }
            return get_reevaluable_base_root(item->m_v);
        }
        default: {
            return nullptr;
        }
    }
}

// Whether scalar expression `e` cannot read any storage reachable through a
// pointer (no pointer/target variables, no function calls).
bool is_scalar_free_of_pointer_target(ASR::expr_t* e) {
    if( e == nullptr || ASRUtils::is_array(ASRUtils::expr_type(e)) ) {
        return false;
    }
    if( ASRUtils::is_value_constant(ASRUtils::expr_value(e)) ) {
        return true;
    }
    if( is_unaliased_designator(e) ) {
        return true;
    }
    switch( e->type ) {
        case ASR::exprType::IntegerBinOp: {
            ASR::IntegerBinOp_t* op = ASR::down_cast<ASR::IntegerBinOp_t>(e);
            return is_scalar_free_of_pointer_target(op->m_left) &&
                is_scalar_free_of_pointer_target(op->m_right);
        }
        case ASR::exprType::RealBinOp: {
            ASR::RealBinOp_t* op = ASR::down_cast<ASR::RealBinOp_t>(e);
            return is_scalar_free_of_pointer_target(op->m_left) &&
                is_scalar_free_of_pointer_target(op->m_right);
        }
        case ASR::exprType::ComplexBinOp: {
            ASR::ComplexBinOp_t* op = ASR::down_cast<ASR::ComplexBinOp_t>(e);
            return is_scalar_free_of_pointer_target(op->m_left) &&
                is_scalar_free_of_pointer_target(op->m_right);
        }
        case ASR::exprType::IntegerUnaryMinus: {
            return is_scalar_free_of_pointer_target(
                ASR::down_cast<ASR::IntegerUnaryMinus_t>(e)->m_arg);
        }
        case ASR::exprType::RealUnaryMinus: {
            return is_scalar_free_of_pointer_target(
                ASR::down_cast<ASR::RealUnaryMinus_t>(e)->m_arg);
        }
        case ASR::exprType::ComplexUnaryMinus: {
            return is_scalar_free_of_pointer_target(
                ASR::down_cast<ASR::ComplexUnaryMinus_t>(e)->m_arg);
        }
        case ASR::exprType::Cast: {
            return is_scalar_free_of_pointer_target(
                ASR::down_cast<ASR::Cast_t>(e)->m_arg);
        }
        case ASR::exprType::IntrinsicArrayFunction: {
            ASR::IntrinsicArrayFunction_t* f =
                ASR::down_cast<ASR::IntrinsicArrayFunction_t>(e);
            if (f->n_args == 1 &&
                    (f->m_arr_intrinsic_id == static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Product) ||
                     f->m_arr_intrinsic_id == static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Sum) ||
                     f->m_arr_intrinsic_id == static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::MaxVal) ||
                     f->m_arr_intrinsic_id == static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::MinVal) ||
                     f->m_arr_intrinsic_id == static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Count))) {
                ASR::expr_t* arg = ASRUtils::get_past_array_physical_cast(f->m_args[0]);
                return is_unaliased_designator(arg);
            }
            return false;
        }
        case ASR::exprType::ArrayBound: {
            ASR::ArrayBound_t* bound = ASR::down_cast<ASR::ArrayBound_t>(e);
            return get_reevaluable_base_root(bound->m_v) != nullptr &&
                (bound->m_dim == nullptr ||
                 is_scalar_free_of_pointer_target(bound->m_dim));
        }
        case ASR::exprType::ArraySize: {
            ASR::ArraySize_t* size = ASR::down_cast<ASR::ArraySize_t>(e);
            return get_reevaluable_base_root(size->m_v) != nullptr &&
                (size->m_dim == nullptr ||
                 is_scalar_free_of_pointer_target(size->m_dim));
        }
        default: {
            return false;
        }
    }
}

// Returns the root Variable_t* for a re-evaluable pointer array or pointer
// array component designator (optionally sliced with non-vector subscripts),
// or nullptr otherwise.
ASR::Variable_t* get_reevaluable_pointer_root(ASR::expr_t* x) {
    if( x == nullptr ) {
        return nullptr;
    }
    x = ASRUtils::get_past_array_physical_cast(x);
    if( ASR::is_a<ASR::ArraySection_t>(*x) ) {
        ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(x);
        for( size_t i = 0; i < section->n_args; i++ ) {
            for( ASR::expr_t* s: {section->m_args[i].m_left,
                                  section->m_args[i].m_right,
                                  section->m_args[i].m_step} ) {
                if( s != nullptr ) {
                    ASR::ttype_t* s_type = ASRUtils::expr_type(s);
                    if( ASRUtils::is_array(s_type) ||
                        !ASRUtils::is_integer(*s_type) ||
                        !is_scalar_free_of_pointer_target(s) ) {
                        return nullptr;
                    }
                }
            }
        }
        x = ASRUtils::get_past_array_physical_cast(section->m_v);
    }
    if( ASR::is_a<ASR::Var_t>(*x) ) {
        ASR::Variable_t* var = get_reevaluable_base_root(x);
        if( var == nullptr || (!ASRUtils::is_pointer(var->m_type) && !var->m_target_attr) ) {
            return nullptr;
        }
        return var;
    }
    if( ASR::is_a<ASR::StructInstanceMember_t>(*x) ) {
        ASR::StructInstanceMember_t* member =
            ASR::down_cast<ASR::StructInstanceMember_t>(x);
        if( ASRUtils::is_array(ASRUtils::expr_type(member->m_v)) ) {
            return nullptr;
        }
        return get_reevaluable_base_root(member->m_v);
    }
    return nullptr;
}

bool contains_associate_variable(ASR::expr_t* x) {
    class AssociateVarFinder: public ASR::BaseWalkVisitor<AssociateVarFinder> {
        public:
        bool found = false;
        AssociateVarFinder() {
            visit_compile_time_value = false;
        }
        void visit_Var(const ASR::Var_t& x) {
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(x.m_v);
            if( ASR::is_a<ASR::Variable_t>(*sym) &&
                is_associate_name(ASR::down_cast<ASR::Variable_t>(sym)) ) {
                found = true;
            }
        }
        // Not skipped with compile-time values, which share its field name
        void visit_call_arg(const ASR::call_arg_t& x) {
            if( x.m_value ) {
                visit_expr(*x.m_value);
            }
        }
        void visit_ttype(const ASR::ttype_t& /*x*/) {}
    } finder;
    finder.visit_expr(*x);
    return finder.found;
}

// Whether the associate name `var` may name storage of the assignment target
// of type `target_type` that is part of the variable `root`, which no pointer
// can reach and which is not storage associated. It may not if the elements
// have different intrinsic types, or if its selector is part of another
// variable: when that variable or `root` is a dummy argument associated with
// the storage of the other, the target may not be defined while the other is
// referenced (Fortran 2018 15.5.2.13), except for the dummy arguments of
// `dummies_sharing_actual`.
bool may_associate_name_alias_target(ASR::Variable_t* var, ASR::symbol_t* root,
        ASR::ttype_t* target_type,
        const DummiesSharingActualType& dummies_sharing_actual) {
    if( are_pointer_element_types_disjoint(var->m_type, target_type) ) {
        return false;
    }
    while( is_associate_name(var) ) {
        ASR::symbol_t* selector_root = get_root_var(get_selector(&var->base));
        if( selector_root == nullptr ) {
            return true;
        }
        selector_root = ASRUtils::symbol_get_past_external(selector_root);
        if( !ASR::is_a<ASR::Variable_t>(*selector_root) ||
            selector_root == &var->base ) {
            return true;
        }
        var = ASR::down_cast<ASR::Variable_t>(selector_root);
    }
    return &var->base == root || dummies_sharing_actual.count(root) > 0 ||
        dummies_sharing_actual.count(&var->base) > 0;
}

// Whether `x` references an associate name that may name storage of the
// assignment target (see may_associate_name_alias_target).
bool references_associate_name_of_target(ASR::expr_t* x, ASR::symbol_t* root,
        ASR::ttype_t* target_type,
        const DummiesSharingActualType& dummies_sharing_actual) {
    class AssociateVarFinder: public ASR::BaseWalkVisitor<AssociateVarFinder> {
        ASR::symbol_t* root;
        ASR::ttype_t* target_type;
        const DummiesSharingActualType& dummies_sharing_actual;
        public:
        bool found = false;
        AssociateVarFinder(ASR::symbol_t* root_, ASR::ttype_t* target_type_,
                const DummiesSharingActualType& dummies_sharing_actual_):
            root(root_), target_type(target_type_),
            dummies_sharing_actual(dummies_sharing_actual_) {
            visit_compile_time_value = false;
        }
        void visit_Var(const ASR::Var_t& x) {
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(x.m_v);
            if( ASR::is_a<ASR::Variable_t>(*sym) &&
                is_associate_name(ASR::down_cast<ASR::Variable_t>(sym)) &&
                may_associate_name_alias_target(
                    ASR::down_cast<ASR::Variable_t>(sym), root, target_type,
                    dummies_sharing_actual) ) {
                found = true;
            }
        }
        // Not skipped with compile-time values, which share its field name
        void visit_call_arg(const ASR::call_arg_t& x) {
            if( x.m_value ) {
                visit_expr(*x.m_value);
            }
        }
        void visit_ttype(const ASR::ttype_t& /*x*/) {}
    } finder(root, target_type, dummies_sharing_actual);
    finder.visit_expr(*x);
    return finder.found;
}

// Whether the value of an array assignment whose target is reached only
// through a non-TARGET variable (see
// get_unaliased_assignment_root) may read the target's storage through an
// ASSOCIATE name, which can alias non-TARGET objects and subobjects
// (Fortran 2018 11.1.3.3). Fortran 2018 10.2.1.3 then requires the value
// to be evaluated before any element of the target is defined, so such a
// value is evaluated into a temporary first.
bool value_may_read_target_through_associate_name(ASR::expr_t* target,
        ASR::expr_t* value, const DummiesSharingActualType& dummies_sharing_actual) {
    ASR::expr_t* v = ASRUtils::get_past_array_physical_cast(value);
    if( ASR::is_a<ASR::FunctionCall_t>(*v) ||
        ASR::is_a<ASR::IntrinsicArrayFunction_t>(*v) ) {
        // The result of a call is fresh storage of its own.
        return false;
    }
    ASR::Variable_t* pointer_root = get_reevaluable_pointer_root(target);
    if( pointer_root != nullptr && ASRUtils::is_pointer(pointer_root->m_type) ) {
        return false;
    }
    ASR::symbol_t* component = nullptr;
    ASR::symbol_t* root = get_unaliased_assignment_root(target, component);
    if( root == nullptr || !ASR::is_a<ASR::Variable_t>(*root) ) {
        return false;
    }
    ASR::Variable_t* root_var = ASR::down_cast<ASR::Variable_t>(root);
    if( root_var->m_target_attr ) {
        return false;
    }
    if( !references_associate_name_of_target(value, root,
            ASRUtils::expr_type(target), dummies_sharing_actual) ) {
        return false;
    }
    if( ASRUtils::is_allocatable(root_var->m_type) ||
        ASRUtils::is_allocatable(target) ) {
        return may_read_target_through_other_name(root_var, target, value);
    }
    return true;
}

// See reads_target_only_in_place (pointer array / pointer component targets).
bool reads_pointer_target_in_place_operands_only(ASR::expr_t* e,
        ASR::expr_t* target, ASR::Variable_t* target_root,
        std::set<ASR::expr_t*>& operands,
        const DummiesSharingActualType& dummies_sharing_actual) {
    ASR::expr_t* d = ASRUtils::get_past_array_physical_cast(e);
    if( ASR::is_a<ASR::ArrayBroadcast_t>(*d) &&
        !ASRUtils::is_array(ASRUtils::expr_type(
            ASR::down_cast<ASR::ArrayBroadcast_t>(d)->m_array)) ) {
        d = ASR::down_cast<ASR::ArrayBroadcast_t>(d)->m_array;
    }
    if( !ASRUtils::is_array(ASRUtils::expr_type(d)) ) {
        return is_scalar_free_of_pointer_target(d);
    }
    if( is_same_designator_as_target(d, target) ) {
        operands.insert(e);
        operands.insert(d);
        return true;
    }
    if( is_unaliased_designator(d) ) {
        operands.insert(e);
        operands.insert(d);
        return true;
    }
    if( ASR::is_a<ASR::ArraySection_t>(*d) ) {
        ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(d);
        ASR::expr_t* base = ASRUtils::get_past_array_physical_cast(section->m_v);
        if( is_unaliased_designator(base) ) {
            bool ok = true;
            for( size_t i = 0; i < section->n_args && ok; i++ ) {
                for( ASR::expr_t* s: {section->m_args[i].m_left,
                                      section->m_args[i].m_right,
                                      section->m_args[i].m_step} ) {
                    if( s != nullptr &&
                        (ASRUtils::is_array(ASRUtils::expr_type(s)) ||
                         !is_scalar_free_of_pointer_target(s)) ) {
                        ok = false;
                        break;
                    }
                }
            }
            if( ok ) {
                return true;
            }
        }
    }
    ASR::Variable_t* d_root = get_reevaluable_pointer_root(d);
    // Fortran 2018 10.2.2.3: non-polymorphic pointers of disjoint intrinsic
    // numeric/logical element type or kind cannot alias the same storage.
    if( d_root != nullptr &&
        are_pointer_targets_disjoint_by_type(target, d, dummies_sharing_actual) ) {
        operands.insert(e);
        operands.insert(d);
        return true;
    }
    // Fortran 2018 15.5.2.13(3)(b): an INTENT(IN) dummy argument cannot alias
    // storage defined through a distinct non-local dummy argument unless a
    // call associates both dummies with the same actual.
    if( d_root != nullptr &&
        target_root->m_intent != ASR::intentType::Local &&
        d_root->m_intent == ASR::intentType::In &&
        d_root != target_root &&
        dummies_sharing_actual.count(&target_root->base) == 0 &&
        dummies_sharing_actual.count(&d_root->base) == 0 ) {
        operands.insert(e);
        operands.insert(d);
        return true;
    }
    auto operand = [&](ASR::expr_t* x) {
        return reads_pointer_target_in_place_operands_only(
            x, target, target_root, operands, dummies_sharing_actual);
    };
    return ASRUtils::ElementwiseReduction::is_elementwise_operation_of(
        d, operand, true, false);
}

// Whether every reference to the storage of the array assignment target
// `target` in its value `value` is to the target itself, through intrinsic
// elementwise operations only, as in `a(i,1:m) = a(i,1:m) + x(1:m)*2.0` or
// `a = 2.0*a + 1.0`. Each element of the target is then read only to compute
// that same element, before it is defined, so the value need not be
// evaluated into a temporary first. The references to the target are
// collected into `operands`, together with the components that do not
// overlap it, such as `s%p` in `a = s%p + 1.0` where `a` is not a target.
bool reads_target_only_in_place(Allocator& al, ASR::expr_t* target,
        ASR::expr_t* lhs_array_var, ASR::expr_t* value,
        std::set<ASR::expr_t*>& operands,
        const DummiesSharingActualType& dummies_sharing_actual) {
    ASR::ttype_t* type = ASRUtils::expr_type(target);
    if( !ASRUtils::is_array(type) || ASRUtils::is_simd_array(target) ||
        ASRUtils::is_simd_array(value) || ASRUtils::is_assumed_rank_array(type) ) {
        return false;
    }
    if( !ASRUtils::ElementwiseReduction::has_elementwise_element_type(target) ) {
        return false;
    }
    ASR::expr_t* v = ASRUtils::get_past_array_physical_cast(value);
    if( !ASRUtils::is_array(ASRUtils::expr_type(v)) ||
        is_same_designator_as_target(v, target) ||
        ASR::is_a<ASR::ArrayBroadcast_t>(*v) ) {
        return false;
    }
    ASR::symbol_t* component = nullptr;
    ASR::expr_t* selection = ASRUtils::get_past_array_physical_cast(target);
    if( ASRUtils::ElementwiseReduction::is_vector_subscripted_designator(selection) ) {
        // The value must be read element by element: the result of an array
        // function cannot be stored directly into the selection.
        if( !ASRUtils::ElementwiseReduction::is_designator(v) &&
            !ASRUtils::ElementwiseReduction::is_elementwise_operation_of(v,
                [](ASR::expr_t*) { return true; }, true, false) ) {
            return false;
        }
        // The subscripts are read for each element, so the assignment must
        // not define them.
        ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(selection);
        ASR::symbol_t* root = get_unaliased_assignment_root(item->m_v, component, true);
        if( root == nullptr ) {
            return false;
        }
        for( size_t i = 0; i < item->n_args; i++ ) {
            if( may_read_target_storage(item->m_args[i].m_right, root, component,
                    &dummies_sharing_actual) ) {
                return false;
            }
        }
        std::set<ASR::expr_t*> found_operands, disjoint_components;
        if( !reads_target_in_place_operands_only(al, value, target, lhs_array_var,
                root, component, found_operands, disjoint_components,
                dummies_sharing_actual) ) {
            return false;
        }
        operands.insert(found_operands.begin(), found_operands.end());
        operands.insert(disjoint_components.begin(), disjoint_components.end());
        return true;
    }
    ASR::symbol_t* root = get_unaliased_assignment_root(target, component, true);
    if( root != nullptr ) {
        // A value that does not read the target at all, as in `x(1:n,1:m) =
        // y(1:n,1:m)`, is read in place as well, unless the target may be
        // reallocated to the shape of the value.
        std::set<ASR::expr_t*> found_operands, disjoint_components;
        if( !reads_target_in_place_operands_only(al, value, target, lhs_array_var,
                root, component, found_operands, disjoint_components,
                dummies_sharing_actual) ||
            (found_operands.empty() && ASRUtils::is_allocatable(type)) ) {
            return false;
        }
        operands.insert(found_operands.begin(), found_operands.end());
        operands.insert(disjoint_components.begin(), disjoint_components.end());
        return true;
    }
    ASR::Variable_t* pointer_root = get_reevaluable_pointer_root(target);
    if( pointer_root == nullptr ||
        may_read_target_through_other_name(pointer_root, target, value) ) {
        return false;
    }
    if( is_associate_name(pointer_root) ) {
        // An associate name may alias an object that is neither a pointer
        // nor a target, which the checks of a pointer target do not expect
        bool is_ptr = false, is_target = false;
        get_pointer_target_flags(get_selector(&pointer_root->base),
            is_ptr, is_target);
        if( !is_ptr && !is_target ) {
            return false;
        }
    }
    std::set<ASR::expr_t*> found_operands;
    if( !reads_pointer_target_in_place_operands_only(value, target,
            pointer_root, found_operands, dummies_sharing_actual) ||
        (found_operands.empty() && ASRUtils::is_allocatable(type)) ) {
        return false;
    }
    operands.insert(found_operands.begin(), found_operands.end());
    return true;
}

static ASR::symbol_t* pure_call_actual(ASR::expr_t* expr, SymbolTable* scope) {
    if (!expr) return nullptr;
    expr = ASRUtils::get_past_array_physical_cast(expr);
    if (!ASR::is_a<ASR::Var_t>(*expr) || !is_unaliased_designator(expr)) {
        return nullptr;
    }
    ASR::symbol_t* symbol = ASRUtils::symbol_get_past_external(
        ASR::down_cast<ASR::Var_t>(expr)->m_v);
    auto* variable = ASR::down_cast<ASR::Variable_t>(symbol);
    if (variable->m_is_volatile || variable->m_is_asynchronous || variable->n_codims ||
            ASRUtils::has_scoped_variable_attribute(*variable, scope)) return nullptr;
    return symbol;
}

// Do not hoist calls out of conditional expressions, implied DOs, or WHERE.
static bool collect_pure_array_calls(ASR::expr_t** expr,
        std::vector<ASR::expr_t**>& calls, SymbolTable* scope) {
    switch ((*expr)->type) {
        case ASR::exprType::Var:
        case ASR::exprType::IntegerConstant:
        case ASR::exprType::RealConstant:
        case ASR::exprType::ComplexConstant:
            return true;
        case ASR::exprType::RealBinOp: {
            auto* op = ASR::down_cast<ASR::RealBinOp_t>(*expr);
            return collect_pure_array_calls(&op->m_left, calls, scope) &&
                collect_pure_array_calls(&op->m_right, calls, scope);
        }
        case ASR::exprType::Cast:
            if (ASR::down_cast<ASR::Cast_t>(*expr)->m_dest) return false;
            return collect_pure_array_calls(
                &ASR::down_cast<ASR::Cast_t>(*expr)->m_arg, calls, scope);
        case ASR::exprType::ArrayPhysicalCast:
            return collect_pure_array_calls(
                &ASR::down_cast<ASR::ArrayPhysicalCast_t>(*expr)->m_arg, calls, scope);
        case ASR::exprType::FunctionCall: {
            auto* call = ASR::down_cast<ASR::FunctionCall_t>(*expr);
            ASR::symbol_t* symbol = ASRUtils::symbol_get_past_external(call->m_name);
            if (!(ASR::is_a<ASR::Function_t>(*symbol) ||
                    ASR::is_a<ASR::StructMethodDeclaration_t>(*symbol)) ||
                    !ASRUtils::get_FunctionType(symbol)->m_pure ||
                    !ASRUtils::is_array(call->m_type) ||
                    ASRUtils::is_allocatable_or_pointer(call->m_type) ||
                    !ASRUtils::is_real(*ASRUtils::extract_type(call->m_type)) ||
                    (call->m_dt && !pure_call_actual(call->m_dt, scope))) return false;
            ASR::Function_t* function = ASRUtils::get_function(symbol);
            for (size_t i = 0; i < function->n_args; i++) {
                auto* dummy = ASRUtils::expr_to_variable_or_null(function->m_args[i]);
                if (!dummy || dummy->m_target_attr ||
                        ASRUtils::is_pointer(dummy->m_type) ||
                        dummy->m_is_volatile || dummy->m_is_asynchronous ||
                        dummy->n_codims ||
                        (dummy->m_intent != ASRUtils::intent_in && !dummy->m_value_attr)) {
                    return false;
                }
            }
            for (size_t i = 0; i < call->n_args; i++) {
                if (call->m_args[i].m_value &&
                        !pure_call_actual(call->m_args[i].m_value, scope)) return false;
            }
            calls.push_back(expr);
            return true;
        }
        default:
            return false;
    }
}

static bool same_pure_array_call(ASR::FunctionCall_t* first,
        ASR::FunctionCall_t* second, SymbolTable* scope) {
    if (ASRUtils::symbol_get_past_external(first->m_name) !=
            ASRUtils::symbol_get_past_external(second->m_name) ||
            first->n_args != second->n_args ||
            pure_call_actual(first->m_dt, scope) != pure_call_actual(second->m_dt, scope)) {
        return false;
    }
    for (size_t i = 0; i < first->n_args; i++) {
        if (pure_call_actual(first->m_args[i].m_value, scope) !=
                pure_call_actual(second->m_args[i].m_value, scope)) return false;
    }
    return true;
}

// Whether the assignments of the body of a WHERE construct cannot define an
// element of an array of the type `type`: they are intrinsic ones to arrays
// whose elements have another intrinsic type or kind.
bool where_body_defines_disjoint_types(ASR::stmt_t** body, size_t n_body,
        ASR::ttype_t* type) {
    for( size_t i = 0; i < n_body; i++ ) {
        if( ASR::is_a<ASR::Where_t>(*body[i]) ) {
            ASR::Where_t* where = ASR::down_cast<ASR::Where_t>(body[i]);
            if( !where_body_defines_disjoint_types(where->m_body, where->n_body, type) ||
                !where_body_defines_disjoint_types(where->m_orelse, where->n_orelse, type) ) {
                return false;
            }
            continue;
        }
        if( !ASR::is_a<ASR::Assignment_t>(*body[i]) ) {
            return false;
        }
        ASR::Assignment_t* assignment = ASR::down_cast<ASR::Assignment_t>(body[i]);
        if( assignment->m_overloaded != nullptr || assignment->m_move_allocation ||
            contains_function_reference(assignment->m_value) ||
            !are_pointer_element_types_disjoint(
                ASRUtils::expr_type(assignment->m_target), type) ) {
            return false;
        }
    }
    return true;
}

// Whether no assignment of the WHERE construct `where` defines data of type
// `type`
bool where_defines_disjoint_types(const ASR::Where_t& where, ASR::ttype_t* type) {
    return where_body_defines_disjoint_types(where.m_body, where.n_body, type) &&
        where_body_defines_disjoint_types(where.m_orelse, where.n_orelse, type);
}

// Whether no assignment of the WHERE construct `where` defines a subscript
// of the designator `x`, such as `k(2)` in `z(k(2))%a`. The subscripts are
// constants or designators (see get_reevaluable_base_root).
bool where_preserves_subscripts(const ASR::Where_t& where, ASR::expr_t* x) {
    class SubscriptChecker: public ASR::BaseWalkVisitor<SubscriptChecker> {
        const ASR::Where_t& where;
        public:
        bool preserved = true;
        SubscriptChecker(const ASR::Where_t& where_): where(where_) {}
        void visit_ArrayItem(const ASR::ArrayItem_t& x) {
            for( size_t i = 0; i < x.n_args; i++ ) {
                ASR::expr_t* index = x.m_args[i].m_right;
                if( !ASRUtils::is_value_constant(ASRUtils::expr_value(index)) &&
                    !where_defines_disjoint_types(where, ASRUtils::expr_type(index)) ) {
                    preserved = false;
                }
            }
            ASR::BaseWalkVisitor<SubscriptChecker>::visit_ArrayItem(x);
        }
        void visit_ttype(const ASR::ttype_t& /*x*/) {}
    } checker(where);
    checker.visit_expr(*x);
    return checker.preserved;
}

// Collects the array components among the operands of the elementwise
// operations of the mask `mask` of the WHERE construct `where` that a pointer
// can reach, e.g. `s%p%a`, but that no assignment of the construct defines.
// The loop of the construct reads them in place.
void get_where_mask_operands_read_in_place(ASR::expr_t* mask,
        const ASR::Where_t& where, std::set<ASR::expr_t*>& operands) {
    ASRUtils::ElementwiseReduction::is_elementwise_operation_of(mask,
        [&](ASR::expr_t* operand) {
            ASR::expr_t* d = ASRUtils::get_past_array_physical_cast(operand);
            if( !ASR::is_a<ASR::StructInstanceMember_t>(*d) ) {
                get_where_mask_operands_read_in_place(operand, where, operands);
            } else if( ASRUtils::is_array(ASRUtils::expr_type(d)) &&
                    get_reevaluable_pointer_root(d) != nullptr &&
                    where_defines_disjoint_types(where, ASRUtils::expr_type(d)) &&
                    where_preserves_subscripts(where, d) ) {
                operands.insert(operand);
            }
            return true;
        }, false);
}

// Whether a call references the elemental `procedure` for each element of an array
static bool is_elemental_array_reference(ASR::symbol_t* procedure,
        const ASR::call_arg_t* args, size_t n_args) {
    if( !ASRUtils::is_elemental(procedure) ) {
        return false;
    }
    for( size_t i = 0; i < n_args; i++ ) {
        if( args[i].m_value != nullptr &&
                ASRUtils::is_array(ASRUtils::expr_type(args[i].m_value)) ) {
            return true;
        }
    }
    return false;
}

// Whether `dummy` may be absent if the actual argument is `value` (F2018
// 15.5.2.12)
static bool may_be_absent(ASR::expr_t* value, const ASR::Variable_t* dummy) {
    if( dummy->m_presence != ASR::presenceType::Optional ) {
        return false;
    }
    value = ASRUtils::get_past_array_physical_cast(value);
    ASR::ttype_t* type = ASRUtils::expr_type(value);
    ASR::Variable_t* actual = ASRUtils::expr_to_variable_or_null(value);
    return ASRUtils::is_allocatable(type) || ASRUtils::is_pointer(type) ||
        (actual != nullptr && actual->m_presence == ASR::presenceType::Optional);
}

// Whether the argument `i` of an elemental reference to `procedure` with an array
// argument is a scalar that is present and not a constant, so that it can be
// evaluated before the loop over the elements
static bool can_evaluate_before_elemental_loop(const ASR::call_arg_t* args,
        size_t i, ASR::symbol_t* procedure) {
    ASR::expr_t* value = args[i].m_value;
    ASR::Function_t* function = ASRUtils::get_function(procedure);
    if( value == nullptr || function == nullptr || i >= function->n_args ||
            ASRUtils::is_value_constant(ASRUtils::expr_value(value)) ) {
        return false;
    }
    ASR::Variable_t* dummy = ASRUtils::expr_to_variable_or_null(function->m_args[i]);
    if( dummy == nullptr || may_be_absent(value, dummy) ) {
        return false;
    }
    ASR::ttype_t* type = ASRUtils::type_get_past_allocatable_pointer(
        ASRUtils::expr_type(value));
    return ASR::is_a<ASR::Integer_t>(*type) || ASR::is_a<ASR::Real_t>(*type) ||
        ASR::is_a<ASR::Complex_t>(*type) || ASR::is_a<ASR::Logical_t>(*type) ||
        ASR::is_a<ASR::String_t>(*type) || ASR::is_a<ASR::StructType_t>(*type);
}

// Whether the scalar argument `i` of an elemental reference to `procedure` with
// an array argument is a value that the procedure may change by defining a
// variable, such as `x` in `x(1) + 0`, or `k` for a VALUE dummy argument. It is
// evaluated before the loop over the elements.
static bool is_evaluated_before_elemental_loop(const ASR::call_arg_t* args,
        size_t i, ASR::symbol_t* procedure) {
    ASR::Function_t* function = ASRUtils::get_function(procedure);
    return !args[i].m_by_reference &&
        can_evaluate_before_elemental_loop(args, i, procedure) &&
        !(function->m_return_var != nullptr &&
          ASRUtils::get_FunctionType(function)->m_pure &&
          !may_pure_procedure_define_target(*function, i));
}

// Whether the dummy argument `i` of `procedure` has the VALUE attribute and its
// actual argument is a variable that is copied before the statement: the dummy
// argument is polymorphic, or an array that the procedure does not copy when it
// starts. The LLVM backend copies the arguments of the other VALUE dummy
// arguments there.
static bool is_copied_for_value_dummy(const ASR::call_arg_t* args,
        size_t i, ASR::symbol_t* procedure) {
    ASR::Function_t* function = ASRUtils::get_function(procedure);
    if( args[i].m_value == nullptr || function == nullptr || i >= function->n_args ) {
        return false;
    }
    ASR::Variable_t* dummy = ASRUtils::expr_to_variable_or_null(function->m_args[i]);
    if( dummy == nullptr || !dummy->m_value_attr ) {
        return false;
    }
    // A constant is in memory that the procedure must not write to
    ASR::expr_t* base = ASRUtils::get_designator_base(args[i].m_value);
    if( !ASRUtils::is_variable_designator(base) && !ASR::is_a<ASR::Var_t>(*base) &&
            !ASRUtils::is_value_constant(ASRUtils::expr_value(args[i].m_value)) &&
            !ASRUtils::is_value_constant(ASRUtils::expr_value(base)) ) {
        return false;
    }
    if( !ASRUtils::is_array(dummy->m_type) ) {
        // An elemental procedure gets the elements of an array one by one
        return ASRUtils::is_class_type(dummy->m_type) &&
            !ASRUtils::is_array(ASRUtils::expr_type(args[i].m_value));
    }
    return !ASRUtils::is_value_array_copied_by_procedure(*dummy, *function);
}

// Whether the statements of the pure procedure `procedure` may define its dummy
// argument `dummy`, also through an associate name. A pure procedure references only
// pure functions, which define none of their arguments. Any pointer can refer to a
// target.
static bool may_define_dummy(const ASR::Function_t& procedure,
        ASR::Variable_t* dummy) {
    if( dummy->m_target_attr ) {
        return true;
    }
    class DefinitionCollector: public ASR::BaseWalkVisitor<DefinitionCollector> {
    public:
        std::set<ASR::symbol_t*> defined;
        // Pointers (or associate names) and what they are associated with
        std::vector<std::pair<ASR::symbol_t*, ASR::symbol_t*>> associations;
        bool has_other_statement = false;

        static ASR::symbol_t* get_root(ASR::expr_t* x) {
            ASR::expr_t* base = ASRUtils::get_designator_base(x);
            return base != nullptr && ASR::is_a<ASR::Var_t>(*base) ?
                ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(base)->m_v) : nullptr;
        }

        void visit_expr(const ASR::expr_t& /*x*/) {}

        void visit_body(ASR::stmt_t** body, size_t n_body) {
            for( size_t i = 0; i < n_body; i++ ) {
                visit_stmt(*body[i]);
            }
        }

        void visit_BlockCall(const ASR::BlockCall_t& x) {
            ASR::Block_t* block = ASR::down_cast<ASR::Block_t>(
                ASRUtils::symbol_get_past_external(x.m_m));
            visit_body(block->m_body, block->n_body);
        }

        void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t& x) {
            ASR::AssociateBlock_t* block = ASR::down_cast<ASR::AssociateBlock_t>(
                ASRUtils::symbol_get_past_external(x.m_m));
            visit_body(block->m_body, block->n_body);
        }

        void visit_stmt(const ASR::stmt_t& x) {
            switch( x.type ) {
                case ASR::stmtType::Assignment:
                    defined.insert(get_root(
                        ASR::down_cast<ASR::Assignment_t>(&x)->m_target));
                    break;
                case ASR::stmtType::Associate: {
                    const ASR::Associate_t* a = ASR::down_cast<ASR::Associate_t>(&x);
                    associations.push_back({get_root(a->m_target), get_root(a->m_value)});
                    if( !ASR::is_a<ASR::Var_t>(*a->m_target) ) { // a pointer component
                        defined.insert(get_root(a->m_target));
                    }
                    break;
                }
                case ASR::stmtType::Allocate: {
                    const ASR::Allocate_t* a = ASR::down_cast<ASR::Allocate_t>(&x);
                    for( size_t i = 0; i < a->n_args; i++ ) {
                        defined.insert(get_root(a->m_args[i].m_a));
                    }
                    for( ASR::expr_t* status: {a->m_stat, a->m_errmsg} ) {
                        if( status != nullptr ) {
                            defined.insert(get_root(status));
                        }
                    }
                    break;
                }
                case ASR::stmtType::ImplicitDeallocate: {
                    const ASR::ImplicitDeallocate_t* d =
                        ASR::down_cast<ASR::ImplicitDeallocate_t>(&x);
                    for( size_t i = 0; i < d->n_vars; i++ ) {
                        defined.insert(get_root(d->m_vars[i]));
                    }
                    break;
                }
                case ASR::stmtType::SubroutineCall: {
                    const ASR::SubroutineCall_t* call =
                        ASR::down_cast<ASR::SubroutineCall_t>(&x);
                    ASR::Function_t* callee = ASRUtils::get_function(call->m_name);
                    for( size_t i = 0; i < call->n_args; i++ ) {
                        ASR::Variable_t* d = callee && i < callee->n_args ?
                            ASRUtils::expr_to_variable_or_null(callee->m_args[i]) : nullptr;
                        if( call->m_args[i].m_value != nullptr && (d == nullptr ||
                                (!d->m_value_attr && d->m_intent != ASR::intentType::In)) ) {
                            defined.insert(get_root(call->m_args[i].m_value));
                        }
                    }
                    break;
                }
                case ASR::stmtType::DoLoop:
                    if( ASR::down_cast<ASR::DoLoop_t>(&x)->m_head.m_v != nullptr ) {
                        defined.insert(get_root(
                            ASR::down_cast<ASR::DoLoop_t>(&x)->m_head.m_v));
                    }
                    ASR::BaseWalkVisitor<DefinitionCollector>::visit_stmt(x);
                    break;
                case ASR::stmtType::If:
                case ASR::stmtType::WhileLoop:
                case ASR::stmtType::Select:
                case ASR::stmtType::BlockCall:
                case ASR::stmtType::AssociateBlockCall:
                case ASR::stmtType::Return:
                case ASR::stmtType::Exit:
                case ASR::stmtType::Cycle:
                    ASR::BaseWalkVisitor<DefinitionCollector>::visit_stmt(x);
                    break;
                default:
                    has_other_statement = true;
            }
        }
    } collector;
    collector.visit_body(procedure.m_body, procedure.n_body);
    // A pointer can refer to another pointer, so this follows the longest chain
    for( size_t i = 0; i < collector.associations.size(); i++ ) {
        for( const auto& association: collector.associations ) {
            if( collector.defined.count(association.first) > 0 ) {
                collector.defined.insert(association.second);
            }
        }
    }
    return procedure.n_body == 0 || collector.has_other_statement ||
        collector.defined.count(nullptr) > 0 ||
        collector.defined.count(&dummy->base) > 0;
}

// Gives an elemental procedure a copy of its polymorphic VALUE dummy argument `a`
// if it may define it, because all the calls for the elements of the array
// arguments get the same actual argument (see is_copied_for_value_dummy). Its
// statements and variables move unchanged to a new procedure, which gets the copy:
//
//     elemental function f(a, i) result(r)
//         if (present(a)) allocate(copy, source=a)   ! if `a` is optional
//         call f_body(copy, i, r)
class ElementalValueDummyCopy {

    private:

    Allocator& al;
    // The symbol tables that moved to a new procedure, with the name of the old one
    std::map<const SymbolTable*, std::string> moved_scopes;

    static bool is_polymorphic_value_dummy(const ASR::Variable_t* dummy) {
        return dummy != nullptr && dummy->m_value_attr &&
            ASRUtils::is_class_type(dummy->m_type);
    }

    // Copies `dummy` if it is present, and returns the copy
    ASR::expr_t* create_copy(SymbolTable* symtab, ASR::Variable_t* dummy,
            Vec<ASR::stmt_t*>& body) {
        const Location& loc = dummy->base.base.loc;
        ASRUtils::ASRBuilder b(al, loc);
        ASR::expr_t* actual = ASRUtils::EXPR(ASR::make_Var_t(al, loc, &dummy->base));
        std::string name = PassUtils::temporary_name(symtab,
            std::string(dummy->m_name) + "_copy_");
        ASR::ttype_t* type = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(al, loc,
            ASRUtils::duplicate_type(al, dummy->m_type)));
        ASR::symbol_t* symbol = ASR::down_cast<ASR::symbol_t>(
            ASRUtils::make_Variable_t_util(al, loc, symtab, s2c(al, name),
                dummy->m_dependencies, dummy->n_dependencies, ASR::intentType::Local,
                nullptr, nullptr, ASR::storage_typeType::TemporaryValue, type,
                dummy->m_type_declaration, ASR::abiType::Source,
                ASR::accessType::Public, ASR::presenceType::Required, false,
                dummy->m_target_attr));
        symtab->add_symbol(name, symbol);
        ASR::expr_t* copy = ASRUtils::EXPR(ASR::make_Var_t(al, loc, symbol));
        ASR::stmt_t* allocate = b.Allocate(copy, nullptr, 0, nullptr, actual);
        if( dummy->m_presence == ASR::presenceType::Optional ) {
            Vec<ASR::expr_t*> args; args.reserve(al, 1);
            args.push_back(al, actual);
            allocate = b.If(ASRUtils::EXPR(ASR::make_IntrinsicElementalFunction_t(al,
                loc, static_cast<int64_t>(
                    ASRUtils::IntrinsicElementalFunctions::Present),
                args.p, args.n, 0, logical, nullptr)), {allocate}, {});
        }
        body.push_back(al, allocate);
        return copy;
    }

    // The dummy arguments and the result of `x`, declared in `symtab`
    void declare_arguments(const ASR::Function_t& x, SymbolTable* symtab) {
        ASRUtils::SymbolDuplicator duplicator(al);
        for( auto& item: x.m_symtab->get_scope() ) {
            if( ASR::is_a<ASR::ExternalSymbol_t>(*item.second) ) {
                duplicator.duplicate_symbol(item.second, symtab);
            }
        }
        std::vector<ASR::expr_t*> arguments(x.m_args, x.m_args + x.n_args);
        if( x.m_return_var != nullptr ) {
            arguments.push_back(x.m_return_var);
        }
        std::vector<std::pair<ASR::Variable_t*, ASR::Variable_t*>> variables;
        for( ASR::expr_t* argument: arguments ) {
            ASR::Variable_t* variable = ASRUtils::EXPR2VAR(argument);
            duplicator.duplicate_symbol(&variable->base, symtab);
            ASR::Variable_t* new_variable = ASR::down_cast<ASR::Variable_t>(
                symtab->get_symbol(variable->m_name));
            if( variable->m_type_declaration != nullptr ) {
                new_variable->m_type_declaration = symtab->resolve_symbol(
                    ASRUtils::symbol_name(variable->m_type_declaration));
            }
            variables.push_back({variable, new_variable});
        }
        duplicator.remap_local_references(variables, symtab);
    }

    // Moves the statements and variables of `x` to a new procedure. Its dummy
    // arguments are those of `x`, but the polymorphic VALUE dummy arguments are
    // passed by reference, and the result is the last one.
    ASR::symbol_t* move_body(ASR::Function_t& x) {
        SymbolTable* parent = x.m_symtab->parent;
        Vec<ASR::expr_t*> args; args.reserve(al, x.n_args + 1);
        for( size_t i = 0; i < x.n_args; i++ ) {
            ASR::Variable_t* dummy = ASRUtils::expr_to_variable_or_null(x.m_args[i]);
            if( is_polymorphic_value_dummy(dummy) ) {
                dummy->m_value_attr = false;
                dummy->m_intent = ASR::intentType::InOut;
            }
            args.push_back(al, x.m_args[i]);
        }
        if( x.m_return_var != nullptr ) {
            ASRUtils::EXPR2VAR(x.m_return_var)->m_intent = ASR::intentType::InOut;
            args.push_back(al, x.m_return_var);
        }
        std::string name = PassUtils::temporary_name(parent,
            std::string(x.m_name) + "_body_");
        ASR::symbol_t* procedure = ASR::down_cast<ASR::symbol_t>(
            ASRUtils::make_Function_t_util(al, x.base.base.loc, x.m_symtab,
                s2c(al, name), x.m_dependencies, x.n_dependencies, args.p, args.size(),
                x.m_body, x.n_body, nullptr, ASR::abiType::Source,
                ASR::accessType::Public, ASR::deftypeType::Implementation, nullptr,
                false, ASRUtils::get_FunctionType(x)->m_pure, false, false, false,
                nullptr, 0, false, false, false));
        parent->add_symbol(name, procedure);
        return procedure;
    }

    void copy_dummies(ASR::Function_t& x) {
        ASR::FunctionType_t* type = ASRUtils::get_FunctionType(x);
        if( !type->m_elemental || x.n_body == 0 ||
                ASRUtils::is_device_only_function(x) ) {
            return;
        }
        std::vector<bool> is_copied(x.n_args, false);
        for( size_t i = 0; i < x.n_args; i++ ) {
            ASR::Variable_t* dummy = ASRUtils::expr_to_variable_or_null(x.m_args[i]);
            is_copied[i] = is_polymorphic_value_dummy(dummy) &&
                (!type->m_pure || may_define_dummy(x, dummy));
        }
        if( std::find(is_copied.begin(), is_copied.end(), true) == is_copied.end() ) {
            return;
        }
        const Location& loc = x.base.base.loc;
        SymbolTable* symtab = al.make_new<SymbolTable>(x.m_symtab->parent);
        declare_arguments(x, symtab);
        auto new_variable = [&](ASR::expr_t* variable) {
            return ASRUtils::EXPR(ASR::make_Var_t(al, variable->base.loc,
                symtab->get_symbol(ASRUtils::EXPR2VAR(variable)->m_name)));
        };
        Vec<ASR::expr_t*> args; args.reserve(al, x.n_args);
        Vec<ASR::call_arg_t> call_args; call_args.reserve(al, x.n_args + 1);
        Vec<ASR::stmt_t*> body; body.reserve(al, x.n_args + 1);
        auto add_call_argument = [&](ASR::expr_t* value) {
            ASR::call_arg_t argument;
            argument.loc = value->base.loc;
            argument.m_value = value;
            call_args.push_back(al, argument);
        };
        for( size_t i = 0; i < x.n_args; i++ ) {
            args.push_back(al, new_variable(x.m_args[i]));
            add_call_argument(is_copied[i] ?
                create_copy(symtab, ASRUtils::EXPR2VAR(args[i]), body) : args[i]);
        }
        ASR::expr_t* result = nullptr;
        if( x.m_return_var != nullptr ) {
            result = new_variable(x.m_return_var);
            add_call_argument(result);
        }
        ASR::symbol_t* procedure = move_body(x);
        body.push_back(al, ASRUtils::ASRBuilder(al, loc).SubroutineCall(
            procedure, call_args));
        moved_scopes[x.m_symtab] = x.m_name;
        symtab->asr_owner = &x.base.base;
        x.m_symtab = symtab;
        x.m_args = args.p;
        x.m_return_var = result;
        x.m_body = body.p;
        x.n_body = body.size();
    }

    void visit_scope(SymbolTable* symtab) {
        std::vector<ASR::symbol_t*> symbols;
        for( auto& item: symtab->get_scope() ) {
            symbols.push_back(item.second);
        }
        for( ASR::symbol_t* symbol: symbols ) {
            if( ASR::is_a<ASR::Module_t>(*symbol) ) {
                visit_scope(ASR::down_cast<ASR::Module_t>(symbol)->m_symtab);
            } else if( ASR::is_a<ASR::Program_t>(*symbol) ) {
                visit_scope(ASR::down_cast<ASR::Program_t>(symbol)->m_symtab);
            } else if( ASR::is_a<ASR::Function_t>(*symbol) ) {
                ASR::Function_t* x = ASR::down_cast<ASR::Function_t>(symbol);
                visit_scope(x->m_symtab);
                copy_dummies(*x);
            }
        }
    }

    public:

    ElementalValueDummyCopy(Allocator& al_): al(al_) {}

    void visit_unit(ASR::TranslationUnit_t& unit) {
        visit_scope(unit.m_symtab);
        ASRUtils::update_paths_to_moved_scopes(unit.m_symtab, moved_scopes);
    }

};

// Whether a kernel can pass the variable itself to the VALUE dummy argument `i`
// of `procedure` that the caller copies: nothing changes the variable during the
// call and the procedure does not define its dummy argument, so that nothing can
// tell the difference. A kernel cannot copy a type with allocatable components,
// nor an array whose size the host cannot compute.
static bool is_value_dummy_only_read(const ASR::call_arg_t* args, size_t n_args,
        size_t i, ASR::symbol_t* procedure,
        const DummiesSharingActualType& dummies_sharing_actual) {
    ASR::Function_t* function = ASRUtils::get_function(procedure);
    if( function == nullptr || i >= function->n_args ||
            !ASRUtils::get_FunctionType(function)->m_pure ) {
        return false;
    }
    ASR::Variable_t* dummy = ASRUtils::expr_to_variable_or_null(function->m_args[i]);
    return dummy != nullptr && dummy->m_value_attr &&
        !may_define_dummy(*function, dummy) &&
        !may_pure_procedure_change_value(args, n_args, i, *function,
            dummies_sharing_actual);
}

// Whether `x` is the characters of a variable, seen as another character type:
// `transfer(v, c)` does not store its result in memory of its own
static bool is_character_view_of_variable(ASR::expr_t* x) {
    if( x == nullptr ) {
        return false;
    }
    x = ASRUtils::get_past_array_physical_cast(x);
    if( !ASR::is_a<ASR::BitCast_t>(*x) ||
            ASRUtils::is_value_constant(ASRUtils::expr_value(x)) ||
            ASRUtils::is_array(ASRUtils::expr_type(x)) ||
            !ASRUtils::is_character(*ASRUtils::expr_type(x)) ) {
        return false;
    }
    ASR::expr_t* source = ASR::down_cast<ASR::BitCast_t>(x)->m_source;
    return ASRUtils::is_variable_designator(source) ||
        is_character_view_of_variable(source);
}

// Whether the argument `i` of a call of `procedure` is a variable that is copied
// into a temporary before the statement. The backend copies a scalar of another
// intrinsic type at the call instead, because the call is not always evaluated,
// e.g. the one in `i <= n .and. f((a(i)))`. But an elemental reference becomes a
// loop, and all its iterations use the value that the scalar has before the
// first one.
static bool is_copied_before_statement(const ASR::call_arg_t* args, size_t i,
        ASR::symbol_t* procedure, bool is_elemental_array_call) {
    if( args[i].m_value != nullptr && ASR::is_a<ASR::GetPointer_t>(
            *ASRUtils::get_past_array_physical_cast(args[i].m_value)) ) {
        // The address of an array element, for an array dummy argument of unknown
        // size (sequence association)
        return false;
    }
    if( is_copied_for_value_dummy(args, i, procedure) ) {
        return true;
    }
    ASR::Function_t* function = ASRUtils::get_function(procedure);
    if( is_character_view_of_variable(args[i].m_value) &&
            !(function != nullptr && function->m_return_var != nullptr &&
              ASRUtils::get_FunctionType(function)->m_pure) ) {
        return true;
    }
    if( !ASRUtils::is_variable_passed_by_value(args, i, procedure) ) {
        return false;
    }
    ASR::ttype_t* type = ASRUtils::type_get_past_allocatable_pointer(
        ASRUtils::expr_type(args[i].m_value));
    return is_elemental_array_call || ASRUtils::is_array(type) ||
        ASRUtils::is_character(*type) || ASR::is_a<ASR::StructType_t>(*type);
}

class ArgSimplifier: public ASR::CallReplacerOnExpressionsVisitor<ArgSimplifier>
{

    private:

    Allocator& al;
    Vec<ASR::stmt_t*>* current_body;
    Vec<ASR::stmt_t*>* body_after_curr_stmt;
    Vec<ASR::stmt_t*>* parent_body_for_where;
    ExprsWithTargetType& exprs_with_target;
    ASR::expr_t* lhs_var;
    bool realloc_lhs;
    bool inside_where;
    bool in_non_elemental_call;
    bool in_readonly_reduction = false;
    FunctionCallPreparation& call_preparation;
    // Section operands of reductions that array_op lowers into a loop, read
    // in place (see get_sections_read_in_place)
    std::set<ASR::expr_t*>& sections_read_in_place;
    // Operations in arguments of elemental intrinsic functions, read in place
    std::set<ASR::expr_t*> operations_read_in_place;
    // The MatMul operand of the value of the current assignment that is
    // computed into its target, the target, the operand that replaces the
    // MatMul, whether the target is reallocated, and the operands whose
    // shape the target's is checked against first (with that of the matmul
    // result, see make_matmul_result_shape_check).
    ASR::expr_t* matmul_into_target;
    ASR::expr_t* matmul_target;
    ASR::expr_t* matmul_target_operand;
    bool matmul_target_realloc_lhs;
    std::vector<ASR::expr_t*> matmul_target_shape_check;
    bool bounds_checking;
    bool stack_arrays;
    bool reuse_pure_calls;
    // The references to the target of the current assignment in its value
    // that read it in place (see reads_target_only_in_place)
    std::set<ASR::expr_t*> target_operands_read_in_place;
    const DummiesSharingActualType& dummies_sharing_actual;
    // Whether an argument of the call being visited was replaced by a
    // temporary
    bool replaced_call_arg = false;
    // The temporary pointer associated with an optional dummy array, keyed by
    // the scope of the call and the dummy (see guard_maybe_absent_actuals)
    std::map<std::pair<SymbolTable*, ASR::symbol_t*>, ASR::symbol_t*>
        optional_pointer_temporaries;

    public:

    // The assignments whose value reads the target only in place
    std::set<ASR::stmt_t*> assignments_reading_target_in_place;
    const std::set<ASR::stmt_t*>* disjoint_in_place_assignments = nullptr;
    // The array assignments of WHERE constructs that are evaluated in place
    // (see WhereArrayCallOrderer::is_evaluated_in_place)
    const std::set<ASR::stmt_t*>* where_assignments_in_place = nullptr;
    // Allocatable assignments created by WhereArrayCallOrderer::save()
    const std::set<ASR::stmt_t*>* where_saved_allocatable_assignments = nullptr;

    ArgSimplifier(Allocator& al_, ExprsWithTargetType& exprs_with_target_, bool realloc_lhs_,
            FunctionCallPreparation& call_preparation_,
            std::set<ASR::expr_t*>& sections_read_in_place_,
            bool bounds_checking_,
            const DummiesSharingActualType& dummies_sharing_actual_,
            bool stack_arrays_, bool reuse_pure_calls_) :
        al(al_), current_body(nullptr), body_after_curr_stmt(nullptr),
            parent_body_for_where(nullptr),
            exprs_with_target(exprs_with_target_), lhs_var(nullptr), realloc_lhs(realloc_lhs_),
            inside_where(false), in_non_elemental_call(false), call_preparation(call_preparation_),
            sections_read_in_place(sections_read_in_place_),
            matmul_into_target(nullptr), matmul_target(nullptr),
            matmul_target_operand(nullptr), matmul_target_realloc_lhs(false),
            bounds_checking(bounds_checking_),
            stack_arrays(stack_arrays_),
            reuse_pure_calls(reuse_pure_calls_),
            dummies_sharing_actual(dummies_sharing_actual_) {}

    void reuse_pure_array_calls(ASR::expr_t*& value) {
        std::vector<ASR::expr_t**> calls;
        if (!collect_pure_array_calls(&value, calls, current_scope)) return;
        std::set<size_t> replaced;
        for (size_t i = 0; i < calls.size(); i++) {
            if (replaced.count(i)) continue;
            auto* first = ASR::down_cast<ASR::FunctionCall_t>(*calls[i]);
            std::vector<size_t> duplicates;
            for (size_t j = i + 1; j < calls.size(); j++) {
                if (!replaced.count(j) && same_pure_array_call(first,
                        ASR::down_cast<ASR::FunctionCall_t>(*calls[j]), current_scope)) {
                    duplicates.push_back(j);
                }
            }
            if (duplicates.empty()) continue;
            prepare_function_actuals(al, first, current_body, current_scope,
                exprs_with_target, realloc_lhs, call_preparation,
                dummies_sharing_actual);
            ASR::expr_t* temporary = create_and_allocate_temporary_variable_for_array(
                *calls[i], "_pure_array_call_", al, current_body, current_scope,
                exprs_with_target);
            *calls[i] = temporary;
            for (size_t j: duplicates) {
                *calls[j] = temporary;
                replaced.insert(j);
            }
        }
    }

    // The index of the first actual of `x` that is an optional dummy array
    // which may be absent, bound to an optional pointer dummy; `x.n_args`
    // if there is none.
    size_t find_maybe_absent_target_actual(ASR::SubroutineCall_t* x) {
        ASR::expr_t** orig_args = get_dummy_args(x->m_name);
        if( orig_args == nullptr ) {
            return x->n_args;
        }
        for( size_t i = 0; i < x->n_args; i++ ) {
            ASR::expr_t* value = x->m_args[i].m_value;
            ASR::Variable_t* dummy = ASRUtils::expr_to_variable_or_null(orig_args[i]);
            if( is_target_of_pointer_dummy(value, dummy) &&
                    is_maybe_absent_actual_of_optional_dummy(value, dummy) ) {
                return i;
            }
        }
        return x->n_args;
    }

    // A pointer dummy given a target array becomes associated with it
    // through a temporary pointer (see traverse_call_args), which would make
    // an optional dummy present even when the actual, itself an optional
    // dummy, is absent. ASR has no actual whose presence follows that of
    // another variable: the backend derives the presence of an optional
    // dummy from an optional `Var` actual only. So such a call becomes
    //     if (present(x)) then
    //         tmp => x; call s(tmp)
    //     else
    //         call s()
    //     end if
    // where every actual naming `x` is replaced by `tmp` in the first call
    // and omitted in the second. The other actuals are evaluated by one
    // branch only. Both branches are transformed again when the `If` is
    // visited, which splits them on the next such optional actual, so `n`
    // distinct optional actuals give `2**n` calls.
    void guard_maybe_absent_actuals(ASR::stmt_t** m_body, size_t n_body) {
        for( size_t i = 0; i < n_body; i++ ) {
            if( !ASR::is_a<ASR::SubroutineCall_t>(*m_body[i]) ) {
                continue;
            }
            ASR::SubroutineCall_t* call = ASR::down_cast<ASR::SubroutineCall_t>(m_body[i]);
            size_t arg = find_maybe_absent_target_actual(call);
            if( arg == call->n_args ) {
                continue;
            }
            const Location& loc = call->base.base.loc;
            ASR::expr_t* actual = ASRUtils::get_past_array_physical_cast(
                call->m_args[arg].m_value);
            ASR::symbol_t* actual_sym = ASR::down_cast<ASR::Var_t>(actual)->m_v;
            ASR::expr_t** orig_args = get_dummy_args(call->m_name);
            ASR::Variable_t* dummy = ASRUtils::expr_to_variable_or_null(orig_args[arg]);
            // The branches of one optional share its temporary
            ASR::symbol_t*& pointer_temporary = optional_pointer_temporaries[
                std::make_pair(current_scope, actual_sym)];
            if( pointer_temporary == nullptr ) {
                ASR::ttype_t* pointer_type = get_pointer_type_for_target(al, actual, loc);
                pointer_temporary = ASR::down_cast<ASR::Var_t>(
                    create_temporary_variable_for_array(al, loc, current_scope,
                        "_subroutine_call_", pointer_type, actual,
                        dummy->m_type_declaration))->m_v;
            }
            ASRUtils::ExprStmtDuplicator duplicator(al);
            ASR::SubroutineCall_t* absent_call = ASR::down_cast<ASR::SubroutineCall_t>(
                duplicator.duplicate_stmt(m_body[i]));
            for( size_t j = arg; j < call->n_args; j++ ) {
                ASR::expr_t* value = call->m_args[j].m_value;
                ASR::Variable_t* dummy_j = ASRUtils::expr_to_variable_or_null(orig_args[j]);
                if( is_target_of_pointer_dummy(value, dummy_j) &&
                        is_maybe_absent_actual_of_optional_dummy(value, dummy_j) &&
                        ASR::down_cast<ASR::Var_t>(ASRUtils::get_past_array_physical_cast(
                            value))->m_v == actual_sym ) {
                    call->m_args[j].m_value = ASRUtils::EXPR(
                        ASR::make_Var_t(al, loc, pointer_temporary));
                    absent_call->m_args[j].m_value = nullptr;
                    absent_call->m_args[j].m_by_reference = false;
                }
            }
            Vec<ASR::expr_t*> present_args; present_args.reserve(al, 1);
            present_args.push_back(al, actual);
            ASR::expr_t* is_present = ASRUtils::EXPR(ASR::make_IntrinsicElementalFunction_t(
                al, loc, static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::Present),
                present_args.p, present_args.n, 0,
                ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
            Vec<ASR::stmt_t*> body; body.reserve(al, 2);
            body.push_back(al, ASRUtils::STMT(ASR::make_Associate_t(
                al, loc, ASRUtils::EXPR(ASR::make_Var_t(al, loc, pointer_temporary)),
                actual, ASR::pointer_bounds_formType::NoPointerBounds)));
            body.push_back(al, m_body[i]);
            Vec<ASR::stmt_t*> orelse; orelse.reserve(al, 1);
            orelse.push_back(al, &absent_call->base);
            m_body[i] = ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr, is_present,
                body.p, body.n, orelse.p, orelse.n));
        }
    }

    void transform_stmts(ASR::stmt_t**& m_body, size_t& n_body) {
        if( !inside_where ) {
            guard_maybe_absent_actuals(m_body, n_body);
        }
        transform_stmts_impl(al, m_body, n_body, current_body, inside_where,
            [this](const ASR::stmt_t& stmt) { visit_stmt(stmt); },
            &body_after_curr_stmt, stack_arrays ? current_scope : nullptr,
            &exprs_with_target);
    }

    bool var_check(ASR::expr_t* expr) {
        return !ASR::is_a<ASR::Var_t>(*expr) && ASRUtils::is_array(ASRUtils::expr_type(expr));
    }

    // `is_defined_by_callee`: the actual argument is associated with a dummy
    // that the procedure may define, so a section without vector subscripts
    // is bound to a pointer rather than copied into a temporary, whose new
    // value would be lost.
    ASR::expr_t* call_create_and_allocate_temporary_variable(ASR::expr_t*& expr, Allocator &al, Vec<ASR::stmt_t*>*& current_body,
        const std::string& name_hint, SymbolTable* current_scope, ExprsWithTargetType& exprs_with_target,
        bool is_defined_by_callee=false) {
        ASR::expr_t* x_m_args_i = ASRUtils::get_past_array_physical_cast(expr);
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*expr) && 
        ASR::down_cast<ASR::ArrayPhysicalCast_t>(expr)->m_old == ASR::array_physical_typeType::AssumedRankArray) {
            x_m_args_i = expr;
        }
        ASR::expr_t* array_var_temporary = nullptr;
        bool is_read_in_place = target_operands_read_in_place.count(expr) > 0 ||
            target_operands_read_in_place.count(x_m_args_i) > 0;
        bool is_pointer_required = ASR::is_a<ASR::ArraySection_t>(*x_m_args_i) &&
                    (is_read_in_place || is_defined_by_callee ||
                    !is_common_symbol_present_in_lhs_and_rhs(al, lhs_var, expr, dummies_sharing_actual)) &&
                    !ASRUtils::is_array_indexed_with_array_indices(ASR::down_cast<ASR::ArraySection_t>(x_m_args_i));
        array_var_temporary = create_and_allocate_temporary_variable_for_array(
            x_m_args_i, name_hint, al, current_body, current_scope, exprs_with_target,
            is_pointer_required);
        return array_var_temporary;
    }

    void visit_IO(ASR::expr_t**& x_values, size_t& n_values, const std::string& name_hint) {
        Vec<ASR::expr_t*> x_m_values; x_m_values.reserve(al, n_values);
        /* For frontends like LC, we will need to traverse the print statement arguments
           in reverse order. */
        for( size_t i = 0; i < n_values; i++ ) {
            if( is_temporary_needed(x_values[i]) ) {
                visit_expr(*x_values[i]);
                ASR::expr_t* array_var_temporary = call_create_and_allocate_temporary_variable(x_values[i], al, current_body, name_hint, current_scope, exprs_with_target);
                x_m_values.push_back(al, array_var_temporary);
            } else if( ASRUtils::is_struct(*ASRUtils::expr_type(x_values[i])) &&
                       !ASR::is_a<ASR::Var_t>(
                            *ASRUtils::get_past_array_physical_cast(x_values[i])) ) {
                visit_expr(*x_values[i]);
                ASR::expr_t* struct_var_temporary = create_and_allocate_temporary_variable_for_struct(
                    ASRUtils::get_past_array_physical_cast(x_values[i]), name_hint, al, current_body,
                    current_scope, exprs_with_target, realloc_lhs);
                if( ASR::is_a<ASR::ArrayPhysicalCast_t>(*x_values[i]) ) {
                    ASR::ArrayPhysicalCast_t* x_m_values_i = ASR::down_cast<ASR::ArrayPhysicalCast_t>(x_values[i]);
                    struct_var_temporary = rebuild_array_physical_cast(
                        al, x_m_values_i, struct_var_temporary);
                }
                x_m_values.push_back(al, struct_var_temporary);
            } else if( ASR::is_a<ASR::ImpliedDoLoop_t>(*x_values[i]) ) {
                ASR::ImpliedDoLoop_t* implied_do_loop = ASR::down_cast<ASR::ImpliedDoLoop_t>(x_values[i]);
                const Location& loc = x_values[i]->base.loc;
                Vec<ASR::expr_t*> array_con_args; array_con_args.reserve(al, 1);
                array_con_args.push_back(al, x_values[i]);
                Vec<ASR::dimension_t> m_dims; m_dims.reserve(al, 1);
                ASRUtils::ASRBuilder builder(al, loc);
                ASR::dimension_t m_dim; m_dim.loc = loc;
                m_dim.m_start = builder.i32(1);
                m_dim.m_length = ASRUtils::get_ImpliedDoLoop_size(al, implied_do_loop);
                m_dims.push_back(al, m_dim);
                ASR::ttype_t* type = ASRUtils::make_Array_t_util(al, loc,
                    implied_do_loop->m_type, m_dims.p, m_dims.size());
                x_m_values.push_back(al, ASRUtils::EXPR(ASRUtils::make_ArrayConstructor_t_util(al, loc,
                    array_con_args.p, array_con_args.size(), type, ASR::arraystorageType::ColMajor)));
            } else {
                visit_expr(*x_values[i]);
                x_m_values.push_back(al, x_values[i]);
            }
        }

        x_values = x_m_values.p;
        n_values = x_m_values.size();
    }

    void traverse_args(Vec<ASR::expr_t*>& x_m_args_vec, ASR::expr_t** x_m_args,
        size_t x_n_args, const std::string& name_hint,
        bool is_defined_by_callee=false) {
        /* For other frontends, we might need to traverse the arguments
           in reverse order. */
        for( size_t i = 0; i < x_n_args; i++ ) {
            if( sections_read_in_place.count(x_m_args[i]) > 0 ) {
                x_m_args_vec.push_back(al, x_m_args[i]);
                continue;
            }
            ASR::expr_t* operation = ASRUtils::get_past_array_physical_cast(x_m_args[i]);
            if( operations_read_in_place.count(operation) > 0 ) {
                visit_expr(*operation);
                x_m_args_vec.push_back(al, operation);
                continue;
            }
            visit_expr(*x_m_args[i]);
            if( is_temporary_needed(x_m_args[i]) ) {
                ASR::expr_t* array_var_temporary = call_create_and_allocate_temporary_variable(x_m_args[i], al, current_body, name_hint, current_scope, exprs_with_target, is_defined_by_callee);
                if( ASR::is_a<ASR::ArrayPhysicalCast_t>(*x_m_args[i]) ) {
                    ASR::ArrayPhysicalCast_t* x_m_args_i = ASR::down_cast<ASR::ArrayPhysicalCast_t>(x_m_args[i]);
                    array_var_temporary = rebuild_array_physical_cast(
                        al, x_m_args_i, array_var_temporary);
                }
                x_m_args_vec.push_back(al, array_var_temporary);
            } else if( ASRUtils::is_struct(*ASRUtils::expr_type(x_m_args[i])) &&
                       !is_directly_addressable_expr(x_m_args[i]) ) {
                ASR::expr_t* struct_var_temporary = create_and_allocate_temporary_variable_for_struct(
                    ASRUtils::get_past_array_physical_cast(x_m_args[i]), name_hint, al, current_body,
                    current_scope, exprs_with_target, realloc_lhs);
                if( ASR::is_a<ASR::ArrayPhysicalCast_t>(*x_m_args[i]) ) {
                    ASR::ArrayPhysicalCast_t* x_m_args_i = ASR::down_cast<ASR::ArrayPhysicalCast_t>(x_m_args[i]);
                    struct_var_temporary = rebuild_array_physical_cast(
                        al, x_m_args_i, struct_var_temporary);
                }
                x_m_args_vec.push_back(al, struct_var_temporary);
            } else {
                x_m_args_vec.push_back(al, x_m_args[i]);
            }
        }
    }

    // Declares a temporary pointer variable of type `pointer_type`,
    // associates it with `target` and passes it as the next actual in
    // `x_m_args_vec`. An argument bound to a pointer array dummy is passed
    // as the address of a pointer descriptor, which `target` lacks: it is
    // either the null pointer constant or a nonpointer array. The null
    // pointer constant carries no type declaration of its own, so for a
    // struct element type the declaration of the dummy argument is used.
    void pass_associated_pointer_temporary(Vec<ASR::call_arg_t>& x_m_args_vec,
        ASR::expr_t* target, ASR::ttype_t* pointer_type,
        ASR::symbol_t* type_declaration, const std::string& name_hint) {
        const Location& loc = target->base.loc;
        ASR::expr_t* pointer_temporary = create_temporary_variable_for_array(
            al, loc, current_scope, name_hint, pointer_type, target,
            type_declaration);
        current_body->push_back(al, ASRUtils::STMT(ASR::make_Associate_t(
            al, loc, pointer_temporary, target,
            ASR::pointer_bounds_formType::NoPointerBounds)));
        ASR::call_arg_t call_arg;
        call_arg.loc = loc;
        call_arg.m_value = pointer_temporary;
        x_m_args_vec.push_back(al, call_arg);
    }

    // Whether `value` is a whole array variable or array component that is
    // neither a pointer nor allocatable, which a pointer dummy can be
    // associated with only through a pointer of its own.
    bool is_nonpointer_array_target(ASR::expr_t* value) {
        if( value == nullptr ) {
            return false;
        }
        ASR::expr_t* value_no_cast = ASRUtils::get_past_array_physical_cast(value);
        ASR::ttype_t* value_type = ASRUtils::expr_type(value_no_cast);
        return (ASR::is_a<ASR::Var_t>(*value_no_cast) ||
                ASR::is_a<ASR::StructInstanceMember_t>(*value_no_cast)) &&
            ASRUtils::is_array(value_type) &&
            !ASRUtils::is_pointer(value_type) &&
            !ASRUtils::is_allocatable(value_type);
    }

    // Whether `value` is a nonpointer array target bound to the pointer
    // dummy `dummy`, passed through a temporary pointer.
    bool is_target_of_pointer_dummy(ASR::expr_t* value, ASR::Variable_t* dummy) {
        return dummy && ASRUtils::is_pointer(dummy->m_type) &&
            is_nonpointer_array_target(value);
    }

    // Whether `value`, the actual of the pointer dummy `dummy`, may be
    // absent while `dummy` may be absent too: `value` is an optional dummy
    // array and `dummy` is optional. Associating a temporary pointer with
    // it unconditionally would make `dummy` present.
    bool is_maybe_absent_actual_of_optional_dummy(ASR::expr_t* value,
            ASR::Variable_t* dummy) {
        if( value == nullptr || dummy == nullptr ||
                dummy->m_presence != ASR::presenceType::Optional ) {
            return false;
        }
        ASR::expr_t* value_no_cast = ASRUtils::get_past_array_physical_cast(value);
        if( !ASR::is_a<ASR::Var_t>(*value_no_cast) ) {
            return false;
        }
        ASR::Variable_t* variable = ASRUtils::expr_to_variable_or_null(value_no_cast);
        return variable && variable->m_presence == ASR::presenceType::Optional;
    }

    // Gathers `arg`, a component of an array of derived type, into a
    // contiguous temporary, passes the temporary in its place, and scatters
    // the temporary back into the component after the call unless the dummy
    // is intent(in). Without an interface the callee may define the dummy, so
    // the component is copied back then as well.
    // `ps(1::2)%y` reaches its elements through two strides at once, which
    // neither the gather nor the scatter below can index. The section is
    // bound to a pointer temporary first, whose descriptor carries the stride
    // of the section, so that what is left is a component of an array
    // variable, `ps_section%y`.
    ASR::expr_t* bind_struct_member_base_to_pointer(ASR::expr_t* designator,
        const std::string& name_hint) {
        ASR::StructInstanceMember_t* member =
            ASR::down_cast<ASR::StructInstanceMember_t>(designator);
        // `ps(1::2)%nest%y` reaches the section through more than one
        // component, so the section is not this member's own base. Bind it
        // below and rebuild this member on top of the result, leaving the
        // component chain above the pointer temporary unchanged.
        if( ASR::is_a<ASR::StructInstanceMember_t>(*member->m_v) ) {
            ASR::expr_t* base = bind_struct_member_base_to_pointer(
                member->m_v, name_hint);
            if( base == member->m_v ) {
                return designator;
            }
            return ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al,
                designator->base.loc, base, member->m_m,
                member->m_type, nullptr));
        }
        if( ASR::is_a<ASR::ArrayItem_t>(*member->m_v) &&
            ASRUtils::struct_base_lending_shape(
                ASR::down_cast<ASR::ArrayItem_t>(member->m_v)) != nullptr ) {
            ASR::expr_t* base = bind_designator_base_to_pointer(
                member->m_v, name_hint);
            if( base == member->m_v ) {
                return designator;
            }
            return ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al,
                designator->base.loc, base, member->m_m,
                member->m_type, nullptr));
        }
        if( !ASR::is_a<ASR::ArraySection_t>(*member->m_v) ||
            ASRUtils::is_array_indexed_with_array_indices(
                ASR::down_cast<ASR::ArraySection_t>(member->m_v)) ) {
            return designator;
        }
        ASR::expr_t* section_pointer = bind_section_to_pointer(member->m_v, name_hint);
        return ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al,
            designator->base.loc, section_pointer, member->m_m,
            member->m_type, nullptr));
    }

    // Associates a pointer temporary with `section` and returns the pointer
    ASR::expr_t* bind_section_to_pointer(ASR::expr_t* section,
        const std::string& name_hint) {
        const Location& loc = section->base.loc;
        ASR::ttype_t* section_type = ASRUtils::create_array_type_with_empty_dims(al,
            ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(section)),
            ASRUtils::expr_type(section));
        section_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, section_type));
        ASR::expr_t* section_pointer = create_temporary_variable_for_array(
            al, loc, current_scope, name_hint + "_section_", section_type, section);
        current_body->push_back(al, ASRUtils::STMT(ASR::make_Associate_t(
            al, loc, section_pointer, section, ASR::pointer_bounds_formType::NoPointerBounds)));
        return section_pointer;
    }

    // `ps(1::2)%u(2)` selects one element of the component out of every
    // element of the section. Its section is bound to a pointer just as the
    // one of `ps(1::2)%u` is.
    ASR::expr_t* bind_designator_base_to_pointer(ASR::expr_t* designator,
        const std::string& name_hint) {
        if( !ASR::is_a<ASR::ArrayItem_t>(*designator) ) {
            return bind_struct_member_base_to_pointer(designator, name_hint);
        }
        ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(designator);
        ASR::expr_t* base = bind_struct_member_base_to_pointer(item->m_v, name_hint);
        if( base == item->m_v ) {
            return designator;
        }
        return ASRUtils::EXPR(ASR::make_ArrayItem_t(al, designator->base.loc,
            base, item->m_args, item->n_args, item->m_type,
            item->m_storage_format, nullptr, false));
    }

    // The value of the subscript or substring bound `x` before the statement:
    // a function in it is referenced once, and the procedure or READ
    // statement may define its variables.
    ASR::expr_t* evaluate_before_statement(ASR::expr_t* x, const std::string& name_hint) {
        if( x == nullptr || ASRUtils::is_value_constant(ASRUtils::expr_value(x)) ) {
            return x;
        }
        return create_and_declare_temporary_variable_for_scalar(x,
            name_hint + "_bound_", al, current_body, current_scope, exprs_with_target);
    }

    // The same for the subscripts of all elements that `designator` goes
    // through, as `r(n)%b(k)%c`
    ASR::expr_t* evaluate_subscripts_before_statement(ASR::expr_t* designator,
        const std::string& name_hint) {
        const Location& loc = designator->base.loc;
        if( ASR::is_a<ASR::StructInstanceMember_t>(*designator) ) {
            ASR::StructInstanceMember_t* member =
                ASR::down_cast<ASR::StructInstanceMember_t>(designator);
            ASR::expr_t* base = evaluate_subscripts_before_statement(member->m_v, name_hint);
            return base == member->m_v ? designator :
                ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc, base,
                    member->m_m, member->m_type, nullptr));
        }
        if( !ASR::is_a<ASR::ArrayItem_t>(*designator) ) {
            return designator;
        }
        ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(designator);
        ASR::expr_t* base = evaluate_subscripts_before_statement(item->m_v, name_hint);
        bool is_same = base == item->m_v;
        Vec<ASR::array_index_t> indices; indices.reserve(al, item->n_args);
        for( size_t i = 0; i < item->n_args; i++ ) {
            ASR::array_index_t index = item->m_args[i];
            index.m_right = evaluate_before_statement(index.m_right, name_hint);
            is_same = is_same && index.m_right == item->m_args[i].m_right;
            indices.push_back(al, index);
        }
        return is_same ? designator : ASRUtils::EXPR(ASR::make_ArrayItem_t(al, loc,
            base, indices.p, indices.size(), item->m_type,
            item->m_storage_format, nullptr, false));
    }

    // Returns the definable substrings `designator` (see
    // `is_definable_array_substring`) as a designator that is the same
    // before and after the statement.
    ASR::expr_t* prepare_array_substring_for_copy_out(ASR::expr_t* designator,
        const std::string& name_hint) {
        ASR::StringSection_t* section = ASR::down_cast<ASR::StringSection_t>(designator);
        const Location& loc = designator->base.loc;
        ASR::expr_t* array = bind_designator_base_to_pointer(
            evaluate_subscripts_before_statement(
                ASRUtils::get_past_array_physical_cast(section->m_arg), name_hint),
            name_hint);
        ASR::expr_t* start = evaluate_before_statement(section->m_start, name_hint);
        ASR::expr_t* end = evaluate_before_statement(section->m_end, name_hint);
        ASR::ttype_t* type = section->m_type;
        if( start != section->m_start || end != section->m_end ) {
            ASR::String_t* string_type = ASRUtils::get_string_type(type);
            ASR::ttype_t* element_type = ASRUtils::TYPE(ASR::make_String_t(al, loc,
                string_type->m_kind, ASRUtils::ASRBuilder(al, loc).SubstringLen(start, end),
                ASR::string_length_kindType::ExpressionLength,
                string_type->m_physical_type));
            ASR::dimension_t* dims = nullptr;
            size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, dims);
            type = ASRUtils::make_Array_t_util(al, loc, element_type, dims, n_dims,
                ASR::abiType::Source, false, ASRUtils::extract_physical_type(type), true);
        }
        return ASRUtils::EXPR(ASR::make_StringSection_t(al, loc, array, start, end,
            section->m_step, type, nullptr));
    }

    // Copies `arg`, a strided designator (see `is_strided_struct_designator`)
    // or definable substrings (see `is_definable_array_substring`), into a
    // contiguous temporary and returns what is passed in its place.
    // With `copy_out` the temporary is copied back into `arg` after the
    // statement.
    ASR::expr_t* copy_in_copy_out_expr(ASR::expr_t* arg, bool copy_out,
        const std::string& name_hint, bool is_elemental_call=false) {
        ASR::expr_t* designator = ASRUtils::get_past_array_physical_cast(arg);
        if( ASR::is_a<ASR::StringSection_t>(*designator) ) {
            designator = prepare_array_substring_for_copy_out(designator, name_hint);
        } else {
            designator = bind_designator_base_to_pointer(designator, name_hint);
        }
        ASR::expr_t* array_var_temporary = create_and_allocate_temporary_variable_for_array(
            designator, name_hint, al, current_body, current_scope, exprs_with_target);
        ASR::expr_t* passed = array_var_temporary;
        if( ASR::is_a<ASR::ArrayPhysicalCast_t>(*arg) ) {
            ASR::ArrayPhysicalCast_t* cast = ASR::down_cast<ASR::ArrayPhysicalCast_t>(arg);
            passed = rebuild_array_physical_cast(al, cast, array_var_temporary);
        } else if( !is_elemental_call &&
                   ASRUtils::is_array(ASRUtils::expr_type(arg)) &&
                   ASRUtils::is_array(ASRUtils::expr_type(array_var_temporary)) ) {
            // The dummy is an array with the physical type of `arg`. The scalar
            // dummy of an elemental procedure gets the elements of the
            // temporary, which has to keep its shape for the loop over them.
            ASR::array_physical_typeType orig_ptype = ASRUtils::extract_physical_type(
                ASRUtils::expr_type(arg));
            ASR::array_physical_typeType temp_ptype = ASRUtils::extract_physical_type(
                ASRUtils::expr_type(array_var_temporary));
            // The substrings of an array of constant size have a temporary
            // without constant extents if their length is not constant. It is
            // passed with its descriptor.
            bool is_allocated_substring = ASR::is_a<ASR::StringSection_t>(*designator) &&
                temp_ptype == ASR::array_physical_typeType::DescriptorArray;
            if( temp_ptype != orig_ptype && !is_allocated_substring ) {
                ASR::ttype_t* cast_type = ASRUtils::duplicate_type(
                    al, ASRUtils::expr_type(array_var_temporary),
                    nullptr, orig_ptype, true);
                passed = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                    al, arg->base.loc, array_var_temporary,
                    temp_ptype, orig_ptype, cast_type, nullptr));
            }
        }
        if( copy_out ) {
            body_after_curr_stmt->push_back(al, ASRUtils::STMT(make_Assignment_t_util(
                al, designator->base.loc, designator, array_var_temporary,
                nullptr, exprs_with_target)));
        }
        return passed;
    }

    // Whether a component along the path of `designator` is inherited from a
    // parent type, so that the type before the `%` does not declare it itself.
    static bool has_inherited_component(ASR::expr_t* designator) {
        while( true ) {
            designator = ASRUtils::get_past_array_physical_cast(designator);
            if( ASR::is_a<ASR::StructInstanceMember_t>(*designator) ) {
                ASR::StructInstanceMember_t* member =
                    ASR::down_cast<ASR::StructInstanceMember_t>(designator);
                ASR::symbol_t* type = ASRUtils::get_struct_sym_from_struct_expr(
                    member->m_v);
                if( type == nullptr ) {
                    return true;
                }
                type = ASRUtils::symbol_get_past_external(type);
                std::string name = ASRUtils::symbol_name(
                    ASRUtils::symbol_get_past_external(member->m_m));
                if( !ASR::is_a<ASR::Struct_t>(*type) ||
                    ASR::down_cast<ASR::Struct_t>(type)->m_symtab->get_symbol(name) ==
                        nullptr ) {
                    return true;
                }
                designator = member->m_v;
            } else if( ASR::is_a<ASR::ArraySection_t>(*designator) ) {
                designator = ASR::down_cast<ASR::ArraySection_t>(designator)->m_v;
            } else if( ASR::is_a<ASR::ArrayItem_t>(*designator) ) {
                designator = ASR::down_cast<ASR::ArrayItem_t>(designator)->m_v;
            } else {
                return false;
            }
        }
    }

    // Whether `arg`, a component of an array of derived type, is associated
    // with the assumed-shape TARGET dummy `dummy` through a pointer. A pointer
    // that the procedure associates with the dummy stays associated with the
    // actual argument after the call (F2018 15.5.2.4), not with a copy of it.
    // The stride of a pointer counts whole elements, which the size of the
    // derived type is a multiple of for an integer, real or logical component.
    // A component of an array of higher rank is still copied: the backend
    // cannot associate a pointer with it. So is an inherited component, whose
    // pointer gets the address of the parent component, and one of a polymorphic
    // array, whose stride is known only at run time.
    static bool is_component_viewed_by_target_dummy(ASR::expr_t* arg, ASR::Variable_t* dummy) {
        if( dummy == nullptr || !dummy->m_target_attr || dummy->m_contiguous_attr ||
            dummy->m_value_attr || !ASRUtils::is_array(dummy->m_type) ||
            ASRUtils::is_allocatable(dummy->m_type) ||
            ASRUtils::extract_n_dims_from_ttype(dummy->m_type) != 1 ||
            ASRUtils::extract_physical_type(dummy->m_type) !=
                ASR::array_physical_typeType::DescriptorArray ) {
            return false;
        }
        ASR::expr_t* designator = ASRUtils::get_past_array_physical_cast(arg);
        if( !ASR::is_a<ASR::StructInstanceMember_t>(*designator) ||
            ASRUtils::get_vector_subscripted_struct_base(designator) != nullptr ||
            has_inherited_component(designator) ) {
            return false;
        }
        ASR::ttype_t* element_type = ASRUtils::extract_type(ASRUtils::expr_type(designator));
        if( !ASR::is_a<ASR::Integer_t>(*element_type) &&
            !ASR::is_a<ASR::Real_t>(*element_type) &&
            !ASR::is_a<ASR::Logical_t>(*element_type) ) {
            return false;
        }
        ASR::expr_t* base = ASRUtils::get_past_array_physical_cast(
            ASR::down_cast<ASR::StructInstanceMember_t>(designator)->m_v);
        return !ASRUtils::is_class_type(ASRUtils::extract_type(ASRUtils::expr_type(base))) &&
            (ASR::is_a<ASR::Var_t>(*base) || ASR::is_a<ASR::ArraySection_t>(*base));
    }

    void copy_in_copy_out_argument(Vec<ASR::call_arg_t>& x_m_args_vec,
        ASR::call_arg_t& arg, ASR::Variable_t* dummy, const std::string& name_hint,
        bool is_elemental_call) {
        bool copy_out = is_copied_back(arg.m_value, dummy);
        ASR::call_arg_t call_arg;
        call_arg.m_value = copy_in_copy_out_expr(arg.m_value, copy_out, name_hint,
            is_elemental_call);
        call_arg.loc = call_arg.m_value->base.loc;
        x_m_args_vec.push_back(al, call_arg);
    }

    // Whether the scalar argument `i` of a reference to the elemental function
    // `procedure` reads the array that the assignment defines element by element
    // with the results, such as `x(1)` in `x = f(x(1), x)`
    bool is_changed_by_elementwise_assignment(const ASR::call_arg_t* args, size_t i,
            ASR::symbol_t* procedure) {
        if( lhs_var == nullptr || inside_where ||
                !can_evaluate_before_elemental_loop(args, i, procedure) ) {
            return false;
        }
        ASR::Function_t* function = ASRUtils::get_function(procedure);
        ASR::Variable_t* dummy = ASRUtils::EXPR2VAR(function->m_args[i]);
        return function->m_return_var != nullptr &&
            (dummy->m_value_attr || dummy->m_intent == ASR::intentType::In) &&
            may_read_storage_of(args[i].m_value, lhs_var);
    }

    // Whether the scalar `value` may read an element of the array `variable`
    bool may_read_storage_of(ASR::expr_t* value, ASR::expr_t* variable) {
        ASR::symbol_t* root = get_root_var(variable);
        return contains_pointer(value) ||
            (root != nullptr && ASRUtils::expr_references_symbol(value, root)) ||
            can_rhs_refer_to_lhs(al, variable, ASRUtils::get_designator_base(value),
                dummies_sharing_actual);
    }

    // Whether the argument `i` of a call of `procedure` is copied into a temporary
    // before the current statement
    bool is_argument_copied(const ASR::call_arg_t* args, size_t n_args, size_t i,
            ASR::symbol_t* procedure, bool is_elemental_array_call) {
        return is_copied_before_statement(args, i, procedure,
                is_elemental_array_call) &&
            !call_preparation.is_argument_copy(args[i].m_value) &&
            !(is_device_scope(current_scope) &&
              is_value_dummy_only_read(args, n_args, i, procedure,
                dummies_sharing_actual));
    }

    // The arguments are those of a call of `procedure`, which may define them,
    // or of a constructor if it is null.
    void traverse_call_args(Vec<ASR::call_arg_t>& x_m_args_vec, ASR::call_arg_t* x_m_args,
        size_t x_n_args, ASR::expr_t **orig_args, const std::string& name_hint,
        ASR::symbol_t* procedure, bool is_elemental_array_call=false,
        bool into_section_target=false, bool is_subroutine_call=false) {
        bool is_call = procedure != nullptr;
        /* For other frontends, we might need to traverse the arguments
           in reverse order. */
        for( size_t i = 0; i < x_n_args; i++ ) {
            ASR::BufferCast_t* buf_cast = nullptr;
            ASR::call_arg_t arg_item = x_m_args[i];
            if (arg_item.m_value && ASR::is_a<ASR::BufferCast_t>(*arg_item.m_value)) {
                buf_cast = ASR::down_cast<ASR::BufferCast_t>(arg_item.m_value);
                arg_item.m_value = buf_cast->m_arg;
            }
            ASR::expr_t* old_base = ASRUtils::get_designator_base(arg_item.m_value);
            auto push_arg = [&](ASR::call_arg_t ca) {
                ASRUtils::update_by_reference(ca, old_base);
                if (buf_cast != nullptr && ca.m_value != nullptr) {
                    ca.m_value = ASRUtils::EXPR(ASR::make_BufferCast_t(
                        al, buf_cast->base.base.loc, ca.m_value, buf_cast->m_type, nullptr));
                }
                x_m_args_vec.push_back(al, ca);
            };
            ASR::Variable_t* dummy = (orig_args && arg_item.m_value) ?
                ASRUtils::expr_to_variable_or_null(orig_args[i]) : nullptr;
            if( is_call && current_body && is_argument_copied(x_m_args, x_n_args,
                    i, procedure, is_elemental_array_call) ) {
                visit_call_arg(arg_item);
                // A character variable passed to an array dummy argument or
                // to one of another physical type is converted after the copy
                ASR::expr_t* actual = ASRUtils::get_past_array_physical_cast(
                    arg_item.m_value);
                ASR::expr_t** designator = &arg_item.m_value;
                if( ASRUtils::is_stringToArray_cast(actual) ) {
                    designator = &ASR::down_cast<ASR::Cast_t>(actual)->m_arg;
                } else if( ASR::is_a<ASR::StringPhysicalCast_t>(*actual) &&
                        ASR::down_cast<ASR::StringPhysicalCast_t>(actual)->m_new !=
                            ASR::string_physical_typeType::DescriptorString ) {
                    designator = &ASR::down_cast<ASR::StringPhysicalCast_t>(actual)->m_arg;
                }
                bool is_copied_if_present = designator == &arg_item.m_value &&
                    is_copied_for_value_dummy(x_m_args, i, procedure) &&
                    may_be_absent(arg_item.m_value, ASRUtils::EXPR2VAR(
                        ASRUtils::get_function(procedure)->m_args[i]));
                ASR::expr_t* variable = get_past_view_of_same_rank(*designator);
                if( ASRUtils::is_array(ASRUtils::expr_type(variable)) &&
                        ASRUtils::extract_physical_type(ASRUtils::expr_type(variable)) ==
                            ASR::array_physical_typeType::UnboundedPointerArray ) {
                    throw LCompilersException("Passing an assumed-size array to a "
                        "dummy argument with the VALUE attribute is not supported yet "
                        "if its type is polymorphic or has character, allocatable or "
                        "pointer array components");
                }
                *designator = match_physical_type_of_actual(is_copied_if_present ?
                        copy_value_of_designator_if_present(variable, name_hint) :
                        copy_value_of_designator(variable, name_hint),
                    *designator, is_elemental_array_call);
                call_preparation.add_argument_copy(arg_item.m_value);
                arg_item.m_by_reference = true; // to the temporary
                replaced_call_arg = true;
                if( designator == &arg_item.m_value ) {
                    push_arg(arg_item);
                    continue;
                }
            }
            if( is_elemental_array_call && current_body &&
                    (is_evaluated_before_elemental_loop(x_m_args, i, procedure) ||
                     is_changed_by_elementwise_assignment(x_m_args, i, procedure)) ) {
                visit_call_arg(arg_item);
                arg_item.m_value = ASRUtils::is_class_type(ASRUtils::extract_type(
                        ASRUtils::expr_type(arg_item.m_value))) ||
                        ASRUtils::is_struct(*ASRUtils::extract_type(
                            ASRUtils::expr_type(arg_item.m_value))) ?
                    copy_value_of_designator(arg_item.m_value, name_hint) :
                    create_and_declare_temporary_variable_for_scalar(
                        arg_item.m_value, name_hint, al, current_body, current_scope,
                        exprs_with_target);
                arg_item.m_by_reference = true; // to the temporary
                push_arg(arg_item);
                continue;
            }
            // A component of an array of derived type cannot be handed over as
            // it is: it is strided, while a dummy argument is reached either
            // through a contiguous buffer or through a descriptor built from
            // the component's own (unit stride) type. It is copied in, and
            // copied back out when the callee may define the dummy.
            // Inside a WHERE the per-statement list belongs to the enclosing
            // construct, so a copy-out would land after the whole WHERE
            // instead of after the call.
            bool copy_in_copy_out = is_call && body_after_curr_stmt != nullptr &&
                !inside_where &&
                is_strided_struct_designator(arg_item.m_value) &&
                !(dummy && ASRUtils::is_pointer(dummy->m_type));
            if( copy_in_copy_out && buf_cast == nullptr &&
                is_component_viewed_by_target_dummy(arg_item.m_value, dummy) ) {
                ASR::expr_t* target = bind_struct_member_base_to_pointer(
                    ASRUtils::get_past_array_physical_cast(arg_item.m_value), name_hint);
                pass_associated_pointer_temporary(x_m_args_vec, target,
                    get_pointer_type_for_target(al, target, target->base.loc),
                    nullptr, name_hint);
                continue;
            }
            if( copy_in_copy_out ) {
                copy_in_copy_out_argument(x_m_args_vec, arg_item, dummy, name_hint,
                    is_elemental_array_call);
                if (buf_cast != nullptr && x_m_args_vec.size() > 0 &&
                        x_m_args_vec.p[x_m_args_vec.size() - 1].m_value != nullptr) {
                    x_m_args_vec.p[x_m_args_vec.size() - 1].m_value =
                        ASRUtils::EXPR(ASR::make_BufferCast_t(
                            al, buf_cast->base.base.loc,
                            x_m_args_vec.p[x_m_args_vec.size() - 1].m_value,
                            buf_cast->m_type, nullptr));
                }
                continue;
            }
            // Substrings that the callee may define are copied back as well.
            // For a function reference the end of the statement is too late:
            // the statement may define the same variable.
            if( is_subroutine_call && body_after_curr_stmt != nullptr &&
                !inside_where && may_define_actual(dummy) &&
                is_definable_array_substring(arg_item.m_value) ) {
                ASR::call_arg_t call_arg;
                call_arg.m_value = copy_in_copy_out_expr(arg_item.m_value, true, name_hint,
                    is_elemental_array_call);
                call_arg.loc = call_arg.m_value->base.loc;
                replaced_call_arg = true;
                push_arg(call_arg);
                continue;
            }
            if (orig_args &&
                (arg_item.m_value && !ASR::is_a<ASR::ArraySection_t>(*ASRUtils::get_past_array_physical_cast(arg_item.m_value)))) {
                ASR::Variable_t* orig_variable = ASRUtils::expr_to_variable_or_null(orig_args[i]);
                if (orig_variable && ASRUtils::is_pointer(orig_variable->m_type) &&
                    is_array_null_pointer_constant(arg_item.m_value)) {
                    // An argument of rank >= 1 bound to a pointer dummy is passed as
                    // the address of an array descriptor. The null pointer constant
                    // carries no descriptor, so associate it with a temporary pointer
                    // variable and pass that variable instead.
                    ASR::expr_t* null_constant =
                        ASRUtils::get_past_array_physical_cast(arg_item.m_value);
                    pass_associated_pointer_temporary(x_m_args_vec, null_constant,
                        ASRUtils::expr_type(null_constant),
                        orig_variable->m_type_declaration, name_hint);
                    if (buf_cast != nullptr && x_m_args_vec.size() > 0 &&
                            x_m_args_vec.p[x_m_args_vec.size() - 1].m_value != nullptr) {
                        x_m_args_vec.p[x_m_args_vec.size() - 1].m_value =
                            ASRUtils::EXPR(ASR::make_BufferCast_t(
                                al, buf_cast->base.base.loc,
                                x_m_args_vec.p[x_m_args_vec.size() - 1].m_value,
                                buf_cast->m_type, nullptr));
                    }
                    continue;
                }
                if (is_call && current_body != nullptr &&
                    is_target_of_pointer_dummy(arg_item.m_value, orig_variable) &&
                    !is_maybe_absent_actual_of_optional_dummy(
                        arg_item.m_value, orig_variable)) {
                    // A pointer dummy given a nonpointer, nonallocatable
                    // array target becomes associated with it. Such an
                    // array has no pointer descriptor of its own, so
                    // associate a temporary pointer with it and pass that
                    // pointer instead. An actual that may be absent is
                    // associated by guard_maybe_absent_actuals instead.
                    // asr_verify rejects a nonpointer actual for a pointer
                    // dummy that is not INTENT(IN).
                    LCOMPILERS_ASSERT(orig_variable->m_intent == ASRUtils::intent_in);
                    ASR::expr_t* target =
                        ASRUtils::get_past_array_physical_cast(arg_item.m_value);
                    ASR::ttype_t* pointer_type = get_pointer_type_for_target(
                        al, target, target->base.loc);
                    pass_associated_pointer_temporary(x_m_args_vec, target,
                        pointer_type, orig_variable->m_type_declaration, name_hint);
                    if (buf_cast != nullptr && x_m_args_vec.size() > 0 &&
                            x_m_args_vec.p[x_m_args_vec.size() - 1].m_value != nullptr) {
                        x_m_args_vec.p[x_m_args_vec.size() - 1].m_value =
                            ASRUtils::EXPR(ASR::make_BufferCast_t(
                                al, buf_cast->base.base.loc,
                                x_m_args_vec.p[x_m_args_vec.size() - 1].m_value,
                                buf_cast->m_type, nullptr));
                    }
                    continue;
                }
                if (orig_variable &&
                    (orig_variable->m_intent == ASRUtils::intent_out ||
                     orig_variable->m_intent == ASRUtils::intent_inout ||
                     ASRUtils::is_pointer(orig_variable->m_type))) {
                    push_arg(arg_item);
                    continue;
                }
                if (orig_variable && orig_variable->m_target_attr &&
                    arg_item.m_value) {
                    ASR::expr_t* arg_no_cast =
                        ASRUtils::get_past_array_physical_cast(arg_item.m_value);
                    if (ASR::is_a<ASR::Var_t>(*arg_no_cast) ||
                        ASR::is_a<ASR::ArrayItem_t>(*arg_no_cast) ||
                        ASR::is_a<ASR::StructInstanceMember_t>(*arg_no_cast)) {
                        push_arg(arg_item);
                        continue;
                    }
                }
            }
            if (is_elemental_array_call && arg_item.m_value != nullptr) {
                // The loop that evaluates this call element by element
                // indexes its array actuals through their base arrays, just
                // as it does the operands of an elemental intrinsic.
                ASR::expr_t* actual = arg_item.m_value;
                ASR::expr_t* operation = ASRUtils::get_past_array_physical_cast(actual);
                if (sections_read_in_place.count(actual) > 0 ||
                        sections_read_in_place.count(operation) > 0) {
                    push_arg(arg_item);
                    continue;
                }
                if (operations_read_in_place.count(operation) > 0) {
                    visit_expr(*operation);
                    ASR::call_arg_t call_arg;
                    call_arg.loc = operation->base.loc;
                    call_arg.m_value = operation;
                    push_arg(call_arg);
                    continue;
                }
                if (into_section_target &&
                        ASRUtils::ElementwiseReduction::is_elementwise_operation(actual)) {
                    // The call's result is computed into the section that the
                    // statement assigns, one element at a time, so this actual
                    // is read element by element as well.
                    visit_expr(*actual);
                    push_arg(arg_item);
                    continue;
                }
                if (inside_where && !in_non_elemental_call &&
                        is_vectorise_able(operation, true)) {
                    visit_expr(*operation);
                    x_m_args_vec.push_back(al, x_m_args[i]);
                    continue;
                }
            }
            if( is_temporary_needed(arg_item.m_value) ) {
                bool prev_non_elemental = in_non_elemental_call;
                if (inside_where) {
                    in_non_elemental_call = true;
                }
                visit_call_arg(arg_item);
                in_non_elemental_call = prev_non_elemental;
                // E.g. the target `b(1:2)` of the elemental defined
                // assignment `b(1:2) = b(2:3)`, which is passed to its
                // `intent(inout)` dummy.
                bool is_defined_by_callee = is_call && dummy &&
                    (dummy->m_intent == ASRUtils::intent_out ||
                     dummy->m_intent == ASRUtils::intent_inout);
                ASR::expr_t* array_var_temporary = call_create_and_allocate_temporary_variable(arg_item.m_value, al, current_body, name_hint, current_scope, exprs_with_target,
                    is_defined_by_callee);
                replaced_call_arg = replaced_call_arg || is_call;
                if( ASR::is_a<ASR::ArrayPhysicalCast_t>(*arg_item.m_value) ) {
                    ASR::ArrayPhysicalCast_t* x_m_args_i = ASR::down_cast<ASR::ArrayPhysicalCast_t>(arg_item.m_value);
                    array_var_temporary = rebuild_array_physical_cast(
                        al, x_m_args_i, array_var_temporary);
                } else if( is_call &&
                           ASRUtils::is_array(ASRUtils::expr_type(arg_item.m_value)) &&
                           ASRUtils::is_array(ASRUtils::expr_type(array_var_temporary)) ) {
                    ASR::array_physical_typeType orig_ptype = ASRUtils::extract_physical_type(
                        ASRUtils::expr_type(arg_item.m_value));
                    ASR::array_physical_typeType temp_ptype = ASRUtils::extract_physical_type(
                        ASRUtils::expr_type(array_var_temporary));
                    if( temp_ptype == ASR::array_physical_typeType::FixedSizeArray &&
                        orig_ptype != temp_ptype ) {
                        ASR::ttype_t* cast_type = ASRUtils::duplicate_type(
                            al, ASRUtils::expr_type(array_var_temporary),
                            nullptr, orig_ptype, true);
                        array_var_temporary = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                            al, arg_item.m_value->base.loc, array_var_temporary,
                            temp_ptype, orig_ptype, cast_type, nullptr));
                    }
                }
                ASR::call_arg_t call_arg;
                call_arg.loc = array_var_temporary->base.loc;
                call_arg.m_value = array_var_temporary;
                push_arg(call_arg);
            } else if( arg_item.m_value &&
                       !ASRUtils::is_array(ASRUtils::expr_type(arg_item.m_value)) &&
                       ASRUtils::is_struct(*ASRUtils::expr_type(arg_item.m_value)) &&
                       // Left to subroutine_from_function, which returns the
                       // result into a variable that is finalized once the
                       // statement is done (see ReplaceExprWithTemporary::
                       // replace_expr), unless the procedure is elemental
                       // and invoked once per element, which would evaluate
                       // the reference again for each of them.
                       (is_elemental_array_call ||
                        !ASRUtils::is_finalizable_function_reference(arg_item.m_value)) &&
                       !ASR::is_a<ASR::Var_t>(
                            *ASRUtils::get_past_array_physical_cast(arg_item.m_value)) &&
                       !ASR::is_a<ASR::ArrayItem_t>(
                            *ASRUtils::get_past_array_physical_cast(arg_item.m_value)) &&
                       // A view of the dynamic value of an addressable
                       // expression, such as a TYPE IS selector, is passed as
                       // it is.
                       !(is_call && !is_caller_copied_value_dummy(dummy) &&
                         ASR::is_a<ASR::Cast_t>(
                              *ASRUtils::get_past_array_physical_cast(arg_item.m_value)) &&
                         is_directly_addressable_expr(arg_item.m_value)) &&
                       // A component is passed as it is to a procedure,
                       // which may define the dummy, e.g. `h%item` with an
                       // allocatable `item` bound to a dummy without intent.
                       !(ASR::is_a<ASR::StructInstanceMember_t>(
                            *ASRUtils::get_past_array_physical_cast(arg_item.m_value)) &&
                         ((is_call && !is_caller_copied_value_dummy(dummy)) ||
                          (!ASRUtils::is_allocatable(ASRUtils::expr_type(arg_item.m_value)) &&
                           !ASRUtils::is_pointer(ASRUtils::expr_type(arg_item.m_value))))) &&
                       !ASR::is_a<ASR::PointerNullConstant_t>(
                            *ASRUtils::get_past_array_physical_cast(arg_item.m_value)) ) {
                visit_call_arg(arg_item);
                // The copy also keeps the argument's value when the
                // constructor is built in the assignment target that the
                // argument reads, e.g. `b = p_t(b%q, b%p)`.
                bool is_constructor_component_source = !is_call &&
                    ASR::is_a<ASR::StructInstanceMember_t>(
                        *ASRUtils::get_past_array_physical_cast(arg_item.m_value));
                ASR::expr_t* struct_var_temporary = create_and_allocate_temporary_variable_for_struct(
                    ASRUtils::get_past_array_physical_cast(arg_item.m_value), name_hint, al, current_body,
                    current_scope, exprs_with_target, realloc_lhs,
                    is_constructor_component_source);
                if( ASR::is_a<ASR::ArrayPhysicalCast_t>(*arg_item.m_value) ) {
                    ASR::ArrayPhysicalCast_t* x_m_args_i = ASR::down_cast<ASR::ArrayPhysicalCast_t>(arg_item.m_value);
                    struct_var_temporary = rebuild_array_physical_cast(
                        al, x_m_args_i, struct_var_temporary);
                }
                ASR::call_arg_t struct_var_temporary_arg;
                struct_var_temporary_arg.loc = struct_var_temporary->base.loc;
                struct_var_temporary_arg.m_value = struct_var_temporary;
                push_arg(struct_var_temporary_arg);
            } else {
                push_arg(arg_item);
            }
        }
        // A temporary that replaced a value is passed by reference
        if( is_call ) {
            ASRUtils::set_by_reference(x_m_args_vec.p, x_m_args_vec.size(), procedure);
        } else {
            ASRUtils::set_by_value(x_m_args_vec.p, x_m_args_vec.size());
        }
    }

    void visit_Variable(const ASR::Variable_t& /*x*/) {
        // Do nothing
    }

    void visit_FunctionType(const ASR::FunctionType_t& /*x*/) {
        // Do nothing
    }

    void visit_ttype(const ASR::ttype_t& /*x*/) {
        // Type annotations are not independent evaluations. Function-result
        // metadata is instantiated and saved by prepare_function_actuals.
    }

    // Evaluates each reduction of `*expr` that array_op lowers into a loop
    // into a scalar variable before the statement, so that it is the value of
    // an assignment to a scalar of its own, e.g. the assignment
    // `z(i) = sum(k(i, :) * x) + b(i)` becomes `t = sum(k(i, :) * x)` and
    // `z(i) = t + b(i)`. `*expr` is evaluated once, before the statement
    // does anything else, as is such a reduction anyway (see
    // ReplaceExprWithTemporary::replace_IntrinsicArrayFunction).
    void hoist_reductions_lowered_to_loop(ASR::expr_t** expr) {
        if (current_body == nullptr || inside_where) {
            return;
        }
        ReductionOperandReplacer replacer([this](ASR::expr_t** reduction) {
            ASR::expr_t* value = *reduction;
            std::string name_hint = "_intrinsic_array_function_" +
                ASRUtils::get_array_intrinsic_name(
                    ASR::down_cast<ASR::IntrinsicArrayFunction_t>(value)->m_arr_intrinsic_id);
            ASR::expr_t* temporary = create_temporary_variable_for_scalar(
                al, value, current_scope, name_hint, false);
            exprs_with_target[value] = std::make_pair(temporary, targetType::GeneratedTarget);
            ASR::expr_t* lhs_var_copy = lhs_var;
            lhs_var = nullptr;
            visit_expr(*value);
            lhs_var = lhs_var_copy;
            current_body->push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                al, value->base.loc, temporary, value, nullptr, false, false)));
            *reduction = temporary;
        }, current_scope, has_only_scalar_reduction_calls(*expr, current_scope));
        replacer.expression_is_side_effect_free =
            !contains_impure_function_reference(*expr);
        replacer.current_expr = expr;
        replacer.replace_expr(*expr);
    }

    void visit_If(const ASR::If_t& x) {
        hoist_reductions_lowered_to_loop(&const_cast<ASR::If_t&>(x).m_test);
        ASR::CallReplacerOnExpressionsVisitor<ArgSimplifier>::visit_If(x);
    }

    // `za%im = v` writes the parts of `za` in place, so its section is not
    // copied; an array `v` is evaluated into a temporary first, as it may
    // read or change `za`, and array_op then loops over both
    void simplify_complex_part_array_assignment(ASR::Assignment_t& x) {
        visit_expr(*x.m_value);
        if (ASRUtils::is_array(ASRUtils::expr_type(x.m_value))) {
            x.m_value = call_create_and_allocate_temporary_variable(x.m_value, al,
                current_body, "_complex_part_value_", current_scope, exprs_with_target);
        }
        bind_complex_part_target(x.m_target);
    }

    // Binds the section that the array real or imaginary part `target` of
    // a complex array designator is taken of to a pointer temporary, so that
    // `target` is defined in place rather than through a copy of the section
    void bind_complex_part_target(ASR::expr_t* target) {
        ASR::expr_t*& arg = ASR::is_a<ASR::ComplexRe_t>(*target)
            ? ASR::down_cast<ASR::ComplexRe_t>(target)->m_arg
            : ASR::down_cast<ASR::ComplexIm_t>(target)->m_arg;
        ASR::expr_t* designator = ASRUtils::get_past_array_physical_cast(arg);
        if (ASR::is_a<ASR::ArraySection_t>(*designator)) {
            arg = bind_section_to_pointer(designator, "complex_part_target");
        } else if (ASR::is_a<ASR::StructInstanceMember_t>(*designator)) {
            ASR::expr_t* bound = bind_struct_member_base_to_pointer(
                designator, "complex_part_target");
            if (bound != designator) {
                arg = bound;
            }
        }
    }

    // Evaluates `subscript` before the current statement if it references a
    // function.
    void evaluate_function_in_subscript_once(ASR::expr_t*& subscript) {
        if( subscript == nullptr || !contains_function_reference(subscript) ) {
            return;
        }
        if( ASRUtils::is_array(ASRUtils::expr_type(subscript)) ) {
            subscript = create_and_allocate_temporary_variable_for_array(
                subscript, "_subscript_", al, current_body, current_scope,
                exprs_with_target);
        } else {
            subscript = create_and_declare_temporary_variable_for_scalar(
                subscript, "_subscript_", al, current_body, current_scope,
                exprs_with_target);
        }
    }

    // Evaluates the functions in the subscripts and substring bounds of
    // `designator` before the current statement, so that `designator` can be
    // used more than once.
    void evaluate_functions_in_designator_once(ASR::expr_t* designator) {
        switch( designator->type ) {
            case ASR::exprType::ArrayPhysicalCast: {
                evaluate_functions_in_designator_once(
                    ASR::down_cast<ASR::ArrayPhysicalCast_t>(designator)->m_arg);
                break;
            }
            case ASR::exprType::StructInstanceMember: {
                evaluate_functions_in_designator_once(
                    ASR::down_cast<ASR::StructInstanceMember_t>(designator)->m_v);
                break;
            }
            case ASR::exprType::ArrayItem:
            case ASR::exprType::ArraySection: {
                evaluate_functions_in_designator_once(
                    ASR::is_a<ASR::ArrayItem_t>(*designator) ?
                        ASR::down_cast<ASR::ArrayItem_t>(designator)->m_v :
                        ASR::down_cast<ASR::ArraySection_t>(designator)->m_v);
                ASR::array_index_t* indices = nullptr;
                size_t n_indices = 0;
                ASRUtils::extract_indices(designator, indices, n_indices);
                for( size_t i = 0; i < n_indices; i++ ) {
                    evaluate_function_in_subscript_once(indices[i].m_left);
                    evaluate_function_in_subscript_once(indices[i].m_right);
                    evaluate_function_in_subscript_once(indices[i].m_step);
                }
                break;
            }
            case ASR::exprType::StringSection: {
                ASR::StringSection_t* section =
                    ASR::down_cast<ASR::StringSection_t>(designator);
                evaluate_functions_in_designator_once(section->m_arg);
                if( !contains_function_reference(section->m_start) &&
                        !contains_function_reference(section->m_end) ) {
                    break;
                }
                evaluate_function_in_subscript_once(section->m_start);
                evaluate_function_in_subscript_once(section->m_end);
                // The length in the type is that of the bounds
                ASR::ttype_t* string_type = ASRUtils::duplicate_type(al,
                    ASRUtils::extract_type(section->m_type));
                ASR::down_cast<ASR::String_t>(string_type)->m_len =
                    ASRUtils::ASRBuilder(al, designator->base.loc).SubstringLen(
                        section->m_start, section->m_end);
                ASR::dimension_t* m_dims = nullptr;
                size_t n_dims = ASRUtils::extract_dimensions_from_ttype(
                    section->m_type, m_dims);
                if( n_dims > 0 ) {
                    Vec<ASR::dimension_t> dims;
                    dims.from_pointer_n_copy(al, m_dims, n_dims);
                    string_type = ASRUtils::duplicate_type(al, string_type, &dims);
                }
                section->m_type = string_type;
                break;
            }
            default: {
                break;
            }
        }
    }

    static bool is_c_char_scalar(ASR::expr_t* value) {
        ASR::ttype_t* type = ASRUtils::expr_type(value);
        return !ASRUtils::is_array(type) && ASRUtils::is_character(*type) &&
            ASRUtils::get_string_type(type)->m_physical_type ==
                ASR::string_physical_typeType::CChar;
    }

    // Whether an assignment to a variable copies the scalar `value` of derived
    // type. It does if the type is small and a bytewise copy does, and on a device,
    // where a polymorphic variable has its declared type and there is no heap for an
    // allocatable temporary.
    bool is_copied_by_assignment(ASR::expr_t* value) {
        ASR::ttype_t* type = ASRUtils::type_get_past_allocatable_pointer(
            ASRUtils::expr_type(value));
        if( !ASR::is_a<ASR::StructType_t>(*type) ||
                ASRUtils::is_unlimited_polymorphic_type(type) ) {
            return false;
        }
        ASR::symbol_t* struct_sym = ASRUtils::symbol_get_past_external(
            ASRUtils::get_struct_sym_from_struct_expr(value));
        int64_t size = ASRUtils::get_struct_expr_byte_size(value);
        return is_device_scope(current_scope) ||
            (!ASRUtils::is_class_type(type) && struct_sym != nullptr &&
             size >= 0 && size <= MAX_STACK_TEMP_STRUCT_BYTES &&
             ASR::is_a<ASR::Struct_t>(*struct_sym) &&
             !ASRUtils::struct_has_owning_component(ASR::down_cast<ASR::Struct_t>(struct_sym)) &&
             !ASRUtils::struct_assignment_is_more_than_a_copy(struct_sym));
    }

    // The derived type `type`, which is not polymorphic if `type` is
    ASR::ttype_t* get_declared_type(ASR::ttype_t* type) {
        return ASRUtils::with_changed<ASR::StructType_t>(al,
            ASRUtils::type_get_past_allocatable_pointer(type),
            [](ASR::StructType_t& t) { t.m_is_cstruct = true; });
    }

    // Copies the scalar `value` of derived type into a variable of its declared
    // type before the current statement
    ASR::expr_t* copy_struct_by_assignment(ASR::expr_t* value,
            const std::string& name_hint) {
        const Location& loc = value->base.loc;
        ASR::ttype_t* type = get_declared_type(ASRUtils::expr_type(value));
        std::string name = PassUtils::temporary_name(current_scope, name_hint);
        ASR::expr_t* temporary = PassUtils::create_auxiliary_variable(loc,
            name, al, current_scope, type, ASR::intentType::Local,
            ASRUtils::get_struct_sym_from_struct_expr(value), value);
        current_body->push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
            al, loc, temporary, value, nullptr, false, false, true)));
        return temporary;
    }

    // The section of all the elements of the array `variable`
    ASR::expr_t* get_whole_section(ASR::expr_t* variable) {
        const Location& loc = variable->base.loc;
        ASRUtils::ASRBuilder b(al, loc);
        ASR::ttype_t* type = ASRUtils::expr_type(variable);
        size_t n_dims = ASRUtils::extract_n_dims_from_ttype(type);
        ASR::expr_t* base = get_past_view_of_same_rank(variable);
        Vec<ASR::array_index_t> indices; indices.reserve(al, n_dims);
        for( size_t i = 0; i < n_dims; i++ ) {
            ASR::array_index_t index;
            index.loc = loc;
            index.m_left = PassUtils::get_bound(base, i + 1, "lbound", al);
            index.m_right = PassUtils::get_bound(base, i + 1, "ubound", al);
            index.m_step = b.i32(1);
            indices.push_back(al, index);
        }
        return ASRUtils::EXPR(ASR::make_ArraySection_t(al, loc, base,
            indices.p, indices.size(), ASRUtils::create_array_type_with_empty_dims(
                al, n_dims, type), nullptr));
    }

    // The array `designator` of derived type, or a pointer to it if it is a
    // section, so that an assignment reads it in place
    ASR::expr_t* associate_section_with_pointer(ASR::expr_t* designator) {
        bool is_section = ASR::is_a<ASR::ArraySection_t>(*designator) &&
            !ASRUtils::is_array_indexed_with_array_indices(
                ASR::down_cast<ASR::ArraySection_t>(designator));
        bool is_section_item = ASR::is_a<ASR::ArrayItem_t>(*designator) &&
            !ASRUtils::is_array_indexed_with_array_indices(
                ASR::down_cast<ASR::ArrayItem_t>(designator)) &&
            ASRUtils::struct_base_lending_shape(
                ASR::down_cast<ASR::ArrayItem_t>(designator)) == nullptr;
        if( !is_section && !is_section_item ) {
            return designator;
        }
        const Location& loc = designator->base.loc;
        ASR::ttype_t* type = ASRUtils::expr_type(designator);
        ASR::ttype_t* pointer_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, loc,
            ASRUtils::create_array_type_with_empty_dims(al,
                ASRUtils::extract_n_dims_from_ttype(type), type)));
        ASR::expr_t* pointer = create_temporary_variable_for_array(al, loc,
            current_scope, "_array_section_pointer_", pointer_type, designator);
        current_body->push_back(al, ASRUtils::STMT(ASR::make_Associate_t(al, loc,
            pointer, designator, ASR::pointer_bounds_formType::NoPointerBounds)));
        exprs_with_target[designator] = std::make_pair(pointer,
            targetType::GeneratedTarget);
        return pointer;
    }

    // Copies the value of the variable `designator` into a temporary before
    // the current statement and returns the temporary. The temporary is not a
    // Fortran variable: copying into it must not invoke component/parent
    // type-bound assignment(=) (F2023 10.2.1.3), and freeing its storage (on
    // re-execution in a loop or at scope exit) must not invoke user FINAL
    // subroutines (F2023 7.5.6.3), represented explicitly via TemporaryValue
    // storage.
    ASR::expr_t* copy_value_of_designator(ASR::expr_t* designator,
            const std::string& name_hint) {
        evaluate_functions_in_designator_once(designator);
        ASR::expr_t* reference = ASRUtils::get_past_array_physical_cast(designator);
        if( ASR::is_a<ASR::FunctionCall_t>(*reference) &&
                ASRUtils::is_array(ASRUtils::expr_type(reference)) &&
                ASRUtils::is_pointer(ASRUtils::expr_type(reference)) ) {
            // The function is referenced once, and its target is copied
            const Location& loc = reference->base.loc;
            ASR::expr_t* pointer = create_temporary_variable_for_array(al, loc,
                current_scope, "_function_result_pointer_",
                ASRUtils::expr_type(reference), reference);
            current_body->push_back(al, ASRUtils::STMT(ASR::make_Associate_t(
                al, loc, pointer, reference,
                ASR::pointer_bounds_formType::NoPointerBounds)));
            designator = pointer;
        }
        if( is_c_char_scalar(designator) ) {
            // The temporary has a descriptor, also if the variable, such as a
            // dummy argument of a bind(C) procedure, does not
            designator = ASRUtils::create_string_physical_cast(al, designator,
                ASR::string_physical_typeType::DescriptorString);
        }
        ASR::ttype_t* type = ASRUtils::expr_type(designator);
        ASR::expr_t* temporary = nullptr;
        if( ASRUtils::is_array(type) ) {
            Vec<ASR::dimension_t> constant_dims;
            bool is_constant = ASRUtils::is_value_constant(ASRUtils::expr_value(designator));
            bool has_constant_shape = extract_constant_dims_from_expr(al, designator,
                &exprs_with_target, constant_dims) &&
                constant_dims.size() == (size_t) ASRUtils::extract_n_dims_from_ttype(type);
            if( has_constant_shape && !ASRUtils::is_character(*type) &&
                    (is_constant || (is_device_scope(current_scope) &&
                      ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(type)))) ) {
                // The storage of an array of derived type in a kernel has a
                // constant size
                const Location& loc = designator->base.loc;
                ASR::ttype_t* element_type = ASRUtils::extract_type(type);
                if( ASR::is_a<ASR::StructType_t>(*element_type) ) {
                    element_type = get_declared_type(element_type);
                }
                std::string name = PassUtils::temporary_name(current_scope, name_hint);
                temporary = PassUtils::create_auxiliary_variable(loc, name, al,
                    current_scope, ASRUtils::TYPE(ASR::make_Array_t(al, loc,
                        element_type, constant_dims.p, constant_dims.n,
                        ASR::array_physical_typeType::FixedSizeArray,
                        ASR::memory_spaceType::Global)), ASR::intentType::Local,
                    ASRUtils::get_struct_sym_from_struct_expr(designator), designator);
                ASR::expr_t* value = ASR::is_a<ASR::StructType_t>(*element_type) ?
                    associate_section_with_pointer(designator) : designator;
                current_body->push_back(al, ASRUtils::STMT(
                    ASRUtils::make_Assignment_t_util(al, loc, temporary, value,
                        nullptr, false, false, true)));
            } else if( ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(type)) ||
                    (is_constant && ASRUtils::is_character(*type)) ) {
                // Use an allocatable TemporaryValue array so repeated
                // executions (e.g. in loops) release prior elements without
                // FINAL, allocate fresh storage, and copy elements with
                // m_new_target = true (no FINAL, no component/parent
                // defined assignment).
                const Location& loc = designator->base.loc;
                ASR::expr_t* variable = get_past_view_of_same_rank(designator);
                if( ASRUtils::is_class_type(ASRUtils::extract_type(type)) &&
                        !is_device_scope(current_scope) &&
                        (ASR::is_a<ASR::ArrayPhysicalCast_t>(*variable) ||
                         !ASRUtils::is_array_physically_descriptor(
                            ASRUtils::expr_type(variable))) ) {
                    // An explicit-shape or assumed-rank array: ALLOCATE gets the
                    // dynamic type from the descriptor of a section
                    designator = get_whole_section(designator);
                    type = ASRUtils::expr_type(designator);
                }
                size_t value_n_dims = ASRUtils::extract_n_dims_from_ttype(type);
                ASR::ttype_t* arr_type = ASRUtils::create_array_type_with_empty_dims(
                    al, value_n_dims, type);
                ASR::ttype_t* temp_type = ASRUtils::TYPE(
                    ASRUtils::make_Allocatable_t_util(al, loc, arr_type));
                std::string var_name = PassUtils::temporary_name(
                    current_scope, name_hint);
                ASR::symbol_t* temp_sym = ASR::down_cast<ASR::symbol_t>(
                    ASRUtils::make_Variable_t_util(
                        al, loc, current_scope, s2c(al, var_name), nullptr, 0,
                        ASR::intentType::Local, nullptr, nullptr,
                        is_device_scope(current_scope) ?
                            ASR::storage_typeType::Default :
                            ASR::storage_typeType::TemporaryValue, temp_type,
                        ASRUtils::get_struct_sym_from_struct_expr(designator),
                        ASR::abiType::Source, ASR::accessType::Public,
                        ASR::presenceType::Required, false));
                current_scope->add_symbol(var_name, temp_sym);
                temporary = ASRUtils::EXPR(ASR::make_Var_t(al, loc, temp_sym));
                ASR::expr_t* rhs = associate_section_with_pointer(designator);
                if( ASRUtils::is_class_type(ASRUtils::extract_type(type)) &&
                        !is_device_scope(current_scope) ) {
                    // Polymorphic arrays (class(T) and class(*)) need SOURCE=
                    // so array_op preserves the dynamic type via mold
                    // allocation and copies elements with m_new_target = true.
                    Vec<ASR::expr_t*> dealloc_args; dealloc_args.reserve(al, 1);
                    dealloc_args.push_back(al, temporary);
                    current_body->push_back(al, ASRUtils::STMT(
                        ASR::make_ImplicitDeallocate_t(al, loc,
                            dealloc_args.p, dealloc_args.n)));
                    Vec<ASR::dimension_t> allocate_dims;
                    bool add_allocated_check = false;
                    ASR::expr_t* len_allocate_expr = nullptr;
                    ASRUtils::ArraySizeStatements size_stmts{current_body, current_scope};
                    if( set_allocation_size(al, rhs, temporary, allocate_dims,
                            value_n_dims, add_allocated_check, len_allocate_expr,
                            &size_stmts) ) {
                        current_body->push_back(al, ASRUtils::ASRBuilder(al, loc).Allocate(
                            temporary, allocate_dims.p, allocate_dims.n, nullptr, rhs));
                    } else {
                        current_body->push_back(al, ASRUtils::ASRBuilder(al, loc).Allocate(
                            temporary, nullptr, 0, nullptr, rhs));
                    }
                } else {
                    insert_allocate_stmt_for_array(
                        al, temporary, rhs, current_body);
                    current_body->push_back(al, ASRUtils::STMT(
                        ASRUtils::make_Assignment_t_util(
                            al, loc, temporary, rhs, nullptr, false, false, true)));
                }
            } else {
                temporary = create_and_allocate_temporary_variable_for_array(
                    designator, name_hint, al, current_body, current_scope,
                    exprs_with_target, false, nullptr, false, true);
            }
        } else if( is_copied_by_assignment(designator) ) {
            temporary = copy_struct_by_assignment(designator, name_hint);
        } else if( ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(type)) ) {
            // Scalar derived type (polymorphic or non-polymorphic): an
            // allocatable TemporaryValue variable preserves dynamic type for
            // polymorphic values, releases any prior execution's storage
            // without FINAL, and copies via SOURCE= without invoking FINAL
            // or component/parent type-bound assignment(=).
            const Location& loc = designator->base.loc;
            ASR::ttype_t* elem_type = ASRUtils::type_get_past_allocatable_pointer(type);
            ASR::ttype_t* temp_type = ASRUtils::TYPE(ASR::make_Allocatable_t(
                al, loc, ASRUtils::duplicate_type(al, elem_type)));
            std::string var_name = PassUtils::temporary_name(
                current_scope, name_hint);
            ASR::symbol_t* temp_sym = ASR::down_cast<ASR::symbol_t>(
                ASRUtils::make_Variable_t_util(
                    al, loc, current_scope, s2c(al, var_name), nullptr, 0,
                    ASR::intentType::Local, nullptr, nullptr,
                    ASR::storage_typeType::TemporaryValue, temp_type,
                    ASRUtils::get_struct_sym_from_struct_expr(designator),
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::presenceType::Required, false));
            current_scope->add_symbol(var_name, temp_sym);
            temporary = ASRUtils::EXPR(ASR::make_Var_t(al, loc, temp_sym));
            Vec<ASR::expr_t*> dealloc_args; dealloc_args.reserve(al, 1);
            dealloc_args.push_back(al, temporary);
            current_body->push_back(al, ASRUtils::STMT(
                ASR::make_ImplicitDeallocate_t(al, loc,
                    dealloc_args.p, dealloc_args.n)));
            current_body->push_back(al, ASRUtils::ASRBuilder(al, loc).Allocate(
                temporary, nullptr, 0, nullptr, designator));
        } else {
            temporary = create_and_declare_temporary_variable_for_scalar(
                designator, name_hint, al, current_body, current_scope,
                exprs_with_target);
        }
        return temporary;
    }

    // Whether the variable `designator` is a present actual argument of an
    // optional dummy argument (see may_be_absent)
    ASR::expr_t* is_present_actual(ASR::expr_t* designator) {
        const Location& loc = designator->base.loc;
        Vec<ASR::expr_t*> args; args.reserve(al, 1);
        args.push_back(al, designator);
        ASR::expr_t* is_present = nullptr;
        ASR::Variable_t* variable = ASRUtils::expr_to_variable_or_null(designator);
        if( variable != nullptr &&
                variable->m_presence == ASR::presenceType::Optional ) {
            is_present = ASRUtils::EXPR(ASR::make_IntrinsicElementalFunction_t(
                al, loc, static_cast<int64_t>(
                    ASRUtils::IntrinsicElementalFunctions::Present),
                args.p, args.n, 0, logical, nullptr));
        }
        ASR::ttype_t* type = ASRUtils::expr_type(designator);
        ASR::expr_t* has_target = nullptr;
        if( ASRUtils::is_allocatable(type) ) {
            has_target = ASRUtils::EXPR(ASR::make_IntrinsicImpureFunction_t(
                al, loc, static_cast<int64_t>(
                    ASRUtils::IntrinsicImpureFunctions::Allocated),
                args.p, args.n, 0, logical, nullptr));
        } else if( ASRUtils::is_pointer(type) ) {
            has_target = ASRUtils::EXPR(ASR::make_PointerAssociated_t(
                al, loc, designator, nullptr, logical, nullptr));
        }
        if( is_present == nullptr || has_target == nullptr ) {
            return is_present != nullptr ? is_present : has_target;
        }
        return ASRUtils::EXPR(ASR::make_LogicalBinOp_t(al, loc, is_present,
            ASR::logicalbinopType::And, has_target, logical, nullptr));
    }

    // Copies the value of the variable `designator`, an actual argument that may
    // be absent, before the current statement:
    //     if (present(x)) then
    //         t = x; p => t
    //     else
    //         nullify(p)
    //     end if
    // Returns the pointer `p`. The dummy argument is absent if it is
    // disassociated.
    ASR::expr_t* copy_value_of_designator_if_present(ASR::expr_t* designator,
            const std::string& name_hint) {
        evaluate_functions_in_designator_once(designator);
        const Location& loc = designator->base.loc;
        ASR::expr_t* is_present = is_present_actual(designator);
        Vec<ASR::stmt_t*> body; body.reserve(al, 4);
        Vec<ASR::stmt_t*>* current_body_copy = current_body;
        current_body = &body;
        ASR::expr_t* temporary = copy_value_of_designator(designator, name_hint);
        current_body = current_body_copy;
        ASR::ttype_t* type = ASRUtils::type_get_past_allocatable_pointer(
            ASRUtils::expr_type(temporary));
        if( ASRUtils::is_array(type) ) {
            type = ASRUtils::create_array_type_with_empty_dims(al,
                ASRUtils::extract_n_dims_from_ttype(type), type);
        } else {
            type = ASRUtils::duplicate_type(al, type);
        }
        std::string name = PassUtils::temporary_name(current_scope,
            name_hint + "_if_present_");
        ASR::expr_t* pointer = PassUtils::create_auxiliary_variable(loc, name, al,
            current_scope, ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, type)),
            ASR::intentType::Local,
            ASRUtils::get_struct_sym_from_struct_expr(designator), designator);
        body.push_back(al, ASRUtils::STMT(ASR::make_Associate_t(al, loc, pointer,
            temporary, ASR::pointer_bounds_formType::NoPointerBounds)));
        Vec<ASR::expr_t*> pointers; pointers.reserve(al, 1);
        pointers.push_back(al, pointer);
        Vec<ASR::stmt_t*> orelse; orelse.reserve(al, 1);
        orelse.push_back(al, ASRUtils::STMT(ASR::make_Nullify_t(al, loc,
            pointers.p, pointers.n)));
        current_body->push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
            is_present, body.p, body.n, orelse.p, orelse.n)));
        return pointer;
    }

    // `value` without the casts of its physical type, except for the one that
    // gives an assumed-rank variable the rank it has in a SELECT RANK block
    static ASR::expr_t* get_past_view_of_same_rank(ASR::expr_t* value) {
        while( ASR::is_a<ASR::ArrayPhysicalCast_t>(*value) &&
                ASR::down_cast<ASR::ArrayPhysicalCast_t>(value)->m_old !=
                    ASR::array_physical_typeType::AssumedRankArray ) {
            value = ASR::down_cast<ASR::ArrayPhysicalCast_t>(value)->m_arg;
        }
        return value;
    }

    // `temporary`, which holds a copy of the actual argument `value`, with the
    // physical type of `value`.
    ASR::expr_t* match_physical_type_of_actual(ASR::expr_t* temporary,
            ASR::expr_t* value, bool is_elemental) {
        if( !ASRUtils::is_array(ASRUtils::expr_type(temporary)) ) {
            return is_c_char_scalar(value) && !is_c_char_scalar(temporary) ?
                ASRUtils::create_string_physical_cast(al, temporary,
                    ASR::string_physical_typeType::CChar) : temporary;
        }
        if( ASR::is_a<ASR::ArrayPhysicalCast_t>(*value) ) {
            temporary = rebuild_array_physical_cast(al,
                ASR::down_cast<ASR::ArrayPhysicalCast_t>(value), temporary);
        } else if( ASRUtils::is_array(ASRUtils::expr_type(value)) &&
                !is_elemental ) {
            ASR::array_physical_typeType temp_phys =
                ASRUtils::extract_physical_type(ASRUtils::expr_type(temporary));
            ASR::array_physical_typeType value_phys =
                ASRUtils::extract_physical_type(ASRUtils::expr_type(value));
            if( temp_phys != value_phys ) {
                temporary = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                    al, value->base.loc, temporary, temp_phys, value_phys,
                    ASRUtils::duplicate_type(al, ASRUtils::expr_type(value)),
                    nullptr));
            }
        }
        return temporary;
    }

    // The defined assignment `x1 = x2` passes `x2` by value. It is
    // copied into a temporary before the call only if the call may change it:
    // because it may share storage with `x1`, such as `b` in `b = b` or `b%n`
    // in `b = b%n`, or because the procedure may define it itself, such as a
    // variable of its module.
    void copy_defined_assignment_value_changed_by_call(ASR::Assignment_t& x) {
        ASR::SubroutineCall_t* call = ASR::down_cast<ASR::SubroutineCall_t>(
            x.m_overloaded);
        if( call->n_args != 2 || call->m_args[1].m_by_reference ) {
            return;
        }
        ASR::expr_t* value = call->m_args[1].m_value;
        bool is_view = is_character_view_of_variable(value);
        if( !is_view && !ASRUtils::is_variable_designator(value) ) {
            return;
        }
        // To the temporary, or to `x2` itself if nothing can tell the difference
        call->m_args[1].m_by_reference = true;
        if( inside_where || call->m_args[0].m_value == nullptr ||
                (!is_view && !may_defined_assignment_value_share_target(call->m_args[0].m_value,
                    value, dummies_sharing_actual) &&
                 !may_be_defined_by_procedure(value, call->m_name)) ) {
            ASRUtils::set_by_reference(call->m_args, call->n_args, call->m_name);
            return;
        }
        ASR::expr_t* designator = get_past_view_of_same_rank(value);
        ASR::expr_t* uncast_temporary = copy_value_of_designator(designator,
            "_defined_assignment_value_");
        ASR::expr_t* temporary = match_physical_type_of_actual(uncast_temporary,
            value, ASRUtils::is_elemental(call->m_name));
        call->m_args[1].m_value = temporary;
        if( is_passed_object(*call, 1, value) ) {
            call->m_dt = temporary;
        }
        ASRUtils::set_by_reference(call->m_args, call->n_args, call->m_name);
        if( x.m_value == value || x.m_value == designator ) {
            x.m_value = uncast_temporary;
        }
    }

    void visit_Assignment(const ASR::Assignment_t& x) {
        ASR::Assignment_t& xx = const_cast<ASR::Assignment_t&>(x);
        if ((ASR::is_a<ASR::ComplexRe_t>(*x.m_target) ||
                ASR::is_a<ASR::ComplexIm_t>(*x.m_target)) &&
                ASRUtils::is_array(ASRUtils::expr_type(x.m_target))) {
            simplify_complex_part_array_assignment(xx);
            return;
        }
        if (reuse_pure_calls && !inside_where && !x.m_overloaded &&
                !x.m_move_allocation && ASR::is_a<ASR::Var_t>(*x.m_target)) {
            reuse_pure_array_calls(xx.m_value);
        }
        // A reduction assigned to a scalar is lowered in place
        if (x.m_overloaded == nullptr &&
                !ASRUtils::ElementwiseReduction::is_assigned_by_loop(x.m_target, x.m_value,
                    x.m_overloaded)) {
            hoist_reductions_lowered_to_loop(&xx.m_value);
        }
        // Assigning to `ps(1::2)%y` walks the stride of the section and the
        // stride of the component at once, which the element-wise lowering
        // cannot index. Binding the section to a pointer first leaves a
        // component of an array variable behind.
        if( ASR::is_a<ASR::StructInstanceMember_t>(*xx.m_target) &&
            ASRUtils::is_array(ASRUtils::expr_type(xx.m_target)) ) {
            xx.m_target = bind_struct_member_base_to_pointer(
                xx.m_target, "assignment_target");
        }
        // The same holds for `ps(1::2)%u(2)`, an element of an array
        // component selected out of every element of a section.
        if( ASR::is_a<ASR::ArrayItem_t>(*xx.m_target) &&
            ASRUtils::struct_base_lending_shape(
                ASR::down_cast<ASR::ArrayItem_t>(xx.m_target)) != nullptr ) {
            ASR::ArrayItem_t* target = ASR::down_cast<ASR::ArrayItem_t>(xx.m_target);
            target->m_v = bind_struct_member_base_to_pointer(
                target->m_v, "assignment_target");
        }
        // And for `ps(1::2)%c(2:3)`, the substrings of a character
        // component of every element of a section.
        if( ASR::is_a<ASR::StringSection_t>(*xx.m_target) &&
            ASRUtils::is_array(ASRUtils::expr_type(xx.m_target)) &&
            ASR::is_a<ASR::StructInstanceMember_t>(
                *ASR::down_cast<ASR::StringSection_t>(xx.m_target)->m_arg) ) {
            ASR::StringSection_t* target = ASR::down_cast<ASR::StringSection_t>(xx.m_target);
            target->m_arg = bind_struct_member_base_to_pointer(
                target->m_arg, "assignment_target");
        }
        // And for `s(1::2)(2:3)`, the substrings of the elements of a
        // section. One with a vector subscript is indexed in place.
        if( ASR::is_a<ASR::StringSection_t>(*xx.m_target) &&
            ASRUtils::is_array(ASRUtils::expr_type(xx.m_target)) ) {
            ASR::StringSection_t* target = ASR::down_cast<ASR::StringSection_t>(xx.m_target);
            if( ASR::is_a<ASR::ArraySection_t>(*target->m_arg) &&
                    !ASRUtils::is_array_indexed_with_array_indices(
                        ASR::down_cast<ASR::ArraySection_t>(target->m_arg)) ) {
                target->m_arg = bind_section_to_pointer(target->m_arg,
                    "assignment_target");
            }
        }
        ASR::expr_t* lhs_array_var = nullptr;
        if( ASRUtils::is_array(ASRUtils::expr_type(x.m_target)) ) {
            lhs_array_var = ASRUtils::extract_array_variable(x.m_target);
        }
        lhs_var = lhs_array_var;
        if( !inside_where && xx.m_overloaded == nullptr && !xx.m_move_allocation ) {
            matmul_target_shape_check.clear();
            matmul_into_target = find_matmul_computable_into_target(
                xx.m_target, xx.m_value, matmul_target_shape_check);
            matmul_target = xx.m_target;
            matmul_target_realloc_lhs = xx.m_realloc_lhs;
            // Unless the target is reallocated to the shape of the matmul
            // result, its shape is checked against that of the other
            // operands and of the matmul result before the result is
            // computed into it, as it would be checked against the shape of
            // the value.
            if( !bounds_checking ||
                (ASRUtils::is_allocatable(xx.m_target) &&
                 (realloc_lhs || xx.m_realloc_lhs)) ) {
                matmul_target_shape_check.clear();
            } else if( matmul_target_shape_check.empty() ) {
                matmul_into_target = nullptr;
            }
        }
        target_operands_read_in_place.clear();
        if( lhs_array_var && !inside_where && x.m_overloaded == nullptr &&
            !x.m_move_allocation ) {
            if (disjoint_in_place_assignments != nullptr &&
                    disjoint_in_place_assignments->count(&xx.base) > 0) {
                assignments_reading_target_in_place.insert(&xx.base);
                std::set<ASR::expr_t*> local_sections;
                get_assignment_sections_read_in_place(xx.m_value, local_sections,
                    operations_read_in_place, true);
                for (ASR::expr_t* s : local_sections) {
                    sections_read_in_place.insert(s);
                    target_operands_read_in_place.insert(s);
                }
                std::function<bool(ASR::expr_t*)> collect_leaves = [&](ASR::expr_t* e) -> bool {
                    if (e == nullptr) return true;
                    ASR::expr_t* d = ASRUtils::get_past_array_physical_cast(e);
                    if (!ASRUtils::is_array(ASRUtils::expr_type(d))) return true;
                    if (ASR::is_a<ASR::Var_t>(*d) || ASR::is_a<ASR::StructInstanceMember_t>(*d)) {
                        target_operands_read_in_place.insert(e);
                        target_operands_read_in_place.insert(d);
                        return true;
                    }
                    return ASRUtils::ElementwiseReduction::is_elementwise_operation_of(
                        d, collect_leaves, true, false);
                };
                collect_leaves(xx.m_value);
            } else if (!(bounds_checking && ASRUtils::ElementwiseReduction::
                        is_vector_subscripted_designator(xx.m_target)) &&
                    reads_target_only_in_place(al, xx.m_target, lhs_array_var,
                    xx.m_value, target_operands_read_in_place, dummies_sharing_actual)) {
                assignments_reading_target_in_place.insert(&xx.base);
                get_assignment_sections_read_in_place(xx.m_value, sections_read_in_place,
                    operations_read_in_place, false,
                    !bounds_checking && !ASRUtils::is_allocatable(xx.m_target));
            }
        }
        if( inside_where && where_assignments_in_place != nullptr &&
                where_assignments_in_place->count(&xx.base) > 0 ) {
            add_elementwise_operations(xx.m_value, operations_read_in_place);
        }
        visit_expr(*xx.m_value);
        // Handle case where LHS is StructInstanceMember over an array
        // e.g., res%a = reshape([1.0,2.0,3.0,4.0],[2,2]) where res is an array
        if (ASR::is_a<ASR::StructInstanceMember_t>(*xx.m_target)) {
            ASR::StructInstanceMember_t* sim = ASR::down_cast<ASR::StructInstanceMember_t>(xx.m_target);
            ASR::expr_t* struct_var = sim->m_v;
            // Check if the struct variable is an array
            if (ASRUtils::is_array(ASRUtils::expr_type(struct_var))) {
                // Check if RHS contains operations that need temporaries
                bool needs_temp = false;

                // Check for ArrayReshape
                if (ASR::is_a<ASR::ArrayReshape_t>(*xx.m_value)) {
                    needs_temp = true;
                }
                // Can extend this for other array intrinsics: matmul, transpose, etc.
                if (needs_temp) {
                    std::string name_hint = "_reshape_temp_";
                    ASR::expr_t* temp_var = call_create_and_allocate_temporary_variable(
                        xx.m_value, al, current_body, name_hint, current_scope, exprs_with_target
                    );
                    xx.m_value = temp_var;
                }
            }
        }
        // The reshaped value is a contiguous buffer, which codegen copies
        // into the target's data as is. A target that is an array section
        // (such as `m(:, ::2)`) or not simply contiguous (such as a
        // non-contiguous assumed-shape dummy or array pointer) must be
        // assigned from a temporary, element by element.
        if ((ASR::is_a<ASR::ArraySection_t>(*xx.m_target) ||
             !ASRUtils::is_simply_contiguous(xx.m_target)) &&
                ASR::is_a<ASR::ArrayReshape_t>(*xx.m_value)) {
            std::string name_hint = "_reshape_temp_";
            xx.m_value = call_create_and_allocate_temporary_variable(
                xx.m_value, al, current_body, name_hint, current_scope, exprs_with_target);
        }
        // e.g.; a = [b, a], where 'a' is an allocatable
        if (realloc_lhs && ASR::is_a<ASR::ArrayConstructor_t>(*xx.m_value) &&
            ASRUtils::is_allocatable(xx.m_target)
        ) {
            ASR::symbol_t* target_sym = extract_symbol(xx.m_target);
            bool create_temp_var_for_rhs = false;
            Vec<ASR::expr_t*> array_vars; array_vars.reserve(al, 1);
            ArrayVarCollector array_var_collector(al, array_vars);
            array_var_collector.visit_expr(*xx.m_value);
            // after collecting variables from RHS, we check whether
            // there is any common variable
            for (size_t i=0; i < array_vars.size(); i++) {
                ASR::symbol_t* sym = extract_symbol(array_vars[i]);
                if (sym && sym == target_sym) {
                    create_temp_var_for_rhs = true;
                }
            }
            // An element of the variable, such as `u(i)%arr(j)` in
            // `u(i)%arr = [(u(i)%arr(j), j=1,n)]` (left in a FORALL by
            // implied_do_loops), is read after the reallocation too.
            ASR::symbol_t* target_root = get_root_var(xx.m_target);
            if (target_root &&
                    ASRUtils::expr_references_symbol(xx.m_value, target_root)) {
                create_temp_var_for_rhs = true;
            }

            if (create_temp_var_for_rhs) {
                visit_expr(*xx.m_value);
                std::string name_hint = "_assignment_";
                ASR::expr_t* array_var_temporary = call_create_and_allocate_temporary_variable(xx.m_value, al, current_body, name_hint, current_scope, exprs_with_target);
                xx.m_value = array_var_temporary;
            }
        }
        // F2018 10.2.1.3: the expression is evaluated before an allocated
        // polymorphic variable of another shape or dynamic type is
        // deallocated (array_op inserts the deallocation). A value that
        // array_op would evaluate element by element after that
        // deallocation, and that names the variable or an array pointer
        // (such as an associate name), is evaluated into a temporary first,
        // e.g. `v = g(v)` with an elemental `g`, `u = int(q) + 1` inside
        // `select type (q => u)`, or `v = v(2:3)`. The result of a call to a
        // non-elemental function is already a temporary.
        ASR::ttype_t* target_type = ASRUtils::expr_type(xx.m_target);
        ASR::ttype_t* value_type = ASRUtils::expr_type(xx.m_value);
        ASR::expr_t* value = ASRUtils::get_past_array_physical_cast(xx.m_value);
        if ((realloc_lhs || xx.m_realloc_lhs ||
                ASR::is_a<ASR::StructInstanceMember_t>(*xx.m_target)) &&
            ASRUtils::is_array(target_type) &&
            ASRUtils::is_allocatable(target_type) &&
            ASRUtils::is_class_type(ASRUtils::extract_type(target_type)) &&
            ASRUtils::is_array(value_type) &&
            !ASR::is_a<ASR::Var_t>(*value) &&
            !(ASR::is_a<ASR::FunctionCall_t>(*value) &&
              !ASRUtils::is_elemental(
                  ASR::down_cast<ASR::FunctionCall_t>(value)->m_name)) &&
            can_rhs_refer_to_lhs(al, xx.m_target, xx.m_value, dummies_sharing_actual)) {
            xx.m_value = create_and_allocate_temporary_variable_for_array(
                value, "_assignment_", al, current_body, current_scope,
                exprs_with_target);
        }
        // Handle struct-type RHS that aliases the LHS, e.g.:
        //   chain2%next = chain2
        // where the RHS expression contains the LHS as a sub-component (or
        // shares a root variable with the LHS). Without a temporary, the
        // deep-copy of the RHS into the LHS clobbers parts of the RHS
        // mid-copy (especially via reallocation of nested allocatable
        // components), producing incorrect results / segfaults.
        {
            if (ASRUtils::is_struct(*ASRUtils::expr_type(xx.m_value)) &&
                !ASRUtils::is_array(ASRUtils::expr_type(xx.m_value)) &&
                !ASRUtils::is_array(ASRUtils::expr_type(xx.m_target)) &&
                ASR::is_a<ASR::StructInstanceMember_t>(*xx.m_target)) {
                ASR::symbol_t* lhs_root = get_root_var(xx.m_target);
                ASR::symbol_t* rhs_root = get_root_var(xx.m_value);
                if (lhs_root && rhs_root && lhs_root == rhs_root) {
                    std::string name_hint = "_struct_assign_";
                    ASR::expr_t* struct_var_temporary =
                        create_and_allocate_temporary_variable_for_struct(
                            xx.m_value, name_hint, al, current_body,
                            current_scope, exprs_with_target, realloc_lhs);
                    xx.m_value = struct_var_temporary;
                }
            }
        }
        if( xx.m_overloaded != nullptr &&
                ASR::is_a<ASR::SubroutineCall_t>(*xx.m_overloaded) ) {
            copy_defined_assignment_value_changed_by_call(xx);
        }
        ASR::CallReplacerOnExpressionsVisitor<ArgSimplifier>::visit_Assignment(x);
        lhs_var = nullptr;
        matmul_into_target = nullptr;
        matmul_target = nullptr;
        matmul_target_operand = nullptr;
        target_operands_read_in_place.clear();
    }

    void visit_Where(const ASR::Where_t &x) {
        bool inside_where_copy = inside_where;
        if( !inside_where ) {
            inside_where = true;
            parent_body_for_where = current_body;
        }
        // The mask of a nested construct is evaluated in the loop of the
        // outermost one (see WhereArrayCallOrderer)
        if( inside_where_copy ) {
            add_elementwise_operations(x.m_test, operations_read_in_place);
        } else {
            target_operands_read_in_place.clear();
            get_where_mask_operands_read_in_place(x.m_test, x,
                target_operands_read_in_place);
        }
        Vec<ASR::stmt_t*>* current_body_copy_ = current_body;
        current_body = parent_body_for_where;
        ASR::expr_t** current_expr_copy_86 = current_expr;
        current_expr = const_cast<ASR::expr_t**>(&(x.m_test));
        call_replacer();
        current_expr = current_expr_copy_86;
        if( x.m_test && visit_expr_after_replacement )
        visit_expr(*x.m_test);
        current_body = current_body_copy_;

        ASR::Where_t& xx = const_cast<ASR::Where_t&>(x);
        transform_stmts(xx.m_body, xx.n_body);
        transform_stmts(xx.m_orelse, xx.n_orelse);

        if( !inside_where_copy ) {
            inside_where = false;
            parent_body_for_where = nullptr;
        }
    }

    void visit_Print(const ASR::Print_t& x) {
        ASR::Print_t& xx = const_cast<ASR::Print_t&>(x);
        std::string name_hint = "print";
        if( is_temporary_needed(xx.m_text) ) {
            visit_expr(*xx.m_text);
            ASR::expr_t* array_var_temporary = call_create_and_allocate_temporary_variable(xx.m_text, al, current_body, name_hint, current_scope, exprs_with_target);
            xx.m_text = array_var_temporary;
        } else if( ASRUtils::is_struct(*ASRUtils::expr_type(xx.m_text)) &&
                    !ASR::is_a<ASR::Var_t>(
                        *ASRUtils::get_past_array_physical_cast(xx.m_text)) ) {
            visit_expr(*xx.m_text);
            ASR::expr_t* struct_var_temporary = create_and_allocate_temporary_variable_for_struct(
                ASRUtils::get_past_array_physical_cast(xx.m_text), name_hint, al, current_body,
                current_scope, exprs_with_target, realloc_lhs);
            if( ASR::is_a<ASR::ArrayPhysicalCast_t>(*xx.m_text) ) {
                ASR::ArrayPhysicalCast_t* x_m_values_i = ASR::down_cast<ASR::ArrayPhysicalCast_t>(xx.m_text);
                struct_var_temporary = rebuild_array_physical_cast(
                    al, x_m_values_i, struct_var_temporary);
            }
            xx.m_text = struct_var_temporary;
        } else if( ASR::is_a<ASR::ImpliedDoLoop_t>(*xx.m_text) ) {
            ASR::ImpliedDoLoop_t* implied_do_loop = ASR::down_cast<ASR::ImpliedDoLoop_t>(xx.m_text);
            const Location& loc = xx.m_text->base.loc;
            Vec<ASR::expr_t*> array_con_args; array_con_args.reserve(al, 1);
            array_con_args.push_back(al, xx.m_text);
            Vec<ASR::dimension_t> m_dims; m_dims.reserve(al, 1);
            ASRUtils::ASRBuilder builder(al, loc);
            ASR::dimension_t m_dim; m_dim.loc = loc;
            m_dim.m_start = builder.i32(1);
            m_dim.m_length = ASRUtils::get_ImpliedDoLoop_size(al, implied_do_loop);
            m_dims.push_back(al, m_dim);
            ASR::ttype_t* type = ASRUtils::make_Array_t_util(al, loc,
                implied_do_loop->m_type, m_dims.p, m_dims.size());
            xx.m_text = ASRUtils::EXPR(ASRUtils::make_ArrayConstructor_t_util(al, loc,
                array_con_args.p, array_con_args.size(), type, ASR::arraystorageType::ColMajor));
        } else {
            visit_expr(*xx.m_text);
        }
        CallReplacerOnExpressionsVisitor::visit_Print(x);
    }

    void visit_FileWrite(const ASR::FileWrite_t& x) {
        ASR::FileWrite_t& xx = const_cast<ASR::FileWrite_t&>(x);
        if( xx.m_unit && ASR::is_a<ASR::ArraySection_t>(*xx.m_unit) &&
                xx.m_nml == nullptr ) {
            // An internal file that is an array section is written through a contiguous copy.
            LCOMPILERS_ASSERT(body_after_curr_stmt != nullptr && !inside_where);
            visit_expr(*xx.m_unit);
            ASR::expr_t* section_pointer = create_and_allocate_temporary_variable_for_array(
                xx.m_unit, "_file_write_unit_pointer_", al, current_body, current_scope,
                exprs_with_target, true);
            xx.m_unit = create_and_allocate_temporary_variable_for_array(
                section_pointer, "_file_write_unit_", al, current_body, current_scope,
                exprs_with_target);
            body_after_curr_stmt->push_back(al, ASRUtils::STMT(make_Assignment_t_util(
                al, section_pointer->base.loc, section_pointer, xx.m_unit, nullptr,
                exprs_with_target)));
        }
        visit_IO(xx.m_values, xx.n_values, "file_write");
        CallReplacerOnExpressionsVisitor::visit_FileWrite(x);
    }

    void visit_FileRead(const ASR::FileRead_t& x) {
        // For FileRead, skip ImpliedDoLoop (handled directly in codegen)
        // Process only non-ImpliedDoLoop values through visit_IO. An array
        // real or imaginary part is read in place, as it is assigned.
        Vec<ASR::expr_t*> non_idl_values;
        non_idl_values.reserve(al, x.n_values);
        for (size_t i = 0; i < x.n_values; i++) {
            if ((ASR::is_a<ASR::ComplexRe_t>(*x.m_values[i]) ||
                    ASR::is_a<ASR::ComplexIm_t>(*x.m_values[i])) &&
                    ASRUtils::is_array(ASRUtils::expr_type(x.m_values[i]))) {
                bind_complex_part_target(x.m_values[i]);
            } else if (body_after_curr_stmt != nullptr && !inside_where &&
                    is_definable_array_substring(x.m_values[i])) {
                x.m_values[i] = copy_in_copy_out_expr(x.m_values[i], true, "_file_read_");
            } else if (!ASR::is_a<ASR::ImpliedDoLoop_t>(*x.m_values[i])) {
                non_idl_values.push_back(al, x.m_values[i]);
            }
        }
        if (non_idl_values.size() > 0) {
            ASR::expr_t** vals = non_idl_values.p;
            size_t n = non_idl_values.size();
            visit_IO(vals, n, "file_read");
        }
        CallReplacerOnExpressionsVisitor::visit_FileRead(x);
    }

    void visit_FileInquire(const ASR::FileInquire_t& x) {
        ASR::FileInquire_t& xx = const_cast<ASR::FileInquire_t&>(x);
        for (size_t i = 0; i < xx.n_iolength_vars; i++) {
            if (ASR::is_a<ASR::ImpliedDoLoop_t>(*xx.m_iolength_vars[i])) {
                continue;
            }
            if (is_temporary_needed(xx.m_iolength_vars[i])) {
                visit_expr(*xx.m_iolength_vars[i]);
                xx.m_iolength_vars[i] = call_create_and_allocate_temporary_variable(
                    xx.m_iolength_vars[i], al, current_body, "file_inquire",
                    current_scope, exprs_with_target);
            } else if (ASRUtils::is_struct(*ASRUtils::expr_type(xx.m_iolength_vars[i])) &&
                       !is_directly_addressable_expr(xx.m_iolength_vars[i])) {
                visit_expr(*xx.m_iolength_vars[i]);
                ASR::expr_t* struct_var_temporary = create_and_allocate_temporary_variable_for_struct(
                    ASRUtils::get_past_array_physical_cast(xx.m_iolength_vars[i]), "file_inquire", al,
                    current_body, current_scope, exprs_with_target, realloc_lhs);
                if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*xx.m_iolength_vars[i])) {
                    ASR::ArrayPhysicalCast_t* item = ASR::down_cast<ASR::ArrayPhysicalCast_t>(xx.m_iolength_vars[i]);
                    struct_var_temporary = rebuild_array_physical_cast(
                        al, item, struct_var_temporary);
                }
                xx.m_iolength_vars[i] = struct_var_temporary;
            }
        }
        CallReplacerOnExpressionsVisitor::visit_FileInquire(x);
    }

    void visit_StringFormat(const ASR::StringFormat_t& x) {
        ASR::StringFormat_t& xx = const_cast<ASR::StringFormat_t&>(x);
        visit_IO(xx.m_args, xx.n_args, "string_format");
        CallReplacerOnExpressionsVisitor::visit_StringFormat(x);
    }

    // Checks that the shape of `matmul_target` is that of the result of
    // `matmul`, which is computed into it: the helper that computes it does
    // not check that the target is not larger, and reports a smaller one as
    // an index out of bounds of its internal result. The extents of the
    // result are those of the operands; the target, relocated to `matmul`,
    // stands for the result in the diagnostic.
    ASR::stmt_t* make_matmul_result_shape_check(ASR::IntrinsicArrayFunction_t* matmul) {
        const Location& loc = matmul->base.base.loc;
        ASRUtils::ExprStmtDuplicator duplicator(al);
        ASR::ttype_t* int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        auto extent = [&](ASR::expr_t* array, int64_t dim) {
            return ASRUtils::EXPR(ASR::make_ArraySize_t(al, loc,
                duplicator.duplicate_expr(array),
                ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, dim, int32_type)),
                int32_type, nullptr));
        };
        ASR::expr_t* matrix_a = matmul->m_args[0];
        ASR::expr_t* matrix_b = matmul->m_args[1];
        // The operand and its dimension that give each extent of the result.
        // overload_id: 3 = A*B, 4 = A*B^T, 5 = A^T*B, 6 = A^T*B^T.
        int64_t oid = matmul->m_overload_id;
        int64_t dim_a = (oid == 5 || oid == 6) ? 2 : 1;
        int64_t dim_b = (oid == 4 || oid == 6) ? 1 : 2;
        std::vector<std::pair<ASR::expr_t*, int64_t>> result_extents;
        if( ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(matrix_a)) == 2 ) {
            result_extents.push_back({matrix_a, dim_a});
        }
        if( ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(matrix_b)) == 2 ) {
            result_extents.push_back({matrix_b, dim_b});
        }
        Vec<ASR::array_extent_check_t> checks;
        checks.reserve(al, result_extents.size());
        for( size_t i = 0; i < result_extents.size(); i++ ) {
            ASR::array_extent_check_t check;
            check.loc = loc;
            check.m_left = 0;
            check.m_right = 1;
            check.m_dim = i + 1;
            check.m_left_extent = extent(matmul_target, i + 1);
            check.m_right_extent = extent(result_extents[i].first,
                result_extents[i].second);
            checks.push_back(al, check);
        }
        ASR::expr_t* result = duplicator.duplicate_expr(matmul_target);
        result->base.loc = loc;
        Vec<ASR::expr_t*> components;
        components.reserve(al, 1);
        components.push_back(al, result);
        return ASRUtils::STMT(ASR::make_DebugCheckArrayBounds_t(al, loc,
            duplicator.duplicate_expr(matmul_target), components.p,
            components.size(), checks.p, checks.size(), false, false));
    }

    ASR::expr_t* visit_BinOp_expr(ASR::expr_t* expr, const std::string& name_hint, ASR::exprType allowed_expr) {
        if (sections_read_in_place.count(expr) > 0) {
            return expr;
        }
        // An operation that the loop of a WHERE construct evaluates element
        // by element (see add_elementwise_operations)
        if (inside_where && operations_read_in_place.count(
                ASRUtils::get_past_array_physical_cast(expr)) > 0) {
            return expr;
        }
        if (reads_elementwise_operands_in_place(allowed_expr) &&
                !ASR::is_a<ASR::ArraySection_t>(
                    *ASRUtils::get_past_array_physical_cast(expr)) &&
                target_operands_read_in_place.count(expr) > 0) {
            return expr;
        }
        if( expr == matmul_target_operand ) {
            return expr;
        }
        if( expr == matmul_into_target ) {
            // `z = matmul(x, w) + b` becomes `z = matmul(x, w); z = z + b`,
            // see find_matmul_computable_into_target.
            visit_expr(*expr);
            ASRUtils::ExprStmtDuplicator duplicator(al);
            if( !matmul_target_shape_check.empty() ) {
                Vec<ASR::expr_t*> operands;
                operands.reserve(al, matmul_target_shape_check.size());
                for( ASR::expr_t* operand: matmul_target_shape_check ) {
                    operands.push_back(al, duplicator.duplicate_expr(operand));
                }
                current_body->push_back(al, PassUtils::make_DebugCheckArrayBounds(al,
                    expr->base.loc, duplicator.duplicate_expr(matmul_target),
                    operands, false));
                current_body->push_back(al, make_matmul_result_shape_check(
                    ASR::down_cast<ASR::IntrinsicArrayFunction_t>(expr)));
            }
            ASR::expr_t* target = duplicator.duplicate_expr(matmul_target);
            exprs_with_target[expr] = std::make_pair(target, targetType::OriginalTarget);
            current_body->push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                al, expr->base.loc, target, expr, nullptr,
                matmul_target_realloc_lhs, false)));
            matmul_into_target = nullptr;
            matmul_target_operand = duplicator.duplicate_expr(matmul_target);
            return matmul_target_operand;
        }
        bool readonly_member_in_place = false;
        if (in_readonly_reduction && reads_elementwise_operands_in_place(allowed_expr)) {
            ASR::expr_t* unwrapped = ASRUtils::get_past_array_physical_cast(expr);
            if (ASR::is_a<ASR::StructInstanceMember_t>(*unwrapped)) {
                auto* sm = ASR::down_cast<ASR::StructInstanceMember_t>(unwrapped);
                ASR::ttype_t* et = ASRUtils::expr_type(expr);
                if (!ASRUtils::is_array(ASRUtils::expr_type(sm->m_v)) &&
                        !ASRUtils::is_character(*et) &&
                        !ASRUtils::is_struct(*et)) {
                    readonly_member_in_place = true;
                }
            }
        }
        if (ASRUtils::is_array(ASRUtils::expr_type(expr)) &&
            !readonly_member_in_place &&
            !(reads_elementwise_operands_in_place(allowed_expr) &&
                (ASR::is_a<ASR::ArrayBroadcast_t>(*expr) ||
                 is_vectorise_able(expr, inside_where && !in_non_elemental_call))) &&
            (expr->type != allowed_expr)
        ) {
            bool prev_non_elemental = in_non_elemental_call;
            if (inside_where) {
                in_non_elemental_call = true;
            }
            visit_expr(*expr);
            in_non_elemental_call = prev_non_elemental;
            ASR::expr_t* array_var_temporary = call_create_and_allocate_temporary_variable(expr, al, current_body, name_hint, current_scope, exprs_with_target);
            return array_var_temporary;
        } else if( ASRUtils::is_struct(*ASRUtils::expr_type(expr)) &&
                    !ASR::is_a<ASR::Var_t>(
                        *ASRUtils::get_past_array_physical_cast(expr)) ) {
            visit_expr(*expr);
            ASR::expr_t* struct_var_temporary = create_and_allocate_temporary_variable_for_struct(
                ASRUtils::get_past_array_physical_cast(expr), name_hint, al, current_body,
                current_scope, exprs_with_target, realloc_lhs);
            if( ASR::is_a<ASR::ArrayPhysicalCast_t>(*expr) ) {
                ASR::ArrayPhysicalCast_t* x_m_values_i = ASR::down_cast<ASR::ArrayPhysicalCast_t>(expr);
                struct_var_temporary = rebuild_array_physical_cast(
                    al, x_m_values_i, struct_var_temporary);
            }
            return struct_var_temporary;
        } else {
            return expr;
        }
    }

    template <typename T>
    bool visit_BinOpUtil(T* binop, const std::string& name_hint,
        std::pair<ASR::expr_t*, ASR::expr_t*>& left_right, ASR::exprType allowed_expr) {
        if( ASRUtils::is_simd_array(binop->m_type) ) {
            return false;
        }
        ASR::expr_t* left = visit_BinOp_expr(binop->m_left, name_hint + "_left_", allowed_expr);
        ASR::expr_t* right = visit_BinOp_expr(binop->m_right, name_hint + "_right_", allowed_expr);
        left_right = std::make_pair(left, right);
        return true;
    }

    template <typename T>
    void rebind_BinOp_shape(T& x) {
        ASR::expr_t* args[] = {x.m_left, x.m_right};
        x.m_type = rebind_prepared_elemental_shape(al, x.m_type, args, 2);
    }

    void visit_IntegerBinOp(const ASR::IntegerBinOp_t& x) {
        ASR::IntegerBinOp_t& xx = const_cast<ASR::IntegerBinOp_t&>(x);
        std::pair<ASR::expr_t*, ASR::expr_t*> binop;
        if( !visit_BinOpUtil(&xx, "integer_binop", binop, ASR::exprType::IntegerBinOp) ) {
            return ;
        }
        xx.m_left = binop.first;
        xx.m_right = binop.second;
        CallReplacerOnExpressionsVisitor::visit_IntegerBinOp(x);
        rebind_BinOp_shape(xx);
    }

    void visit_RealBinOp(const ASR::RealBinOp_t& x) {
        ASR::RealBinOp_t& xx = const_cast<ASR::RealBinOp_t&>(x);
        std::pair<ASR::expr_t*, ASR::expr_t*> binop;
        if( !visit_BinOpUtil(&xx, "real_binop", binop, ASR::exprType::RealBinOp) ) {
            return ;
        }
        xx.m_left = binop.first;
        xx.m_right = binop.second;
        CallReplacerOnExpressionsVisitor::visit_RealBinOp(x);
        rebind_BinOp_shape(xx);
    }

    void visit_ComplexBinOp(const ASR::ComplexBinOp_t& x) {
        ASR::ComplexBinOp_t& xx = const_cast<ASR::ComplexBinOp_t&>(x);
        std::pair<ASR::expr_t*, ASR::expr_t*> binop;
        if( !visit_BinOpUtil(&xx, "complex_binop", binop, ASR::exprType::ComplexBinOp) ) {
            return ;
        }
        xx.m_left = binop.first;
        xx.m_right = binop.second;
        CallReplacerOnExpressionsVisitor::visit_ComplexBinOp(x);
        rebind_BinOp_shape(xx);
    }

    void visit_UnsignedIntegerBinOp(const ASR::UnsignedIntegerBinOp_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<ArgSimplifier>::visit_UnsignedIntegerBinOp(x);
        rebind_BinOp_shape(const_cast<ASR::UnsignedIntegerBinOp_t&>(x));
    }

    void visit_LogicalBinOp(const ASR::LogicalBinOp_t& x) {
        ASR::LogicalBinOp_t& xx = const_cast<ASR::LogicalBinOp_t&>(x);
        std::pair<ASR::expr_t*, ASR::expr_t*> binop;
        if( !visit_BinOpUtil(&xx, "logical_binop", binop, ASR::exprType::LogicalBinOp) ) {
            return ;
        }
        xx.m_left = binop.first;
        xx.m_right = binop.second;
        CallReplacerOnExpressionsVisitor::visit_LogicalBinOp(x);
        rebind_BinOp_shape(xx);
    }

    void visit_LogicalNot(const ASR::LogicalNot_t& x) {
        ASR::LogicalNot_t& xx = const_cast<ASR::LogicalNot_t&>(x);
        xx.m_arg = visit_BinOp_expr(x.m_arg, "logical_not_", ASR::exprType::LogicalNot);
        CallReplacerOnExpressionsVisitor::visit_LogicalNot(x);
        xx.m_type = rebind_prepared_elemental_shape(al, xx.m_type, &xx.m_arg, 1);
    }

    void visit_RealUnaryMinus(const ASR::RealUnaryMinus_t& x) {
        ASR::RealUnaryMinus_t& xx = const_cast<ASR::RealUnaryMinus_t&>(x);
        // Replace only when the x.m_arg i.e., the operand of RealUnaryMinus
        // must need evaluation. For example -some_function_call, here some_function_call
        // needs temporary if it is non-elemental and returns an array. -(a + b) doesn't
        // need a temporary because it can be vectorised as -(a(i) + b(i))
        if( !is_vectorise_able(xx.m_arg, inside_where && !in_non_elemental_call) ) {
            xx.m_arg = visit_BinOp_expr(x.m_arg, "real_unary_minus_", ASR::exprType::RealUnaryMinus);
        }
        CallReplacerOnExpressionsVisitor::visit_RealUnaryMinus(x);
        xx.m_type = rebind_prepared_elemental_shape(al, xx.m_type, &xx.m_arg, 1);
    }

    void visit_IntegerUnaryMinus(const ASR::IntegerUnaryMinus_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<ArgSimplifier>::visit_IntegerUnaryMinus(x);
        auto& xx = const_cast<ASR::IntegerUnaryMinus_t&>(x);
        xx.m_type = rebind_prepared_elemental_shape(al, xx.m_type, &xx.m_arg, 1);
    }

    void visit_ComplexUnaryMinus(const ASR::ComplexUnaryMinus_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<ArgSimplifier>::visit_ComplexUnaryMinus(x);
        auto& xx = const_cast<ASR::ComplexUnaryMinus_t&>(x);
        xx.m_type = rebind_prepared_elemental_shape(al, xx.m_type, &xx.m_arg, 1);
    }

    void visit_Cast(const ASR::Cast_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<ArgSimplifier>::visit_Cast(x);
        auto& xx = const_cast<ASR::Cast_t&>(x);
        xx.m_type = rebind_prepared_elemental_shape(al, xx.m_type, &xx.m_arg, 1);
    }

    void visit_RealCompare(const ASR::RealCompare_t& x) {
        ASR::RealCompare_t& xx = const_cast<ASR::RealCompare_t&>(x);
        std::pair<ASR::expr_t*, ASR::expr_t*> binop;
        if( !visit_BinOpUtil(&xx, "real_compare", binop, ASR::exprType::RealCompare) ) {
            return ;
        }
        xx.m_left = binop.first;
        xx.m_right = binop.second;
        CallReplacerOnExpressionsVisitor::visit_RealCompare(x);
        rebind_BinOp_shape(xx);
    }

    void visit_IntegerCompare(const ASR::IntegerCompare_t& x) {
        ASR::IntegerCompare_t& xx = const_cast<ASR::IntegerCompare_t&>(x);
        std::pair<ASR::expr_t*, ASR::expr_t*> binop;
        if( !visit_BinOpUtil(&xx, "integer_compare", binop, ASR::exprType::IntegerCompare) ) {
            return ;
        }
        xx.m_left = binop.first;
        xx.m_right = binop.second;
        CallReplacerOnExpressionsVisitor::visit_IntegerCompare(x);
        rebind_BinOp_shape(xx);
    }

    void visit_StringCompare(const ASR::StringCompare_t& x) {
        ASR::StringCompare_t& xx = const_cast<ASR::StringCompare_t&>(x);
        std::pair<ASR::expr_t*, ASR::expr_t*> binop;
        if( !visit_BinOpUtil(&xx, "string_compare", binop, ASR::exprType::StringCompare) ) {
            return ;
        }
        xx.m_left = binop.first;
        xx.m_right = binop.second;
        CallReplacerOnExpressionsVisitor::visit_StringCompare(x);
        rebind_BinOp_shape(xx);
    }

    void visit_ComplexCompare(const ASR::ComplexCompare_t& x) {
        ASR::ComplexCompare_t& xx = const_cast<ASR::ComplexCompare_t&>(x);
        std::pair<ASR::expr_t*, ASR::expr_t*> binop;
        if( !visit_BinOpUtil(&xx, "complex_compare", binop, ASR::exprType::ComplexCompare) ) {
            return ;
        }
        xx.m_left = binop.first;
        xx.m_right = binop.second;
        CallReplacerOnExpressionsVisitor::visit_ComplexCompare(x);
        rebind_BinOp_shape(xx);
    }

    void visit_LogicalCompare(const ASR::LogicalCompare_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<ArgSimplifier>::visit_LogicalCompare(x);
        rebind_BinOp_shape(const_cast<ASR::LogicalCompare_t&>(x));
    }

    void visit_UnsignedIntegerCompare(const ASR::UnsignedIntegerCompare_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<ArgSimplifier>::visit_UnsignedIntegerCompare(x);
        rebind_BinOp_shape(const_cast<ASR::UnsignedIntegerCompare_t&>(x));
    }

    template <typename T>
    void visit_TypeConstructor(const T& x, const std::string& name_hint) {
        Vec<ASR::expr_t*> x_m_args; x_m_args.reserve(al, x.n_args);
        traverse_args(x_m_args, x.m_args, x.n_args, name_hint);
        T& xx = const_cast<T&>(x);
        xx.m_args = x_m_args.p;
        xx.n_args = x_m_args.size();
    }

    void visit_EnumConstructor(const ASR::EnumConstructor_t& x) {
        visit_TypeConstructor(x, std::string("_enum_type_constructor_") +
            ASRUtils::symbol_name(x.m_dt_sym));
    }

    void visit_UnionConstructor(const ASR::UnionConstructor_t& x) {
        visit_TypeConstructor(x, std::string("_union_type_constructor_") +
            ASRUtils::symbol_name(x.m_dt_sym));
    }

    void visit_TypeInquiry(const ASR::TypeInquiry_t& x) {
        Vec<ASR::expr_t*> x_m_args_; x_m_args_.reserve(al, 1);
        x_m_args_.push_back(al, x.m_arg);
        Vec<ASR::expr_t*> x_m_args; x_m_args.reserve(al, 1);
        traverse_args(x_m_args, x_m_args_.p, x_m_args_.size(), std::string("_type_inquiry_"));
        ASR::TypeInquiry_t& xx = const_cast<ASR::TypeInquiry_t&>(x);
        xx.m_arg = x_m_args[0];
    }

    void visit_ArrayConstructor(const ASR::ArrayConstructor_t& x) {
        bool prev_non_elemental = in_non_elemental_call;
        in_non_elemental_call = true;
        Vec<ASR::expr_t*> x_m_args; x_m_args.reserve(al, x.n_args);
        traverse_args(x_m_args, x.m_args, x.n_args, std::string("_array_constructor_"));
        ASR::ArrayConstructor_t& xx = const_cast<ASR::ArrayConstructor_t&>(x);
        xx.m_args = x_m_args.p;
        xx.n_args = x_m_args.size();
        in_non_elemental_call = prev_non_elemental;
    }

    template <typename T>
    void visit_IntrinsicCall(const T& x, const std::string& name_hint) {
        std::vector<ASR::expr_t*> original_args;
        for (size_t i = 0; i < x.n_args; i++) {
            original_args.push_back(x.m_args[i]);
        }
        Vec<ASR::expr_t*> x_m_args; x_m_args.reserve(al, x.n_args);
        traverse_args(x_m_args, x.m_args, x.n_args, name_hint);
        T& xx = const_cast<T&>(x);
        xx.m_args = x_m_args.p;
        xx.n_args = x_m_args.size();
        xx.m_type = rebind_prepared_actuals_in_type(al, x.m_type,
            original_args, xx.m_args);
    }

    void visit_IntrinsicImpureFunction(const ASR::IntrinsicImpureFunction_t& x) {
        bool prev_non_elemental = in_non_elemental_call;
        in_non_elemental_call = true;
        if (ASRUtils::IntrinsicImpureFunctionRegistry::has_side_effects(
                x.m_impure_intrinsic_id)) {
            std::string name_hint = "_intrinsic_impure_function_" +
                ASRUtils::get_impure_intrinsic_name(x.m_impure_intrinsic_id);
            Vec<ASR::expr_t*> x_m_args; x_m_args.reserve(al, x.n_args);
            for (size_t i = 0; i < x.n_args; i++) {
                if (body_after_curr_stmt != nullptr && !inside_where &&
                    is_strided_struct_designator(x.m_args[i])) {
                    x_m_args.push_back(al, copy_in_copy_out_expr(x.m_args[i], true, name_hint));
                    continue;
                }
                traverse_args(x_m_args, x.m_args + i, 1, name_hint, true);
            }
            ASR::IntrinsicImpureFunction_t& xx = const_cast<ASR::IntrinsicImpureFunction_t&>(x);
            xx.m_args = x_m_args.p;
            xx.n_args = x_m_args.size();
            in_non_elemental_call = prev_non_elemental;
            return;
        }
        ASR::CallReplacerOnExpressionsVisitor<ArgSimplifier>::visit_IntrinsicImpureFunction(x);
        in_non_elemental_call = prev_non_elemental;
    }

    void visit_IntrinsicImpureSubroutine(const ASR::IntrinsicImpureSubroutine_t& x) {
        // Argument `to` in `move_alloc` can be an unallocated struct type variable, so creating a
        // temporary and assigning `to` to it will lead to a segfault during deepcopying the values.
        // Hence, skip creating temporaries for `move_alloc` arguments and pass directly. 
        // This also saves an extra overhead of copying back the allocated pointers from the temporary 
        // to the actual variable.
        // Please see `integration_tests/derived_types_78.f90` for an example.
        if (ASRUtils::get_intrinsic_subroutine_name(x.m_sub_intrinsic_id) == "MoveAlloc") {
            return;
        }
        std::string name_hint = "_intrinsic_impure_subroutine_" +
            ASRUtils::get_intrinsic_subroutine_name(x.m_sub_intrinsic_id);
        Vec<ASR::expr_t*> x_m_args; x_m_args.reserve(al, x.n_args);
        for( size_t i = 0; i < x.n_args; i++ ) {
            // The coarray pass reads a coindexed argument into a temporary,
            // and writes it back when the intrinsic defines it.
            if( ASR::is_a<ASR::CoarrayRef_t>(*x.m_args[i]) ) {
                x_m_args.push_back(al, x.m_args[i]);
                continue;
            }
            // A strided designator, such as `w%y` or `a%u(1)`, is passed as a
            // contiguous copy, which is copied back when the intrinsic
            // defines the argument, as in `call random_number(a%u(1))`.
            // Inside a WHERE the per-statement list belongs to the enclosing
            // construct, so the copy-out would land after the whole WHERE.
            if( body_after_curr_stmt != nullptr && !inside_where &&
                is_strided_struct_designator(x.m_args[i]) &&
                !ASRUtils::IntrinsicImpureSubroutineRegistry::is_intent_in_argument(x, i) ) {
                x_m_args.push_back(al, copy_in_copy_out_expr(x.m_args[i], true, name_hint));
                continue;
            }
            traverse_args(x_m_args, x.m_args + i, 1, name_hint);
        }
        ASR::IntrinsicImpureSubroutine_t& xx = const_cast<ASR::IntrinsicImpureSubroutine_t&>(x);
        xx.m_args = x_m_args.p;
        xx.n_args = x_m_args.size();
    }

    void visit_IntrinsicElementalFunction(const ASR::IntrinsicElementalFunction_t& x) {
        if (!ASRUtils::is_value_constant(x.m_value)) {   // Only simplify runtime function's args
            // array_op indexes an elemental intrinsic's operands alongside
            // its result. Leave intrinsic array expressions in place, just
            // as for reduction operands, but keep function calls materialized.
            // WHERE has its own rules for evaluating masked operands.
            // LHS reallocation must still be able to recover the operand's shape.
            // A pointer or storage-associated target may overlap another name
            // in the value, which the ordinary self-reference check cannot see.
            bool unaliased_target = lhs_var == nullptr ||
                (ASR::is_a<ASR::Var_t>(*lhs_var) && is_unaliased_variable(
                    ASR::down_cast<ASR::Var_t>(lhs_var)->m_v));
            // Mutating list intrinsics have no result type to inspect.
            // Inside WHERE, unaliased elementwise operands stay in place so they
            // are not hoisted before the WHERE construct (which would read
            // stale values from earlier statements in the WHERE block and
            // evaluate masked-out elements).
            if (unaliased_target && x.m_type != nullptr &&
                    ASRUtils::ElementwiseReduction::is_elementwise_operation(
                    const_cast<ASR::expr_t*>(&x.base))) {
                for (size_t i = 0; i < x.n_args; i++) {
                    if (x.m_args[i] != nullptr &&
                            ASRUtils::ElementwiseReduction::is_elementwise_operation(x.m_args[i]) &&
                            (inside_where ||
                             ASRUtils::get_expr_size_expr(
                                ASRUtils::get_past_array_physical_cast(x.m_args[i])) != nullptr)) {
                        operations_read_in_place.insert(
                            ASRUtils::get_past_array_physical_cast(x.m_args[i]));
                    }
                }
            }
            if (inside_where && !in_non_elemental_call && x.m_type != nullptr &&
                    ASRUtils::is_array(x.m_type)) {
                for (size_t i = 0; i < x.n_args; i++) {
                    if (x.m_args[i] != nullptr) {
                        ASR::expr_t* arg = ASRUtils::get_past_array_physical_cast(x.m_args[i]);
                        if (ASRUtils::is_array(ASRUtils::expr_type(arg)) &&
                                is_vectorise_able(arg, true)) {
                            operations_read_in_place.insert(arg);
                        }
                    }
                }
            }
            visit_IntrinsicCall(x, "_intrinsic_elemental_function_" +
                ASRUtils::get_intrinsic_name(x.m_intrinsic_id));
            auto& xx = const_cast<ASR::IntrinsicElementalFunction_t&>(x);
            xx.m_type = rebind_prepared_elemental_shape(al, xx.m_type,
                xx.m_args, xx.n_args);
        }
    }

    void visit_IntrinsicArrayFunction(const ASR::IntrinsicArrayFunction_t& x) {
        bool prev_non_elemental = in_non_elemental_call;
        in_non_elemental_call = true;
        ASR::IntrinsicArrayFunction_t& xx = const_cast<ASR::IntrinsicArrayFunction_t&>(x);
        if (is_reduction_lowered_to_loop(&xx.base, exprs_with_target)) {
            // array_op accumulates the elements of an elementwise operand
            // in a loop, so the operand is prepared in place, as the value
            // of an array assignment is, not evaluated into a temporary.
            // The loop indexes its sections through their base arrays.
            get_sections_read_in_place(&xx, sections_read_in_place,
                operations_read_in_place, true);
            std::string name_hint = "_intrinsic_array_function_" +
                ASRUtils::get_array_intrinsic_name(x.m_arr_intrinsic_id);
            Vec<ASR::expr_t*> x_m_args; x_m_args.reserve(al, x.n_args);
            for (size_t i = 0; i < x.n_args; i++) {
                if (x.m_args[i] != nullptr &&
                        ASRUtils::ElementwiseReduction::is_elementwise_operation(x.m_args[i])) {
                    // A nested reduction is a scalar operand, evaluated once
                    hoist_reductions_lowered_to_loop(&xx.m_args[i]);
                    bool prev_readonly = in_readonly_reduction;
                    in_readonly_reduction = true;
                    visit_expr(*x.m_args[i]);
                    in_readonly_reduction = prev_readonly;
                    x_m_args.push_back(al, x.m_args[i]);
                } else {
                    traverse_args(x_m_args, x.m_args + i, 1, name_hint);
                }
            }
            xx.m_args = x_m_args.p;
            xx.n_args = x_m_args.size();
            in_non_elemental_call = prev_non_elemental;
            return;
        }
        if (!ASRUtils::is_value_constant(x.m_value)) {   // Only simplify runtime function's args
            visit_IntrinsicCall(x, "_intrinsic_array_function_" +
                ASRUtils::get_array_intrinsic_name(x.m_arr_intrinsic_id));
        }
        in_non_elemental_call = prev_non_elemental;
        int dim_arg_idx = ASRUtils::IntrinsicArrayFunctionRegistry::get_dim_arg_index(
            static_cast<ASRUtils::IntrinsicArrayFunctions>(x.m_arr_intrinsic_id));
        if( dim_arg_idx >= 1 &&
            (size_t) dim_arg_idx < x.n_args && x.m_args[dim_arg_idx] != nullptr &&
            ASRUtils::is_array(x.m_type) ) {
            Vec<ASR::dimension_t> dims;
            diag::Diagnostics diags;
            ASRUtils::ArrIntrinsic::fill_dimensions_for_ArrIntrinsic(
                al, ASRUtils::extract_n_dims_from_ttype(x.m_type), x.m_args[0],
                x.m_args[dim_arg_idx], diags, !ASRUtils::is_value_constant(x.m_args[dim_arg_idx]), dims);
            xx.m_type = ASRUtils::duplicate_type(al, x.m_type, &dims,
                ASR::array_physical_typeType::DescriptorArray, true);
        }
    }

    template <typename T>
    void rebind_and_simplify_call_arg_cast_dims(T& xx) {
        if (!current_scope) {
            return;
        }
        ASR::symbol_t* callee = ASRUtils::symbol_get_past_external(xx.m_name);
        ASR::FunctionType_t* func_type = nullptr;
        if (ASR::is_a<ASR::Function_t>(*callee) ||
            ASR::is_a<ASR::StructMethodDeclaration_t>(*callee) ||
            ASR::is_a<ASR::Variable_t>(*callee)) {
            if (ASR::Function_t* func = ASRUtils::get_function(callee)) {
                func_type = ASRUtils::get_FunctionType(*func);
            }
        }

        for (size_t i = 0; i < xx.n_args; i++) {
            if (!xx.m_args[i].m_value ||
                !ASR::is_a<ASR::ArrayPhysicalCast_t>(*xx.m_args[i].m_value)) {
                continue;
            }
            ASR::ArrayPhysicalCast_t* cast =
                ASR::down_cast<ASR::ArrayPhysicalCast_t>(xx.m_args[i].m_value);
            if (!ASRUtils::is_array(cast->m_type)) {
                continue;
            }

            // Re-instantiate dependent dummy dimensions in cast->m_type from
            // the callee's FunctionType using the prepared actuals so that
            // cast->m_type does not keep stale copies of pre-simplification
            // sections or array expressions.
            if (func_type && i < func_type->n_arg_types &&
                ASRUtils::is_array(func_type->m_arg_types[i]) &&
                (!ASRUtils::is_pointer(ASRUtils::type_get_past_allocatable(
                    ASRUtils::expr_type(cast->m_arg))) ||
                 // rebuild_array_physical_cast keeps constant extents, so the
                 // length of a character dummy has to be rebound here.
                 ASRUtils::is_fixed_size_array(ASRUtils::type_get_past_allocatable_pointer(
                    func_type->m_arg_types[i])))) {
                ASR::ttype_t* orig_t = ASRUtils::type_get_past_allocatable_pointer(
                    func_type->m_arg_types[i]);
                ASR::ttype_t* cast_t = ASRUtils::type_get_past_allocatable_pointer(
                    cast->m_type);
                ASR::Array_t* orig_arg_array_t = ASR::is_a<ASR::Array_t>(*orig_t)
                    ? ASR::down_cast<ASR::Array_t>(orig_t) : nullptr;
                ASR::Array_t* cast_array_t = ASR::is_a<ASR::Array_t>(*cast_t)
                    ? ASR::down_cast<ASR::Array_t>(cast_t) : nullptr;
                if (orig_arg_array_t && cast_array_t &&
                    orig_arg_array_t->n_dims == cast_array_t->n_dims &&
                    orig_arg_array_t->m_physical_type != ASR::array_physical_typeType::AssumedRankArray) {
                    // The declared length of a character dummy is rebound like
                    // its extents.
                    ASR::expr_t* string_length = ASRUtils::get_sequence_dummy_string_length(
                        ASRUtils::expr_type(cast->m_arg), func_type->m_arg_types[i],
                        cast->m_new);
                    class CheckFunctionParams: public ASR::BaseWalkVisitor<CheckFunctionParams> {
                    public:
                        ASR::call_arg_t* args;
                        size_t n_args;
                        bool found = false;
                        bool missing_arg = false;
                        CheckFunctionParams(ASR::call_arg_t* args_, size_t n_args_)
                            : args(args_), n_args(n_args_) {}
                        void visit_FunctionParam(const ASR::FunctionParam_t& fp) {
                            found = true;
                            if (fp.m_param_number < 0 ||
                                static_cast<size_t>(fp.m_param_number) >= n_args ||
                                !args[fp.m_param_number].m_value) {
                                missing_arg = true;
                            }
                        }
                    } check_fp(xx.m_args, xx.n_args);
                    for (size_t d = 0; d < orig_arg_array_t->n_dims; d++) {
                        if (orig_arg_array_t->m_dims[d].m_start) {
                            check_fp.visit_expr(*orig_arg_array_t->m_dims[d].m_start);
                        }
                        if (orig_arg_array_t->m_dims[d].m_length) {
                            check_fp.visit_expr(*orig_arg_array_t->m_dims[d].m_length);
                        }
                    }
                    if (string_length != nullptr) {
                        check_fp.visit_expr(*string_length);
                    }
                    if (check_fp.found && !check_fp.missing_arg) {
                        Vec<ASR::dimension_t> dims;
                        dims.from_pointer_n_copy(al, orig_arg_array_t->m_dims, orig_arg_array_t->n_dims);
                        ASRUtils::ReplaceFunctionParamWithArg r(al, xx.m_args, xx.n_args);
                        SetChar temp_deps;
                        temp_deps.reserve(al, 1);
                        ASRUtils::CheckSymbolReplacer c(al, current_scope, temp_deps);
                        ASRUtils::ExprStmtDuplicator dup(al);
                        dup.allow_procedure_calls = true;
                        dup.success = true;
                        class NormalizeCastDims: public ASR::BaseExprReplacer<NormalizeCastDims> {
                            Allocator& al;
                        public:
                            NormalizeCastDims(Allocator& al_): al(al_) {}
                            void replace_ArrayPhysicalCast(ASR::ArrayPhysicalCast_t* c_node) {
                                ASR::BaseExprReplacer<NormalizeCastDims>::replace_ArrayPhysicalCast(c_node);
                                *this->current_expr = rebuild_array_physical_cast(al, c_node);
                            }
                        } norm(al);
                        bool valid = true;
                        for (size_t d = 0; d < dims.size(); d++) {
                            dims.p[d].loc = cast->base.base.loc;
                            if (dims[d].m_length == nullptr && dims[d].m_start == nullptr) {
                                if (cast->m_new == ASR::array_physical_typeType::DescriptorArray) {
                                    valid = false;
                                    break;
                                }
                                continue;
                            }
                            if (dims[d].m_length) {
                                ASR::expr_t* repl = r.replace_FunctionParam_with_arg(dims[d].m_length);
                                dims.p[d].m_length = (repl == dims[d].m_length)
                                    ? dup.duplicate_expr(repl) : repl;
                                norm.current_expr = &dims.p[d].m_length;
                                norm.replace_expr(dims.p[d].m_length);
                            }
                            if (dims[d].m_start) {
                                ASR::expr_t* repl = r.replace_FunctionParam_with_arg(dims[d].m_start);
                                dims.p[d].m_start = (repl == dims[d].m_start)
                                    ? dup.duplicate_expr(repl) : repl;
                                norm.current_expr = &dims.p[d].m_start;
                                norm.replace_expr(dims.p[d].m_start);
                            }
                            valid = c.check_and_update_symbols(dims[d].m_length) &&
                                    c.check_and_update_symbols(dims[d].m_start) &&
                                    !ASRUtils::has_unbounded_pointer_array_item(dims[d].m_length) &&
                                    !ASRUtils::has_unbounded_pointer_array_item(dims[d].m_start);
                            if (!valid) break;
                        }
                        if (valid && string_length != nullptr) {
                            ASR::expr_t* repl = r.replace_FunctionParam_with_arg(string_length);
                            string_length = (repl == string_length)
                                ? dup.duplicate_expr(repl) : repl;
                            norm.current_expr = &string_length;
                            norm.replace_expr(string_length);
                            valid = c.check_and_update_symbols(string_length) &&
                                    !ASRUtils::has_unbounded_pointer_array_item(string_length);
                        }
                        if (valid) {
                            ASR::ttype_t* new_type = ASRUtils::duplicate_type_mutable(
                                al, cast->m_type, &dims, cast->m_new, true);
                            cast->m_type = ASR::intern_ttype_tree(al, new_type);
                            if (string_length != nullptr) {
                                cast->m_type = ASRUtils::with_changed<ASR::String_t>(al,
                                    cast->m_type, [&](ASR::String_t &str) {
                                        str.m_len = string_length;
                                        str.m_len_kind = ASR::string_length_kindType::ExpressionLength;
                                    });
                            }
                        } else {
                            // Dependent dims could not be rebound to the prepared
                            // actuals; fall back to the actual's own dimensions so
                            // stale pre-simplification expressions do not linger in
                            // cast->m_type.
                            ASR::ttype_t* arg_t = ASRUtils::type_get_past_allocatable(
                                ASRUtils::expr_type(cast->m_arg));
                            ASR::dimension_t* arg_dims_ptr = nullptr;
                            size_t n_arg_dims = ASRUtils::extract_dimensions_from_ttype(
                                arg_t, arg_dims_ptr);
                            if (n_arg_dims > 0) {
                                Vec<ASR::dimension_t> arg_dims;
                                arg_dims.from_pointer_n_copy(al, arg_dims_ptr, n_arg_dims);
                                cast->m_type = ASRUtils::duplicate_type(
                                    al, cast->m_type, &arg_dims, cast->m_new, true);
                            } else {
                                // An AssumedRankArray actual has zero stored
                                // dimensions; keep the cast's rank with
                                // deferred bounds instead of dropping the
                                // array type to a scalar.
                                Vec<ASR::dimension_t> empty_dims;
                                empty_dims.reserve(al, cast_array_t->n_dims);
                                for (size_t d = 0; d < cast_array_t->n_dims; d++) {
                                    ASR::dimension_t dim;
                                    dim.loc = cast->base.base.loc;
                                    dim.m_start = nullptr;
                                    dim.m_length = nullptr;
                                    empty_dims.push_back(al, dim);
                                }
                                cast->m_type = ASRUtils::duplicate_type(
                                    al, cast->m_type, &empty_dims, cast->m_new, true);
                            }
                            if (string_length != nullptr) {
                                cast->m_type = with_string_length_of(al,
                                    cast->m_type, arg_t);
                            }
                        }
                    }
                }
            }

            if (!current_body || inside_where) {
                continue;
            }

            // Simplify any non-constant expressions (e.g. array sections or
            // reductions) remaining in cast->m_type dimensions, or in the
            // length of a character dummy, since
            // visit_ttype is intentionally a no-op in ArgSimplifier.
            ASR::dimension_t* cast_dims = nullptr;
            size_t n_cast_dims = ASRUtils::extract_dimensions_from_ttype(cast->m_type, cast_dims);
            auto is_complex_dim = [](ASR::expr_t* e) {
                return e != nullptr &&
                       !ASR::is_a<ASR::Var_t>(*e) &&
                       !ASRUtils::is_value_constant(ASRUtils::expr_value(e));
            };
            bool has_complex_dim = false;
            for (size_t d = 0; d < n_cast_dims; d++) {
                if (is_complex_dim(cast_dims[d].m_start) ||
                    is_complex_dim(cast_dims[d].m_length)) {
                    has_complex_dim = true;
                    break;
                }
            }
            bool has_complex_length = func_type && i < func_type->n_arg_types &&
                ASRUtils::get_sequence_dummy_string_length(
                    ASRUtils::expr_type(cast->m_arg), func_type->m_arg_types[i],
                    cast->m_new) != nullptr &&
                is_complex_dim(ASRUtils::get_string_type(cast->m_type)->m_len);
            if (has_complex_dim || has_complex_length) {
                ASR::ttype_t* new_type = ASRUtils::duplicate_type_mutable(al, cast->m_type);
                ASR::dimension_t* new_dims = nullptr;
                size_t n_new_dims = ASRUtils::extract_dimensions_from_ttype(new_type, new_dims);
                ASR::expr_t* lhs_var_copy = lhs_var;
                lhs_var = nullptr;
                for (size_t d = 0; d < n_new_dims; d++) {
                    if (is_complex_dim(new_dims[d].m_start)) {
                        hoist_reductions_lowered_to_loop(&new_dims[d].m_start);
                        visit_expr(*new_dims[d].m_start);
                    }
                    if (is_complex_dim(new_dims[d].m_length)) {
                        hoist_reductions_lowered_to_loop(&new_dims[d].m_length);
                        visit_expr(*new_dims[d].m_length);
                    }
                }
                if (has_complex_length) {
                    ASR::String_t* str = ASRUtils::get_string_type(new_type);
                    hoist_reductions_lowered_to_loop(&str->m_len);
                    visit_expr(*str->m_len);
                }
                lhs_var = lhs_var_copy;
                cast->m_type = ASR::intern_ttype_tree(al, new_type);
            }
        }
    }

    // The value of a defined operation that is a pointer, such as `a + b`, is
    // copied like that of a variable: the pointer has a target that the
    // procedure may change.
    static void pass_defined_operations_as_references(ASR::call_arg_t* args,
            size_t n_args, ASR::symbol_t* procedure) {
        ASR::expr_t** dummies = get_dummy_args(procedure);
        for( size_t i = 0; i < n_args; i++ ) {
            if( args[i].m_value == nullptr ) {
                continue;
            }
            ASR::expr_t** value = &args[i].m_value;
            while( ASR::is_a<ASR::ArrayPhysicalCast_t>(**value) ) {
                value = &ASR::down_cast<ASR::ArrayPhysicalCast_t>(*value)->m_arg;
            }
            ASR::expr_t* reference = get_past_defined_operation(*value);
            if( reference == *value || reference == nullptr ||
                    !ASRUtils::is_variable_designator(reference) ) {
                continue;
            }
            *value = reference;
            ASR::Variable_t* dummy = dummies == nullptr ? nullptr :
                ASRUtils::expr_to_variable_or_null(dummies[i]);
            args[i].m_by_reference = true;
            ASRUtils::set_by_value(args[i], dummy);
        }
    }

    template <typename T>
    void visit_Call(const T& x, const std::string& name_hint) {
        // LCOMPILERS_ASSERT(!x.m_dt || !ASRUtils::is_array(ASRUtils::expr_type(x.m_dt)));
        Vec<ASR::call_arg_t> x_m_args; x_m_args.reserve(al, x.n_args);
        ASR::expr_t **orig_args = get_dummy_args(x.m_name);
        bool is_elemental_array_call = is_elemental_array_reference(
            x.m_name, x.m_args, x.n_args);
        bool replaced_call_arg_copy = replaced_call_arg;
        replaced_call_arg = false;
        bool into_section_target = false;
        if constexpr (std::is_same_v<T, ASR::FunctionCall_t>) {
            ASR::expr_t* call_expr = const_cast<ASR::expr_t*>(&x.base);
            if (ASRUtils::ElementwiseReduction::is_elemental_function_reference(
                    call_expr)) {
                // The value of a section assignment is computed into the
                // section pointer, so an elementwise actual is read in place
                // per element.
                auto target = exprs_with_target.find(call_expr);
                into_section_target = target != exprs_with_target.end() &&
                    target->second.second ==
                        targetType::GeneratedTargetPointerForArraySection;
            }
        }
        pass_defined_operations_as_references(x.m_args, x.n_args, x.m_name);
        ASR::Function_t* called = ASRUtils::get_function(x.m_name);
        if (called && ASRUtils::get_FunctionType(called)->m_pure) {
            // No copy is needed of a variable that the call cannot change
            for (size_t i = 0; i < x.n_args; i++) {
                if (ASRUtils::is_variable_passed_by_value(x.m_args, i, x.m_name)) {
                    x.m_args[i].m_by_reference = !may_pure_procedure_change_value(
                        x.m_args, x.n_args, i, *called, dummies_sharing_actual);
                }
            }
        }
        std::vector<ASR::expr_t*> original_args;
        original_args.reserve(x.n_args);
        std::vector<bool> by_value(x.n_args);
        for (size_t i = 0; i < x.n_args; i++) {
            original_args.push_back(x.m_args[i].m_value);
            by_value[i] = is_argument_copied(x.m_args, x.n_args, i, x.m_name,
                is_elemental_array_call);
        }
        traverse_call_args(x_m_args, x.m_args, x.n_args, orig_args,
            name_hint + ASRUtils::symbol_name(x.m_name), x.m_name,
            is_elemental_array_call, into_section_target,
            std::is_same_v<T, ASR::SubroutineCall_t>);
        T& xx = const_cast<T&>(x);
        for (size_t i = 0; i < x_m_args.size(); i++) {
            if (by_value[i] && is_passed_object(xx, i, original_args[i])) {
                // The passed object is the copy
                xx.m_dt = x_m_args[i].m_value;
            } else {
                xx.m_dt = passed_object_dispatch(xx.m_dt, original_args[i],
                    x_m_args[i].m_value);
            }
        }
        xx.m_args = x_m_args.p;
        xx.n_args = x_m_args.size();
        // A temporary can have another physical type than the actual it
        // replaces, such as the allocatable descriptor of an array of
        // deferred-length strings for a concatenation passed to an
        // explicit-shape dummy: the arguments are matched with the dummy
        // arguments again.
        if (replaced_call_arg) {
            ASRUtils::rematch_call_args(al, xx);
        }
        rebind_and_simplify_call_arg_cast_dims(xx);
        replaced_call_arg = replaced_call_arg_copy;
    }

    void visit_StructConstructor(const ASR::StructConstructor_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<ArgSimplifier>::visit_StructConstructor(x);
        Vec<ASR::call_arg_t> x_m_args; x_m_args.reserve(al, x.n_args);
        traverse_call_args(x_m_args, x.m_args, x.n_args, nullptr,
            std::string("_struct_type_constructor_") + ASRUtils::symbol_name(x.m_dt_sym), nullptr);
        ASR::StructConstructor_t& xx = const_cast<ASR::StructConstructor_t&>(x);
        xx.m_args = x_m_args.p;
        xx.n_args = x_m_args.size();
    }

    void visit_StructConstant(const ASR::StructConstant_t& /*x*/) {
        // Its arguments are constants emitted as static data, not temporaries
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
        visit_Call(x, "_subroutine_call_");
        ASR::CallReplacerOnExpressionsVisitor<ArgSimplifier>::visit_SubroutineCall(x);
    }

    void visit_FunctionCall(const ASR::FunctionCall_t& x) {
        bool prev_non_elemental = in_non_elemental_call;
        if (!ASRUtils::is_elemental(x.m_name)) {
            in_non_elemental_call = true;
        }
        // Normalize children before call preparation can materialize an
        // actual. The emitted assignments are not revisited by this visitor.
        ASR::CallReplacerOnExpressionsVisitor<ArgSimplifier>::visit_FunctionCall(x);
        if (!inside_where) {
            prepare_function_actuals(al, const_cast<ASR::FunctionCall_t*>(&x),
                current_body, current_scope, exprs_with_target, realloc_lhs,
                call_preparation, dummies_sharing_actual);
        }
        visit_Call(x, "_function_call_");
        in_non_elemental_call = prev_non_elemental;
    }

    template <typename T>
    void visit_OverloadedOp(const T& x) {
        if (x.m_overloaded != nullptr) {
            visit_expr(*x.m_overloaded);
            const_cast<T&>(x).m_type = ASRUtils::expr_type(x.m_overloaded);
        }
    }

    void visit_OverloadedCompare(const ASR::OverloadedCompare_t& x) {
        visit_OverloadedOp(x);
    }

    void visit_OverloadedBinOp(const ASR::OverloadedBinOp_t& x) {
        visit_OverloadedOp(x);
    }

    void visit_OverloadedBoolOp(const ASR::OverloadedBoolOp_t& x) {
        visit_OverloadedOp(x);
    }

    void visit_OverloadedUnaryMinus(const ASR::OverloadedUnaryMinus_t& x) {
        visit_OverloadedOp(x);
    }

    void visit_OverloadedStringConcat(const ASR::OverloadedStringConcat_t& x) {
        visit_OverloadedOp(x);
    }

    void replace_expr_with_temporary_variable(ASR::expr_t* &xx_member,
        ASR::expr_t* x_member, const std::string& name_hint,
        bool override_physical_type=false) {
        if( var_check(x_member)) {
            bool prev_non_elemental = in_non_elemental_call;
            if (inside_where) {
                in_non_elemental_call = true;
            }
            visit_expr(*x_member);
            in_non_elemental_call = prev_non_elemental;
            bool is_pointer_required =
                name_hint.find("_array_is_contiguous_array") != std::string::npos &&
                ((ASR::is_a<ASR::ArraySection_t>(*x_member) &&
                  !ASRUtils::is_array_indexed_with_array_indices(ASR::down_cast<ASR::ArraySection_t>(x_member))) ||
                 ASRUtils::is_pointer(ASRUtils::expr_type(x_member)));
            xx_member = create_and_allocate_temporary_variable_for_array(x_member,
                name_hint, al, current_body, current_scope, exprs_with_target,
                is_pointer_required, nullptr, override_physical_type);
        }
    }

    void visit_ArrayReshape(const ASR::ArrayReshape_t& x) {
        bool prev_non_elemental = in_non_elemental_call;
        in_non_elemental_call = true;
        ASR::ArrayReshape_t& xx = const_cast<ASR::ArrayReshape_t&>(x);
        if( !ASR::is_a<ASR::Var_t>(*ASRUtils::get_past_array_physical_cast(x.m_shape)) ) {
            replace_expr_with_temporary_variable(xx.m_shape, x.m_shape, "_array_reshape_shape", true);
            ASR::ttype_t* shape_ttype = ASRUtils::expr_type(xx.m_shape);
            ASR::array_physical_typeType shape_ptype = ASRUtils::extract_physical_type(shape_ttype);
            if( shape_ptype != ASR::array_physical_typeType::DescriptorArray ) {
                xx.m_shape = ASRUtils::EXPR(ASR::make_ArrayPhysicalCast_t(
                    al, xx.m_shape->base.loc, xx.m_shape, shape_ptype,
                    ASR::array_physical_typeType::DescriptorArray,
                    ASRUtils::duplicate_type(al, shape_ttype, nullptr,
                        ASR::array_physical_typeType::DescriptorArray, true),
                    nullptr)
                );
            }
        }
        if ( ASR::is_a<ASR::ArrayPhysicalCast_t>(*x.m_array) && ASR::down_cast<ASR::ArrayPhysicalCast_t>(x.m_array)->m_old ==
            ASR::array_physical_typeType::AssumedRankArray ) {
            in_non_elemental_call = prev_non_elemental;
            return ; 
        }
        replace_expr_with_temporary_variable(xx.m_array, x.m_array, "_array_reshape_array", true);
        in_non_elemental_call = prev_non_elemental;
        if( !ASRUtils::is_fixed_size_array(xx.m_type) ) {
            // A result whose shape is only known at run time cannot be stored
            // inline, so it is reshaped from a descriptor of `source`.
            ASR::ttype_t* array_ttype = ASRUtils::expr_type(xx.m_array);
            ASR::array_physical_typeType array_ptype = ASRUtils::extract_physical_type(array_ttype);
            if( array_ptype == ASR::array_physical_typeType::FixedSizeArray ) {
                xx.m_array = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                    al, xx.m_array->base.loc, xx.m_array, array_ptype,
                    ASR::array_physical_typeType::DescriptorArray,
                    ASRUtils::duplicate_type(al, array_ttype, nullptr,
                        ASR::array_physical_typeType::DescriptorArray, true),
                    nullptr));
            }
            return;
        }
        if( ASRUtils::is_fixed_size_array(ASRUtils::expr_type(xx.m_array)) &&
            ASRUtils::extract_physical_type(xx.m_type) !=
            ASR::array_physical_typeType::FixedSizeArray &&
            !ASRUtils::is_array_of_strings(ASRUtils::expr_type(xx.m_array))) {
            xx.m_type = ASRUtils::duplicate_type(al, xx.m_type, nullptr,
                ASR::array_physical_typeType::FixedSizeArray, true);
        }
    }

    // Whether the SIZE of a TRANSFER is to be evaluated into a variable, as it
    // may not be evaluated again. Not in the body of a WHERE, which has no
    // place for a scalar assignment.
    bool is_transfer_size_evaluated_once(const ASR::BitCast_t& x) {
        return current_body != nullptr && x.m_size != nullptr &&
            ASRUtils::is_array(x.m_type) &&
            (!inside_where || current_body == parent_body_for_where) &&
            !ASRUtils::is_value_constant(ASRUtils::expr_value(x.m_size)) &&
            !PassUtils::is_reevaluable_integer_expr(x.m_size, true, true);
    }

    // Evaluates the SIZE of a TRANSFER into a scalar variable before the
    // statement. It is used for the shape of the result and of its
    // temporaries, whose loops and bounds would otherwise reference a function
    // in it again, e.g. for each element.
    void evaluate_transfer_size(ASR::BitCast_t& x) {
        ASR::expr_t* size = x.m_size;
        const Location& loc = size->base.loc;
        ASR::expr_t* variable = create_temporary_variable_for_scalar(
            al, size, current_scope, "_transfer_size_", false);
        visit_expr(*size);
        exprs_with_target[size] = std::make_pair(variable, targetType::GeneratedTarget);
        current_body->push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
            al, loc, variable, size, nullptr, false, false)));
        x.m_size = variable;
        ASR::dimension_t* dims = nullptr;
        size_t rank = ASRUtils::extract_dimensions_from_ttype(x.m_type, dims);
        LCOMPILERS_ASSERT(rank == 1);
        Vec<ASR::dimension_t> size_dims;
        size_dims.reserve(al, rank);
        ASR::dimension_t dim = dims[0];
        dim.m_length = dim.m_length ? CastingUtil::perform_casting(variable,
            ASRUtils::expr_type(dim.m_length), al, loc) : variable;
        size_dims.push_back(al, dim);
        x.m_type = ASRUtils::duplicate_type(al, x.m_type, &size_dims,
            ASRUtils::extract_physical_type(x.m_type), true);
    }

    void visit_BitCast(const ASR::BitCast_t& x) {
        ASR::BitCast_t& xx = const_cast<ASR::BitCast_t&>(x);
        bool evaluate_size = is_transfer_size_evaluated_once(x);
        // A function in the source is referenced before one in SIZE, which
        // may depend on it, as in transfer(read_packet(), m, packet_length())
        bool evaluate_source_first = evaluate_size &&
            contains_function_reference(x.m_source);
        if (evaluate_size && !evaluate_source_first) {
            evaluate_transfer_size(xx);
        }
        if (current_body != nullptr && ASRUtils::is_array(ASRUtils::expr_type(x.m_source))) {
            bool needs_temp_for_type = ASRUtils::is_array(x.m_type) &&
                !ASRUtils::is_fixed_size_array(x.m_type) &&
                is_temporary_needed(x.m_source);
            bool needs_contiguous_copy = !ASRUtils::is_simply_contiguous(x.m_source);
            if (needs_temp_for_type || needs_contiguous_copy || evaluate_source_first) {
                // Evaluate the source once into a contiguous temporary: the
                // backend reads the source bytes in order, and a runtime-sized
                // result computes its extent from the size of the source.
                std::vector<ASR::expr_t*> original_source = {x.m_source};
                visit_expr(*x.m_source);
                xx.m_source = create_and_allocate_temporary_variable_for_array(x.m_source,
                    "_transfer_source_", al, current_body, current_scope, exprs_with_target);
                if (ASRUtils::is_pointer(ASRUtils::expr_type(xx.m_source)) &&
                        !ASRUtils::is_simply_contiguous(xx.m_source)) {
                    // The temporary for a pointer function result is a
                    // pointer to its target, which is copied
                    xx.m_source = create_and_allocate_temporary_variable_for_array(
                        xx.m_source, "_transfer_source_", al, current_body,
                        current_scope, exprs_with_target);
                }
                if (ASRUtils::is_array(x.m_type) && !ASRUtils::is_fixed_size_array(x.m_type)) {
                    xx.m_type = rebind_prepared_actuals_in_type(al, x.m_type,
                        original_source, &xx.m_source);
                }
            }
        } else if (evaluate_source_first) {
            visit_expr(*x.m_source);
            xx.m_source = ASRUtils::is_struct(*ASRUtils::expr_type(x.m_source)) ?
                create_and_allocate_temporary_variable_for_struct(x.m_source,
                    "_transfer_source_", al, current_body, current_scope,
                    exprs_with_target, realloc_lhs) :
                create_and_declare_temporary_variable_for_scalar(x.m_source,
                    "_transfer_source_", al, current_body, current_scope, exprs_with_target);
        }
        if (evaluate_source_first) {
            evaluate_transfer_size(xx);
        }
        ASR::CallReplacerOnExpressionsVisitor<ArgSimplifier>::visit_BitCast(x);
    }

    void visit_Allocate(const ASR::Allocate_t& x) {
        // The elements of an array result of TRANSFER are not those of its
        // source, so array_op, which copies the source of the ALLOCATE
        // element by element, needs the result itself.
        if (current_body != nullptr && x.m_source != nullptr &&
                ASRUtils::is_array(ASRUtils::expr_type(x.m_source)) &&
                contains_array_bitcast(x.m_source)) {
            evaluate_allocate_source(const_cast<ASR::Allocate_t&>(x));
        }
        ASR::CallReplacerOnExpressionsVisitor<ArgSimplifier>::visit_Allocate(x);
    }

    // Evaluates the array source of an ALLOCATE into a temporary. The objects
    // that take their extents from the source take them from the temporary, so
    // that a function in the source is not referenced again.
    void evaluate_allocate_source(ASR::Allocate_t& x) {
        ASR::dimension_t* source_dims = nullptr;
        size_t source_rank = ASRUtils::extract_dimensions_from_ttype(
            ASRUtils::expr_type(x.m_source), source_dims);
        visit_expr(*x.m_source);
        x.m_source = create_and_allocate_temporary_variable_for_array(x.m_source,
            "_allocate_source_", al, current_body, current_scope, exprs_with_target);
        for (size_t i = 0; i < x.n_args; i++) {
            ASR::alloc_arg_t& object = x.m_args[i];
            for (size_t j = 0; j < object.n_dims && j < source_rank; j++) {
                // The bounds of an object without its own are those in the
                // type of the source: the same expression, not a copy of it.
                // Equal bounds that the user wrote are other expressions.
                ASR::expr_t*& length = object.m_dims[j].m_length;
                if (length != nullptr && length == source_dims[j].m_length &&
                        !ASRUtils::is_value_constant(ASRUtils::expr_value(length))) {
                    length = CastingUtil::perform_casting(
                        ASRUtils::get_size(x.m_source, j + 1, al),
                        ASRUtils::expr_type(length), al, length->base.loc);
                }
            }
        }
    }

    void visit_ArrayIsContiguous(const ASR::ArrayIsContiguous_t& x) {
        ASR::ArrayIsContiguous_t& xx = const_cast<ASR::ArrayIsContiguous_t&>(x);
        ASR::expr_t* m_array = x.m_array;
        if (ASR::is_a<ASR::StructInstanceMember_t>(*m_array)) {
            ASR::StructInstanceMember_t* sim =
                ASR::down_cast<ASR::StructInstanceMember_t>(m_array);
            if (ASRUtils::is_array(ASRUtils::expr_type(sim->m_v)) &&
                    !ASRUtils::is_array(ASRUtils::symbol_type(
                        ASRUtils::symbol_get_past_external(sim->m_m)))) {
                xx.m_value = ASRUtils::EXPR(ASR::make_LogicalConstant_t(
                    al, x.base.base.loc, false, x.m_type));
                return;
            }
        }
        replace_expr_with_temporary_variable(xx.m_array, x.m_array, "_array_is_contiguous_array");
    }

    void visit_ComplexConstructor(const ASR::ComplexConstructor_t& x) {
        ASR::ComplexConstructor_t& xx = const_cast<ASR::ComplexConstructor_t&>(x);

        replace_expr_with_temporary_variable(xx.m_re, x.m_re, "_complex_constructor_re");

        replace_expr_with_temporary_variable(xx.m_im, xx.m_im, "_complex_constructor_im");

        // Also simplify the arguments in a scalar part, such as the section
        // in `maxval(z(3:4)%re)`
        CallReplacerOnExpressionsVisitor::visit_ComplexConstructor(x);
    }

    void visit_ArrayTranspose(const ASR::ArrayTranspose_t& x) {
        bool prev_non_elemental = in_non_elemental_call;
        in_non_elemental_call = true;
        ASR::ArrayTranspose_t& xx = const_cast<ASR::ArrayTranspose_t&>(x);

        replace_expr_with_temporary_variable(xx.m_matrix, x.m_matrix, "_array_transpose_matrix_");
        in_non_elemental_call = prev_non_elemental;
    }

    void visit_ArrayPack(const ASR::ArrayPack_t& x) {
        bool prev_non_elemental = in_non_elemental_call;
        in_non_elemental_call = true;
        ASR::ArrayPack_t& xx = const_cast<ASR::ArrayPack_t&>(x);

        replace_expr_with_temporary_variable(xx.m_array, x.m_array, "_array_pack_array_");

        replace_expr_with_temporary_variable(xx.m_mask, x.m_mask, "_array_pack_mask_");

        if( x.m_vector ) {
            replace_expr_with_temporary_variable(xx.m_vector, x.m_vector, "_array_pack_vector_");
        }
        in_non_elemental_call = prev_non_elemental;
    }

    void visit_ComplexRe(const ASR::ComplexRe_t& x) {
        ASR::ComplexRe_t& xx = const_cast<ASR::ComplexRe_t&>(x);
        if (!is_directly_addressable_expr(xx.m_arg)) {
            replace_expr_with_temporary_variable(xx.m_arg, x.m_arg, "_complex_re_");
            PassUtils::restore_complex_part_array_descriptor(al, &xx);
        }
    }

    void visit_ComplexIm(const ASR::ComplexIm_t& x) {
        ASR::ComplexIm_t& xx = const_cast<ASR::ComplexIm_t&>(x);
        if (!is_directly_addressable_expr(xx.m_arg)) {
            replace_expr_with_temporary_variable(xx.m_arg, x.m_arg, "_complex_im_");
            PassUtils::restore_complex_part_array_descriptor(al, &xx);
        }
    }

    void visit_RealSqrt(const ASR::RealSqrt_t& x) {
        ASR::RealSqrt_t& xx = const_cast<ASR::RealSqrt_t&>(x);

        replace_expr_with_temporary_variable(xx.m_arg, x.m_arg, "_real_sqrt_");
    }

    void visit_ArrayBound(const ASR::ArrayBound_t& x) {
        ASR::ArrayBound_t& xx = const_cast<ASR::ArrayBound_t&>(x);

        if( is_temporary_needed(xx.m_v) ) {
            if( ASR::is_a<ASR::ArraySection_t>(*xx.m_v) &&
                !ASRUtils::is_array_indexed_with_array_indices(
                    ASR::down_cast<ASR::ArraySection_t>(xx.m_v)) &&
                ASRUtils::is_class_type(
                    ASRUtils::extract_type(ASRUtils::expr_type(xx.m_v))) ) {
                visit_expr(*xx.m_v);
                xx.m_v = bind_section_to_pointer(xx.m_v, "_array_bound_v");
            } else {
                replace_expr_with_temporary_variable(xx.m_v, x.m_v, "_array_bound_v");
            }
        }
    }

    void visit_ArraySize(const ASR::ArraySize_t& x) {
        ASR::ArraySize_t& xx = const_cast<ASR::ArraySize_t&>(x);
        if( is_temporary_needed(xx.m_v) ) {
            if( ASR::is_a<ASR::ArraySection_t>(*xx.m_v) &&
                !ASRUtils::is_array_indexed_with_array_indices(
                    ASR::down_cast<ASR::ArraySection_t>(xx.m_v)) ) {
                visit_expr(*xx.m_v);
                xx.m_v = bind_section_to_pointer(xx.m_v, "_array_size_v");
            } else {
                replace_expr_with_temporary_variable(xx.m_v, x.m_v, "_array_size_v");
            }
        }
    }

    /**
     * In case `x.test` expression needs temporaries
     *
     * FROM :
     *      DO while(any(x == skip_tokens))
     *       ...
     *      END DO
     * TO :
     *     DO while (.true.)
     *      temp1 = x == skip_tokens
     *      temp2 = Any(temp1)
     *          if (.not. temp2) exit
     *      ...
     *     END DO
     */
    void visit_WhileLoop(const ASR::WhileLoop_t &x){
        Vec<ASR::stmt_t*>* const current_body_temp = current_body; 
        Vec<ASR::stmt_t*> while_test_body_{};
        while_test_body_.reserve(al, 0);
        current_body = &while_test_body_; 
        visit_expr(*x.m_test);
        if (!while_test_body_.empty()){ // Temps Created! 
            ASRUtils::ASRBuilder builder(al, x.base.base.loc);
            while_test_body_.push_back(al, builder.If(builder.Not(x.m_test), {builder.Exit()}, {}));
            for(size_t i = 0; i< x.n_body; i++){
                while_test_body_.push_back(al, x.m_body[i]);
            }
            const_cast<ASR::WhileLoop_t&>(x).m_body = while_test_body_.p; 
            const_cast<ASR::WhileLoop_t&>(x).n_body = while_test_body_.n;
            const_cast<ASR::WhileLoop_t&>(x).m_test = builder.logical_true(); 
        }
        current_body = current_body_temp;
        CallReplacerOnExpressionsVisitor::visit_WhileLoop(x);      
    }
};

class ReplaceExprWithTemporary: public ASR::BaseExprReplacer<ReplaceExprWithTemporary> {

    private:

    Allocator& al;
    ExprsWithTargetType& exprs_with_target;
    bool realloc_lhs;
    FunctionCallPreparation& call_preparation;
    const DummiesSharingActualType& dummies_sharing_actual;

    public:

    Vec<ASR::stmt_t*>* current_body;
    SymbolTable* current_scope;
    bool is_assignment_target_array_section_item;
    bool is_simd_expression;
    ASR::ttype_t* simd_type;
    ASR::expr_t* parent_expr;
    ASR::expr_t* lhs_var;
    bool reading_target_in_place = false;
    // Per-assignment reallocation flag (`Assignment_t::m_realloc_lhs`).
    bool assignment_realloc_lhs = false;
    // The array with a vector subscript below the components of the
    // assignment target being replaced, as `w(idx)` in `w(idx)%u(2) = ...`.
    ASR::expr_t* assignment_target_vector_base = nullptr;
    // Sections that ArgSimplifier left in place (see get_sections_read_in_place)
    const std::set<ASR::expr_t*>* sections_read_in_place = nullptr;

    ReplaceExprWithTemporary(Allocator& al_, ExprsWithTargetType& exprs_with_target_, bool realloc_lhs_,
            FunctionCallPreparation& call_preparation_,
            const DummiesSharingActualType& dummies_sharing_actual_) :
        al(al_), exprs_with_target(exprs_with_target_), realloc_lhs(realloc_lhs_),
        call_preparation(call_preparation_),
        dummies_sharing_actual(dummies_sharing_actual_), current_scope(nullptr),
        is_assignment_target_array_section_item(false), is_simd_expression(false), simd_type(nullptr),
        parent_expr(nullptr), lhs_var(nullptr) {}

    void replace_ttype(ASR::ttype_t* /*x*/) {
        // Do nothing
    }

    // Whether the expression being replaced is an operand of an array
    // expression, which is evaluated element by element once lowered.
    bool in_array_context = false;

    // Whether a scalar operand of such an expression that references a
    // function is evaluated once, before the statement (see replace_expr).
    // Not in a WHERE construct, whose temporaries all precede the construct
    // while only its first mask expression is evaluated there, nor in the
    // value of a defined assignment, which only its subroutine call
    // evaluates.
    bool evaluate_function_references_once = true;

    // A WHERE assignment never reallocates its variable (F2018 10.2.3.1)
    bool inside_where = false;
    bool in_non_elemental_call = false;

    // The elementwise operations that a loop evaluates element by element:
    // those of the WHERE assignment or nested mask being replaced (see
    // WhereArrayCallOrderer::is_evaluated_in_place), or of the value of an
    // assignment that reads its target in place (see
    // reads_target_only_in_place)
    std::set<ASR::expr_t*> operations_in_place;

    // Whether the scalar operand `x` of an array expression is evaluated
    // once into a variable. One of a derived type is not if it is
    // polymorphic or finalized, since the variable would be one more entity
    // of the type, nor if it references a function whose result is
    // finalized, which is left in place (see replace_FunctionCall).
    bool is_evaluated_once(ASR::expr_t* x) {
        if (!evaluate_function_references_once ||
                !contains_function_reference(x)) {
            return false;
        }
        ASR::ttype_t* type = ASRUtils::extract_type(ASRUtils::expr_type(x));
        if (!ASR::is_a<ASR::StructType_t>(*type)) {
            return true;
        }
        return !ASRUtils::is_class_type(type) &&
            !ASRUtils::contains_finalizable_function_reference(x) &&
            !ASRUtils::struct_needs_finalization(
                ASRUtils::get_struct_sym_from_struct_expr(x));
    }

    // A reference to a function whose result is finalized after the statement
    // (F2018 7.5.6.3 p5) is left in place (see replace_FunctionCall), so that
    // subroutine_from_function returns the result into a variable that is
    // finalized once the statement is done. The function_result_scope pass
    // associates every such reference that a statement evaluates once with a
    // pointer before this pass; those that remain are in an implied DO loop,
    // a branch of a conditional expression, a FORALL or a parallel region.
    // In an array expression, which the loop it becomes would evaluate once
    // per element, a scalar operand that contains such a reference is
    // evaluated once, before the statement, into a variable.
    //
    // So is a scalar operand that references any other function (see
    // is_evaluated_once): the expression is evaluated once and its value is
    // then used for every element (F2018 10.2.1.3, 10.1.4), so `a = f(4)`
    // references f once, not once per element of a.
    void replace_expr(ASR::expr_t* x) {
        if (x == nullptr) {
            return;
        }
        ASR::ttype_t* type = ASRUtils::expr_type(x);
        bool is_array_expr = type != nullptr && ASRUtils::is_array(type);
        if (in_array_context && type != nullptr && !is_array_expr &&
                !ASRUtils::is_struct(*type) &&
                ASRUtils::contains_finalizable_function_reference(x)) {
            force_replace_current_expr_for_scalar(current_expr,
                "_finalizable_result_", al, current_body, current_scope,
                exprs_with_target);
            return;
        }
        if (in_array_context && type != nullptr && !is_array_expr &&
                is_evaluated_once(x)) {
            // The assignment that saves this value is not visited again.
            // Prepare its children, including dependent function results,
            // before allocating or capturing the whole scalar.
            in_array_context = false;
            ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_expr(x);
            in_array_context = true;
            if (!is_evaluated_once(*current_expr)) {
                return;
            }
            if (ASRUtils::is_struct(*type)) {
                force_replace_current_expr_for_struct(current_expr,
                    "_scalar_operand_", al, current_body, current_scope,
                    exprs_with_target);
            } else {
                force_replace_current_expr_for_scalar(current_expr,
                    "_scalar_operand_", al, current_body, current_scope,
                    exprs_with_target);
            }
            return;
        }
        bool in_array_context_copy = in_array_context;
        in_array_context = in_array_context || is_array_expr;
        ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_expr(x);
        in_array_context = in_array_context_copy;
    }

    bool is_current_expr_linked_to_target(ExprsWithTargetType& exprs_with_target, ASR::expr_t** &current_expr) {
        return exprs_with_target.find(*current_expr) != exprs_with_target.end();
    }

    bool is_current_expr_linked_to_target_then_return(ASR::expr_t** &current_expr, ExprsWithTargetType& exprs_with_target,
        Vec<ASR::stmt_t*>* &current_body, bool &realloc_lhs, Allocator& al) {
        if( is_current_expr_linked_to_target(exprs_with_target, current_expr) ) {
            if( inside_where ) {
                return true;
            }
            std::pair<ASR::expr_t*, targetType>& target_info = exprs_with_target[*current_expr];
            ASR::expr_t* target = target_info.first; targetType target_Type = target_info.second;
            ASR::expr_t* underlying_target = ASRUtils::get_past_array_physical_cast(target);
            // Only a whole allocatable variable is reallocated (F2018
            // 10.2.1.3), not one with a vector subscript, a(i), even
            // though its type is that of the variable
            if( ASR::is_a<ASR::ArrayItem_t>(*underlying_target) ) {
                return true;
            }
            if( underlying_target != target &&
                ASRUtils::is_allocatable(ASRUtils::expr_type(underlying_target)) &&
                target_Type == targetType::OriginalTarget &&
                (realloc_lhs || assignment_realloc_lhs) ) {
                insert_allocate_stmt_for_array(al, underlying_target, *current_expr,
                                               current_body, target, true);
            } else if( ASRUtils::is_allocatable(ASRUtils::expr_type(target)) &&
                target_Type == targetType::OriginalTarget &&
                (realloc_lhs || assignment_realloc_lhs) ) {
                insert_allocate_stmt_for_array(al, target, *current_expr,
                                               current_body, nullptr, true);
            }
            return true;
        }
        return false;
    }

    void force_replace_current_expr_for_array(ASR::expr_t** &current_expr, const std::string& name_hint, Allocator& al,
        Vec<ASR::stmt_t*>* &current_body, SymbolTable* &current_scope, ExprsWithTargetType& exprs_with_target,
        bool is_assignment_target_array_section_item) {
        *current_expr = create_and_allocate_temporary_variable_for_array(
                *current_expr, name_hint, al, current_body,
                current_scope, exprs_with_target, is_assignment_target_array_section_item);
    }

    void force_replace_current_expr_for_struct(ASR::expr_t** &current_expr, const std::string& name_hint, Allocator& al,
        Vec<ASR::stmt_t*>* &current_body, SymbolTable* &current_scope, ExprsWithTargetType& exprs_with_target) {
        *current_expr = create_and_allocate_temporary_variable_for_struct(
                *current_expr, name_hint, al, current_body,
                current_scope, exprs_with_target, realloc_lhs);
    }

    void force_replace_current_expr_for_scalar(ASR::expr_t** &current_expr, const std::string& name_hint, Allocator& al,
        Vec<ASR::stmt_t*>* &current_body, SymbolTable* &current_scope, ExprsWithTargetType& exprs_with_target) {
        *current_expr = create_and_declare_temporary_variable_for_scalar(
                *current_expr, name_hint, al, current_body,
                current_scope, exprs_with_target);
    }

    template <typename T>
    void replace_current_expr(T* &x, const std::string& name_hint) {
        if( is_current_expr_linked_to_target_then_return(current_expr, exprs_with_target, current_body, realloc_lhs, al) ) {
            return;
        }
        if( ASRUtils::is_array(x->m_type) ) {
            force_replace_current_expr_for_array(current_expr, name_hint, al, current_body, current_scope, exprs_with_target, is_assignment_target_array_section_item);
        } else if( ASRUtils::is_struct(*x->m_type) ) {
            force_replace_current_expr_for_struct(current_expr, name_hint, al, current_body, current_scope, exprs_with_target);
        }
    }

    void replace_ComplexConstructor(ASR::ComplexConstructor_t* x) {
        // A scalar part, such as `maxval(z%re)` in `z(1:2)%re = maxval(z%re)`,
        // is evaluated once into a temporary, not once per element
        ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_ComplexConstructor(x);
        replace_current_expr(x, "_complex_constructor_");
    }

    void reinstantiate_result_type(ASR::ttype_t* type, ASR::ttype_t* declared_type,
            ASRUtils::ReplaceFunctionParamWithArg& replacer) {
        type = ASRUtils::type_get_past_allocatable_pointer(type);
        declared_type = ASRUtils::type_get_past_allocatable_pointer(declared_type);
        if (ASR::is_a<ASR::Array_t>(*type)) {
            ASR::Array_t* array = ASR::down_cast<ASR::Array_t>(type);
            if (ASR::is_a<ASR::Array_t>(*declared_type)) {
                ASR::Array_t* declared_array = ASR::down_cast<ASR::Array_t>(declared_type);
                LCOMPILERS_ASSERT(array->n_dims == declared_array->n_dims);
                for (size_t i = 0; i < array->n_dims; i++) {
                    // Only a bound that depends on the actuals needs
                    // rebinding. A constant one, such as the lower bound of
                    // one of a function reference, is kept as is.
                    if (array->m_dims[i].m_start && declared_array->m_dims[i].m_start &&
                            !ASRUtils::is_value_constant(
                                ASRUtils::expr_value(array->m_dims[i].m_start))) {
                        array->m_dims[i].m_start = replacer.replace_FunctionParam_with_arg(
                            declared_array->m_dims[i].m_start);
                    }
                    if (array->m_dims[i].m_length && declared_array->m_dims[i].m_length) {
                        array->m_dims[i].m_length = replacer.replace_FunctionParam_with_arg(
                            declared_array->m_dims[i].m_length);
                    }
                }
                declared_type = declared_array->m_type;
            }
            // An elemental reference has the actual's shape, but its element
            // type still comes from the scalar declared result.
            reinstantiate_result_type(array->m_type, declared_type, replacer);
        } else if (ASR::is_a<ASR::String_t>(*type) &&
                ASR::is_a<ASR::String_t>(*declared_type)) {
            ASR::String_t* string = ASR::down_cast<ASR::String_t>(type);
            ASR::String_t* declared_string = ASR::down_cast<ASR::String_t>(declared_type);
            // Assumed lengths belong to the caller; deferred lengths and
            // shapes belong to the returned descriptor, not the signature.
            if (string->m_len_kind == ASR::string_length_kindType::ExpressionLength &&
                    declared_string->m_len_kind == ASR::string_length_kindType::ExpressionLength &&
                    declared_string->m_len && !ASRUtils::is_value_constant(
                        ASRUtils::expr_value(declared_string->m_len))) {
                string->m_len = replacer.replace_FunctionParam_with_arg(
                    declared_string->m_len);
            }
        }
    }

    bool is_association_actual(ASR::expr_t* arg) {
        if (!arg) {
            return false;
        }
        arg = ASRUtils::get_past_array_physical_cast(arg);
        switch (arg->type) {
            case ASR::exprType::StringSection:
                return is_association_actual(
                    ASR::down_cast<ASR::StringSection_t>(arg)->m_arg);
            case ASR::exprType::StringItem:
                return is_association_actual(
                    ASR::down_cast<ASR::StringItem_t>(arg)->m_arg);
            case ASR::exprType::ComplexRe:
                return is_association_actual(
                    ASR::down_cast<ASR::ComplexRe_t>(arg)->m_arg);
            case ASR::exprType::ComplexIm:
                return is_association_actual(
                    ASR::down_cast<ASR::ComplexIm_t>(arg)->m_arg);
            case ASR::exprType::ArrayItem:
                return is_association_actual(
                    ASR::down_cast<ASR::ArrayItem_t>(arg)->m_v);
            case ASR::exprType::ArraySection:
                return is_association_actual(
                    ASR::down_cast<ASR::ArraySection_t>(arg)->m_v);
            case ASR::exprType::StructInstanceMember:
                return is_association_actual(
                    ASR::down_cast<ASR::StructInstanceMember_t>(arg)->m_v);
            case ASR::exprType::FunctionCall:
                return ASRUtils::is_pointer(ASRUtils::expr_type(arg));
            default: {
                ASR::Variable_t* root = designator_root_variable(arg);
                return (root && root->m_storage != ASR::storage_typeType::Parameter) ||
                    is_class_to_struct_view_of_variable(arg);
            }
        }
    }

    void stabilize_actual_selector(ASR::expr_t*& selector) {
        if (!selector || !contains_function_reference(selector)) {
            return;
        }
        ASR::expr_t** saved_expr = current_expr;
        bool saved_context = in_array_context;
        current_expr = &selector;
        in_array_context = false;
        replace_expr(selector);
        if (is_evaluated_once(selector)) {
            if (ASRUtils::is_array(ASRUtils::expr_type(selector))) {
                force_replace_current_expr_for_array(current_expr,
                    "_actual_selector_", al, current_body, current_scope,
                    exprs_with_target, false);
            } else {
                force_replace_current_expr_for_scalar(current_expr,
                    "_actual_selector_", al, current_body, current_scope,
                    exprs_with_target);
            }
        }
        in_array_context = saved_context;
        current_expr = saved_expr;
    }

    // Actual variables denote storage even for an INTENT(IN) dummy (for
    // example, a TARGET dummy may retain its address). Save selectors, never
    // their selected values, and leave pointer/allocatable identity intact.
    void stabilize_actual_designator(ASR::expr_t*& arg) {
        switch (arg->type) {
            case ASR::exprType::ArrayPhysicalCast:
                stabilize_actual_designator(
                    ASR::down_cast<ASR::ArrayPhysicalCast_t>(arg)->m_arg);
                break;
            case ASR::exprType::BufferCast:
                stabilize_actual_designator(
                    ASR::down_cast<ASR::BufferCast_t>(arg)->m_arg);
                break;
            case ASR::exprType::StringPhysicalCast:
                stabilize_actual_designator(
                    ASR::down_cast<ASR::StringPhysicalCast_t>(arg)->m_arg);
                break;
            case ASR::exprType::ArrayItem: {
                auto* item = ASR::down_cast<ASR::ArrayItem_t>(arg);
                stabilize_actual_designator(item->m_v);
                for (size_t i = 0; i < item->n_args; i++) {
                    stabilize_actual_selector(item->m_args[i].m_left);
                    stabilize_actual_selector(item->m_args[i].m_right);
                    stabilize_actual_selector(item->m_args[i].m_step);
                }
                break;
            }
            case ASR::exprType::ArraySection: {
                auto* section = ASR::down_cast<ASR::ArraySection_t>(arg);
                stabilize_actual_designator(section->m_v);
                for (size_t i = 0; i < section->n_args; i++) {
                    stabilize_actual_selector(section->m_args[i].m_left);
                    stabilize_actual_selector(section->m_args[i].m_right);
                    stabilize_actual_selector(section->m_args[i].m_step);
                }
                break;
            }
            case ASR::exprType::StructInstanceMember:
                stabilize_actual_designator(
                    ASR::down_cast<ASR::StructInstanceMember_t>(arg)->m_v);
                break;
            case ASR::exprType::StringSection: {
                auto* section = ASR::down_cast<ASR::StringSection_t>(arg);
                stabilize_actual_designator(section->m_arg);
                stabilize_actual_selector(section->m_start);
                stabilize_actual_selector(section->m_end);
                stabilize_actual_selector(section->m_step);
                break;
            }
            case ASR::exprType::StringItem: {
                auto* item = ASR::down_cast<ASR::StringItem_t>(arg);
                stabilize_actual_designator(item->m_arg);
                stabilize_actual_selector(item->m_idx);
                break;
            }
            case ASR::exprType::ComplexRe:
                stabilize_actual_designator(
                    ASR::down_cast<ASR::ComplexRe_t>(arg)->m_arg);
                break;
            case ASR::exprType::ComplexIm:
                stabilize_actual_designator(
                    ASR::down_cast<ASR::ComplexIm_t>(arg)->m_arg);
                break;
            case ASR::exprType::FunctionCall: {
                ASR::expr_t** saved_expr = current_expr;
                bool saved_context = in_array_context;
                current_expr = &arg;
                in_array_context = false;
                prepare_function_actuals(ASR::down_cast<ASR::FunctionCall_t>(arg));
                ASR::expr_t* pointer = ASRUtils::is_array(ASRUtils::expr_type(arg)) ?
                    create_temporary_variable_for_array(al, arg, current_scope,
                        "_actual_pointer_") :
                    create_temporary_variable_for_scalar(al, arg, current_scope,
                        "_actual_pointer_", true);
                current_body->push_back(al, ASRUtils::STMT(ASR::make_Associate_t(
                    al, arg->base.loc, pointer, arg, ASR::pointer_bounds_formType::NoPointerBounds)));
                arg = pointer;
                current_expr = saved_expr;
                in_array_context = saved_context;
                break;
            }
            default:
                break;
        }
    }

    static ASR::expr_t* restore_array_physical_type(Allocator& al,
            ASR::expr_t* expr, ASR::array_physical_typeType orig_ptype) {
        if (!expr || !ASRUtils::is_array(ASRUtils::expr_type(expr))) {
            return expr;
        }
        ASR::array_physical_typeType new_ptype =
            ASRUtils::extract_physical_type(ASRUtils::expr_type(expr));
        if (new_ptype == orig_ptype) {
            return expr;
        }
        ASR::ttype_t* cast_type = ASRUtils::duplicate_type(
            al, ASRUtils::expr_type(expr), nullptr, orig_ptype, true);
        return ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
            al, expr->base.loc, expr, new_ptype, orig_ptype,
            cast_type, nullptr));
    }

    void materialize_array_actual(ASR::expr_t*& arg,
            bool preserve_physical_type = true) {
        ASR::array_physical_typeType orig_ptype =
            ASRUtils::extract_physical_type(ASRUtils::expr_type(arg));
        ASR::ArrayPhysicalCast_t* cast = ASR::is_a<ASR::ArrayPhysicalCast_t>(*arg) ?
            ASR::down_cast<ASR::ArrayPhysicalCast_t>(arg) : nullptr;
        // Capture the value, not the call-only descriptor conversion. Semantic
        // casts remain part of the value, just as in ordinary call lowering.
        if (cast && cast->m_old != ASR::array_physical_typeType::AssumedRankArray) {
            arg = ASRUtils::get_past_array_physical_cast(arg);
        } else {
            cast = nullptr;
        }
        ASR::expr_t** saved_expr = current_expr;
        current_expr = &arg;
        force_replace_current_expr_for_array(current_expr, "_result_arg_",
            al, current_body, current_scope, exprs_with_target,
            is_assignment_target_array_section_item);
        if (cast) {
            arg = rebuild_array_physical_cast(al, cast, arg);
        } else if (preserve_physical_type) {
            arg = restore_array_physical_type(al, arg, orig_ptype);
        }
        current_expr = saved_expr;
    }

    void prepare_function_actuals(ASR::FunctionCall_t* x) {
        class PendingMetadata: public FunctionResultMetadataReplacer<PendingMetadata> {
            const FunctionCallPreparation& preparation;
        public:
            bool found = false;
            PendingMetadata(const FunctionCallPreparation& preparation):
                preparation(preparation) {}
            void replace_expr(ASR::expr_t* expr) {
                found |= expr && !ASRUtils::is_value_constant(
                    ASRUtils::expr_value(expr)) &&
                    !preparation.is_saved_metadata(expr);
            }
        } pending_metadata(call_preparation);
        pending_metadata.replace_ttype(x->m_type);
        ASR::ttype_t* declared_type = ASRUtils::get_FunctionType(
            x->m_name)->m_return_var_type;
        class MetadataArguments: public ASR::BaseWalkVisitor<MetadataArguments> {
        public:
            std::set<size_t> indices;
            void visit_StructType(const ASR::StructType_t& /*x*/) {}
            void visit_UnionType(const ASR::UnionType_t& /*x*/) {}
            void visit_FunctionType(const ASR::FunctionType_t& /*x*/) {}
            void visit_FunctionParam(const ASR::FunctionParam_t& param) {
                indices.insert(param.m_param_number);
            }
        } metadata_arguments;
        if (declared_type && pending_metadata.found) {
            metadata_arguments.visit_ttype(*declared_type);
        }
        // Fixed and descriptor-owned results still prepare their children,
        // but need no extra actual copies or canonical metadata substitution.
        size_t original_body_size = current_body->size();
        std::vector<ASR::expr_t*> original_args;
        for (size_t i = 0; i < x->n_args; i++) {
            original_args.push_back(x->m_args[i].m_value);
        }
        bool is_elemental = ASRUtils::is_elemental(x->m_name);
        ASR::expr_t** saved_expr = current_expr;
        for (size_t i = 0; i < x->n_args; i++) {
            ASR::expr_t*& arg = x->m_args[i].m_value;
            ASR::expr_t* old_base = ASRUtils::get_designator_base(arg);
            if (is_association_actual(arg)) {
                stabilize_actual_designator(arg);
            } else {
                bool restore_ptype = !is_elemental && arg &&
                    ASRUtils::is_array(ASRUtils::expr_type(arg));
                ASR::array_physical_typeType orig_ptype = restore_ptype ?
                    ASRUtils::extract_physical_type(ASRUtils::expr_type(arg)) :
                    ASR::array_physical_typeType::DescriptorArray;
                current_expr = &arg;
                replace_expr(arg);
                // Canonical specification expressions can call a helper
                // with this array. Prepare its data operand before emitting
                // either that helper call or the result allocation.
                if (arg && metadata_arguments.indices.count(i) &&
                        ASRUtils::is_array(ASRUtils::expr_type(arg)) &&
                        is_temporary_needed(arg)) {
                    materialize_array_actual(arg, !is_elemental);
                }
                if (restore_ptype) {
                    arg = restore_array_physical_type(al, arg, orig_ptype);
                }
            }
            ASRUtils::update_by_reference(x->m_args[i], old_base);
        }
        ASRUtils::set_by_reference(x->m_args, x->n_args, x->m_name);
        current_expr = saved_expr;
        for (size_t i = 0; i < x->n_args; i++) {
            x->m_dt = passed_object_dispatch(x->m_dt, original_args[i],
                x->m_args[i].m_value);
        }
        ASR::expr_t* shape_arg = ASRUtils::elemental_call_shape_arg(*x);
        if (shape_arg && !ASR::is_a<ASR::ArrayBroadcast_t>(*shape_arg)) {
            x->m_type = rebind_prepared_elemental_shape(al, x->m_type, &shape_arg, 1);
        } else if (is_elemental) {
            for (size_t i = 0; i < x->n_args; i++) {
                if (x->m_args[i].m_value && ASRUtils::is_array(
                        ASRUtils::expr_type(x->m_args[i].m_value)) &&
                        !ASR::is_a<ASR::ArrayBroadcast_t>(*x->m_args[i].m_value)) {
                    x->m_type = rebind_prepared_elemental_shape(al, x->m_type,
                        &x->m_args[i].m_value, 1);
                    break;
                }
            }
        }
        if (declared_type && pending_metadata.found) {
            for (size_t i: metadata_arguments.indices) {
                LCOMPILERS_ASSERT(i < x->n_args);
                ASR::expr_t* arg = x->m_args[i].m_value;
                if (!arg || is_association_actual(arg) || !is_evaluated_once(arg)) {
                    continue;
                }
                ASR::expr_t** current_expr_copy = current_expr;
                x->m_args[i].m_by_reference = true; // to the copy made here
                current_expr = &x->m_args[i].m_value;
                if (ASRUtils::is_array(ASRUtils::expr_type(arg))) {
                    materialize_array_actual(x->m_args[i].m_value, !is_elemental);
                } else if (ASRUtils::is_struct(*ASRUtils::expr_type(arg))) {
                    force_replace_current_expr_for_struct(current_expr,
                        "_result_arg_", al, current_body, current_scope,
                        exprs_with_target);
                } else {
                    force_replace_current_expr_for_scalar(current_expr,
                        "_result_arg_", al, current_body, current_scope,
                        exprs_with_target);
                }
                current_expr = current_expr_copy;
            }
            ASRUtils::set_by_reference(x->m_args, x->n_args, x->m_name);
            bool actuals_changed = current_body->size() != original_body_size;
            for (size_t i = 0; i < x->n_args; i++) {
                actuals_changed |= original_args[i] != x->m_args[i].m_value;
            }
            if (actuals_changed || evaluate_function_references_once) {
                // Rebuild all call-local result metadata from the canonical
                // formulas, after actuals have been saved. The instantiated old
                // type may contain independent copies of those source expressions.
                // The copy is changed in place below, then interned.
                ASR::ttype_t* return_type = ASRUtils::duplicate_type_mutable(al, x->m_type,
                    nullptr, ASRUtils::is_array(x->m_type) ?
                        ASRUtils::extract_physical_type(x->m_type) :
                        ASR::array_physical_typeType::DescriptorArray, true);
                Vec<ASR::call_arg_t> type_args;
                type_args.reserve(al, x->n_args);
                for (size_t i = 0; i < x->n_args; i++) {
                    ASR::call_arg_t arg = x->m_args[i];
                    if (arg.m_value) {
                        // Metadata inquiries use the descriptor, not the
                        // call-only physical conversion.
                        arg.m_value = ASRUtils::get_past_array_physical_cast(arg.m_value);
                    }
                    type_args.push_back(al, arg);
                }
                ASRUtils::ReplaceFunctionParamWithArg replacer(
                    al, type_args.p, type_args.size());
                reinstantiate_result_type(return_type, declared_type, replacer);
                class NormalizeMetadata:
                    public FunctionResultMetadataReplacer<NormalizeMetadata> {
                    Allocator& al;
                public:
                    NormalizeMetadata(Allocator& al): al(al) {}

                    void replace_ArrayPhysicalCast(ASR::ArrayPhysicalCast_t* cast) {
                        ASR::BaseExprReplacer<NormalizeMetadata>
                            ::replace_ArrayPhysicalCast(cast);
                        *current_expr = rebuild_array_physical_cast(al, cast);
                    }
                    void replace_ArraySize(ASR::ArraySize_t* size) {
                        ASR::BaseExprReplacer<NormalizeMetadata>
                            ::replace_ArraySize(size);
                        if (ASR::is_a<ASR::ArraySection_t>(
                                *ASRUtils::get_past_array_physical_cast(size->m_v))) {
                            *current_expr = ASRUtils::EXPR(
                                ASRUtils::make_ArraySize_t_util(al, size->base.base.loc,
                                    size->m_v, size->m_dim, size->m_type,
                                    size->m_value, true));
                        }
                    }
                    void replace_FunctionCall(ASR::FunctionCall_t* call) {
                        ASR::BaseExprReplacer<NormalizeMetadata>
                            ::replace_FunctionCall(call);
                        if (ASR::symbol_t* resolved =
                                ASRUtils::resolve_overridden_struct_method(call)) {
                            call->m_name = resolved;
                        }
                        // Stripping call-only physical casts from `type_args`
                        // leaves array arguments to helper/specification
                        // function calls with the caller's physical type;
                        // re-cast them to what the callee expects.
                        ASR::Function_t* callee = ASRUtils::get_function(call->m_name);
                        if (callee != nullptr) {
                            ASR::FunctionType_t* ftype = ASRUtils::get_FunctionType(callee);
                            for (size_t i = 0; i < call->n_args && i < ftype->n_arg_types; i++) {
                                ASR::expr_t* arg = call->m_args[i].m_value;
                                if (!arg) continue;
                                ASR::ttype_t* arg_type = ASRUtils::expr_type(arg);
                                ASR::ttype_t* param_type = ftype->m_arg_types[i];
                                if (ASRUtils::is_array(arg_type) && ASRUtils::is_array(param_type)) {
                                    ASR::array_physical_typeType arg_ptype =
                                        ASRUtils::extract_physical_type(arg_type);
                                    ASR::array_physical_typeType param_ptype =
                                        ASRUtils::extract_physical_type(param_type);
                                    if (arg_ptype != param_ptype) {
                                        ASR::ttype_t* target_type = nullptr;
                                        if (param_ptype == ASR::array_physical_typeType::DescriptorArray) {
                                            target_type = ASRUtils::duplicate_type(
                                                al, arg_type, nullptr, param_ptype, true);
                                        } else {
                                            ASRUtils::ReplaceFunctionParamWithArg r(
                                                al, call->m_args, call->n_args);
                                            target_type = r.replace_type(param_type);
                                        }
                                        call->m_args[i].m_value = ASRUtils::EXPR(
                                            ASRUtils::make_ArrayPhysicalCast_t_util(
                                                al, arg->base.loc, arg, arg_ptype, param_ptype,
                                                target_type, nullptr));
                                    }
                                }
                            }
                        }
                    }
                } normalize_metadata(al);
                // A formal descriptor in a metadata inquiry may have been
                // replaced by a fixed-size or pointer-array actual.
                normalize_metadata.replace_ttype(return_type);
                ASRUtils::ProcedureTypeImporter(al, current_scope, true)
                    .replace_ttype(return_type);
                // Specification values are those on entry to this call, not
                // values obtained after an INOUT/OUT dummy has changed storage.
                class SaveMetadata: public FunctionResultMetadataReplacer<SaveMetadata> {
                    ReplaceExprWithTemporary& owner;
                public:
                    SaveMetadata(ReplaceExprWithTemporary& owner): owner(owner) {}
                    void replace_expr(ASR::expr_t* expr) {
                        if (expr && !ASRUtils::is_value_constant(
                                ASRUtils::expr_value(expr)) &&
                                !owner.call_preparation.is_saved_metadata(expr)) {
                            std::string name = PassUtils::temporary_name(
                                owner.current_scope, "_result_metadata_");
                            ASR::stmt_t* assignment;
                            *current_expr = PassUtils::create_auxiliary_variable_for_expr(
                                expr, name, owner.al, owner.current_scope, assignment);
                            owner.call_preparation.metadata_values.insert(
                                ASR::down_cast<ASR::Var_t>(*current_expr)->m_v);
                            owner.current_body->push_back(owner.al, assignment);
                        }
                    }
                } save_metadata(*this);
                save_metadata.replace_ttype(return_type);
                x->m_type = ASR::intern_ttype_tree(al, return_type);
            }
        }
    }

    void replace_FunctionCall(ASR::FunctionCall_t* x) {
        bool prev_non_elemental = in_non_elemental_call;
        if( !ASRUtils::is_elemental(x->m_name) ) {
            in_non_elemental_call = true;
        }
        prepare_function_actuals(x);
        in_non_elemental_call = prev_non_elemental;
        if( ASRUtils::is_elemental(x->m_name) && !ASR::is_a<ASR::StructType_t>(*x->m_type)) {
            // ASR::Function_t* f = ASR::down_cast<ASR::Function_t>(x->m_name);
            // std::cout << f << "\n";
            if (ASRUtils::is_array(x->m_type)) {
                // The function is invoked once per element: see replace_expr.
                for (size_t i = 0; i < x->n_args; i++) {
                    if (ASRUtils::contains_finalizable_function_reference(
                            x->m_args[i].m_value) ||
                        (evaluate_function_references_once &&
                            contains_function_reference(x->m_args[i].m_value) &&
                            !ASRUtils::is_array(ASRUtils::expr_type(
                                x->m_args[i].m_value)))) {
                        ASR::expr_t** current_expr_copy = current_expr;
                        ASR::expr_t* old_base = ASRUtils::get_designator_base(
                            x->m_args[i].m_value);
                        current_expr = &x->m_args[i].m_value;
                        replace_expr(x->m_args[i].m_value);
                        current_expr = current_expr_copy;
                        ASRUtils::update_by_reference(x->m_args[i], old_base);
                    }
                }
                ASRUtils::set_by_reference(x->m_args, x->n_args, x->m_name);
            }
            return ;
        }
        // Left to subroutine_from_function (see replace_expr).
        if( !in_array_context &&
                ASRUtils::is_finalizable_function_reference(*current_expr) ) {
            return ;
        }

        if( is_current_expr_linked_to_target(exprs_with_target, current_expr) && ASRUtils::is_array(x->m_type) ) {
            targetType target_Type = exprs_with_target[*current_expr].second;
            ASR::expr_t* target = exprs_with_target[*current_expr].first;
            ASR::array_index_t* m_args = nullptr; size_t n_args = 0;
            ASRUtils::extract_indices(target, m_args, n_args);
            if( (target_Type == targetType::OriginalTarget && (realloc_lhs || assignment_realloc_lhs ||
                 ASRUtils::is_array_indexed_with_array_indices(m_args, n_args) ||
                 is_strided_struct_designator(target) ||
                 ((ASRUtils::is_array(ASRUtils::expr_type(target)) ||
                   ASRUtils::is_array(x->m_type)) &&
                   is_common_symbol_present_in_lhs_and_rhs(al, target, *current_expr, dummies_sharing_actual))) ) ||
                 target_Type == targetType::GeneratedTargetPointerForArraySection ||
                (!ASRUtils::is_allocatable(target) && ASRUtils::is_allocatable(x->m_type)) ||
                // The call associates its pointer result; the assignment copies from it.
                ASRUtils::is_pointer(x->m_type) ) {
                force_replace_current_expr_for_array(current_expr, std::string("_function_call_") +
                                           ASRUtils::symbol_name(x->m_name), al, current_body, current_scope,
                                           exprs_with_target, is_assignment_target_array_section_item);
                return ;
            }
        }
        if( !ASRUtils::is_array(x->m_type) &&
               is_common_symbol_present_in_lhs_and_rhs(al, lhs_var, *current_expr, dummies_sharing_actual) ) {
            force_replace_current_expr_for_scalar(current_expr, std::string("_function_call_") +
                                           ASRUtils::symbol_name(x->m_name), al, current_body, current_scope, exprs_with_target);
            return ;
        }

        replace_current_expr(x, std::string("_function_call_") +
            ASRUtils::symbol_name(x->m_name));
    }

    void replace_ArrayPhysicalCast(ASR::ArrayPhysicalCast_t* x) {
        ASR::expr_t* original_arg = x->m_arg;
        ASR::ttype_t* original_type = ASRUtils::expr_type(original_arg);
        ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_ArrayPhysicalCast(x);
        // An unchanged conversion can carry explicit-shape dummy bounds,
        // rather than the source object's shape.
        if (x->m_arg != original_arg ||
                ASRUtils::expr_type(x->m_arg) != original_type ||
                ASRUtils::extract_physical_type(ASRUtils::expr_type(x->m_arg)) != x->m_old) {
            *current_expr = rebuild_array_physical_cast(al, x);
        }
    }

    void replace_IntrinsicArrayFunction(ASR::IntrinsicArrayFunction_t* x) {
        std::vector<ASR::expr_t*> original_args;
        for (size_t i = 0; i < x->n_args; i++) {
            original_args.push_back(x->m_args[i]);
        }
        // The elementwise operand of a reduction that array_op lowers into
        // a loop is read in place, as an operand of the reduction, not
        // evaluated on its own (see replace_IntegerBinOp)
        ASR::expr_t* parent_expr_copy = parent_expr;
        if (is_reduction_lowered_to_loop(&x->base, exprs_with_target)) {
            parent_expr = &x->base;
        }
        bool prev_non_elemental = in_non_elemental_call;
        in_non_elemental_call = true;
        ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_IntrinsicArrayFunction(x);
        in_non_elemental_call = prev_non_elemental;
        parent_expr = parent_expr_copy;
        x->m_type = rebind_prepared_actuals_in_type(al, x->m_type,
            original_args, x->m_args);
        std::string name_hint = std::string("_intrinsic_array_function_") + ASRUtils::get_array_intrinsic_name(x->m_arr_intrinsic_id);
        bool is_linked_to_target = is_current_expr_linked_to_target(exprs_with_target, current_expr);
        if (!ASRUtils::is_array(x->m_type)) {
            if (!is_linked_to_target ||
                exprs_with_target[*current_expr].second ==
                    targetType::GeneratedTargetPointerForArraySection ||
                ASRUtils::is_array(ASRUtils::expr_type(exprs_with_target[*current_expr].first)) ||
                is_common_symbol_present_in_lhs_and_rhs(
                    al, exprs_with_target[*current_expr].first, *current_expr, dummies_sharing_actual)) {
                force_replace_current_expr_for_scalar(current_expr, name_hint, al, current_body, current_scope, exprs_with_target);
            } else {
                replace_current_expr(x, name_hint);
            }
        } else if (is_linked_to_target && (
            (static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Transpose) == x->m_arr_intrinsic_id &&
             exprs_with_target[*current_expr].second == targetType::OriginalTarget) ||
            exprs_with_target[*current_expr].second ==
                targetType::GeneratedTargetPointerForArraySection ||
            is_strided_struct_designator(exprs_with_target[*current_expr].first) ||
            ASR::is_a<ASR::StringSection_t>(*exprs_with_target[*current_expr].first) ||
            is_common_symbol_present_in_lhs_and_rhs(
                al, exprs_with_target[*current_expr].first, *current_expr, dummies_sharing_actual))
        ) {
            // x = transpose(x), where 'x' is user-variable
            // needs have a temporary, there might be more
            // intrinsic array functions needing this. The function cannot
            // return into the substrings of an array, `x(:,:)(2:3)`, either.
            force_replace_current_expr_for_array(current_expr, name_hint, al, current_body, current_scope,
                                                exprs_with_target, is_assignment_target_array_section_item);
        } else if (is_linked_to_target &&
                exprs_with_target[*current_expr].second == targetType::OriginalTarget &&
                ASRUtils::is_allocatable(x->m_type) &&
                !ASRUtils::is_allocatable(exprs_with_target[*current_expr].first)) {
            // An intrinsic array function can have an allocatable result, such
            // as shape() of an assumed-rank array. A later pass
            // (intrinsic_function) implements it as a function whose result
            // argument is allocatable, so it cannot be returned straight into
            // a non-allocatable target. Return it into an allocatable
            // temporary and copy that into the target, as replace_FunctionCall
            // does for the same case.
            force_replace_current_expr_for_array(current_expr, name_hint, al, current_body, current_scope,
                                                exprs_with_target, is_assignment_target_array_section_item);
        } else {
            replace_current_expr(x, name_hint);
        }
    }

    void replace_IntrinsicImpureFunction(ASR::IntrinsicImpureFunction_t* x) {
        replace_current_expr(x, std::string("_intrinsic_impure_function_") +
            ASRUtils::get_impure_intrinsic_name(x->m_impure_intrinsic_id));
    }

    void replace_StructConstructor(ASR::StructConstructor_t* x) {
        replace_current_expr(x, "_struct_constructor_");
    }

    void replace_StructConstant(ASR::StructConstant_t* /*x*/) {
        // A StructConstant is emitted as static data, so its arguments
        // must stay constants and are never replaced by temporaries
    }

    void replace_EnumConstructor(ASR::EnumConstructor_t* x) {
        replace_current_expr(x, "_enum_constructor_");
    }

    void replace_UnionConstructor(ASR::UnionConstructor_t* x) {
        replace_current_expr(x, "_union_constructor_");
    }

    void replace_ImpliedDoLoop(ASR::ImpliedDoLoop_t* x) {
        replace_current_expr(x, "_implied_do_loop_");
    }

    void replace_ListConstant(ASR::ListConstant_t* x) {
        replace_current_expr(x, "_list_constant_");
    }

    void replace_SetConstant(ASR::SetConstant_t* x) {
        replace_current_expr(x, "_set_constant_");
    }

    void replace_TupleConstant(ASR::TupleConstant_t* x) {
        replace_current_expr(x, "_tuple_constant_");
    }

    void replace_StringSection(ASR::StringSection_t* x) {
        replace_current_expr(x, "_string_section_");
    }

    void replace_DictConstant(ASR::DictConstant_t* x) {
        replace_current_expr(x, "_dict_constant_");
    }

    void replace_ArrayConstructor(ASR::ArrayConstructor_t* x) {
        bool prev_non_elemental = in_non_elemental_call;
        in_non_elemental_call = true;
        ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_ArrayConstructor(x);
        in_non_elemental_call = prev_non_elemental;
        replace_current_expr(x, "_array_constructor_");
    }

    void replace_ArrayConstant(ASR::ArrayConstant_t* /*x*/) {
        // assign a temporary variable only when either
        // (a). there is no target, e.g. size([1, 2, 3])
        // (b). there is an OriginalTarget and realloc_lhs is true e.g. `x = [1, 2, 3, 4]`
        if (exprs_with_target.find(*current_expr) == exprs_with_target.end() ||
            (exprs_with_target[*current_expr].second == targetType::OriginalTarget &&
             (realloc_lhs || assignment_realloc_lhs))) {
            force_replace_current_expr_for_array(current_expr, "_array_constant_", al, current_body, current_scope,
                                                exprs_with_target, is_assignment_target_array_section_item);
        }
    }

    ASR::expr_t* generate_associate_for_array_section(ASR::expr_t** &current_expr, Allocator& al, const Location &loc,
        SymbolTable* &current_scope, Vec<ASR::stmt_t*>* &current_body) {
        size_t value_n_dims = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(*current_expr));
        ASR::ttype_t* tmp_type = ASRUtils::create_array_type_with_empty_dims(
                al, value_n_dims, ASRUtils::expr_type(*current_expr));
        tmp_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, tmp_type));
        ASR::expr_t* array_expr_ptr = create_temporary_variable_for_array(
                al, loc, current_scope, "_array_section_pointer_", tmp_type, *current_expr);
        current_body->push_back(al, ASRUtils::STMT(ASR::make_Associate_t(
                al, loc, array_expr_ptr, *current_expr, ASR::pointer_bounds_formType::NoPointerBounds)));
        *current_expr = array_expr_ptr;
        return array_expr_ptr;
    }

    // The designator of a coindexed object names storage on another image,
    // which the coarray pass reads or writes as a whole, so no part of it
    // may be replaced by a local temporary. Only the expressions inside it
    // (subscripts and cosubscripts) are.
    void replace_coindexed_designator(ASR::expr_t* x) {
        ASR::expr_t** current_expr_copy = current_expr;
        auto replace_in = [&](ASR::expr_t*& e) {
            if( e == nullptr ) return ;
            current_expr = &e;
            replace_expr(e);
        };
        auto replace_indices = [&](ASR::array_index_t* args, size_t n_args) {
            for( size_t i = 0; i < n_args; i++ ) {
                replace_in(args[i].m_left);
                replace_in(args[i].m_right);
                replace_in(args[i].m_step);
            }
        };
        if( ASR::is_a<ASR::ArraySection_t>(*x) ) {
            ASR::ArraySection_t* s = ASR::down_cast<ASR::ArraySection_t>(x);
            replace_indices(s->m_args, s->n_args);
            replace_coindexed_designator(s->m_v);
        } else if( ASR::is_a<ASR::ArrayItem_t>(*x) ) {
            ASR::ArrayItem_t* s = ASR::down_cast<ASR::ArrayItem_t>(x);
            replace_indices(s->m_args, s->n_args);
            replace_coindexed_designator(s->m_v);
        } else if( ASR::is_a<ASR::StructInstanceMember_t>(*x) ) {
            replace_coindexed_designator(
                ASR::down_cast<ASR::StructInstanceMember_t>(x)->m_v);
        }
        current_expr = current_expr_copy;
    }

    void replace_CoarrayRef(ASR::CoarrayRef_t* x) {
        replace_coindexed_designator(x->m_var);
        ASR::expr_t** current_expr_copy = current_expr;
        for( size_t i = 0; i < x->n_coindices; i++ ) {
            if( x->m_coindices[i].m_index == nullptr ) continue;
            current_expr = &(x->m_coindices[i].m_index);
            replace_expr(x->m_coindices[i].m_index);
        }
        current_expr = current_expr_copy;
    }

    void replace_ArraySection(ASR::ArraySection_t* x) {
        if( sections_read_in_place != nullptr &&
                sections_read_in_place->count(&x->base) > 0 ) {
            return ;
        }
        ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_ArraySection(x);
        if( ASRUtils::is_array_indexed_with_array_indices(x) ) {
            bool keep_in_where = inside_where && !in_non_elemental_call;
            for( size_t i = 0; i < x->n_args; i++ ) {
                if( is_temporary_needed(x->m_args[i].m_right) &&
                    !(keep_in_where &&
                      ASRUtils::is_vector_subscripted_selection(
                          ASRUtils::get_past_array_physical_cast(x->m_args[i].m_right))) ) {
                    x->m_args[i].m_right = create_and_allocate_temporary_variable_for_array(
                        x->m_args[i].m_right, "_vector_subscript_", al, current_body,
                        current_scope, exprs_with_target);
                }
            }
            bool aliases_lhs = is_common_symbol_present_in_lhs_and_rhs(
                al, lhs_var, x->m_v, dummies_sharing_actual);
            if( (!keep_in_where &&
                 exprs_with_target.find(*current_expr) == exprs_with_target.end() &&
                 !is_assignment_target_array_section_item) ||
                aliases_lhs ) {
                *current_expr = create_and_allocate_temporary_variable_for_array(
                    *current_expr, "_array_section_", al, current_body,
                    current_scope, exprs_with_target);
            }
            return ;
        }

        const Location& loc = x->base.base.loc;
        if( is_simd_expression ) {
            if( is_current_expr_linked_to_target(exprs_with_target, current_expr) ) {
                return ;
            }

            ASR::expr_t* array_expr_ptr = generate_associate_for_array_section(current_expr,
                al, loc, current_scope, current_body);

            array_expr_ptr = create_temporary_variable_for_array(
                al, loc, current_scope, "_array_section_copy_", simd_type);
            current_body->push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                    al, loc, array_expr_ptr, *current_expr, nullptr, false, false)));
            *current_expr = array_expr_ptr;
            return ;
        }

        if( exprs_with_target.find(*current_expr) != exprs_with_target.end() ) {
            // For self-referential section assignments, aliasing RHS as a pointer can
            // violate Fortran assignment semantics for overlapping slices.
            if (is_common_symbol_present_in_lhs_and_rhs(al, lhs_var, x->m_v, dummies_sharing_actual)) {
                *current_expr = create_and_allocate_temporary_variable_for_array(
                    *current_expr, "_array_section_", al, current_body,
                    current_scope, exprs_with_target);
            } else {
                generate_associate_for_array_section(current_expr, al, loc, current_scope, current_body);
            }
            return ;
        }

        replace_current_expr(x, "_array_section_");
    }

    // `associated(p, a(i::k))` asks for the storage of the section, so the
    // section is bound to a pointer and not copied.
    void replace_PointerAssociated(ASR::PointerAssociated_t* x) {
        ASR::expr_t* target = x->m_tgt == nullptr ? nullptr :
            ASRUtils::get_past_array_physical_cast(x->m_tgt);
        if( target == nullptr || !ASR::is_a<ASR::ArraySection_t>(*target) ||
            ASRUtils::is_array_indexed_with_array_indices(
                ASR::down_cast<ASR::ArraySection_t>(target)) ) {
            ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_PointerAssociated(x);
            return ;
        }
        ASR::expr_t** current_expr_copy = current_expr;
        current_expr = &(x->m_ptr);
        replace_expr(x->m_ptr);
        ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_ArraySection(
            ASR::down_cast<ASR::ArraySection_t>(target));
        x->m_tgt = target;
        current_expr = &(x->m_tgt);
        generate_associate_for_array_section(current_expr, al, target->base.loc,
            current_scope, current_body);
        current_expr = current_expr_copy;
    }

    void replace_StructInstanceMember(ASR::StructInstanceMember_t* x) {
        ASR::StructInstanceMember_t* innermost = x;
        while( ASR::is_a<ASR::StructInstanceMember_t>(*innermost->m_v) ) {
            innermost = ASR::down_cast<ASR::StructInstanceMember_t>(innermost->m_v);
        }
        // For a component of a non-vector-subscripted array section (both
        // non-polymorphic and polymorphic, e.g. `arr(:)%x`, `arr(1:n:2)%sub%x`),
        // bind the section to a pointer temporary instead of copying the
        // derived-type array. This avoids deep copies, preserves dynamic
        // element strides for polymorphic arrays, and never instantiates an
        // abstract declared type. If the section aliases the assignment target,
        // materialize a temporary of only the extracted component type.
        if( ASR::is_a<ASR::ArraySection_t>(*innermost->m_v) &&
            !ASRUtils::is_array_indexed_with_array_indices(
                ASR::down_cast<ASR::ArraySection_t>(innermost->m_v)) ) {
            if( sections_read_in_place != nullptr &&
                sections_read_in_place->count(innermost->m_v) > 0 ) {
                return ;
            }
            ASR::expr_t** current_expr_copy = current_expr;
            current_expr = &(innermost->m_v);
            ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_ArraySection(
                ASR::down_cast<ASR::ArraySection_t>(innermost->m_v));
            bool aliases_lhs = is_common_symbol_present_in_lhs_and_rhs(
                al, lhs_var, innermost->m_v, dummies_sharing_actual);
            generate_associate_for_array_section(current_expr, al,
                innermost->m_v->base.loc, current_scope, current_body);
            current_expr = current_expr_copy;
            if( aliases_lhs &&
                ASRUtils::is_array(x->m_type) &&
                !ASRUtils::is_array(ASRUtils::symbol_type(x->m_m)) ) {
                *current_expr = create_and_allocate_temporary_variable_for_array(
                    *current_expr, "_struct_member_", al, current_body,
                    current_scope, exprs_with_target,
                    is_assignment_target_array_section_item);
            }
            return ;
        }
        // For a component of a vector-subscripted polymorphic array (e.g.
        // `p([1, 3])%y`, `p(idx)%sub%y`, `p(idx)%arr(2)`), do not copy the
        // polymorphic base into a temporary of its declared type (which is
        // invalid when the declared type is abstract and too small for
        // extended dynamic types). Instead, evaluate its subscripts and
        // materialize a temporary of the extracted component array itself
        // (for `p(idx)%arr(2)`, the enclosing `replace_ArrayItem` materializes
        // the indexed element array).
        if( ASRUtils::is_vector_subscripted_selection(innermost->m_v) &&
            ASRUtils::is_class_type(
                ASRUtils::extract_type(ASRUtils::expr_type(innermost->m_v))) ) {
            ASR::expr_t** current_expr_copy = current_expr;
            current_expr = &(innermost->m_v);
            if( ASR::is_a<ASR::ArraySection_t>(*innermost->m_v) ) {
                ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_ArraySection(
                    ASR::down_cast<ASR::ArraySection_t>(innermost->m_v));
            } else {
                ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_ArrayItem(
                    ASR::down_cast<ASR::ArrayItem_t>(innermost->m_v));
            }
            ASR::array_index_t* m_args = nullptr; size_t n_args = 0;
            ASRUtils::extract_indices(innermost->m_v, m_args, n_args);
            for( size_t i = 0; i < n_args; i++ ) {
                if( is_temporary_needed(m_args[i].m_right) ) {
                    m_args[i].m_right = create_and_allocate_temporary_variable_for_array(
                        m_args[i].m_right, "_vector_subscript_", al, current_body,
                        current_scope, exprs_with_target);
                }
            }
            current_expr = current_expr_copy;
            // The target `w(idx)%u(2) = ...` is assigned in place, through
            // `w(idx(i))`, so only its subscripts are evaluated beforehand.
            if( innermost->m_v == assignment_target_vector_base ) {
                return ;
            }
            if( ASRUtils::is_array(x->m_type) &&
                !ASRUtils::is_array(ASRUtils::symbol_type(x->m_m)) ) {
                *current_expr = create_and_allocate_temporary_variable_for_array(
                    *current_expr, "_struct_member_", al, current_body,
                    current_scope, exprs_with_target,
                    is_assignment_target_array_section_item);
            }
            return ;
        }
        ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_StructInstanceMember(x);
    }

    void replace_ArrayTranspose(ASR::ArrayTranspose_t* x) {
        bool prev_non_elemental = in_non_elemental_call;
        in_non_elemental_call = true;
        ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_ArrayTranspose(x);
        in_non_elemental_call = prev_non_elemental;
        replace_current_expr(x, "_array_transpose_");
    }

    void replace_ArrayPack(ASR::ArrayPack_t* x) {
        bool prev_non_elemental = in_non_elemental_call;
        in_non_elemental_call = true;
        ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_ArrayPack(x);
        in_non_elemental_call = prev_non_elemental;
        replace_current_expr(x, "_array_pack_");
    }

    // An array that the elements of `x` can be read from by subscripts:
    // `x` itself if it is a variable, else a temporary copy of it.
    ASR::expr_t* get_subscriptable_array(ASR::expr_t* x, const std::string& name_hint) {
        ASR::expr_t* array = ASRUtils::get_past_array_physical_cast(x);
        if (ASR::is_a<ASR::Var_t>(*array) &&
                !ASRUtils::is_assumed_rank_array(ASRUtils::expr_type(array))) {
            return array;
        }
        return create_and_allocate_temporary_variable_for_array(
            x, name_hint, al, current_body, current_scope, exprs_with_target);
    }

    // Loops over the elements of `array` in array element order, executing
    // `body(element)` for each of them.
    ASR::stmt_t* loop_over_array_elements(ASR::expr_t* array,
            const std::function<std::vector<ASR::stmt_t*>(ASR::expr_t*)>& body) {
        const Location& loc = array->base.loc;
        ASRUtils::ASRBuilder b(al, loc);
        int rank = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(array));
        std::vector<ASR::expr_t*> indices;
        for (int i = 0; i < rank; i++) {
            indices.push_back(create_temporary_variable_for_array(al, loc,
                current_scope, "_reshape_pad_index_", b.int_type(4)));
        }
        std::vector<ASR::stmt_t*> loop_body = body(b.ArrayItem_01(array, indices));
        // The first subscript varies fastest
        for (int i = 0; i < rank; i++) {
            loop_body = {b.DoLoop(indices[i], b.GetLBound(array, i + 1),
                b.GetUBound(array, i + 1), loop_body)};
        }
        return loop_body[0];
    }

    /*
        The code generators apply `pad` only to a `source` of numeric or
        logical type stored inline. Otherwise `pad` is applied here:
        `reshape` is given a new `source` of `product(shape)` elements, the
        elements of `source` followed by those of `pad`, repeated as often
        as needed, each assigned (deep copied) from its original:

            allocate(padded(product(shape)))
            k = 0
            do over the elements e of source in array element order
                if (k < product(shape)) padded(k + 1) = e
                k = k + 1
            end do
            do while (k < product(shape) .and. size(pad) > 0)
                do over the elements e of pad in array element order
                    if (k < product(shape)) padded(k + 1) = e
                    k = k + 1
                end do
            end do
    */
    void append_reshape_pad_to_source(ASR::ArrayReshape_t* x) {
        if (x->m_pad == nullptr || x->m_value != nullptr || current_body == nullptr) {
            return;
        }
        ASR::ttype_t* source_type = ASRUtils::expr_type(x->m_array);
        ASR::ttype_t* element_type = ASRUtils::extract_type(source_type);
        bool is_struct = ASR::is_a<ASR::StructType_t>(*element_type);
        if ((!is_struct && ASRUtils::extract_physical_type(source_type) ==
                ASR::array_physical_typeType::FixedSizeArray &&
                x->m_order == nullptr) ||
                ASRUtils::is_class_type(element_type)) {
            return;
        }
        copy_reshape_source_and_pad(x);
    }

    // Gives `x` a contiguous rank 1 `source` that holds the elements of
    // `source` and `pad` (see append_reshape_pad_to_source).
    void copy_reshape_source_and_pad(ASR::ArrayReshape_t* x) {
        ASR::ttype_t* source_type = ASRUtils::expr_type(x->m_array);
        bool is_character = ASRUtils::is_character(*source_type);
        const Location& loc = x->base.base.loc;
        ASRUtils::ASRBuilder b(al, loc);
        ASR::ttype_t* index_type = b.int_type(4);
        ASR::expr_t* result_size = nullptr;
        int64_t fixed_result_size = ASRUtils::get_fixed_size_of_array(x->m_type);
        if (fixed_result_size >= 0) {
            result_size = b.i32(fixed_result_size);
        } else {
            ASR::expr_t* shape = get_subscriptable_array(x->m_shape, "_reshape_shape_");
            int rank = ASRUtils::extract_n_dims_from_ttype(x->m_type);
            ASR::expr_t* product = nullptr;
            for (int i = 0; i < rank; i++) {
                ASR::expr_t* extent = b.i2i_t(b.ArrayItem_01(shape,
                    {b.Add(b.GetLBound(shape, 1), b.i32(i))}), index_type);
                product = product ? b.Mul(product, extent) : extent;
            }
            result_size = create_temporary_variable_for_array(al, loc,
                current_scope, "_reshape_result_size_", index_type);
            current_body->push_back(al, b.Assignment(result_size, product));
        }
        ASR::expr_t* source = get_subscriptable_array(x->m_array, "_reshape_source_");
        ASR::expr_t* pad = x->m_pad ?
            get_subscriptable_array(x->m_pad, "_reshape_pad_") : nullptr;
        ASR::ttype_t* padded_type = normalize_string_temporary_type(al, loc,
            ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(
                al, loc, ASRUtils::create_array_type_with_empty_dims(al, 1, source_type))),
            true);
        ASR::expr_t* padded = create_temporary_variable_for_array(al, loc,
            current_scope, "_reshape_padded_source_", padded_type, source);
        ASR::expr_t* k = create_temporary_variable_for_array(al, loc,
            current_scope, "_reshape_pad_count_", index_type);

        Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
        ASR::dimension_t dim;
        dim.loc = loc;
        dim.m_start = b.i32(1);
        dim.m_length = result_size;
        dims.push_back(al, dim);
        current_body->push_back(al, b.Deallocate(padded));
        current_body->push_back(al, b.Allocate(padded, dims.p, dims.n,
            is_character ? b.StringLen(source) : nullptr));
        current_body->push_back(al, b.Assignment(k, b.i32(0)));
        auto append_element = [&](ASR::expr_t* element) -> std::vector<ASR::stmt_t*> {
            return {
                b.If(b.Lt(k, result_size), {
                    b.Assignment(b.ArrayItem_01(padded, {b.Add(k, b.i32(1))}), element)
                }, {}),
                b.Assignment(k, b.Add(k, b.i32(1)))
            };
        };
        current_body->push_back(al, loop_over_array_elements(source, append_element));
        if (pad) {
            current_body->push_back(al, b.While(
                b.And(b.Lt(k, result_size), b.Gt(b.ArraySize(pad, nullptr, index_type), b.i32(0))),
                {loop_over_array_elements(pad, append_element)}));
        }
        x->m_array = padded;
        x->m_pad = nullptr;
    }

    /*
        Evaluates `reshape` of a character array into a new variable, which
        is returned. The elements of a character array share one length,
        which may only be known at run time, and their characters are stored
        apart from the array descriptor, so the elements are assigned one by
        one instead of being copied as raw bytes by the code generators:

            allocate(character(len(source)) :: result(shape(1), shape(2), ...))
            do i2 = 1, shape(2)
                do i1 = 1, shape(1)
                    result(i1, i2) = source(1 + (i1 - 1)*stride1 + (i2 - 1)*stride2)
                end do
            end do

        where `source` is of rank 1 with `pad` appended, and the strides
        follow from `shape` and `order`: subscript order(1) varies fastest.
        The result does not share storage with `source`, so it can be
        assigned to `source` itself, and that assignment converts the length
        of the elements to the length of its variable.
    */
    ASR::expr_t* evaluate_character_reshape(ASR::ArrayReshape_t* x) {
        const Location& loc = x->base.base.loc;
        ASRUtils::ASRBuilder b(al, loc);
        ASR::ttype_t* index_type = b.int_type(4);
        int rank = ASRUtils::extract_n_dims_from_ttype(x->m_type);
        if (x->m_pad || ASRUtils::extract_n_dims_from_ttype(
                ASRUtils::expr_type(x->m_array)) != 1) {
            copy_reshape_source_and_pad(x);
        } else {
            x->m_array = get_subscriptable_array(x->m_array, "_reshape_source_");
        }
        ASR::expr_t* source = x->m_array;
        ASR::expr_t* result = create_temporary_variable_for_array(
            al, &x->base, current_scope, "_array_reshape_", false, false);
        insert_allocate_stmt_for_array(al, result, &x->base, current_body);

        auto save = [&](const std::string& name_hint, ASR::expr_t* value) {
            ASR::expr_t* variable = create_temporary_variable_for_array(al, loc,
                current_scope, name_hint, index_type);
            current_body->push_back(al, b.Assignment(variable, value));
            return variable;
        };
        std::vector<ASR::expr_t*> strides;
        ASR::expr_t* next_stride = save("_reshape_next_stride_", b.i32(1));
        if (x->m_order == nullptr) {
            for (int i = 0; i < rank; i++) {
                strides.push_back(save("_reshape_stride_", next_stride));
                current_body->push_back(al, b.Assignment(next_stride,
                    b.Mul(next_stride, b.ArraySize(result, b.i32(i + 1), index_type))));
            }
        } else {
            ASR::expr_t* order = get_subscriptable_array(x->m_order, "_reshape_order_");
            for (int i = 0; i < rank; i++) {
                strides.push_back(save("_reshape_stride_", b.i32(0)));
            }
            for (int i = 0; i < rank; i++) {
                ASR::expr_t* dim = save("_reshape_order_dim_", b.i2i_t(b.ArrayItem_01(
                    order, {b.Add(b.GetLBound(order, 1), b.i32(i))}), index_type));
                for (int j = 0; j < rank; j++) {
                    current_body->push_back(al, b.If(b.Eq(dim, b.i32(j + 1)), {
                        b.Assignment(strides[j], next_stride)
                    }, {}));
                }
                current_body->push_back(al, b.Assignment(next_stride,
                    b.Mul(next_stride, b.ArraySize(result, dim, index_type))));
            }
        }

        std::vector<ASR::expr_t*> indices;
        ASR::expr_t* position = b.GetLBound(source, 1);
        for (int i = 0; i < rank; i++) {
            indices.push_back(create_temporary_variable_for_array(al, loc,
                current_scope, "_reshape_index_", index_type));
            position = b.Add(position,
                b.Mul(b.Sub(indices[i], b.i32(1)), strides[i]));
        }
        std::vector<ASR::stmt_t*> loop_body = {b.Assignment(
            b.ArrayItem_01(result, indices), b.ArrayItem_01(source, {position}))};
        // The first subscript varies fastest
        for (int i = 0; i < rank; i++) {
            loop_body = {b.DoLoop(indices[i], b.i32(1),
                b.ArraySize(result, b.i32(i + 1), index_type), loop_body)};
        }
        current_body->push_back(al, loop_body[0]);
        return result;
    }

    void replace_ArrayReshape(ASR::ArrayReshape_t* x) {
        bool prev_non_elemental = in_non_elemental_call;
        in_non_elemental_call = true;
        ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_ArrayReshape(x);
        in_non_elemental_call = prev_non_elemental;
        if (x->m_value == nullptr && current_body != nullptr &&
                ASRUtils::is_character(*x->m_type)) {
            *current_expr = evaluate_character_reshape(x);
            return;
        }
        append_reshape_pad_to_source(x);
        ASR::ttype_t* element_type = ASRUtils::extract_type(x->m_type);
        ASR::ttype_t* source_type = ASRUtils::expr_type(x->m_array);
        ASR::array_physical_typeType source_ptype =
            ASRUtils::extract_physical_type(source_type);
        // The size of a descriptor array, or of an explicit-shape array with
        // run-time bounds, is unbounded: its copy does not go on the stack.
        bool is_source_size_known_at_run_time_only =
            source_ptype == ASR::array_physical_typeType::DescriptorArray ||
            (source_ptype == ASR::array_physical_typeType::PointerArray &&
             !ASRUtils::is_fixed_size_array(source_type));
        if( x->m_value == nullptr && x->m_result == nullptr && x->m_pad == nullptr &&
            is_source_size_known_at_run_time_only &&
            (ASRUtils::is_integer(*element_type) || ASRUtils::is_real(*element_type) ||
             ASRUtils::is_complex(*element_type) || ASRUtils::is_logical(*element_type)) ) {
            // The result owns storage independent of the source, including
            // when an assignment will reallocate or overwrite that source.
            ASR::ttype_t* temporary_type = ASRUtils::TYPE(ASR::make_Allocatable_t(
                al, x->base.base.loc, ASRUtils::create_array_type_with_empty_dims(
                    al, ASRUtils::extract_n_dims_from_ttype(x->m_type), x->m_type)));
            x->m_result = create_temporary_variable_for_array(
                al, x->base.base.loc, current_scope, "_array_reshape_",
                temporary_type, &x->base);
            insert_allocate_stmt_for_array(al, x->m_result, &x->base, current_body);
        }
        replace_current_expr(x, "_array_reshape_");
    }

    void replace_ArrayItem(ASR::ArrayItem_t* x) {
        if( sections_read_in_place != nullptr &&
                sections_read_in_place->count(&x->base) > 0 ) {
            return ;
        }
        if( ASRUtils::is_array_indexed_with_array_indices(x) ) {
            bool keep_in_where = inside_where && !in_non_elemental_call;
            ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_ArrayItem(x);
            for( size_t i = 0; i < x->n_args; i++ ) {
                if( is_temporary_needed(x->m_args[i].m_right) &&
                    !(keep_in_where &&
                      ASRUtils::is_vector_subscripted_selection(
                          ASRUtils::get_past_array_physical_cast(x->m_args[i].m_right))) ) {
                    x->m_args[i].m_right = create_and_allocate_temporary_variable_for_array(
                        x->m_args[i].m_right, "_vector_subscript_", al, current_body,
                        current_scope, exprs_with_target);
                }
            }
            bool aliases_lhs = is_common_symbol_present_in_lhs_and_rhs(
                al, lhs_var, x->m_v, dummies_sharing_actual);
            if( (!keep_in_where &&
                 exprs_with_target.find(*current_expr) == exprs_with_target.end() &&
                 !is_assignment_target_array_section_item) ||
                aliases_lhs ) {
                *current_expr = create_and_allocate_temporary_variable_for_array(
                    *current_expr, "_array_item_", al, current_body,
                    current_scope, exprs_with_target);
            }
            return ;
        } else if( ASRUtils::struct_base_lending_shape(x) != nullptr ) {
            // `ps(1::2)%u(2)` selects one element of the component out of
            // every element of the section, so it is an array, and the
            // section is replaced exactly as it is in `ps(1::2)%y`. What
            // still shares storage with the target afterwards is copied as a
            // whole, not as the scalar an element would be.
            bool aliases_lhs = is_common_symbol_present_in_lhs_and_rhs(
                al, lhs_var, x->m_v, dummies_sharing_actual);
            ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_ArrayItem(x);
            ASR::expr_t* vector_base =
                ASRUtils::get_vector_subscripted_struct_base(&x->base);
            bool materialize_vector_base = vector_base != nullptr &&
                vector_base != assignment_target_vector_base;
            if( aliases_lhs ||
                materialize_vector_base ||
                is_common_symbol_present_in_lhs_and_rhs(al, lhs_var, x->m_v, dummies_sharing_actual) ) {
                *current_expr = create_and_allocate_temporary_variable_for_array(
                    *current_expr, "_array_item_", al, current_body,
                    current_scope, exprs_with_target);
            }
            return ;
        } else if( !reading_target_in_place &&
                is_common_symbol_present_in_lhs_and_rhs(al, lhs_var, x->m_v, dummies_sharing_actual) ) {
            ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_ArrayItem(x);
            *current_expr = create_and_declare_temporary_variable_for_scalar(*current_expr,
                "_array_item_", al, current_body, current_scope, exprs_with_target);
        }

        if( ASR::is_a<ASR::StructInstanceMember_t>(*x->m_v) ) {
            return ;
        }
        ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_ArrayItem(x);
    }

    void replace_PointerToCPtr(ASR::PointerToCPtr_t* x) {
        if (ASR::is_a<ASR::GetPointer_t>(*x->m_arg)) {
            ASR::GetPointer_t* gp = ASR::down_cast<ASR::GetPointer_t>(x->m_arg);
            if (ASR::is_a<ASR::ArraySection_t>(*gp->m_arg)) {
                ASR::ArraySection_t* sec = ASR::down_cast<ASR::ArraySection_t>(gp->m_arg);
                if (!ASRUtils::is_array_indexed_with_array_indices(sec)) {
                    ASR::expr_t** current_expr_copy = current_expr;
                    current_expr = &gp->m_arg;
                    ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_ArraySection(sec);
                    ASR::expr_t* ptr = generate_associate_for_array_section(
                        current_expr, al, sec->base.base.loc, current_scope, current_body);
                    current_expr = current_expr_copy;
                    x->m_arg = ptr;
                    return;
                }
            }
        }
        ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_PointerToCPtr(x);
    }

    // The argument of GetPointer is storage, e.g. `dst(lv(1))` passed by
    // sequence association, so it must not be replaced by a copy.
    void replace_GetPointer(ASR::GetPointer_t* x) {
        bool saved_context = in_array_context;
        in_array_context = false;
        if (ASR::is_a<ASR::StringSection_t>(*x->m_arg)) {
            ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_StringSection(
                ASR::down_cast<ASR::StringSection_t>(x->m_arg));
        } else {
            ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_GetPointer(x);
        }
        in_array_context = saved_context;
    }

    void replace_IntrinsicElementalFunction(ASR::IntrinsicElementalFunction_t* x) {
        std::vector<ASR::expr_t*> original_args;
        for (size_t i = 0; i < x->n_args; i++) {
            original_args.push_back(x->m_args[i]);
        }
        ASR::expr_t** current_expr_copy = current_expr;
        for (size_t i=0; i<x->n_args; i++) {
            current_expr = &(x->m_args[i]);
            replace_expr(*current_expr);
        }
        current_expr = current_expr_copy;
        x->m_type = rebind_prepared_actuals_in_type(al, x->m_type,
            original_args, x->m_args);
        x->m_type = rebind_prepared_elemental_shape(al, x->m_type,
            x->m_args, x->n_args);
        // Statement-only intrinsics have no result to materialize.
        if (x->m_type != nullptr && !ASRUtils::is_array(x->m_type) &&
                ASRUtils::is_character(*x->m_type) &&
                is_evaluated_once(&x->base)) {
            auto target = exprs_with_target.find(*current_expr);
            if (target != exprs_with_target.end() &&
                    target->second.second == targetType::GeneratedTarget &&
                    !ASRUtils::is_array(ASRUtils::expr_type(target->second.first))) {
                // This scalar assignment is already the capture of this value.
                return;
            }
            ASR::String_t* string_type = ASRUtils::get_string_type(&x->base);
            if (string_type->m_len == nullptr ||
                    !ASRUtils::is_value_constant(
                        ASRUtils::expr_value(string_type->m_len))) {
                // Intrinsic lowering can use a string operand both as a
                // value and to compute its length. Preserve this occurrence
                // before those uses become separate expression trees.
                force_replace_current_expr_for_scalar(current_expr,
                    "_string_operand_", al, current_body, current_scope,
                    exprs_with_target);
            }
        }
    }

    void replace_IntegerBinOp(ASR::IntegerBinOp_t* x) {
        ASR::expr_t* parent_expr_copy = parent_expr;
        parent_expr = *current_expr;
        ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_IntegerBinOp(x);
        parent_expr = parent_expr_copy;
        if( parent_expr == nullptr && operations_in_place.count(&x->base) == 0 ) {
            replace_current_expr(x, "_integer_binop_");
        }
    }

    void replace_StructStaticMember(ASR::StructStaticMember_t* x) {
        replace_current_expr(x, "_struct_static_member_");
    }

    void replace_EnumStaticMember(ASR::EnumStaticMember_t* x) {
        replace_current_expr(x, "_enum_static_member_");
    }

    void replace_UnionInstanceMember(ASR::UnionInstanceMember_t* x) {
        replace_current_expr(x, "_union_instance_member_");
    }

    void replace_OverloadedCompare(ASR::OverloadedCompare_t* x) {
        replace_OverloadedOperator(x);
    }

    template <typename T>
    void replace_OverloadedOperator(T* x) {
        LCOMPILERS_ASSERT(x->m_overloaded);
        std::pair<ASR::expr_t*, targetType> target_Info =
            std::make_pair(nullptr, targetType::GeneratedTarget);
        if( exprs_with_target.find(*current_expr) != exprs_with_target.end() ) {
            target_Info = exprs_with_target[*current_expr];
        }
        *current_expr = x->m_overloaded;
        if( target_Info.first != nullptr ) {
            exprs_with_target[*current_expr] = target_Info;
        }
        ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_expr(*current_expr);
    }

    void replace_OverloadedBinOp(ASR::OverloadedBinOp_t* x) {
        replace_OverloadedOperator(x);
    }

    void replace_OverloadedUnaryMinus(ASR::OverloadedUnaryMinus_t* x) {
        replace_OverloadedOperator(x);
    }

    void replace_OverloadedBoolOp(ASR::OverloadedBoolOp_t* x) {
        replace_OverloadedOperator(x);
    }

    void replace_OverloadedStringConcat(ASR::OverloadedStringConcat_t* x) {
        replace_OverloadedOperator(x);
    }

    void replace_ComplexRe(ASR::ComplexRe_t* x) {
        if (is_directly_addressable_expr(x->m_arg)) {
            return;
        }
        replace_current_expr(x, "_complex_re_");
    }

    void replace_ComplexIm(ASR::ComplexIm_t* x) {
        if (is_directly_addressable_expr(x->m_arg)) {
            return;
        }
        replace_current_expr(x, "_complex_im_");
    }

    void replace_ListSection(ASR::ListSection_t* x) {
        replace_current_expr(x, "_list_section_");
    }

    void replace_ListRepeat(ASR::ListRepeat_t* x) {
        replace_current_expr(x, "_list_repeat_");
    }

    void replace_DictPop(ASR::DictPop_t* x) {
        replace_current_expr(x, "_dict_pop_");
    }

    void replace_SetPop(ASR::SetPop_t* x) {
        replace_current_expr(x, "_set_pop_");
    }

    void replace_RealSqrt(ASR::RealSqrt_t* x) {
        replace_current_expr(x, "_real_sqrt_");
    }

    void replace_array_inquiry_base(ASR::expr_t*& v, const std::string& name_hint) {
        bool saved_is_target = is_assignment_target_array_section_item;
        bool saved_is_simd = is_simd_expression;
        ASR::expr_t* saved_vector_base = assignment_target_vector_base;
        is_assignment_target_array_section_item = false;
        is_simd_expression = false;
        assignment_target_vector_base = nullptr;
        ASR::expr_t* stripped = ASRUtils::get_past_array_physical_cast(v);
        if( exprs_with_target.find(v) != exprs_with_target.end() ||
            exprs_with_target.find(stripped) != exprs_with_target.end() ) {
            ASRUtils::ExprStmtDuplicator expr_duplicator(al);
            v = expr_duplicator.duplicate_expr(v);
        }
        replace_expr(v);
        if( is_temporary_needed(v) ) {
            force_replace_current_expr_for_array(current_expr, name_hint, al, current_body, current_scope,
                                                    exprs_with_target, false);
        }
        assignment_target_vector_base = saved_vector_base;
        is_simd_expression = saved_is_simd;
        is_assignment_target_array_section_item = saved_is_target;
    }

    void replace_ArrayBound(ASR::ArrayBound_t* x) {
        ASR::expr_t** current_expr_copy_149 = current_expr;
        current_expr = &(x->m_v);
        if( is_temporary_needed(x->m_v) ) {
            if( ASR::is_a<ASR::ArraySection_t>(*x->m_v) &&
                !ASRUtils::is_array_indexed_with_array_indices(
                    ASR::down_cast<ASR::ArraySection_t>(x->m_v)) &&
                ASRUtils::is_class_type(
                    ASRUtils::extract_type(ASRUtils::expr_type(x->m_v))) ) {
                ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_ArraySection(
                    ASR::down_cast<ASR::ArraySection_t>(x->m_v));
                generate_associate_for_array_section(current_expr, al,
                    x->m_v->base.loc, current_scope, current_body);
            } else {
                replace_array_inquiry_base(x->m_v, "_array_bound_v");
            }
        }
        current_expr = current_expr_copy_149;
    }

    void replace_ArraySize(ASR::ArraySize_t* x) {
        ASR::expr_t** current_expr_copy_149 = current_expr;
        current_expr = &(x->m_v);
        if( is_temporary_needed(x->m_v) ) {
            if( ASR::is_a<ASR::ArraySection_t>(*x->m_v) &&
                !ASRUtils::is_array_indexed_with_array_indices(
                    ASR::down_cast<ASR::ArraySection_t>(x->m_v)) ) {
                bool saved_is_target = is_assignment_target_array_section_item;
                bool saved_is_simd = is_simd_expression;
                ASR::expr_t* saved_vector_base = assignment_target_vector_base;
                is_assignment_target_array_section_item = false;
                is_simd_expression = false;
                assignment_target_vector_base = nullptr;
                ASR::BaseExprReplacer<ReplaceExprWithTemporary>::replace_ArraySection(
                    ASR::down_cast<ASR::ArraySection_t>(x->m_v));
                generate_associate_for_array_section(current_expr, al,
                    x->m_v->base.loc, current_scope, current_body);
                assignment_target_vector_base = saved_vector_base;
                is_simd_expression = saved_is_simd;
                is_assignment_target_array_section_item = saved_is_target;
            } else {
                replace_array_inquiry_base(x->m_v, "_array_size_v");
            }
        }
        current_expr = current_expr_copy_149;
    }
};

void prepare_function_actuals(Allocator& al, ASR::FunctionCall_t* call,
    Vec<ASR::stmt_t*>* current_body, SymbolTable* current_scope,
    ExprsWithTargetType& exprs_with_target, bool realloc_lhs,
    FunctionCallPreparation& call_preparation,
    const DummiesSharingActualType& dummies_sharing_actual) {
    ReplaceExprWithTemporary replacer(al, exprs_with_target, realloc_lhs,
        call_preparation, dummies_sharing_actual);
    replacer.call_replacer_on_value = false;
    replacer.current_body = current_body;
    replacer.current_scope = current_scope;
    ASR::expr_t* expr = &call->base;
    replacer.current_expr = &expr;
    // ArgSimplifier can allocate a function-result temporary before the
    // general expression traversal. Prepare both value and association
    // actuals here: allocation and data must use the same evaluation.
    replacer.prepare_function_actuals(call);
}

class ReplaceExprWithTemporaryVisitor:
    public ASR::CallReplacerOnExpressionsVisitor<ReplaceExprWithTemporaryVisitor> {

    private:

    Allocator& al;
    ExprsWithTargetType& exprs_with_target;
    Vec<ASR::stmt_t*>* current_body;
    ReplaceExprWithTemporary replacer;
    Vec<ASR::stmt_t*>* parent_body_for_where;
    bool inside_where;
    bool stack_arrays;
    const DummiesSharingActualType& dummies_sharing_actual;

    public:

    // The assignments whose value reads the target only in place, found
    // by ArgSimplifier before it replaced any part of the value
    const std::set<ASR::stmt_t*>* assignments_reading_target_in_place = nullptr;
    // The array assignments of WHERE constructs that are evaluated in place
    // (see WhereArrayCallOrderer::is_evaluated_in_place)
    const std::set<ASR::stmt_t*>* where_assignments_in_place = nullptr;
    // Allocatable assignments created by WhereArrayCallOrderer::save()
    const std::set<ASR::stmt_t*>* where_saved_allocatable_assignments = nullptr;

    ReplaceExprWithTemporaryVisitor(Allocator& al_, ExprsWithTargetType& exprs_with_target_, bool realloc_lhs_,
            FunctionCallPreparation& call_preparation,
            const std::set<ASR::expr_t*>& sections_read_in_place,
            const DummiesSharingActualType& dummies_sharing_actual_,
            bool stack_arrays_ = false):
        al(al_), exprs_with_target(exprs_with_target_),
        replacer(al, exprs_with_target, realloc_lhs_, call_preparation,
            dummies_sharing_actual_),
        parent_body_for_where(nullptr), inside_where(false),
        stack_arrays(stack_arrays_),
        dummies_sharing_actual(dummies_sharing_actual_) {
        replacer.sections_read_in_place = &sections_read_in_place;
        replacer.call_replacer_on_value = false;
        call_replacer_on_value = false;
    }

    void call_replacer() {
        replacer.current_expr = current_expr;
        replacer.current_body = current_body;
        replacer.current_scope = current_scope;
        replacer.replace_expr(*current_expr);
    }

    void visit_ttype(const ASR::ttype_t& /*x*/) {
        // Result metadata has its own explicit pre-call evaluation statements.
    }

    void visit_Variable(const ASR::Variable_t& /*x*/) {
        // Do nothing
    }

    void visit_FunctionType(const ASR::FunctionType_t& /*x*/) {
        // Do nothing
    }

    void visit_StructConstant(const ASR::StructConstant_t& /*x*/) {
        // Its arguments are constants emitted as static data, not temporaries
    }

    void transform_stmts(ASR::stmt_t **&m_body, size_t &n_body) {
        transform_stmts_impl(al, m_body, n_body, current_body, inside_where,
            [this](const ASR::stmt_t& stmt) { visit_stmt(stmt); }, nullptr,
            stack_arrays ? current_scope : nullptr, &exprs_with_target);
    }

    void visit_WhileLoop(const ASR::WhileLoop_t &x) {
        Vec<ASR::stmt_t*>* const parent_body = current_body;
        Vec<ASR::stmt_t*> check_stmts; check_stmts.reserve(al, 0);
        current_body = &check_stmts;

        ASR::expr_t** current_expr_copy = current_expr;
        current_expr = const_cast<ASR::expr_t**>(&x.m_test);
        call_replacer();
        current_expr = current_expr_copy;
        if (x.m_test && visit_expr_after_replacement) {
            visit_expr(*x.m_test);
        }
        current_body = parent_body;

        ASR::WhileLoop_t& xx = const_cast<ASR::WhileLoop_t&>(x);
        transform_stmts(xx.m_body, xx.n_body);
        transform_stmts(xx.m_orelse, xx.n_orelse);
        if (check_stmts.empty()) {
            return;
        }

        // Evaluate condition temporaries at the loop head, including after
        // CYCLE, rather than only before the loop and at the end of its body.
        ASRUtils::ASRBuilder builder(al, x.base.base.loc);
        Vec<ASR::stmt_t*> exit_body;
        exit_body.reserve(al, x.n_orelse + 1);
        for (size_t i = 0; i < x.n_orelse; i++) {
            exit_body.push_back(al, x.m_orelse[i]);
        }
        exit_body.push_back(al, ASRUtils::STMT(ASR::make_Exit_t(
            al, x.base.base.loc, x.m_name)));
        Vec<ASR::stmt_t*> body;
        body.reserve(al, check_stmts.size() + 1 + x.n_body);
        for (size_t i = 0; i < check_stmts.size(); i++) {
            body.push_back(al, check_stmts[i]);
        }
        body.push_back(al, ASRUtils::STMT(ASR::make_If_t(al,
            x.base.base.loc, nullptr, builder.Not(x.m_test),
            exit_body.p, exit_body.size(), nullptr, 0)));
        for (size_t i = 0; i < x.n_body; i++) {
            body.push_back(al, x.m_body[i]);
        }
        xx.m_test = builder.logical_true();
        xx.m_body = body.p;
        xx.n_body = body.size();
        xx.m_orelse = nullptr;
        xx.n_orelse = 0;
    }

    void visit_Where(const ASR::Where_t &x) {
        bool inside_where_copy = inside_where;
        if( !inside_where ) {
            inside_where = true;
            parent_body_for_where = current_body;
        }
        replacer.inside_where = true;
        // Only the first mask expression of the construct is evaluated
        // before it, where the temporaries of the construct are.
        bool evaluate_once_copy = replacer.evaluate_function_references_once;
        replacer.evaluate_function_references_once =
            evaluate_once_copy && !inside_where_copy;
        // The mask of a nested construct is evaluated in the loop of the
        // outermost one (see WhereArrayCallOrderer)
        if( inside_where_copy ) {
            add_elementwise_operations(x.m_test, replacer.operations_in_place);
        }
        Vec<ASR::stmt_t*>* current_body_copy_ = current_body;
        current_body = parent_body_for_where;
        ASR::expr_t** current_expr_copy_86 = current_expr;
        current_expr = const_cast<ASR::expr_t**>(&(x.m_test));
        call_replacer();
        current_expr = current_expr_copy_86;
        if( x.m_test && visit_expr_after_replacement )
        visit_expr(*x.m_test);
        current_body = current_body_copy_;
        replacer.operations_in_place.clear();

        replacer.evaluate_function_references_once = false;
        ASR::Where_t& xx = const_cast<ASR::Where_t&>(x);
        transform_stmts(xx.m_body, xx.n_body);
        transform_stmts(xx.m_orelse, xx.n_orelse);
        replacer.evaluate_function_references_once = evaluate_once_copy;

        if( !inside_where_copy ) {
            inside_where = false;
            parent_body_for_where = nullptr;
            replacer.inside_where = false;
        }
    }


    void visit_CoarrayRef(const ASR::CoarrayRef_t& /*x*/) {
        // The replacer has already visited the expressions inside the
        // coindexed designator; the designator itself must stay as is.
    }

    void visit_ArrayItem(const ASR::ArrayItem_t& x) {
        if( ASR::is_a<ASR::StructInstanceMember_t>(*x.m_v) ) {
            return ;
        }
        ASR::CallReplacerOnExpressionsVisitor<ReplaceExprWithTemporaryVisitor>::visit_ArrayItem(x);
    }

    void visit_IntrinsicArrayFunction(const ASR::IntrinsicArrayFunction_t& x) {
        // The elementwise operand of a reduction that array_op lowers into
        // a loop is read in place (see
        // ReplaceExprWithTemporary::replace_IntrinsicArrayFunction)
        ASR::expr_t* parent_expr_copy = replacer.parent_expr;
        ASR::expr_t* reduction = const_cast<ASR::expr_t*>(&x.base);
        if (is_reduction_lowered_to_loop(reduction, exprs_with_target)) {
            replacer.parent_expr = reduction;
        }
        ASR::CallReplacerOnExpressionsVisitor<ReplaceExprWithTemporaryVisitor>::visit_IntrinsicArrayFunction(x);
        replacer.parent_expr = parent_expr_copy;
    }

    // A subscript that denotes the same value throughout an assignment: a
    // constant, or a bound of an array, which assigning to a section of an
    // array cannot change.
    static bool is_invariant_section_subscript(ASR::expr_t* expr) {
        if( ASRUtils::is_value_constant(expr) ||
            ASRUtils::is_value_constant(ASRUtils::expr_value(expr)) ) {
            return true;
        }
        if( !ASR::is_a<ASR::ArrayBound_t>(*expr) ) {
            return false;
        }
        ASR::ArrayBound_t* bound = ASR::down_cast<ASR::ArrayBound_t>(expr);
        return ASR::is_a<ASR::Var_t>(*bound->m_v) && bound->m_dim != nullptr &&
            ASRUtils::is_value_constant(ASRUtils::expr_value(bound->m_dim));
    }

    // A scalar integer expression of variables and constants, which can be
    // evaluated once before the assignment without any further temporaries.
    static bool is_simple_section_subscript(ASR::expr_t* expr) {
        if( !ASR::is_a<ASR::Integer_t>(*ASRUtils::expr_type(expr)) ) {
            return false;
        }
        if( is_invariant_section_subscript(expr) ) {
            return true;
        }
        switch( expr->type ) {
            case ASR::exprType::Var: {
                return ASR::is_a<ASR::Variable_t>(*ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(expr)->m_v));
            }
            case ASR::exprType::IntegerBinOp: {
                ASR::IntegerBinOp_t* binop = ASR::down_cast<ASR::IntegerBinOp_t>(expr);
                return is_simple_section_subscript(binop->m_left) &&
                    is_simple_section_subscript(binop->m_right);
            }
            case ASR::exprType::IntegerUnaryMinus: {
                return is_simple_section_subscript(
                    ASR::down_cast<ASR::IntegerUnaryMinus_t>(expr)->m_arg);
            }
            case ASR::exprType::Cast: {
                ASR::Cast_t* cast = ASR::down_cast<ASR::Cast_t>(expr);
                return cast->m_kind == ASR::cast_kindType::IntegerToInteger &&
                    is_simple_section_subscript(cast->m_arg);
            }
            default: {
                return false;
            }
        }
    }

    // A rank one constant value, such as the value of a named constant of a
    // module, which TransformVariableInitialiser substitutes for it. It is
    // named like the named constant that implied_do_loops makes of a
    // literal value, so that array_op indexes it alongside the target.
    static bool is_nameable_array_constant(ASR::expr_t* value) {
        return ASR::is_a<ASR::ArrayConstant_t>(*value) &&
            PassUtils::is_nameable_array_constant(
                ASR::down_cast<ASR::ArrayConstant_t>(value));
    }

    // Whether the section target of `a(:, i) = value`, with `a` an array
    // variable of intrinsic type, is left for array_op to assign element by
    // element through `a` itself, instead of through a pointer to the
    // section, which needs a descriptor of its own. An array value must be
    // an elemental expression, whose operands array_op indexes alongside.
    bool is_section_assigned_through_base(const ASR::Assignment_t& x) {
        if( inside_where || x.m_overloaded != nullptr || x.m_move_allocation ||
            !ASR::is_a<ASR::ArraySection_t>(*x.m_target) ||
            ASRUtils::is_simd_array(x.m_target) ||
            ASRUtils::is_simd_array(x.m_value) ) {
            return false;
        }
        if( ASRUtils::is_array(ASRUtils::expr_type(x.m_value)) &&
            !is_nameable_array_constant(x.m_value) ) {
            switch( x.m_value->type ) {
                case ASR::exprType::Var:
                case ASR::exprType::StructInstanceMember:
                case ASR::exprType::ArraySection:
                case ASR::exprType::FunctionCall:
                case ASR::exprType::IntrinsicElementalFunction:
                case ASR::exprType::IntrinsicArrayFunction:
                case ASR::exprType::Cast:
                case ASR::exprType::IntegerBinOp:
                case ASR::exprType::UnsignedIntegerBinOp:
                case ASR::exprType::RealBinOp:
                case ASR::exprType::ComplexBinOp:
                case ASR::exprType::LogicalBinOp:
                case ASR::exprType::IntegerCompare:
                case ASR::exprType::RealCompare:
                case ASR::exprType::ComplexCompare:
                case ASR::exprType::IntegerUnaryMinus:
                case ASR::exprType::RealUnaryMinus:
                case ASR::exprType::ComplexUnaryMinus:
                case ASR::exprType::LogicalNot: {
                    break;
                }
                default: {
                    return false;
                }
            }
        }
        ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(x.m_target);
        if( !ASR::is_a<ASR::Var_t>(*section->m_v) &&
            !(ASR::is_a<ASR::StructInstanceMember_t>(*section->m_v) &&
              ASRUtils::extract_n_dims_from_ttype(section->m_type) >= 2 &&
              assignments_reading_target_in_place != nullptr &&
              assignments_reading_target_in_place->count(
                  const_cast<ASR::stmt_t*>(&x.base)) > 0) ) {
            return false;
        }
        ASR::ttype_t* base_type = ASRUtils::expr_type(section->m_v);
        if( !ASRUtils::is_array(base_type) ||
            ASRUtils::is_assumed_rank_array(base_type) ) {
            return false;
        }
        switch( ASRUtils::extract_type(base_type)->type ) {
            case ASR::ttypeType::Integer:
            case ASR::ttypeType::UnsignedInteger:
            case ASR::ttypeType::Real:
            case ASR::ttypeType::Complex:
            case ASR::ttypeType::Logical: {
                break;
            }
            default: {
                return false;
            }
        }
        for( size_t i = 0; i < section->n_args; i++ ) {
            ASR::array_index_t& index = section->m_args[i];
            if( index.m_left == nullptr && index.m_step == nullptr ) {
                if( index.m_right == nullptr ||
                    !is_simple_section_subscript(index.m_right) ) {
                    return false;
                }
            } else if( index.m_left == nullptr || index.m_right == nullptr ||
                index.m_step == nullptr ) {
                return false;
            } else {
                // array_op converts a triplet to the loop index kind, which
                // is integer(4) by default, and checks the shape against an
                // integer(4) size of the section; neither holds every value
                // of a wider subscript, which the pointer path handles.
                for( ASR::expr_t* subscript: {index.m_left, index.m_right, index.m_step} ) {
                    if( !is_simple_section_subscript(subscript) ||
                        ASRUtils::extract_kind_from_ttype_t(
                            ASRUtils::expr_type(subscript)) > 4 ) {
                        return false;
                    }
                }
            }
        }
        return true;
    }

    // The scalar subscripts of the section or selection `x` are evaluated
    // before the assignment, so neither the assignment nor the loop that
    // carries it out changes them. A vector subscript is left in place: the
    // assignment defines none of its elements (see
    // get_assignment_sections_read_in_place).
    void evaluate_section_subscripts_once(ASR::expr_t* x) {
        ASR::array_index_t* indices = nullptr;
        size_t n_indices = 0;
        ASRUtils::extract_indices(x, indices, n_indices);
        for( size_t i = 0; i < n_indices; i++ ) {
            ASR::array_index_t& index = indices[i];
            for( ASR::expr_t** subscript: {&index.m_left, &index.m_right, &index.m_step} ) {
                if( *subscript != nullptr &&
                    !ASRUtils::is_array(ASRUtils::expr_type(*subscript)) &&
                    !is_invariant_section_subscript(*subscript) ) {
                    *subscript = create_and_declare_temporary_variable_for_scalar(
                        *subscript, "_array_section_subscript_", al, current_body,
                        current_scope, exprs_with_target);
                }
            }
        }
    }

    // The value `x2` of the call of the defined assignment `x`, if it is still
    // the value `value` of `x`.
    ASR::expr_t** get_defined_assignment_value_arg(const ASR::Assignment_t& x,
            ASR::expr_t* value) {
        if( x.m_overloaded == nullptr ||
            !ASR::is_a<ASR::SubroutineCall_t>(*x.m_overloaded) ) {
            return nullptr;
        }
        ASR::SubroutineCall_t* call = ASR::down_cast<ASR::SubroutineCall_t>(
            x.m_overloaded);
        if( call->n_args != 2 || call->m_args[1].m_value == nullptr ||
            ASRUtils::get_past_array_physical_cast(call->m_args[1].m_value) !=
            ASRUtils::get_past_array_physical_cast(value) ) {
            return nullptr;
        }
        return &call->m_args[1].m_value;
    }

    // F2018 10.2.1.4: the defined assignment `x1 = x2` is the call
    // `s(x1, (x2))`, so its value is evaluated before any element of the
    // target is defined, which matters because a target section is defined
    // in place (see `call_create_and_allocate_temporary_variable`). The value
    // of the assignment is evaluated into a temporary when it may refer to
    // the target, e.g. `b(4:1:-1) = b`, `x%arr(4:1:-1) = x%arr` or
    // `b(2:3) = b(2)`, and the call is given that temporary as `x2`. A value
    // that the call prepared differently, e.g. a section bound to a pointer
    // (see `traverse_call_args`), is left alone.
    void pass_evaluated_value_to_defined_assignment(const ASR::Assignment_t& x,
            ASR::expr_t* value_before_replacement) {
        ASR::expr_t** value_arg_ptr = get_defined_assignment_value_arg(
            x, value_before_replacement);
        if( value_arg_ptr == nullptr ||
            ASRUtils::is_pointer(ASRUtils::expr_type(x.m_value)) ) {
            return;
        }
        ASR::expr_t* value_arg = *value_arg_ptr;
        ASR::expr_t* value = ASRUtils::get_past_array_physical_cast(x.m_value);
        if( ASR::is_a<ASR::ArrayPhysicalCast_t>(*value_arg) ) {
            value = rebuild_array_physical_cast(al,
                ASR::down_cast<ASR::ArrayPhysicalCast_t>(value_arg), value);
        }
        *value_arg_ptr = value;
    }

    void visit_Assignment(const ASR::Assignment_t &x) {
        ASR::array_index_t* m_args = nullptr; size_t n_args = 0;
        ASR::expr_t* lhs_array_var = nullptr;
        if( ASRUtils::is_array(ASRUtils::expr_type(x.m_target)) ) {
            lhs_array_var = ASRUtils::extract_array_variable(x.m_target);
        }
        // An array result of TRANSFER can be copied into the target as a
        // whole, which needs elements that are next to each other.
        bool is_bitcast_to_noncontiguous_target =
            !inside_where && x.m_overloaded == nullptr && lhs_array_var &&
            ASR::is_a<ASR::BitCast_t>(*x.m_value) &&
            ASRUtils::is_array(ASRUtils::expr_type(x.m_value)) &&
            ASRUtils::is_array(ASRUtils::expr_type(
                ASR::down_cast<ASR::BitCast_t>(x.m_value)->m_source)) &&
            !ASRUtils::is_simply_contiguous(x.m_target);
        // Computed on the original target and value, before either is
        // bound to a temporary.
        ASR::expr_t* target_before_replacement = x.m_target;
        ASR::symbol_t* target_root = lhs_array_var ?
            get_root_var(x.m_target) : nullptr;
        bool value_may_read_target_through_associate =
            !inside_where && x.m_overloaded == nullptr && !x.m_move_allocation &&
            lhs_array_var && ASRUtils::is_array(ASRUtils::expr_type(x.m_value)) &&
            value_may_read_target_through_associate_name(x.m_target, x.m_value,
                dummies_sharing_actual);
        if (assignments_reading_target_in_place != nullptr &&
                assignments_reading_target_in_place->count(
                    const_cast<ASR::stmt_t*>(&x.base)) > 0) {
            std::set<ASR::expr_t*> sections, operations;
            ElementwiseSectionCollector collector(sections, operations);
            collector.visit_expr(*x.m_value);
            for (ASR::expr_t* section: sections) {
                if (replacer.sections_read_in_place->count(section) > 0) {
                    evaluate_section_subscripts_once(section);
                }
            }
        }
        if( is_section_assigned_through_base(x) ) {
            ASRUtils::extract_indices(x.m_target, m_args, n_args);
            evaluate_section_subscripts_once(x.m_target);
            if( is_nameable_array_constant(x.m_value) ) {
                const_cast<ASR::Assignment_t&>(x).m_value = PassUtils::create_named_array_constant(
                    al, ASR::down_cast<ASR::ArrayConstant_t>(x.m_value), current_scope);
            }
            // The value is prepared exactly as for a pointer to the section.
            exprs_with_target[x.m_value] = std::make_pair(x.m_target, targetType::GeneratedTargetPointerForArraySection);
        } else if( ASR::is_a<ASR::ArraySection_t>(*x.m_target) ||
            ASR::is_a<ASR::ArrayItem_t>(*x.m_target) ||
            ASRUtils::get_vector_subscripted_struct_base(x.m_target) != nullptr ) {
            ASRUtils::extract_indices(x.m_target, m_args, n_args);
            bool is_assignment_target_array_section_item = replacer.is_assignment_target_array_section_item;
            replacer.is_assignment_target_array_section_item = true;
            ASR::expr_t* assignment_target_vector_base = replacer.assignment_target_vector_base;
            replacer.assignment_target_vector_base =
                ASRUtils::get_vector_subscripted_struct_base(x.m_target);
            ASR::expr_t** current_expr_copy_8 = current_expr;
            ASR::expr_t* original_target = x.m_target;
            current_expr = const_cast<ASR::expr_t**>(&(x.m_target));
            call_replacer();
            current_expr = current_expr_copy_8;
            replacer.assignment_target_vector_base = assignment_target_vector_base;
            replacer.is_assignment_target_array_section_item = is_assignment_target_array_section_item;
            if( x.m_target != original_target ) {
                exprs_with_target[x.m_value] = std::make_pair(x.m_target, targetType::GeneratedTargetPointerForArraySection);
            }
        }
        ASR::expr_t** current_expr_copy_9 = current_expr;
        bool is_simd_expr_copy = replacer.is_simd_expression;
        ASR::ttype_t* simd_type_copy = replacer.simd_type;
        replacer.is_simd_expression = ASRUtils::is_simd_array(x.m_value);
        replacer.simd_type = ASRUtils::expr_type(x.m_value);
        replacer.lhs_var = lhs_array_var;

        // For self-referencing allocatable array section assignments (e.g., arr = arr(2:3)),
        // we must create a temporary even when target is allocatable, because realloc
        // frees/moves the source memory before copying.
        // IMPORTANT: Only apply to ArraySection/ArrayItem on RHS, NOT to function calls
        // like reshape() which create independent arrays. The check must happen BEFORE
        // call_replacer() transforms x.m_value.
        bool is_self_ref_allocatable_array = lhs_array_var &&
            ASRUtils::is_array(ASRUtils::expr_type(x.m_value)) &&
            !ASRUtils::is_simd_array(x.m_value) &&
            ASRUtils::is_allocatable(x.m_target) &&
            !ASRUtils::is_unlimited_polymorphic_type(ASRUtils::expr_type(x.m_value)) &&
            (ASR::is_a<ASR::ArraySection_t>(*x.m_value) ||
             ASR::is_a<ASR::ArrayItem_t>(*x.m_value) ||
             ASR::is_a<ASR::StructInstanceMember_t>(*x.m_value)) &&
            is_common_symbol_present_in_lhs_and_rhs(al, lhs_array_var, x.m_value, dummies_sharing_actual);
        is_self_ref_allocatable_array = is_self_ref_allocatable_array ||
            (lhs_array_var && ASRUtils::is_allocatable(x.m_target) &&
             is_bitcast_reading_target(x.m_value, x.m_target));

        ASR::expr_t* value_before_replacement = x.m_value;
        // The value of a defined assignment is evaluated into a temporary
        // also when it names an array pointer, e.g. `b(4:1:-1) = p`.
        bool is_defined_assignment_value_aliasing_target =
            get_defined_assignment_value_arg(x, x.m_value) != nullptr &&
            lhs_array_var && ASRUtils::is_array(ASRUtils::expr_type(x.m_value)) &&
            can_rhs_refer_to_lhs(al, lhs_array_var, x.m_value, dummies_sharing_actual);
        bool reads_target_in_place = assignments_reading_target_in_place &&
            assignments_reading_target_in_place->count(
                const_cast<ASR::stmt_t*>(&x.base)) > 0;
        // The value of an assignment of a WHERE construct that is evaluated
        // in place is evaluated in the loop of the construct, not before it
        if( inside_where && where_assignments_in_place != nullptr &&
                where_assignments_in_place->count(
                    const_cast<ASR::stmt_t*>(&x.base)) > 0 ) {
            reads_target_in_place = true;
        }
        // The loop of such an assignment evaluates every elementwise operation
        // of the value. An integer operation evaluated into a temporary before
        // it would also copy the sections that ArgSimplifier left in place.
        if( reads_target_in_place ) {
            add_elementwise_operations(x.m_value, replacer.operations_in_place);
        }
        current_expr = const_cast<ASR::expr_t**>(&(x.m_value));
        // A scalar value is assigned to each element of an array target.
        replacer.in_array_context = ASRUtils::is_array(
            ASRUtils::expr_type(x.m_target));
        bool assignment_realloc_lhs_copy = replacer.assignment_realloc_lhs;
        // `m_realloc_lhs` of an assignment asks for the allocation of its
        // target also without `realloc_lhs`: a component, such as an item of
        // an output implied DO loop, for every value; another target, such as
        // the subscript of a READ item, unless the value is a function
        // reference. That one is assigned directly, since a temporary would
        // add a copy, e.g. for the target of an ASSOCIATE construct.
        replacer.assignment_realloc_lhs = (x.m_realloc_lhs &&
                (ASR::is_a<ASR::StructInstanceMember_t>(*x.m_target) ||
                 !ASR::is_a<ASR::FunctionCall_t>(*x.m_value))) ||
            (where_saved_allocatable_assignments != nullptr &&
             where_saved_allocatable_assignments->count(
                const_cast<ASR::stmt_t*>(&x.base)) > 0);
        bool evaluate_once_copy = replacer.evaluate_function_references_once;
        replacer.evaluate_function_references_once =
            evaluate_once_copy && x.m_overloaded == nullptr;
        bool reading_in_place_copy = replacer.reading_target_in_place;
        replacer.reading_target_in_place = reads_target_in_place;
        call_replacer();
        replacer.reading_target_in_place = reading_in_place_copy;
        replacer.evaluate_function_references_once = evaluate_once_copy;
        replacer.in_array_context = false;
        replacer.lhs_var = nullptr;
        // A character value is evaluated for each element of the target, so
        // one that reads other elements of the target, e.g. `s(1)(3:3) // s`,
        // is evaluated into a temporary first. So is any value that reads a
        // deferred-length target that is reallocated: its length changes even
        // if its shape does not, e.g. `v = v // "x"`.
        bool is_character_value_reading_target = false;
        if( target_root && !inside_where && x.m_overloaded == nullptr &&
            !x.m_move_allocation &&
            ASRUtils::is_character(*ASRUtils::expr_type(x.m_target)) &&
            ASRUtils::is_character(*ASRUtils::expr_type(x.m_value)) &&
            !ASR::is_a<ASR::Var_t>(
                *ASRUtils::get_past_array_physical_cast(x.m_value)) ) {
            bool is_reallocated_to_length_of_value =
                ASRUtils::is_allocatable(x.m_target) &&
                (x.m_realloc_lhs ||
                 ASR::is_a<ASR::StructInstanceMember_t>(*x.m_target)) &&
                ASRUtils::get_string_type(x.m_target)->m_len_kind ==
                    ASR::string_length_kindType::DeferredLength;
            CharacterTargetReadFinder finder(target_before_replacement,
                target_root, !is_reallocated_to_length_of_value);
            finder.visit_expr(*x.m_value);
            is_character_value_reading_target = finder.found;
        }
        // `w(idx)%u = ...` is assigned element by element through `w(idx(i))`
        // just like `w(idx) = ...`. Inside WHERE, array_op::visit_If expands
        // both the target and an elementwise RHS in the masked loop, so do not
        // hoist the RHS unconditionally before the WHERE construct.
        bool is_assignment_target_array_section_item = !inside_where &&
                    !reads_target_in_place &&
                    (ASRUtils::is_array_indexed_with_array_indices(m_args, n_args) ||
                     ASRUtils::get_vector_subscripted_struct_base(x.m_target) != nullptr) &&
                    ASRUtils::is_array(ASRUtils::expr_type(x.m_value)) && !is_directly_addressable_expr(x.m_value);
        if(  is_assignment_target_array_section_item ||
            (!reads_target_in_place &&
            (ASR::is_a<ASR::ArraySection_t>(*x.m_target) || ASR::is_a<ASR::ArrayItem_t>(*x.m_target)) &&
            is_common_symbol_present_in_lhs_and_rhs(al, lhs_array_var, x.m_value, dummies_sharing_actual)) ||
            (!reads_target_in_place &&
            lhs_array_var && ASRUtils::is_array(ASRUtils::expr_type(x.m_value)) &&
            !ASRUtils::is_simd_array(x.m_value) &&
            (ASRUtils::is_allocatable(x.m_target)
                ? (!ASRUtils::is_unlimited_polymorphic_type(ASRUtils::expr_type(x.m_value)) &&
                   (has_pointer_target_alias(al, lhs_array_var, x.m_value,
                        dummies_sharing_actual) ||
                    value_may_read_target_through_associate))
                : (is_common_symbol_present_in_lhs_and_rhs(al, lhs_array_var, x.m_value, dummies_sharing_actual) ||
                   value_may_read_target_through_associate))) ||
            is_self_ref_allocatable_array ||
            is_bitcast_to_noncontiguous_target ||
            is_character_value_reading_target ||
            is_defined_assignment_value_aliasing_target ) {
            ASR::ttype_t* value_type = ASRUtils::expr_type(x.m_value);
            if (ASRUtils::is_array(value_type)) {
                replacer.force_replace_current_expr_for_array(current_expr, "_assignment_value_", al, current_body, current_scope,
                                                    exprs_with_target, is_assignment_target_array_section_item);
            } else if (ASRUtils::is_struct(*value_type)) {
                replacer.force_replace_current_expr_for_struct(current_expr, "_assignment_value_", al, current_body, current_scope,
                                                    exprs_with_target);
            } else {
                replacer.force_replace_current_expr_for_scalar(current_expr, "_assignment_value_", al, current_body, current_scope,
                                                    exprs_with_target);
            }
        }
        if( x.m_value != value_before_replacement ) {
            pass_evaluated_value_to_defined_assignment(x, value_before_replacement);
        }
        replacer.assignment_realloc_lhs = assignment_realloc_lhs_copy;
        current_expr = current_expr_copy_9;
        replacer.is_simd_expression = is_simd_expr_copy;
        replacer.simd_type = simd_type_copy;
        if( !ASRUtils::is_simd_array(x.m_value) ) {
            visit_expr(*x.m_value);
        }
        replacer.operations_in_place.clear();
        if (x.m_overloaded) {
            visit_stmt(*x.m_overloaded);
        }
    }

    void visit_Associate(const ASR::Associate_t& x) {
        // A vector subscript is not a view of the array. Copy its elements
        // into a temporary before associating a name with them. An ordinary
        // section stays a view, so assigning through the name updates the
        // original array. `reshape` of a character array is evaluated into
        // a variable (see evaluate_character_reshape).
        ASR::expr_t* value = ASRUtils::get_past_array_physical_cast(x.m_value);
        bool vector_subscript = false;
        if (ASR::is_a<ASR::ArrayItem_t>(*value)) {
            vector_subscript = ASRUtils::is_array_indexed_with_array_indices(
                ASR::down_cast<ASR::ArrayItem_t>(value));
        } else if (ASR::is_a<ASR::ArraySection_t>(*value)) {
            vector_subscript = ASRUtils::is_array_indexed_with_array_indices(
                ASR::down_cast<ASR::ArraySection_t>(value));
        }
        bool character_reshape = ASR::is_a<ASR::ArrayReshape_t>(*value) &&
            ASRUtils::is_character(*ASRUtils::expr_type(value));
        if (!vector_subscript && !character_reshape) {
            return;
        }
        ASR::expr_t** current_expr_copy = current_expr;
        current_expr = const_cast<ASR::expr_t**>(&x.m_value);
        call_replacer();
        current_expr = current_expr_copy;
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
        // An elemental subroutine referenced with an array argument is
        // invoked once per element.
        bool elemental_array_call = false;
        if (ASRUtils::is_elemental(x.m_name)) {
            for (size_t i = 0; i < x.n_args; i++) {
                if (x.m_args[i].m_value && ASRUtils::is_array(
                        ASRUtils::expr_type(x.m_args[i].m_value))) {
                    elemental_array_call = true;
                }
            }
        }
        replacer.in_array_context = elemental_array_call;
        ASR::SubroutineCall_t& xx = const_cast<ASR::SubroutineCall_t&>(x);
        std::vector<ASR::expr_t*> original_args;
        std::vector<bool> by_reference = ASRUtils::get_by_reference(
            xx.m_args, xx.n_args);
        original_args.reserve(xx.n_args);
        for (size_t i = 0; i < xx.n_args; i++) {
            original_args.push_back(xx.m_args[i].m_value);
            this->visit_call_arg(xx.m_args[i]);
        }
        ASRUtils::limit_by_reference(xx.m_args, xx.n_args, xx.m_name, by_reference);
        ASR::expr_t* dt = xx.m_dt;
        for (size_t i = 0; i < xx.n_args; i++) {
            xx.m_dt = passed_object_dispatch(xx.m_dt, original_args[i],
                xx.m_args[i].m_value);
        }
        if (xx.m_dt && xx.m_dt == dt) {
            ASR::expr_t** current_expr_copy = current_expr;
            current_expr = &(xx.m_dt);
            this->call_replacer();
            current_expr = current_expr_copy;
            if (xx.m_dt && visit_expr_after_replacement) {
                this->visit_expr(*xx.m_dt);
            }
        }
        replacer.in_array_context = false;
    }

    void visit_CPtrToPointer(const ASR::CPtrToPointer_t& x) {
        ASR::CallReplacerOnExpressionsVisitor<ReplaceExprWithTemporaryVisitor>::visit_CPtrToPointer(x);
        // The replacer leaves an elemental intrinsic function reference,
        // such as `int(shp)`, for array_op to evaluate element by element,
        // which it does not do for the SHAPE and LOWER arguments of
        // c_f_pointer. Evaluate such an argument into a temporary.
        ASR::CPtrToPointer_t& xx = const_cast<ASR::CPtrToPointer_t&>(x);
        for (ASR::expr_t** arg: {&xx.m_shape, &xx.m_lower_bounds}) {
            if (is_temporary_needed(*arg)) {
                *arg = create_and_allocate_temporary_variable_for_array(
                    *arg, "_c_f_pointer_bounds_", al, current_body,
                    current_scope, exprs_with_target);
            }
        }
    }

    // The values of a READ implied DO are destinations. Walk their
    // subscripts, and the loop bounds, without replacing a value by a
    // temporary: an array section is read in place.
    void visit_read_implied_do(const ASR::ImpliedDoLoop_t& x) {
        for (size_t i = 0; i < x.n_values; i++) {
            if (!x.m_values[i]) {
                continue;
            }
            if (ASR::is_a<ASR::ImpliedDoLoop_t>(*x.m_values[i])) {
                visit_read_implied_do(
                    *ASR::down_cast<ASR::ImpliedDoLoop_t>(x.m_values[i]));
            } else {
                visit_expr(*x.m_values[i]);
            }
        }
        auto replace_and_visit = [this](ASR::expr_t* const* slot) {
            if (!slot || !*slot) {
                return;
            }
            ASR::expr_t** saved = current_expr;
            current_expr = const_cast<ASR::expr_t**>(slot);
            call_replacer();
            current_expr = saved;
            if (*slot) {
                visit_expr(**slot);
            }
        };
        replace_and_visit(&x.m_var);
        replace_and_visit(&x.m_start);
        replace_and_visit(&x.m_end);
        replace_and_visit(&x.m_increment);
    }

    void visit_FileRead(const ASR::FileRead_t& x) {
        ASR::FileRead_t& xx = const_cast<ASR::FileRead_t&>(x);
        size_t n_values = xx.n_values;
        ASR::expr_t** values = xx.m_values;
        xx.n_values = 0;
        xx.m_values = nullptr;
        ASR::CallReplacerOnExpressionsVisitor<ReplaceExprWithTemporaryVisitor>::visit_FileRead(x);
        xx.n_values = n_values;
        xx.m_values = values;
        for (size_t i = 0; i < n_values; i++) {
            if (!xx.m_values[i]) {
                continue;
            }
            if (ASR::is_a<ASR::ImpliedDoLoop_t>(*xx.m_values[i])) {
                // Replacing the loop builds a temporary of one element per
                // trip. That drops an array-valued item such as a(i, :).
                visit_read_implied_do(
                    *ASR::down_cast<ASR::ImpliedDoLoop_t>(xx.m_values[i]));
                continue;
            }
            ASR::expr_t** saved = current_expr;
            current_expr = &xx.m_values[i];
            call_replacer();
            current_expr = saved;
            if (visit_expr_after_replacement) {
                visit_expr(*xx.m_values[i]);
            }
        }
    }

    void visit_FileWrite(const ASR::FileWrite_t& x) {
        // Skip temporary creation for character array internal file units:
        // m_unit is an output target (array-section units are copied back
        // earlier in this pass, and other non-contiguous array units are
        // handled with copy-back in string_format_array_args).
        ASR::FileWrite_t& xx = const_cast<ASR::FileWrite_t&>(x);
        ASR::expr_t* saved = xx.m_unit;
        if (saved && ASRUtils::is_character(*ASRUtils::expr_type(saved))
                && ASRUtils::is_array(ASRUtils::expr_type(saved))) {
            xx.m_unit = nullptr;
        }
        ASR::CallReplacerOnExpressionsVisitor<ReplaceExprWithTemporaryVisitor>::visit_FileWrite(x);
        xx.m_unit = saved;
    }

};

// A nonelemental array-valued function reference produces one whole array.
// An elemental reference is not included: it stays in the WHERE construct
// and is evaluated per true element.
static bool is_nonelemental_array_call(ASR::expr_t* expr) {
    if( !ASR::is_a<ASR::FunctionCall_t>(*expr) ) {
        return false;
    }
    ASR::FunctionCall_t* call = ASR::down_cast<ASR::FunctionCall_t>(expr);
    return !ASRUtils::is_elemental(call->m_name) &&
        ASRUtils::is_array(call->m_type);
}

static bool expr_has_nonelemental_array_call(ASR::expr_t* expr) {
    if( expr == nullptr ) {
        return false;
    }
    class FindCall: public ASR::BaseWalkVisitor<FindCall> {
    public:
        bool found = false;
        FindCall() {
            visit_compile_time_value = false;
        }
        void visit_FunctionCall(const ASR::FunctionCall_t& x) {
            if( found ) {
                return ;
            }
            if( is_nonelemental_array_call(
                    const_cast<ASR::expr_t*>(&x.base)) ) {
                found = true;
                return ;
            }
            ASR::BaseWalkVisitor<FindCall>::visit_FunctionCall(x);
        }
        // Not skipped with compile-time values, which share its field name
        void visit_call_arg(const ASR::call_arg_t& x) {
            if( x.m_value ) {
                visit_expr(*x.m_value);
            }
        }
        void visit_ttype(const ASR::ttype_t& /*x*/) {}
    } find;
    find.visit_expr(*expr);
    return find.found;
}

// Assigns the array `value` to a new temporary in `body` and returns the
// temporary. An allocatable or pointer function result is taken as it is.
// Otherwise, unless its shape (and character length, if any) is constant, the
// temporary is allocatable and its assignment sets `m_realloc_lhs = true`
// so ReplaceExprWithTemporaryVisitor and array_op allocate it from the
// simplified expression rather than sizing it prematurely here before
// nested array intrinsics, reshapes, constructors, or call actuals have
// been materialized. Such an assignment is added to `allocating_assignments`.
ASR::expr_t* assign_array_to_new_temporary(Allocator& al, ASR::expr_t* value,
        const std::string& name_hint, Vec<ASR::stmt_t*>*& body,
        SymbolTable* scope, ExprsWithTargetType& exprs_with_target,
        std::set<ASR::stmt_t*>& allocating_assignments) {
    const Location& loc = value->base.loc;
    ASR::ttype_t* type = ASRUtils::expr_type(value);
    if( ASR::is_a<ASR::FunctionCall_t>(*value) &&
            ASRUtils::is_allocatable_or_pointer(type) ) {
        return create_and_allocate_temporary_variable_for_array(value,
            name_hint, al, body, scope, exprs_with_target);
    }
    bool is_nonconst_char = ASRUtils::is_character(*type) &&
        ASRUtils::get_fixed_string_len(type) < 0;
    if( !ASRUtils::is_fixed_size_array(type) || is_nonconst_char ) {
        type = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(al, loc,
            ASRUtils::create_array_type_with_empty_dims(al,
                ASRUtils::extract_n_dims_from_ttype(type), type)));
    }
    type = normalize_string_temporary_type(al, loc, type, true);
    ASR::expr_t* temporary = create_temporary_variable_for_array(al, loc,
        scope, name_hint, type, value);
    bool realloc_lhs = ASRUtils::is_allocatable(temporary);
    ASR::stmt_t* assign = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
        al, loc, ASRUtils::ExprStmtDuplicator(al).duplicate_expr(temporary),
        value, nullptr, realloc_lhs, false));
    if( realloc_lhs ) {
        allocating_assignments.insert(assign);
    }
    body->push_back(al, assign);
    return temporary;
}

// F2023 10.2.3.2: the mask of a WHERE construct is evaluated once, then its
// statements are executed in order. A nonelemental function reference in an
// assignment or in the mask of a nested construct (or masked ELSEWHERE) is
// evaluated without masked control when its statement is reached, after the
// statements before it. Elemental operations stay under the control mask.
//
// Before the other visitors of this pass run, such a construct is rewritten
// into statements outside of it: the mask is saved, every nonelemental array
// call is assigned to a temporary at its place in that order, and the
// assignments between them stay in constructs masked by the saved masks.
// The other visitors then see no such call inside a WHERE construct, whose
// statements they move before the whole construct.
//
// The statements of a construct are carried out together, element by
// element, and the temporaries of their operands are evaluated before the
// whole construct. Each statement must still be carried out completely
// before the next one. So a construct is also split, the same way, before a
// statement that may access an element that a statement before it assigns,
// or assign an element that one before it accesses, other than the element
// of the same iteration, e.g. `f(:) = 7` followed by `f(:) = f(:) + 1`,
// `g(1:3) = f(2:4)` or `g = f / sum(f)`, `g = f(4:1:-1)` followed by
// `f = 7`, or `f(4:1:-1) = g` followed by `f = 9`. Any pointer, target,
// associate name, storage associated variable or function reference may
// access the storage of another variable. After this visitor, the
// statements of a construct thus access each element they share in the
// same iteration only.
//
// The other visitors evaluate the elementwise operations of an assignment
// that is evaluated in place (see is_evaluated_in_place), and of the mask of
// a nested construct, in the loop of the construct. The value of any other
// array assignment may be evaluated, in part or as a whole, before the
// construct, so a construct is also split before such an assignment whose
// value may access an element that a statement before it assigns.
class WhereArrayCallOrderer:
    public PassUtils::PassVisitor<WhereArrayCallOrderer> {
public:

    WhereArrayCallOrderer(Allocator& al_, ExprsWithTargetType& exprs_with_target_,
            const DummiesSharingActualType& dummies_sharing_actual_):
        PassVisitor(al_, nullptr), exprs_with_target(exprs_with_target_),
        dummies_sharing_actual(dummies_sharing_actual_) {
        pass_result.reserve(al, 1);
    }

    // The array assignments of WHERE constructs that are evaluated in place
    // (see is_evaluated_in_place)
    std::set<ASR::stmt_t*> assignments_in_place;

    // Allocatable assignments created by save() whose allocation is deferred
    // until ReplaceExprWithTemporaryVisitor has simplified their subexpressions.
    std::set<ASR::stmt_t*> saved_allocatable_assignments;

    void visit_Where(const ASR::Where_t& x) {
        find_assignments_in_place(x.m_body, x.n_body);
        find_assignments_in_place(x.m_orelse, x.n_orelse);
        Accesses accesses;
        if( !stmts_need_ordering(x.m_body, x.n_body) &&
                !stmts_need_ordering(x.m_orelse, x.n_orelse) &&
                !append_accesses(x.m_body, x.n_body, accesses) &&
                !append_accesses(x.m_orelse, x.n_orelse, accesses) ) {
            // The mask of the outermost construct is evaluated first
            // anyway, so a call there needs no reordering.
            return ;
        }
        ASR::expr_t* mask = save_mask(x.m_test, nullptr);
        emit_masked_stmts(x.m_body, x.n_body, mask, mask);
        emit_masked_stmts(x.m_orelse, x.n_orelse, logical_not(mask), mask);
    }

private:

    ExprsWithTargetType& exprs_with_target;
    const DummiesSharingActualType& dummies_sharing_actual;

    static bool expr_has_elementwise_vector_subscript(ASR::expr_t* expr) {
        if( expr == nullptr ) {
            return false;
        }
        class Finder: public ASR::BaseWalkVisitor<Finder> {
        public:
            bool found = false;
            Finder() { visit_compile_time_value = false; }
            void visit_ttype(const ASR::ttype_t& /*x*/) {}
            void visit_ArrayItem(const ASR::ArrayItem_t& x) {
                if( ASRUtils::is_array(x.m_type) &&
                        ASRUtils::is_array_indexed_with_array_indices(
                            x.m_args, x.n_args) ) {
                    found = true;
                    return ;
                }
                ASR::BaseWalkVisitor<Finder>::visit_ArrayItem(x);
            }
            void visit_ArraySection(const ASR::ArraySection_t& x) {
                if( ASRUtils::is_array_indexed_with_array_indices(
                        x.m_args, x.n_args) ) {
                    found = true;
                    return ;
                }
                ASR::BaseWalkVisitor<Finder>::visit_ArraySection(x);
            }
            void visit_IntrinsicArrayFunction(const ASR::IntrinsicArrayFunction_t& /*x*/) {}
            void visit_IntrinsicImpureFunction(const ASR::IntrinsicImpureFunction_t& /*x*/) {}
            void visit_ArrayTranspose(const ASR::ArrayTranspose_t& /*x*/) {}
            void visit_ArrayPack(const ASR::ArrayPack_t& /*x*/) {}
            void visit_ArrayReshape(const ASR::ArrayReshape_t& /*x*/) {}
            void visit_FunctionCall(const ASR::FunctionCall_t& x) {
                if( ASRUtils::is_elemental(x.m_name) ) {
                    ASR::BaseWalkVisitor<Finder>::visit_FunctionCall(x);
                }
            }
        } finder;
        finder.visit_expr(*expr);
        return finder.found;
    }

    // The storage accessed by statements of a construct that are carried
    // out together: the targets of their array assignments, the
    // expressions evaluated for each element (the values, the masks of
    // nested constructs and the targets themselves, whose subscripts are
    // read), the values of the array assignments that are not evaluated in
    // place, which may be evaluated before the construct, and the other
    // statements, which passes generate (see is_array_stmt).
    struct Accesses {
        std::vector<ASR::expr_t*> targets;
        std::vector<ASR::expr_t*> exprs;
        std::vector<ASR::expr_t*> values_before;
        std::vector<ASR::stmt_t*> stmts;

        void append(const Accesses& other) {
            targets.insert(targets.end(), other.targets.begin(), other.targets.end());
            exprs.insert(exprs.end(), other.exprs.begin(), other.exprs.end());
            values_before.insert(values_before.end(),
                other.values_before.begin(), other.values_before.end());
            stmts.insert(stmts.end(), other.stmts.begin(), other.stmts.end());
        }
    };

    // Finds a reference that may access the storage of an array assignment
    // target that is not reached only through one variable (see
    // get_unaliased_assignment_root): its variable `base` or an associate
    // name of it, or any pointer, target, associate name, storage
    // associated variable or pointer component.
    class AliasedStorageFinder: public ASR::BaseWalkVisitor<AliasedStorageFinder> {
    public:
        ASR::symbol_t* base;
        bool found = false;
        AliasedStorageFinder(ASR::symbol_t* base_): base(base_) {
            visit_compile_time_value = false;
        }
        void visit_Var(const ASR::Var_t& x) {
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(x.m_v);
            if( get_associated_symbol(sym) == base ) {
                found = true;
            } else if( ASR::is_a<ASR::Variable_t>(*sym) ) {
                ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
                found = found || ASRUtils::is_pointer(var->m_type) ||
                    var->m_target_attr || is_associate_name(var) ||
                    may_be_storage_associated(var);
            }
        }
        void visit_StructInstanceMember(const ASR::StructInstanceMember_t& x) {
            found = found || ASRUtils::is_pointer(ASRUtils::symbol_type(
                ASRUtils::symbol_get_past_external(x.m_m)));
            visit_expr(*x.m_v);
        }
        // Not skipped with compile-time values, which share its field name
        void visit_call_arg(const ASR::call_arg_t& x) {
            if( x.m_value ) {
                visit_expr(*x.m_value);
            }
        }
        void visit_ttype(const ASR::ttype_t& /*x*/) {}
    };

    // Whether `x`, an expression or a statement, may access the storage of
    // the array assignment target `target`. A function it references may
    // access anything.
    template <typename T>
    static bool may_access(const T& x, ASR::expr_t* target) {
        ContainsFunctionReference calls;
        walk(calls, x);
        if( calls.found ) {
            return true;
        }
        ASR::symbol_t* component = nullptr;
        if( ASR::symbol_t* root = get_unaliased_assignment_root(target,
                component) ) {
            TargetStorageReadFinder finder(root, component);
            walk(finder, x);
            return finder.found;
        }
        ASR::symbol_t* base = get_root_var(
            ASRUtils::get_past_array_physical_cast(target));
        if( base == nullptr ) {
            return true;
        }
        AliasedStorageFinder finder(get_associated_symbol(
            ASRUtils::symbol_get_past_external(base)));
        walk(finder, x);
        return finder.found;
    }

    template <typename Visitor>
    static void walk(Visitor& v, ASR::expr_t* x) {
        v.visit_expr(*x);
    }

    template <typename Visitor>
    static void walk(Visitor& v, ASR::stmt_t* x) {
        v.visit_stmt(*x);
    }

    // Whether `expr` designates a whole array: an array variable or an
    // array component of a scalar structure designated by variables and
    // components alone, such as `f`, `a%x` or `a%in%x`, that elementwise
    // operations read element by element rather than evaluate into a
    // temporary first (see is_vectorise_able). So a component that a pointer
    // may reach, such as `ts%x` of a TARGET or `ps%x` of a POINTER
    // structure, or `h%p%x` through a pointer component, is not one.
    static bool is_whole_array_designator(ASR::expr_t* expr) {
        expr = ASRUtils::get_past_array_physical_cast(expr);
        if( !ASRUtils::is_array(ASRUtils::expr_type(expr)) ||
                !is_vectorise_able(expr) ) {
            return false;
        }
        while( ASR::is_a<ASR::StructInstanceMember_t>(*expr) ) {
            expr = ASR::down_cast<ASR::StructInstanceMember_t>(expr)->m_v;
            if( ASRUtils::is_array(ASRUtils::expr_type(expr)) ) {
                return false;
            }
        }
        return ASR::is_a<ASR::Var_t>(*expr);
    }

    // Whether `expr`, evaluated for each element of a construct, may access
    // the storage of the array assignment target `target` other than at
    // the element being assigned. Only `target` itself, as a whole array
    // designator read by elementwise operations, is accessed at that
    // element.
    static bool may_access_other_elements(ASR::expr_t* expr,
            ASR::expr_t* target) {
        ASR::expr_t* x = get_past_defined_operation(
            ASRUtils::get_past_array_physical_cast(expr));
        if( is_whole_array_designator(x) &&
                is_same_designator_as_target(x, target) ) {
            return false;
        }
        if( ASRUtils::ElementwiseReduction::is_elemental_function_reference(x) &&
                !ASRUtils::is_simd_array(x) ) {
            ASR::FunctionCall_t* call = ASR::down_cast<ASR::FunctionCall_t>(x);
            ASR::symbol_t* component = nullptr;
            ASR::symbol_t* root = get_unaliased_assignment_root(target,
                component);
            std::set<ASR::Function_t*> visiting;
            if( root == nullptr || function_may_read_target(
                    ASR::down_cast<ASR::Function_t>(
                        ASRUtils::symbol_get_past_external(call->m_name)),
                    root, component, visiting) ) {
                return true;
            }
            for( size_t i = 0; i < call->n_args; i++ ) {
                if( call->m_args[i].m_value != nullptr &&
                        may_access_other_elements(call->m_args[i].m_value, target) ) {
                    return true;
                }
            }
            return false;
        }
        bool other = false;
        if( ASRUtils::ElementwiseReduction::is_elementwise_operation_of(x,
                [&](ASR::expr_t* operand) {
                    other = other || may_access_other_elements(operand, target);
                    return true;
                }, true, true) ) {
            return other;
        }
        return may_access(x, target);
    }

    // Whether the array assignment `x` in a WHERE construct is evaluated in
    // place: its value accesses its target only at the element being
    // assigned, and its target, without a vector subscript, is reached only
    // through one variable, which nothing else may access, or is reached
    // only through one variable without pointer indirection (see
    // get_unaliased_assignment_root), such as `s%c`, `s%t(2)%c(1:3)` or a
    // TARGET variable, which may_access_other_elements then checks for
    // pointer references. The other visitors then evaluate the elementwise
    // operations of its value in the loop of the construct, rather than
    // before it. The value of an assignment to a vector subscript is
    // evaluated into a temporary before the construct.
    static bool is_evaluated_in_place(const ASR::Assignment_t& x) {
        if( x.m_overloaded != nullptr || x.m_move_allocation ||
                !ASRUtils::is_array(ASRUtils::expr_type(x.m_target)) ||
                ASRUtils::is_simd_array(x.m_target) ||
                ASRUtils::is_simd_array(x.m_value) ) {
            return false;
        }
        ASR::array_index_t* m_args = nullptr;
        size_t n_args = 0;
        ASRUtils::extract_indices(x.m_target, m_args, n_args);
        if( ASRUtils::is_array_indexed_with_array_indices(m_args, n_args) ) {
            return false;
        }
        ASR::expr_t* var = ASRUtils::extract_array_variable(x.m_target);
        ASR::symbol_t* component = nullptr;
        return ((ASR::is_a<ASR::Var_t>(*var) &&
                is_unaliased_variable(ASR::down_cast<ASR::Var_t>(var)->m_v)) ||
                get_unaliased_assignment_root(x.m_target, component) != nullptr) &&
            !may_access_other_elements(x.m_value, x.m_target);
    }

    void find_assignments_in_place(ASR::stmt_t** stmts, size_t n) {
        for( size_t i = 0; i < n; i++ ) {
            if( ASR::is_a<ASR::Where_t>(*stmts[i]) ) {
                ASR::Where_t* x = ASR::down_cast<ASR::Where_t>(stmts[i]);
                find_assignments_in_place(x->m_body, x->n_body);
                find_assignments_in_place(x->m_orelse, x->n_orelse);
            } else if( is_array_stmt(stmts, i) && is_evaluated_in_place(
                    *ASR::down_cast<ASR::Assignment_t>(stmts[i])) ) {
                assignments_in_place.insert(stmts[i]);
            }
        }
    }

    // Whether `accesses` may access the storage of the array assignment
    // target `target` other than at the element being assigned.
    static bool may_access_other_elements(const Accesses& accesses,
            ASR::expr_t* target) {
        for( ASR::expr_t* expr: accesses.exprs ) {
            if( may_access_other_elements(expr, target) ) {
                return true;
            }
        }
        for( ASR::stmt_t* stmt: accesses.stmts ) {
            if( may_access(stmt, target) ) {
                return true;
            }
        }
        return false;
    }

    // Whether the statements of `later`, carried out after those of
    // `earlier` element by element in one loop, may then access an element
    // that one of `earlier` assigns, or assign an element that one of
    // `earlier` accesses, other than the element of the same iteration:
    // the result would then depend on whether that iteration came before.
    static bool accesses_conflict(const Accesses& earlier,
            const Accesses& later) {
        for( ASR::expr_t* target: earlier.targets ) {
            if( may_access_other_elements(later, target) ) {
                return true;
            }
            for( ASR::expr_t* value: later.values_before ) {
                if( may_access(value, target) ) {
                    return true;
                }
            }
        }
        for( ASR::expr_t* target: later.targets ) {
            if( may_access_other_elements(earlier, target) ) {
                return true;
            }
        }
        return false;
    }

    // A WHERE construct in the source contains only array assignments and
    // nested constructs. Other statements, such as the scalar assignments
    // that fill an array constructor, come from passes that evaluate an
    // operand of the array statement after them. They assign only
    // temporaries that other statements do not access. An array constructor
    // is evaluated without masked control (F2023 10.2.3.2), and once, so
    // emit_masked_stmts carries them out right before their array statement,
    // outside of the construct.
    static bool is_array_stmt(ASR::stmt_t** stmts, size_t i) {
        return ASR::is_a<ASR::Where_t>(*stmts[i]) ||
            (ASR::is_a<ASR::Assignment_t>(*stmts[i]) && ASRUtils::is_array(
                ASRUtils::expr_type(ASR::down_cast<ASR::Assignment_t>(
                    stmts[i])->m_target)) &&
                !is_array_constructor_item(stmts, i));
    }

    // Whether `stmts[i]` assigns an array valued item of an array
    // constructor to a section of its temporary,
    //     index = lbound(temporary, 1)
    //     temporary(index:index + size(item) - 1) = item
    // where other statements that fill the temporary may be between the two
    // (see PassUtils::ReplacerUtils::replace_ArrayConstructor_). The scalar
    // assignment, which the source cannot have here, tells it apart from an
    // array assignment of the source.
    static bool is_array_constructor_item(ASR::stmt_t** stmts, size_t i) {
        ASR::expr_t* target = ASR::down_cast<ASR::Assignment_t>(stmts[i])->m_target;
        if( !ASR::is_a<ASR::ArraySection_t>(*target) ) {
            return false;
        }
        ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(target);
        if( section->n_args != 1 || section->m_args[0].m_left == nullptr ||
                !ASR::is_a<ASR::Var_t>(*section->m_args[0].m_left) ||
                !ASR::is_a<ASR::Var_t>(*section->m_v) ) {
            return false;
        }
        for( size_t j = i; j > 0; j-- ) {
            if( !ASR::is_a<ASR::Assignment_t>(*stmts[j - 1]) ) {
                continue;
            }
            ASR::Assignment_t* start = ASR::down_cast<ASR::Assignment_t>(stmts[j - 1]);
            if( ASR::is_a<ASR::ArrayBound_t>(*start->m_value) &&
                    ASRUtils::expr_equal(start->m_target, section->m_args[0].m_left) &&
                    ASRUtils::expr_equal(ASRUtils::get_past_array_physical_cast(
                        ASR::down_cast<ASR::ArrayBound_t>(start->m_value)->m_v),
                        section->m_v) ) {
                return true;
            }
        }
        return false;
    }

    // Appends the accesses of `stmts[0:n-1]`, carried out after those
    // already in `accesses`, to it. Returns whether those of an array
    // statement among them conflict with the ones before (see
    // accesses_conflict).
    bool append_accesses(ASR::stmt_t** stmts, size_t n,
            Accesses& accesses) {
        bool conflict = false;
        Accesses unit;
        auto append_unit = [&]() {
            conflict = accesses_conflict(accesses, unit) || conflict;
            accesses.append(unit);
            unit = Accesses();
        };
        for( size_t i = 0; i < n; i++ ) {
            if( !is_array_stmt(stmts, i) ) {
                unit.stmts.push_back(stmts[i]);
            } else if( ASR::is_a<ASR::Where_t>(*stmts[i]) ) {
                ASR::Where_t* x = ASR::down_cast<ASR::Where_t>(stmts[i]);
                unit.exprs.push_back(x->m_test);
                append_unit();
                conflict = append_accesses(x->m_body, x->n_body,
                    accesses) || conflict;
                conflict = append_accesses(x->m_orelse, x->n_orelse,
                    accesses) || conflict;
            } else {
                ASR::Assignment_t* x = ASR::down_cast<ASR::Assignment_t>(stmts[i]);
                unit.targets.push_back(x->m_target);
                unit.exprs.push_back(x->m_target);
                unit.exprs.push_back(x->m_value);
                if( assignments_in_place.count(stmts[i]) == 0 ) {
                    unit.values_before.push_back(x->m_value);
                }
                append_unit();
            }
        }
        append_unit();
        return conflict;
    }

    static bool is_array_call_assignment(ASR::stmt_t* stmt) {
        if( !ASR::is_a<ASR::Assignment_t>(*stmt) ) {
            return false;
        }
        ASR::Assignment_t* assignment = ASR::down_cast<ASR::Assignment_t>(stmt);
        return assignment->m_overloaded == nullptr &&
            expr_has_nonelemental_array_call(assignment->m_value);
    }

    static bool expr_has_elemental_call(ASR::expr_t* expr) {
        if( expr == nullptr ) {
            return false;
        }
        class Finder: public ASR::BaseWalkVisitor<Finder> {
        public:
            bool found = false;
            Finder() { visit_compile_time_value = false; }
            void visit_ttype(const ASR::ttype_t& /*x*/) {}
            void visit_FunctionCall(const ASR::FunctionCall_t& x) {
                if( ASRUtils::is_elemental(x.m_name) &&
                        ASRUtils::is_array(x.m_type) ) {
                    found = true;
                    return ;
                }
            }
            void visit_call_arg(const ASR::call_arg_t& x) {
                if( x.m_value ) {
                    visit_expr(*x.m_value);
                }
            }
            void visit_IntrinsicArrayFunction(const ASR::IntrinsicArrayFunction_t& /*x*/) {}
            void visit_IntrinsicImpureFunction(const ASR::IntrinsicImpureFunction_t& /*x*/) {}
            void visit_ArrayTranspose(const ASR::ArrayTranspose_t& /*x*/) {}
            void visit_ArrayPack(const ASR::ArrayPack_t& /*x*/) {}
            void visit_ArrayReshape(const ASR::ArrayReshape_t& /*x*/) {}
        } finder;
        finder.visit_expr(*expr);
        return finder.found;
    }

    bool is_aliasing_masked_rhs_assignment(ASR::stmt_t* stmt) {
        if( !ASR::is_a<ASR::Assignment_t>(*stmt) ) {
            return false;
        }
        ASR::Assignment_t* assignment = ASR::down_cast<ASR::Assignment_t>(stmt);
        ASR::ttype_t* target_type = ASRUtils::expr_type(assignment->m_target);
        ASR::ttype_t* value_type = ASRUtils::expr_type(assignment->m_value);
        if( assignment->m_overloaded != nullptr ||
                assignment->m_move_allocation ||
                !ASRUtils::is_array(target_type) ||
                !ASRUtils::is_array(value_type) ||
                ASRUtils::is_class_type(ASRUtils::extract_type(value_type)) ) {
            return false;
        }
        bool has_vecsub = expr_has_elementwise_vector_subscript(assignment->m_target) ||
            expr_has_elementwise_vector_subscript(assignment->m_value);
        if( !has_vecsub &&
                (assignments_in_place.count(stmt) > 0 ||
                 !expr_has_elemental_call(assignment->m_value)) ) {
            return false;
        }
        ASR::expr_t* lhs_var = ASRUtils::extract_array_variable(assignment->m_target);
        if( can_rhs_refer_to_lhs(al, lhs_var, assignment->m_value,
                dummies_sharing_actual) ) {
            return true;
        }
        if( !has_vecsub && lhs_var != nullptr && ASR::is_a<ASR::Var_t>(*lhs_var) ) {
            if( contains_associate_variable(assignment->m_value) ) {
                return true;
            }
            if( ASRUtils::is_allocatable(target_type) &&
                    has_pointer_target_alias(al, lhs_var, assignment->m_value,
                        dummies_sharing_actual) ) {
                return true;
            }
        }
        return false;
    }

    bool where_needs_ordering(ASR::Where_t* x) {
        return expr_has_nonelemental_array_call(x->m_test) ||
            stmts_need_ordering(x->m_body, x->n_body) ||
            stmts_need_ordering(x->m_orelse, x->n_orelse);
    }

    // The index of the first of the statements directly before `stmts[i]`
    // that passes generate to evaluate an operand of it (see is_array_stmt),
    // or `i` if there are none.
    static size_t first_operand_stmt(ASR::stmt_t** stmts, size_t i) {
        while( i > 0 && !is_array_stmt(stmts, i - 1) ) {
            i--;
        }
        return i;
    }

    // Whether statements that evaluate an operand of the array statement
    // `stmts[i]`, such as the loop that fills an array constructor in the
    // value of an assignment or in the mask of a nested construct, are
    // before it.
    static bool has_operand_stmts(ASR::stmt_t** stmts, size_t i) {
        return is_array_stmt(stmts, i) && first_operand_stmt(stmts, i) < i;
    }

    bool stmts_need_ordering(ASR::stmt_t** stmts, size_t n) {
        for( size_t i = 0; i < n; i++ ) {
            if( is_array_call_assignment(stmts[i]) ||
                    has_operand_stmts(stmts, i) ||
                    is_aliasing_masked_rhs_assignment(stmts[i]) ||
                    (ASR::is_a<ASR::Where_t>(*stmts[i]) && where_needs_ordering(
                        ASR::down_cast<ASR::Where_t>(stmts[i]))) ) {
                return true;
            }
        }
        return false;
    }

    // Creates and (when not fixed-size) allocates a temporary with the element
    // type of `value` and the shape of `shape_source` (the saved mask variable
    // of the WHERE construct, which conforms with `target` and never evaluates
    // masked-out vector subscripts).
    ASR::expr_t* create_masked_rhs_temp(ASR::expr_t* value,
            ASR::expr_t* shape_source, ASR::expr_t* target,
            const std::string& name_hint) {
        const Location& loc = value->base.loc;
        ASR::ttype_t* val_type = ASRUtils::expr_type(value);
        ASR::ttype_t* shape_type = ASRUtils::expr_type(shape_source);
        ASR::ttype_t* elem_type = ASRUtils::extract_type(val_type);
        size_t n_dims = ASRUtils::extract_n_dims_from_ttype(shape_type);
        bool is_nonconst_char = ASRUtils::is_character(*elem_type) &&
            ASRUtils::get_fixed_string_len(elem_type) < 0;
        ASR::ttype_t* temp_type = nullptr;
        if( ASRUtils::is_fixed_size_array(shape_type) && !is_nonconst_char ) {
            ASR::dimension_t* m_dims = nullptr;
            ASRUtils::extract_dimensions_from_ttype(shape_type, m_dims);
            Vec<ASR::dimension_t> dims;
            dims.from_pointer_n_copy(al, m_dims, n_dims);
            temp_type = ASRUtils::make_Array_t_util(al, loc,
                ASRUtils::duplicate_type(al, elem_type), dims.p, dims.size());
        } else {
            temp_type = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(al, loc,
                ASRUtils::create_array_type_with_empty_dims(al, n_dims, val_type)));
        }
        temp_type = normalize_string_temporary_type(al, loc, temp_type, true);
        ASR::expr_t* temporary = create_temporary_variable_for_array(al, loc,
            current_scope, name_hint, temp_type, value);
        if( ASRUtils::is_allocatable(temporary) ) {
            ASRUtils::ASRBuilder b(al, loc);
            Vec<ASR::dimension_t> alloc_dims;
            alloc_dims.reserve(al, n_dims);
            for( size_t d = 0; d < n_dims; d++ ) {
                ASR::dimension_t dim;
                dim.loc = loc;
                dim.m_start = b.i32(1);
                dim.m_length = ASRUtils::EXPR(ASR::make_ArraySize_t(
                    al, loc, duplicate(shape_source), b.i32(d + 1),
                    b.int_type(4), nullptr));
                alloc_dims.push_back(al, dim);
            }
            ASR::expr_t* len_expr = nullptr;
            if( ASRUtils::is_character(*elem_type) ) {
                ASR::String_t* tmp_str = ASR::down_cast<ASR::String_t>(
                    ASRUtils::extract_type(ASRUtils::expr_type(temporary)));
                if( tmp_str->m_len_kind == ASR::string_length_kindType::DeferredLength ) {
                    len_expr = ASRUtils::Max::create_extent(al,
                        b.StringLen(duplicate(target)));
                }
            }
            Vec<ASR::alloc_arg_t> alloc_args; alloc_args.reserve(al, 1);
            ASR::alloc_arg_t alloc_arg;
            alloc_arg.loc = loc;
            alloc_arg.m_a = temporary;
            alloc_arg.m_dims = alloc_dims.p;
            alloc_arg.n_dims = alloc_dims.size();
            alloc_arg.m_len_expr = len_expr;
            alloc_arg.m_type = nullptr;
            alloc_arg.m_sym_subclass = nullptr;
            alloc_arg.m_codims = nullptr;
            alloc_arg.n_codims = 0;
            alloc_args.push_back(al, alloc_arg);
            Vec<ASR::expr_t*> dealloc_args; dealloc_args.reserve(al, 1);
            dealloc_args.push_back(al, temporary);
            pass_result.push_back(al, ASRUtils::STMT(ASR::make_ExplicitDeallocate_t(
                al, loc, dealloc_args.p, dealloc_args.size(), nullptr, nullptr)));
            pass_result.push_back(al, ASRUtils::STMT(ASR::make_Allocate_t(
                al, loc, alloc_args.p, alloc_args.size(), nullptr, nullptr, nullptr)));
        }
        return temporary;
    }

    // Assigns `value` to a new temporary when this statement is reached
    // (see assign_array_to_new_temporary).
    ASR::expr_t* save(ASR::expr_t* value, const std::string& name_hint) {
        Vec<ASR::stmt_t*>* body = &pass_result;
        return assign_array_to_new_temporary(al, value, name_hint, body,
            current_scope, exprs_with_target, saved_allocatable_assignments);
    }

    // Assigns each outermost nonelemental array call of `*expr` to a new
    // temporary and reads the temporary instead.
    void hoist_array_calls(ASR::expr_t** expr) {
        class CallHoister: public ASR::BaseExprReplacer<CallHoister> {
        public:
            WhereArrayCallOrderer& v;
            CallHoister(WhereArrayCallOrderer& v_): v(v_) {
                call_replacer_on_value = false;
            }
            void replace_FunctionCall(ASR::FunctionCall_t* x) {
                if( !is_nonelemental_array_call(&x->base) ) {
                    ASR::BaseExprReplacer<CallHoister>::replace_FunctionCall(x);
                    return ;
                }
                *current_expr = v.save(&x->base, "_where_function_result_");
            }
            void replace_ArrayPhysicalCast(ASR::ArrayPhysicalCast_t* x) {
                ASR::expr_t* arg = x->m_arg;
                ASR::BaseExprReplacer<CallHoister>::replace_ArrayPhysicalCast(x);
                if( x->m_arg != arg ) {
                    *current_expr = rebuild_array_physical_cast(v.al, x, x->m_arg);
                }
            }
            void replace_ttype(ASR::ttype_t* /*x*/) {}
        } hoister(*this);
        hoister.current_expr = expr;
        hoister.replace_expr(*expr);
    }

    ASR::expr_t* duplicate(ASR::expr_t* expr) {
        ASRUtils::ExprStmtDuplicator duplicator(al);
        return duplicator.duplicate_expr(expr);
    }

    ASR::expr_t* logical_not(ASR::expr_t* mask) {
        return ASRUtils::EXPR(ASR::make_LogicalNot_t(al, mask->base.loc,
            duplicate(mask),
            ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(mask)),
            nullptr));
    }

    ASR::expr_t* logical_and(ASR::expr_t* left, ASR::expr_t* right) {
        return ASRUtils::EXPR(ASR::make_LogicalBinOp_t(al, left->base.loc,
            duplicate(left), ASR::logicalbinopType::And, right,
            ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(left)),
            nullptr));
    }

    ASR::expr_t* cast_logical_kind(ASR::expr_t* expr, ASR::ttype_t* target_type) {
        ASR::ttype_t* src_type = ASRUtils::type_get_past_allocatable_pointer(
            ASRUtils::expr_type(expr));
        int src_kind = ASRUtils::extract_kind_from_ttype_t(src_type);
        int dst_kind = ASRUtils::extract_kind_from_ttype_t(target_type);
        if (src_kind == dst_kind) {
            return expr;
        }
        ASR::ttype_t* cast_type = ASRUtils::with_changed<ASR::Logical_t>(
            al, src_type, [dst_kind](ASR::Logical_t& l) { l.m_kind = dst_kind; });
        return ASRUtils::EXPR(ASR::make_Cast_t(al, expr->base.loc, expr,
            ASR::cast_kindType::LogicalToLogical, cast_type, nullptr, nullptr));
    }

    // Saves the mask `test`. Its elemental operations are evaluated only
    // where `control` is true. The saved mask is false where `control`
    // is false, so it is the control mask of the nested construct.
    ASR::expr_t* save_mask(ASR::expr_t* test, ASR::expr_t* control) {
        hoist_array_calls(&test);
        if( control == nullptr ) {
            return save(test, "_where_mask_");
        }
        ASR::expr_t* mask = save(duplicate(control), "_where_mask_");
        Vec<ASR::stmt_t*> body; body.reserve(al, 1);
        ASR::stmt_t* assign = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
            al, test->base.loc, duplicate(mask),
            cast_logical_kind(test, ASRUtils::expr_type(mask)),
            nullptr, false, false));
        assignments_in_place.insert(assign);
        body.push_back(al, assign);
        emit_masked(control, body);
        return mask;
    }

    void emit_masked(ASR::expr_t* mask, Vec<ASR::stmt_t*>& body) {
        if( body.size() == 0 ) {
            return ;
        }
        pass_result.push_back(al, ASRUtils::STMT(ASR::make_Where_t(al,
            mask->base.loc, duplicate(mask), body.p, body.size(), nullptr, 0)));
        body.reserve(al, 1);
    }

    // `mask` is the control mask of every statement in `stmts`, and `mask_var`
    // is a saved logical variable with the shape of the WHERE construct.
    void emit_masked_stmts(ASR::stmt_t** stmts, size_t n, ASR::expr_t* mask,
            ASR::expr_t* mask_var) {
        Vec<ASR::stmt_t*> body; body.reserve(al, n);
        // The accesses of the statements in `body`
        Accesses accesses;
        // The first statement not in `body`
        size_t start = 0;
        auto add_to_body = [&](size_t end) {
            for( ; start < end; start++ ) {
                body.push_back(al, stmts[start]);
            }
        };
        for( size_t i = 0; i < n; i++ ) {
            bool has_call = is_array_call_assignment(stmts[i]);
            bool has_aliasing_masked_rhs = is_aliasing_masked_rhs_assignment(stmts[i]);
            if( has_operand_stmts(stmts, i) ) {
                add_to_body(first_operand_stmt(stmts, i));
                emit_masked(mask, body);
                accesses = Accesses();
                for( ; start < i; start++ ) {
                    pass_result.push_back(al, stmts[start]);
                }
            }
            if( has_call || has_aliasing_masked_rhs ) {
                add_to_body(i);
                emit_masked(mask, body);
                ASR::Assignment_t* assign = ASR::down_cast<ASR::Assignment_t>(stmts[i]);
                if( has_call ) {
                    hoist_array_calls(&assign->m_value);
                }
                if( has_aliasing_masked_rhs ) {
                    ASR::expr_t* tmp = create_masked_rhs_temp(
                        assign->m_value, mask_var, assign->m_target, "_where_rhs_");
                    Vec<ASR::stmt_t*> eval_body; eval_body.reserve(al, 1);
                    ASR::stmt_t* eval_assign = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                        al, assign->base.base.loc, duplicate(tmp), assign->m_value,
                        nullptr, false, false));
                    assignments_in_place.insert(eval_assign);
                    eval_body.push_back(al, eval_assign);
                    emit_masked(mask, eval_body);
                    assign->m_value = tmp;
                }
                add_to_body(i + 1);
                accesses = Accesses();
                append_accesses(stmts + i, 1, accesses);
                continue;
            }
            if( !is_array_stmt(stmts, i) ) {
                continue;
            }
            Accesses unit;
            bool conflicts_within = append_accesses(stmts + start,
                i + 1 - start, unit);
            if( ASR::is_a<ASR::Where_t>(*stmts[i]) &&
                    (conflicts_within || where_needs_ordering(
                        ASR::down_cast<ASR::Where_t>(stmts[i]))) ) {
                ASR::Where_t* nested = ASR::down_cast<ASR::Where_t>(stmts[i]);
                add_to_body(i);
                emit_masked(mask, body);
                start = i + 1;
                accesses = Accesses();
                ASR::expr_t* nested_mask = save_mask(nested->m_test, mask);
                emit_masked_stmts(nested->m_body, nested->n_body, nested_mask, nested_mask);
                emit_masked_stmts(nested->m_orelse, nested->n_orelse,
                    logical_and(mask, logical_not(nested_mask)), mask_var);
                continue;
            }
            if( accesses_conflict(accesses, unit) ) {
                emit_masked(mask, body);
                accesses = Accesses();
            }
            accesses.append(unit);
            add_to_body(i + 1);
        }
        add_to_body(n);
        emit_masked(mask, body);
    }

};

bool check_if_ASR_owner_is_module(ASR::asr_t* &asr_owner) {
    return ASR::is_a<ASR::symbol_t>(*asr_owner) && ASR::is_a<ASR::Module_t>(*ASR::down_cast<ASR::symbol_t>(asr_owner));
}

bool check_if_ASR_owner_is_enum(ASR::asr_t* &asr_owner) {
    return ASR::is_a<ASR::symbol_t>(*asr_owner) && ASR::is_a<ASR::Enum_t>(*ASR::down_cast<ASR::symbol_t>(asr_owner));
}

bool check_if_ASR_owner_is_struct(ASR::asr_t* &asr_owner) {
    return ASR::is_a<ASR::symbol_t>(*asr_owner) && ASR::is_a<ASR::Struct_t>(*ASR::down_cast<ASR::symbol_t>(asr_owner));
}

class ReplaceModuleVarWithValue:
    public ASR::BaseExprReplacer<ReplaceModuleVarWithValue> {

    private:

    Allocator& al;

    public:

    SymbolTable* current_scope;

    ReplaceModuleVarWithValue(Allocator& al_): al(al_), current_scope(nullptr) {}

    void replace_Var(ASR::Var_t* x) {
        if( !ASR::is_a<ASR::Variable_t>(
                *ASRUtils::symbol_get_past_external(x->m_v)) ) {
            return ;
        }

        ASR::Variable_t* y = ASR::down_cast<ASR::Variable_t>(
            ASRUtils::symbol_get_past_external(x->m_v));
        if( !((check_if_ASR_owner_is_module(y->m_parent_symtab->asr_owner)) &&
              y->m_storage == ASR::storage_typeType::Parameter) ||
            y->m_symbolic_value == nullptr ||
            (y->m_value && ASR::is_a<ASR::StructConstant_t>(*y->m_value))) {
            return ;
        }

        ASRUtils::ExprStmtDuplicator expr_duplicator(al);
        ASR::expr_t* value = nullptr;
        if (y->m_value) {
            value = y->m_value;
        } else {
            value = y->m_symbolic_value;
        }

        *current_expr = expr_duplicator.duplicate_expr(value);
        // Preserve the declared bounds of a named constant array on the
        // duplicated ArrayConstant without mutating y->m_value in place.
        if (ASR::is_a<ASR::ArrayConstant_t>(**current_expr)) {
            ASR::ArrayConstant_t* arr_const_value =
                ASR::down_cast<ASR::ArrayConstant_t>(*current_expr);
            arr_const_value->m_type = expr_duplicator.duplicate_ttype(y->m_type);
        }
        if (current_scope != nullptr) {
            *current_expr = ASRUtils::externalize_struct_refs_in_init(
                al, *current_expr, current_scope);
        }
        replace_expr(*current_expr);
    }

};

class TransformVariableInitialiser:
    public ASR::CallReplacerOnExpressionsVisitor<TransformVariableInitialiser> {

    private:

    Allocator& al;
    ExprsWithTargetType& exprs_with_target;
    std::map<SymbolTable*, Vec<ASR::stmt_t*>> symtab2decls;
    ReplaceModuleVarWithValue replacer;

    public:

    TransformVariableInitialiser(Allocator& al_, ExprsWithTargetType& exprs_with_target_): al(al_),
        exprs_with_target(exprs_with_target_), replacer(al_) {}

    void call_replacer() {
        replacer.current_expr = current_expr;
        replacer.current_scope = current_scope;
        replacer.replace_expr(*current_expr);
    }

    void replace_module_params_in_type(const ASR::Variable_t &x) {
        SymbolTable* current_scope_copy = current_scope;
        current_scope = x.m_parent_symtab;
        visit_ttype(*x.m_type);
        current_scope = current_scope_copy;
    }

    void visit_Variable(const ASR::Variable_t &x) {
        SymbolTable* parent_scope = x.m_parent_symtab;
        bool in_external_undefined_fn = false;
        if ( ASR::is_a<ASR::symbol_t>(*parent_scope->asr_owner) ) {
            ASR::symbol_t* parent_scope_symbol = ASR::down_cast<ASR::symbol_t>(parent_scope->asr_owner);
            if ( ASR::is_a<ASR::Function_t>(*parent_scope_symbol) ) {
                ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(parent_scope_symbol);
                ASR::FunctionType_t* func_type = ASR::down_cast<ASR::FunctionType_t>(func->m_function_signature);
                in_external_undefined_fn = (func_type->m_abi == ASR::abiType::ExternalUndefined);
            }
        }
        bool in_type_or_module_scope =
            check_if_ASR_owner_is_module(parent_scope->asr_owner) ||
            check_if_ASR_owner_is_enum(parent_scope->asr_owner) ||
            check_if_ASR_owner_is_struct(parent_scope->asr_owner);
        if (!in_external_undefined_fn && !in_type_or_module_scope) {
            replace_module_params_in_type(x);
        }
        if (!ASRUtils::has_own_storage(x)) {
            // The initial value of a variable in a common block is the
            // initial value of the block's static storage, which the view
            // of the block gives. The symbolic value of a HostAssociated
            // variable designates the variable it denotes.
            return;
        }
        ASR::expr_t* value = x.m_value ? x.m_value : x.m_symbolic_value;
        // TODO: StructType expressions aren't evaluated at compile time
        // currently, see: https://github.com/lfortran/lfortran/issues/4909
        if (in_external_undefined_fn) {
            // Preserve compile-time values of Parameter locals so
            // available_externally inlining and constant folding see
            // their true values instead of uninitialized allocas.
            if (x.m_storage == ASR::storage_typeType::Parameter) {
                return;
            }
            // it is safe to do because we are not going to instantiate this function in LLVM
            ASR::Variable_t& xx = const_cast<ASR::Variable_t&>(x);
            xx.m_symbolic_value = nullptr;
            xx.m_value = nullptr;
            return;
        }
        bool parameter_struct_type = false;
        bool parameter_value_is_array = false;
        bool parameter_struct_has_character_member = false;
        bool parameter_struct_has_array_member = false;
        if (value != nullptr &&
                x.m_storage == ASR::storage_typeType::Parameter &&
                ASR::is_a<ASR::StructType_t>(
                    *ASRUtils::extract_type(ASRUtils::expr_type(value)))) {
            parameter_struct_type = true;
            parameter_value_is_array = ASRUtils::is_array(ASRUtils::expr_type(value));
            ASR::symbol_t* struct_sym = x.m_type_declaration;
            if (struct_sym == nullptr) {
                struct_sym = ASRUtils::get_struct_sym_from_struct_expr(value);
            }
            if (struct_sym != nullptr) {
                ASR::Struct_t* struct_type = ASR::down_cast<ASR::Struct_t>(
                    ASRUtils::symbol_get_past_external(struct_sym));
                parameter_struct_has_character_member =
                    struct_type_has_character_member(struct_type);
                parameter_struct_has_array_member =
                    struct_type_has_array_member(struct_type);
            }
        }
        bool skip_parameter_constant = x.m_storage == ASR::storage_typeType::Parameter &&
            ASRUtils::is_value_constant(value) &&
            (!parameter_struct_type || parameter_value_is_array ||
                (parameter_struct_has_array_member &&
                    !parameter_struct_has_character_member));
        if (ASRUtils::is_entry_initialized_local(x)) {
            // It must be evaluated before the declarations that depend on
            // it (e.g. an automatic array bound), not in the body, but any
            // module Parameter reference inside it must still be substituted
            // because module Parameter variables are not emitted as globals.
            if (x.m_symbolic_value != nullptr) {
                SymbolTable* current_scope_copy = current_scope;
                ASR::expr_t** current_expr_copy = current_expr;
                current_scope = x.m_parent_symtab;
                current_expr = const_cast<ASR::expr_t**>(&(x.m_symbolic_value));
                call_replacer();
                current_expr = current_expr_copy;
                current_scope = current_scope_copy;
            }
            return;
        }
        if (in_type_or_module_scope ||
            // A global that a statement of an interactive cell declares
            // belongs to that cell's translation unit: its constant
            // initializer is static data the backend lays out, and no
            // procedure body exists to run the statements this pass would
            // otherwise create for it.
            (ASRUtils::is_tu_scope(x.m_parent_symtab) &&
                x.m_type->type == ASR::ttypeType::StructType &&
                value != nullptr && ASRUtils::is_value_constant(value)) ||
            skip_parameter_constant || (
                (x.m_storage == ASR::storage_typeType::Save ||
                    x.m_storage == ASR::storage_typeType::Threadprivate) &&
                value &&
                ASRUtils::is_value_constant(value)
            )
        ) {
            return;
        }

        const Location& loc = x.base.base.loc;
        for( size_t i = 0; i < x.n_dependencies; i++ ) {
            std::string dep_name = x.m_dependencies[i];
            visit_symbol(*(current_scope->resolve_symbol(dep_name)));
        }

        ASR::Variable_t& xx = const_cast<ASR::Variable_t&>(x);
        if (value) {
            if( symtab2decls.find(x.m_parent_symtab) == symtab2decls.end() ) {
                Vec<ASR::stmt_t*> result_vec; result_vec.reserve(al, 1);
                symtab2decls[x.m_parent_symtab] = result_vec;
            }
            Vec<ASR::stmt_t*>& result_vec = symtab2decls[x.m_parent_symtab];
            ASR::expr_t* target = ASRUtils::EXPR(ASR::make_Var_t(al, loc, &(xx.base)));

            // if `m_value` is present, then use that for converting it into
            // assignment/association below, otherwise use `m_symbolic_value`
            // for the same. As `m_value` is usually more "simplified" than
            // `m_symbolic_value`
            ASR::expr_t* value = nullptr;
            if (xx.m_value) {
                value = xx.m_value;
            } else {
                value = xx.m_symbolic_value;
            }

            exprs_with_target[value] = std::make_pair(target, targetType::OriginalTarget);
            // Transform local variables, but not dummy arguments
            if (xx.m_intent == ASR::intentType::Local) {
                if (ASRUtils::is_pointer(x.m_type)) {
                    result_vec.push_back(al, ASRUtils::STMT(ASR::make_Associate_t(
                        al, loc, target, value, ASR::pointer_bounds_formType::NoPointerBounds)));
                } else {
                    result_vec.push_back(al, ASRUtils::STMT(make_Assignment_t_util(
                            al, loc, target, value, nullptr, exprs_with_target)));
                }
            }
            xx.m_symbolic_value = nullptr;
            xx.m_value = nullptr;
        }
    }

    void transform_stmts(ASR::stmt_t **&m_body, size_t &n_body) {
        Vec<ASR::stmt_t*> body;
        body.reserve(al, n_body);

        if( symtab2decls.find(current_scope) != symtab2decls.end() ) {
            Vec<ASR::stmt_t*>& decls = symtab2decls[current_scope];
            for (size_t j = 0; j < decls.size(); j++) {
                body.push_back(al, decls[j]);
            }
            symtab2decls.erase(current_scope);
        }

        for (size_t i = 0; i < n_body; i++) {
            visit_stmt(*m_body[i]);
            body.push_back(al, m_body[i]);
        }
        m_body = body.p;
        n_body = body.size();
    }

};

// Evaluates the condition of `loop` at the start of its body, after the
// statements `body` that it depends on, unless there are none.
static void evaluate_condition_in_loop(Allocator& al, ASR::WhileLoop_t& loop,
        Vec<ASR::stmt_t*>& body) {
    if( body.empty() ) {
        return;
    }
    ASRUtils::ASRBuilder builder(al, loop.base.base.loc);
    body.push_back(al, builder.If(builder.Not(loop.m_test), {builder.Exit()}, {}));
    for( size_t i = 0; i < loop.n_body; i++ ) {
        body.push_back(al, loop.m_body[i]);
    }
    loop.m_test = builder.logical_true();
    loop.m_body = body.p;
    loop.n_body = body.n;
}

// A strided component of an array of derived type is passed to a procedure in a
// contiguous temporary, which is copied back after the statement if the
// procedure may define the dummy argument (see ArgSimplifier). That is too late
// for a function reference if the statement itself defines the component, as in
// `w%y = f(w%y)`, or contains other statements, as `if (f(w%y) > 0) w%y = 1`:
// the old values would replace the new ones.
//
// This visitor evaluates such a reference in an assignment of its own before the
// statement, `t = f(w%y)`, so that the component is copied back directly after
// the function returns. Both operands of `.and.` and `.or.` are evaluated, as for
// any other reference to a function with side effects, and the condition of a
// `do while` loop is evaluated in each iteration.
//
// References that are evaluated repeatedly by one statement (in an implied do
// loop or in the body of a WHERE construct), only under a condition (in the
// branches of a conditional expression) or after a part of the statement is
// executed (in an input item) are not changed, nor polymorphic results that are
// arguments of a CALL statement.
class FunctionArgumentCopyBack:
    public ASR::CallReplacerOnExpressionsVisitor<FunctionArgumentCopyBack> {

    private:

    Allocator& al;
    ExprsWithTargetType& exprs_with_target;
    std::set<ASR::stmt_t*>& allocating_assignments;
    Vec<ASR::stmt_t*>* current_body = nullptr;
    bool inside_where_mask = false;

    // Whether argument `i` of `call` is a component that is copied back after
    // the call. In the mask of a WHERE construct ArgSimplifier does not
    // associate a component with a TARGET dummy argument, so such a call is
    // evaluated before the statement as well.
    bool is_copied_back_argument(const ASR::FunctionCall_t& call, size_t i,
            ASR::expr_t** dummies) {
        ASR::expr_t* actual = call.m_args[i].m_value;
        bool is_buffer = actual != nullptr && ASR::is_a<ASR::BufferCast_t>(*actual);
        if( is_buffer ) {
            actual = ASR::down_cast<ASR::BufferCast_t>(actual)->m_arg;
        }
        if( !is_strided_struct_designator(actual) ) {
            return false;
        }
        ASR::Variable_t* dummy = dummies ?
            ASRUtils::expr_to_variable_or_null(dummies[i]) : nullptr;
        if( inside_where_mask && dummy != nullptr && dummy->m_target_attr ) {
            return true;
        }
        return !(dummy && ASRUtils::is_pointer(dummy->m_type)) &&
            (is_buffer || !ArgSimplifier::is_component_viewed_by_target_dummy(
                actual, dummy)) &&
            is_copied_back(actual, dummy);
    }

    // Whether an argument of `call` is copied back after the call
    bool has_copied_back_argument(const ASR::FunctionCall_t& call) {
        if( call.m_value != nullptr ) {
            return false;
        }
        ASR::expr_t** dummies = get_dummy_args(call.m_name);
        for( size_t i = 0; i < call.n_args; i++ ) {
            if( is_copied_back_argument(call, i, dummies) ) {
                return true;
            }
        }
        return false;
    }

    bool contains_copied_back_argument(ASR::expr_t* expr) {
        class Finder: public ASR::BaseWalkVisitor<Finder> {
        public:
            FunctionArgumentCopyBack& v;
            bool found = false;
            Finder(FunctionArgumentCopyBack& v_): v(v_) {
                visit_compile_time_value = false;
            }
            void visit_ttype(const ASR::ttype_t& /*x*/) {}
            void visit_ImpliedDoLoop(const ASR::ImpliedDoLoop_t& /*x*/) {}
            void visit_FunctionCall(const ASR::FunctionCall_t& x) {
                if( v.has_copied_back_argument(x) ) {
                    found = true;
                    return;
                }
                for( size_t i = 0; i < x.n_args; i++ ) {
                    if( x.m_args[i].m_value ) {
                        visit_expr(*x.m_args[i].m_value);
                    }
                }
            }
        } finder(*this);
        finder.visit_expr(*expr);
        return finder.found;
    }

    // Whether the arguments of `call`, the value of an assignment to `target`,
    // may be copied back after the assignment: `target` is a variable that
    // shares no storage with them.
    bool is_assigned_before_copy_back(ASR::expr_t* target,
            const ASR::FunctionCall_t& call) {
        if( !ASR::is_a<ASR::Var_t>(*target) ) {
            return false;
        }
        ASR::Variable_t* variable = designator_root_variable(target);
        if( variable == nullptr || variable->m_target_attr ||
                ASRUtils::is_pointer(variable->m_type) ) {
            return false;
        }
        if( !has_copied_back_argument(call) ) {
            return false;
        }
        ASR::expr_t** dummies = get_dummy_args(call.m_name);
        for( size_t i = 0; i < call.n_args; i++ ) {
            if( !is_copied_back_argument(call, i, dummies) ) {
                continue;
            }
            ASR::expr_t* actual = call.m_args[i].m_value;
            if( ASR::is_a<ASR::BufferCast_t>(*actual) ) {
                actual = ASR::down_cast<ASR::BufferCast_t>(actual)->m_arg;
            }
            if( designator_root_variable(
                    ASRUtils::get_past_array_physical_cast(actual)) == variable ) {
                return false;
            }
        }
        return true;
    }

    // Evaluates `value` before the current statement and returns the temporary
    // with its value.
    ASR::expr_t* evaluate_before_statement(ASR::expr_t* value) {
        const Location& loc = value->base.loc;
        const std::string name_hint = "_function_value_";
        SymbolTable* scope = get_scope_for_temporaries(current_scope);
        ASR::ttype_t* type = ASRUtils::expr_type(value);
        if( ASRUtils::is_array(type) ) {
            return assign_array_to_new_temporary(al, value, name_hint,
                current_body, scope, exprs_with_target, allocating_assignments);
        }
        if( ASRUtils::is_struct(*type) ) {
            return create_and_allocate_temporary_variable_for_struct(value,
                name_hint, al, current_body, scope, exprs_with_target, false);
        }
        ASR::expr_t* temporary = create_temporary_variable_for_scalar(al, value,
            scope, name_hint, false);
        ASR::Variable_t* variable = ASRUtils::EXPR2VAR(temporary);
        if( ASRUtils::is_pointer(variable->m_type) ) {
            current_body->push_back(al, ASRUtils::STMT(ASR::make_Associate_t(al, loc,
                temporary, value, ASR::pointer_bounds_formType::NoPointerBounds)));
            return temporary;
        }
        if( !ASRUtils::is_character(*variable->m_type) ) {
            variable->m_type = ASRUtils::type_get_past_allocatable(variable->m_type);
        }
        assign(temporary, value);
        return temporary;
    }

    void assign(ASR::expr_t* target, ASR::expr_t* value) {
        current_body->push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
            al, value->base.loc, target, value, nullptr, false, false)));
    }

    class Replacer: public ASR::BaseExprReplacer<Replacer> {

        FunctionArgumentCopyBack& v;
        // A reference that stays where it is; its arguments are replaced
        ASR::expr_t* kept_call;
        // Whether the expression contains a reference with a polymorphic result
        // whose arguments are copied back. The result is not copied into a
        // temporary, which would be finalized as well: the smallest expression
        // around it that is not polymorphic is evaluated before the statement.
        bool has_polymorphic_call = false;
        // The references evaluated before the statement, with their temporaries.
        // The extents and lengths in the types of the expressions around a
        // reference may contain it as well, e.g. `size(g(w%y))` in the type of
        // `f(g(w%y))`, and then use its temporary.
        std::vector<std::pair<ASR::FunctionCall_t*, ASR::expr_t*>> evaluated;
        bool inside_type = false;

        void evaluate(ASR::expr_t* x) {
            *current_expr = v.evaluate_before_statement(x);
            if( ASR::is_a<ASR::FunctionCall_t>(*x) ) {
                evaluated.push_back(std::make_pair(
                    ASR::down_cast<ASR::FunctionCall_t>(x), *current_expr));
            }
        }

        // The temporary with the value of `x`, a copy of an evaluated
        // reference in a type, or nullptr. The copy has the same location.
        ASR::expr_t* evaluated_value(ASR::FunctionCall_t* x) {
            const Location& loc = x->base.base.loc;
            for( auto it = evaluated.rbegin(); it != evaluated.rend(); it++ ) {
                const Location& call_loc = it->first->base.base.loc;
                if( it->first->m_name == x->m_name && call_loc.first == loc.first &&
                        call_loc.last == loc.last ) {
                    return it->second;
                }
            }
            return nullptr;
        }

        static bool is_polymorphic(ASR::expr_t* expr) {
            return ASRUtils::is_class_type(
                ASRUtils::extract_type(ASRUtils::expr_type(expr)));
        }

        void replace(ASR::expr_t** expr) {
            if( *expr == nullptr ) {
                return;
            }
            ASR::expr_t** current_expr_copy = current_expr;
            current_expr = expr;
            replace_expr(*expr);
            current_expr = current_expr_copy;
        }

        // `m_left` and `m_right` of a defined operation are arguments of the
        // function reference `m_overloaded`, which alone is evaluated
        template <typename T>
        void replace_defined_operation(T* x) {
            replace(&x->m_overloaded);
            replace_ttype(x->m_type);
        }

        public:

        Replacer(FunctionArgumentCopyBack& v_, ASR::expr_t* kept_call_):
                v(v_), kept_call(kept_call_) {
            call_replacer_on_value = false;
        }

        void replace_expr(ASR::expr_t* x) {
            bool has_polymorphic_call_copy = has_polymorphic_call;
            has_polymorphic_call = false;
            ASR::BaseExprReplacer<Replacer>::replace_expr(x);
            if( has_polymorphic_call && *current_expr == x && x != kept_call &&
                    !is_polymorphic(x) && (ASR::is_a<ASR::FunctionCall_t>(*x) ||
                    !ASRUtils::is_struct(*ASRUtils::expr_type(x))) ) {
                evaluate(x);
            }
            has_polymorphic_call = has_polymorphic_call_copy ||
                (has_polymorphic_call && *current_expr == x);
        }

        void replace_ttype(ASR::ttype_t* x) {
            if( evaluated.empty() ) {
                return;
            }
            bool inside_type_copy = inside_type;
            inside_type = true;
            ASR::BaseExprReplacer<Replacer>::replace_ttype(x);
            inside_type = inside_type_copy;
        }

        void replace_StructConstant(ASR::StructConstant_t* /*x*/) {}
        void replace_ImpliedDoLoop(ASR::ImpliedDoLoop_t* /*x*/) {}

        void replace_IfExp(ASR::IfExp_t* x) {
            replace(&x->m_test);
        }

        void replace_OverloadedCompare(ASR::OverloadedCompare_t* x) {
            replace_defined_operation(x);
        }
        void replace_OverloadedBinOp(ASR::OverloadedBinOp_t* x) {
            replace_defined_operation(x);
        }
        void replace_OverloadedBoolOp(ASR::OverloadedBoolOp_t* x) {
            replace_defined_operation(x);
        }
        void replace_OverloadedUnaryMinus(ASR::OverloadedUnaryMinus_t* x) {
            replace_defined_operation(x);
        }
        void replace_OverloadedStringConcat(ASR::OverloadedStringConcat_t* x) {
            replace_defined_operation(x);
        }

        void replace_ArrayPhysicalCast(ASR::ArrayPhysicalCast_t* x) {
            ASR::expr_t* arg = x->m_arg;
            replace(&x->m_arg);
            replace_ttype(x->m_type);
            if( x->m_arg != arg ) {
                *current_expr = rebuild_array_physical_cast(v.al, x, x->m_arg);
            }
        }

        void replace_FunctionCall(ASR::FunctionCall_t* x) {
            if( x->m_value != nullptr ) {
                return;
            }
            if( inside_type ) {
                ASR::expr_t* value = evaluated_value(x);
                if( value != nullptr ) {
                    *current_expr = ASRUtils::ExprStmtDuplicator(v.al)
                        .duplicate_expr(value);
                } else {
                    ASR::BaseExprReplacer<Replacer>::replace_FunctionCall(x);
                }
                return;
            }
            replace_arguments(*x);
            replace_ttype(x->m_type);
            if( &x->base == kept_call || !v.has_copied_back_argument(*x) ) {
                return;
            }
            if( is_polymorphic(&x->base) ) {
                has_polymorphic_call = true;
            } else {
                evaluate(&x->base);
            }
        }

        // Replaces the arguments of a function reference or a CALL statement
        template <typename T>
        void replace_arguments(T& x) {
            bool replaced_array = false;
            for( size_t i = 0; i < x.n_args; i++ ) {
                ASR::expr_t* actual = x.m_args[i].m_value;
                ASR::expr_t* old_base = ASRUtils::get_designator_base(actual);
                replace(&x.m_args[i].m_value);
                ASRUtils::update_by_reference(x.m_args[i], old_base);
                if( x.m_args[i].m_value != actual ) {
                    x.m_dt = passed_object_dispatch(x.m_dt, actual,
                        x.m_args[i].m_value);
                    replaced_array = replaced_array ||
                        ASRUtils::is_array(ASRUtils::expr_type(actual));
                }
            }
            ASRUtils::set_by_reference(x.m_args, x.n_args, x.m_name);
            if( replaced_array ) {
                ASRUtils::rematch_call_args(v.al, x);
            }
        }
    };

    void replace(ASR::expr_t** expr, ASR::expr_t* kept_call=nullptr) {
        if( current_body == nullptr || *expr == nullptr ||
                !contains_copied_back_argument(*expr) ) {
            return;
        }
        Replacer replacer(*this, kept_call);
        replacer.current_expr = expr;
        replacer.replace_expr(*expr);
    }

    public:

    FunctionArgumentCopyBack(Allocator& al_, ExprsWithTargetType& exprs_with_target_,
            std::set<ASR::stmt_t*>& allocating_assignments_):
            al(al_), exprs_with_target(exprs_with_target_),
            allocating_assignments(allocating_assignments_) {
        visit_expr_after_replacement = false;
    }

    void call_replacer() {
        replace(current_expr);
    }

    void transform_stmts(ASR::stmt_t**& m_body, size_t& n_body) {
        transform_stmts_impl(al, m_body, n_body, current_body, false,
            [this](const ASR::stmt_t& stmt) { visit_stmt(stmt); });
    }

    void visit_Variable(const ASR::Variable_t& /*x*/) {}
    void visit_ttype(const ASR::ttype_t& /*x*/) {}
    void visit_Template(const ASR::Template_t& /*x*/) {}
    void visit_ForAllSingle(const ASR::ForAllSingle_t& /*x*/) {}

    void visit_Assignment(const ASR::Assignment_t& x) {
        ASR::Assignment_t& xx = const_cast<ASR::Assignment_t&>(x);
        if( x.m_overloaded != nullptr ) {
            // The defined assignment is the call, whose arguments are the
            // target and the value
            ASR::SubroutineCall_t* call = ASR::down_cast<ASR::SubroutineCall_t>(
                x.m_overloaded);
            std::vector<ASR::expr_t*> actuals;
            for( size_t i = 0; i < call->n_args; i++ ) {
                actuals.push_back(call->m_args[i].m_value);
            }
            visit_SubroutineCall(*call);
            for( size_t i = 0; i < call->n_args; i++ ) {
                if( actuals[i] == x.m_value ) {
                    xx.m_value = call->m_args[i].m_value;
                }
            }
            return;
        }
        replace(&xx.m_target);
        bool is_kept = x.m_move_allocation ||
            (ASR::is_a<ASR::FunctionCall_t>(*x.m_value) &&
             is_assigned_before_copy_back(x.m_target,
                 *ASR::down_cast<ASR::FunctionCall_t>(x.m_value)));
        replace(&xx.m_value, is_kept ? x.m_value : nullptr);
    }

    // The pointer is associated with the target of the function result
    void visit_Associate(const ASR::Associate_t& x) {
        ASR::Associate_t& xx = const_cast<ASR::Associate_t&>(x);
        replace(&xx.m_target);
        replace(&xx.m_value, x.m_value);
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
        if( current_body == nullptr ) {
            return;
        }
        Replacer(*this, nullptr).replace_arguments(
            const_cast<ASR::SubroutineCall_t&>(x));
    }

    // An input item may depend on the items before it, as in
    // `read *, n, b(f(n, w%y))`, so the items are not changed. The specifiers
    // of an input/output statement do not depend on one another or on the items
    // (F2018 12.12), nor the bounds and SOURCE= of an ALLOCATE statement on STAT=
    // or on the allocated objects (F2018 9.7.1.1).
    void visit_FileRead(const ASR::FileRead_t& x) {
        ASR::FileRead_t& xx = const_cast<ASR::FileRead_t&>(x);
        size_t n_values = x.n_values;
        ASR::stmt_t* overloaded = x.m_overloaded;
        xx.n_values = 0;
        xx.m_overloaded = nullptr;
        ASR::CallReplacerOnExpressionsVisitor<FunctionArgumentCopyBack>::visit_FileRead(x);
        xx.n_values = n_values;
        xx.m_overloaded = overloaded;
    }

    // The items of defined output are arguments of the call `m_overloaded`
    void visit_FileWrite(const ASR::FileWrite_t& x) {
        ASR::FileWrite_t& xx = const_cast<ASR::FileWrite_t&>(x);
        size_t n_values = x.n_values;
        if( x.m_overloaded != nullptr ) {
            xx.n_values = 0;
        }
        ASR::CallReplacerOnExpressionsVisitor<FunctionArgumentCopyBack>::visit_FileWrite(x);
        xx.n_values = n_values;
    }

    void visit_Where(const ASR::Where_t& x) {
        inside_where_mask = true;
        replace(&const_cast<ASR::Where_t&>(x).m_test);
        inside_where_mask = false;
    }

    void visit_WhileLoop(const ASR::WhileLoop_t& x) {
        ASR::WhileLoop_t& xx = const_cast<ASR::WhileLoop_t&>(x);
        Vec<ASR::stmt_t*> body; body.reserve(al, x.n_body + 2);
        Vec<ASR::stmt_t*>* current_body_copy = current_body;
        current_body = &body;
        replace(&xx.m_test);
        current_body = current_body_copy;
        transform_stmts(xx.m_body, xx.n_body);
        transform_stmts(xx.m_orelse, xx.n_orelse);
        evaluate_condition_in_loop(al, xx, body);
    }
};

// Only the chosen arm of a conditional expression is evaluated (F2023 10.1.4).
// If an arm passes a variable by value that ArgSimplifier copies into a
// temporary before the statement, such as `a` in
// `(allocated(a) ? f((a)) : 0)`, the copy must be made only if that arm is
// chosen, and the reference that reads the copy evaluated after it. So the
// whole expression is evaluated before the statement by an IF construct, whose
// statements the other visitors then simplify like any others:
//
//     if (allocated(a)) then
//         t = f((a))
//     else
//         t = 0
//     end if
//
// The right operand of `.and.` and `.or.` is treated in the same way. The result
// is a scalar of intrinsic type; the conditional_expr pass lowers all others. The
// expressions of a WHERE construct are evaluated before the whole construct, so
// WhereArrayCallOrderer, which splits it where that would be too early, runs
// before this visitor. An implied do loop is not changed: an arm may depend on
// its index. An expression that is a constant, such as `kind(l .and. f((a)))`,
// is not evaluated.
class ConditionalCopyLowering:
    public ASR::CallReplacerOnExpressionsVisitor<ConditionalCopyLowering> {

    private:

    Allocator& al;
    Vec<ASR::stmt_t*>* current_body = nullptr;
    bool inside_where = false;

    // Whether an arm of a conditional expression in `expr` copies a variable
    static bool contains_copy(ASR::expr_t* expr) {
        class Finder: public ASR::BaseWalkVisitor<Finder> {
        public:
            bool found = false;
            Finder() { visit_compile_time_value = false; }
            void visit_ttype(const ASR::ttype_t& /*x*/) {}
            void visit_ImpliedDoLoop(const ASR::ImpliedDoLoop_t& /*x*/) {}
            void visit_call_arg(const ASR::call_arg_t& x) {
                if( x.m_value != nullptr ) {
                    visit_expr(*x.m_value);
                }
            }
            void visit_FunctionCall(const ASR::FunctionCall_t& x) {
                bool is_elemental_array_call = is_elemental_array_reference(
                    x.m_name, x.m_args, x.n_args);
                for( size_t i = 0; i < x.n_args; i++ ) {
                    if( is_copied_before_statement(x.m_args, i, x.m_name,
                                is_elemental_array_call) ||
                            (is_elemental_array_call &&
                             is_evaluated_before_elemental_loop(x.m_args, i,
                                x.m_name)) ) {
                        found = true;
                        return;
                    }
                }
                ASR::BaseWalkVisitor<Finder>::visit_FunctionCall(x);
            }
        } finder;
        finder.visit_expr(*expr);
        return finder.found;
    }

    class Replacer: public ASR::BaseExprReplacer<Replacer> {

        ConditionalCopyLowering& v;

        void replace(ASR::expr_t** expr) {
            ASR::expr_t** current_expr_copy = current_expr;
            current_expr = expr;
            replace_expr(*expr);
            current_expr = current_expr_copy;
        }

        void assign_arm(ASR::expr_t* temporary, ASR::expr_t** arm,
                Vec<ASR::stmt_t*>& body) {
            body.reserve(v.al, 1);
            Vec<ASR::stmt_t*>* current_body_copy = v.current_body;
            v.current_body = &body;
            replace(arm);
            v.current_body = current_body_copy;
            body.push_back(v.al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                v.al, (*arm)->base.loc, temporary, *arm, nullptr,
                ASRUtils::is_allocatable(temporary), false)));
        }

        // Replaces the current expression, `value`, by a temporary that an IF
        // construct assigns
        void evaluate_by_if(ASR::expr_t* test, ASR::expr_t* body_value,
                ASR::expr_t* orelse_value, ASR::expr_t* value) {
            ASR::expr_t* temporary = create_temporary_variable_for_scalar(v.al,
                value, get_scope_for_temporaries(v.current_scope),
                "_conditional_expr_");
            Vec<ASR::stmt_t*> body, orelse;
            assign_arm(temporary, &body_value, body);
            assign_arm(temporary, &orelse_value, orelse);
            v.current_body->push_back(v.al, ASRUtils::STMT(ASR::make_If_t(v.al,
                value->base.loc, nullptr, test, body.p, body.size(), orelse.p,
                orelse.size())));
            *current_expr = temporary;
        }

        public:

        Replacer(ConditionalCopyLowering& v_): v(v_) {
            call_replacer_on_value = false;
        }

        void replace_expr(ASR::expr_t* x) {
            if( x != nullptr && !ASRUtils::is_value_constant(ASRUtils::expr_value(x)) ) {
                ASR::BaseExprReplacer<Replacer>::replace_expr(x);
            }
        }

        void replace_ttype(ASR::ttype_t* /*x*/) {}
        void replace_ImpliedDoLoop(ASR::ImpliedDoLoop_t* /*x*/) {}

        void replace_IfExp(ASR::IfExp_t* x) {
            replace(&x->m_test);
            if( !contains_copy(x->m_body) && !contains_copy(x->m_orelse) ) {
                return;
            }
            evaluate_by_if(x->m_test, x->m_body, x->m_orelse, &x->base);
        }

        // `l .and. r` is `(l ? r : .false.)` and `l .or. r` is `(l ? .true. : r)`:
        // the LLVM backend does not evaluate `r` if `l` determines the result
        void replace_LogicalBinOp(ASR::LogicalBinOp_t* x) {
            replace(&x->m_left);
            bool is_and = x->m_op == ASR::logicalbinopType::And;
            if( (!is_and && x->m_op != ASR::logicalbinopType::Or) ||
                    ASRUtils::is_array(x->m_type) || !contains_copy(x->m_right) ) {
                replace(&x->m_right);
                return;
            }
            ASR::expr_t* result = ASRUtils::EXPR(ASR::make_LogicalConstant_t(
                v.al, x->base.base.loc, !is_and, x->m_type));
            evaluate_by_if(x->m_left, is_and ? x->m_right : result,
                is_and ? result : x->m_right, &x->base);
        }
    };

    public:

    ConditionalCopyLowering(Allocator& al_): al(al_) {
        visit_expr_after_replacement = false;
    }

    void call_replacer() {
        if( current_body == nullptr || *current_expr == nullptr ) {
            return;
        }
        Replacer replacer(*this);
        replacer.current_expr = current_expr;
        replacer.replace_expr(*current_expr);
    }

    void visit_Variable(const ASR::Variable_t& /*x*/) {}
    void visit_ttype(const ASR::ttype_t& /*x*/) {}

    void transform_stmts(ASR::stmt_t**& m_body, size_t& n_body) {
        transform_stmts_impl(al, m_body, n_body, current_body, inside_where,
            [this](const ASR::stmt_t& stmt) { visit_stmt(stmt); });
    }

    void visit_Where(const ASR::Where_t& x) {
        bool inside_where_copy = inside_where;
        inside_where = true;
        ASR::CallReplacerOnExpressionsVisitor<ConditionalCopyLowering>::visit_Where(x);
        inside_where = inside_where_copy;
    }

    // The condition is evaluated in each iteration
    void visit_WhileLoop(const ASR::WhileLoop_t& x) {
        ASR::WhileLoop_t& xx = const_cast<ASR::WhileLoop_t&>(x);
        Vec<ASR::stmt_t*> body; body.reserve(al, x.n_body + 2);
        Vec<ASR::stmt_t*>* current_body_copy = current_body;
        current_body = &body;
        current_expr = &xx.m_test;
        call_replacer();
        current_body = current_body_copy;
        transform_stmts(xx.m_body, xx.n_body);
        transform_stmts(xx.m_orelse, xx.n_orelse);
        evaluate_condition_in_loop(al, xx, body);
    }
};

class CheckNodeTypesInExpr: public ASR::BaseWalkVisitor<CheckNodeTypesInExpr> {
    private:

    Vec<ASR::exprType>& nodes;

    public:

    bool is_node_incorrect;
    CheckNodeTypesInExpr(Vec<ASR::exprType>& nodes_):
        nodes(nodes_), is_node_incorrect(false) {}

    void visit_expr(const ASR::expr_t& e) {
        if( is_node_incorrect ) {
            return;
        }
        bool is_node_correct = false;
        for( size_t i = 0; i < nodes.size(); i++ ) {
            if( e.type == nodes[i] ) {
                if( e.type == ASR::exprType::FunctionCall ) {
                    ASR::FunctionCall_t* func_call = ASR::down_cast<ASR::FunctionCall_t>(&(e));
                    if( !ASRUtils::is_array(func_call->m_type) ) {
                        is_node_correct = true;
                    }
                } else if( e.type == ASR::exprType::IntrinsicElementalFunction ) {
                    ASR::IntrinsicElementalFunction_t* elem_func = ASR::down_cast<ASR::IntrinsicElementalFunction_t>(&(e));
                    if( !ASRUtils::is_array(elem_func->m_type) ) {
                        is_node_correct = true;
                    }
                } else {
                    is_node_correct = true;
                }
                break;
            }
        }
        is_node_incorrect = is_node_incorrect || !is_node_correct;
        ASR::BaseWalkVisitor<CheckNodeTypesInExpr>::visit_expr(e);
    }

};

class VerifySimplifierASROutput:
    public ASR::BaseWalkVisitor<VerifySimplifierASROutput> {

    private:

    Allocator& al;
    ExprsWithTargetType& exprs_with_target;
    // Sections, and operations in arguments of elemental intrinsic
    // functions, that a reduction lowered into a loop reads in place
    std::set<ASR::expr_t*> sections_read_in_place;
    std::set<ASR::expr_t*> operations_read_in_place;
    const std::set<ASR::expr_t*>& assignment_sections_read_in_place;
    bool inside_where = false;

    public:

    VerifySimplifierASROutput(Allocator& al_, ExprsWithTargetType& exprs_with_target_,
            const std::set<ASR::expr_t*>& assignment_sections_read_in_place_) :
        al(al_), exprs_with_target(exprs_with_target_),
        assignment_sections_read_in_place(assignment_sections_read_in_place_) {
        visit_compile_time_value = false;
        (void)exprs_with_target; // explicitly reference to avoid unused warning
    }

    void visit_Where(const ASR::Where_t& x) {
        bool prev = inside_where;
        inside_where = true;
        ASR::BaseWalkVisitor<VerifySimplifierASROutput>::visit_Where(x);
        inside_where = prev;
    }

    void visit_Assignment(const ASR::Assignment_t& x) {
        bool is_value_assumed_rank = ASR::is_a<ASR::ArrayPhysicalCast_t>(*x.m_value) && 
            ASR::down_cast<ASR::ArrayPhysicalCast_t>(x.m_value)->m_old == ASR::array_physical_typeType::AssumedRankArray;
        if( !ASRUtils::is_simd_array(x.m_value) && !is_value_assumed_rank) {
            LCOMPILERS_ASSERT(!ASR::is_a<ASR::ArrayPhysicalCast_t>(*x.m_value));
        }
        if( ASR::is_a<ASR::ArraySection_t>(*x.m_target) ) {
            visit_expr(*x.m_target);
        }
        visit_expr(*x.m_value);
        if (x.m_overloaded) {
            visit_stmt(*x.m_overloaded);
        }
    }

    void visit_FunctionType(const ASR::FunctionType_t& /*x*/) {
        // Do nothing
    }

    void visit_Associate(const ASR::Associate_t& /*x*/) {
        return ;
    }

    void check_for_var_if_array(ASR::expr_t* expr) {
        expr = ASRUtils::get_past_buffer_cast(expr);
        if ( is_temporary_needed(expr) && sections_read_in_place.count(expr) == 0 &&
                assignment_sections_read_in_place.count(expr) == 0 ) {
            // A coindexed object is read into a temporary, and written back,
            // by the coarray pass.
            [[maybe_unused]] ASR::expr_t* stripped_expr = ASRUtils::get_past_array_physical_cast(expr);
            LCOMPILERS_ASSERT(
                ASR::is_a<ASR::Var_t>(*stripped_expr) ||
                ASR::is_a<ASR::StructInstanceMember_t>(*stripped_expr) ||
                ASR::is_a<ASR::UnionInstanceMember_t>(*stripped_expr) ||
                ASR::is_a<ASR::CoarrayRef_t>(*stripped_expr) ||
                (inside_where && ASRUtils::is_vector_subscripted_selection(stripped_expr)));
        }
    }

    void check_if_linked_to_target([[maybe_unused]] ASR::expr_t expr, ASR::ttype_t* type) {
        if( ASRUtils::is_aggregate_type(type) &&
            ASRUtils::is_simd_array(type) ) {
            LCOMPILERS_ASSERT(exprs_with_target.find(&expr) != exprs_with_target.end());
        }
    }

    template <typename T>
    void visit_IO(const T& x) {
        for( size_t i = 0; i < x.n_values; i++ ) {
            check_for_var_if_array(x.m_values[i]);
        }
    }

    void visit_Print(const ASR::Print_t& x) {
        check_for_var_if_array(x.m_text);
    }

    void visit_FileWrite(const ASR::FileWrite_t& x) {
        visit_IO(x);
    }

    void visit_FileInquire(const ASR::FileInquire_t& x) {
        for (size_t i = 0; i < x.n_iolength_vars; i++) {
            if (!ASR::is_a<ASR::ImpliedDoLoop_t>(*x.m_iolength_vars[i])) {
                check_for_var_if_array(x.m_iolength_vars[i]);
            }
        }
        ASR::BaseWalkVisitor<VerifySimplifierASROutput>::visit_FileInquire(x);
    }

    void visit_CPtrToPointer(const ASR::CPtrToPointer_t& x) {
        check_for_var_if_array(x.m_shape);
        check_for_var_if_array(x.m_lower_bounds);
        ASR::BaseWalkVisitor<VerifySimplifierASROutput>::visit_CPtrToPointer(x);
    }

    void traverse_call_args(ASR::call_arg_t* m_args, size_t n_args,
            ASR::expr_t **orig_args = nullptr, bool elemental = false) {
        for( size_t i = 0; i < n_args; i++ ) {
            ASR::expr_t* unwrapped_val = ASRUtils::get_past_buffer_cast(m_args[i].m_value);
            if (elemental && unwrapped_val != nullptr) {
                // An elemental array call that the loop evaluates element by
                // element keeps the sections and operations that ArgSimplifier
                // left in place (see get_sections_read_in_place).
                ASR::expr_t* actual = unwrapped_val;
                ASR::expr_t* operation = ASRUtils::get_past_array_physical_cast(actual);
                if (sections_read_in_place.count(actual) > 0 ||
                        sections_read_in_place.count(operation) > 0 ||
                        operations_read_in_place.count(operation) > 0 ||
                        ASRUtils::ElementwiseReduction::is_elementwise_operation(actual) ||
                        (inside_where && is_vectorise_able(operation, true))) {
                    visit_expr(*actual);
                    continue;
                }
            }
            if (orig_args &&
                (unwrapped_val && !ASR::is_a<ASR::ArraySection_t>(*ASRUtils::get_past_array_physical_cast(unwrapped_val)))) {
                ASR::Variable_t* orig_variable = ASRUtils::expr_to_variable_or_null(orig_args[i]);
                if (orig_variable &&
                    (orig_variable->m_intent == ASRUtils::intent_out ||
                     orig_variable->m_intent == ASRUtils::intent_inout ||
                     ASRUtils::is_pointer(orig_variable->m_type))) {
                    continue;
                }
            }
            check_for_var_if_array(unwrapped_val);
        }
    }

    void traverse_args(ASR::expr_t** m_args, size_t n_args) {
        for( size_t i = 0; i < n_args; i++ ) {
            check_for_var_if_array(m_args[i]);
        }
    }

    template <typename T>
    void visit_Call(const T& x) {
        ASR::expr_t **orig_args = nullptr;
        ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(x.m_name);
        if (ASR::is_a<ASR::Function_t>(*sym)) {
            orig_args = ASR::down_cast<ASR::Function_t>(sym)->m_args;
        }
        traverse_call_args(x.m_args, x.n_args, orig_args,
            ASRUtils::is_elemental(x.m_name));
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
        visit_Call(x);
    }

    template <typename T>
    void visit_IntrinsicCall(const T& x) {
        traverse_args(x.m_args, x.n_args);
    }

    void visit_IntrinsicImpureSubroutine(const ASR::IntrinsicImpureSubroutine_t& x) {
        visit_IntrinsicCall(x);
    }

    void visit_ComplexConstructor(const ASR::ComplexConstructor_t& x) {
        check_for_var_if_array(x.m_re);
        check_for_var_if_array(x.m_im);
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_FunctionCall(const ASR::FunctionCall_t& x) {
        visit_Call(x);
        if( !ASRUtils::is_elemental(x.m_name) ) {
            check_if_linked_to_target(x.base, x.m_type);
        }
    }

    void visit_IntrinsicElementalFunction(const ASR::IntrinsicElementalFunction_t& x) {
        if (!ASRUtils::is_value_constant(x.m_value)) {   // Only verify args for runtime functions
            bool elementwise = x.m_type != nullptr &&
                ASRUtils::ElementwiseReduction::is_elementwise_operation(
                    const_cast<ASR::expr_t*>(&x.base));
            for (size_t i = 0; i < x.n_args; i++) {
                if (operations_read_in_place.count(x.m_args[i]) > 0 ||
                        (elementwise && x.m_args[i] != nullptr &&
                         ASRUtils::ElementwiseReduction::is_elementwise_operation(x.m_args[i])) ||
                        (inside_where && x.m_args[i] != nullptr &&
                         is_vectorise_able(ASRUtils::get_past_array_physical_cast(x.m_args[i]), true))) {
                    visit_expr(*x.m_args[i]);
                } else {
                    check_for_var_if_array(x.m_args[i]);
                }
            }
        }
    }

    void visit_IntrinsicArrayFunction(const ASR::IntrinsicArrayFunction_t& x) {
        if (is_reduction_lowered_to_loop(const_cast<ASR::expr_t*>(&x.base),
                exprs_with_target)) {
            // An elementwise operand is read in place, element by element,
            // and so are its sections
            get_sections_read_in_place(const_cast<ASR::IntrinsicArrayFunction_t*>(&x),
                sections_read_in_place, operations_read_in_place, true);
            for (size_t i = 0; i < x.n_args; i++) {
                if (x.m_args[i] != nullptr &&
                        ASRUtils::ElementwiseReduction::is_elementwise_operation(x.m_args[i])) {
                    visit_expr(*x.m_args[i]);
                } else {
                    check_for_var_if_array(x.m_args[i]);
                }
            }
            return;
        }
        if (!ASRUtils::is_value_constant(x.m_value)) {   // Only verify args for runtime functions
            visit_IntrinsicCall(x);
        }
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_StructConstructor(const ASR::StructConstructor_t& x) {
        traverse_call_args(x.m_args, x.n_args);
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_EnumTypeConstructor(const ASR::EnumConstructor_t& x) {
        traverse_args(x.m_args, x.n_args);
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_UnionConstructor(const ASR::UnionConstructor_t& x) {
        traverse_args(x.m_args, x.n_args);
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_ImpliedDoLoop(const ASR::ImpliedDoLoop_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_ListConstant(const ASR::ListConstant_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_SetConstant(const ASR::SetConstant_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_TupleConstant(const ASR::TupleConstant_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_StringSection(const ASR::StringSection_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_DictConstant(const ASR::DictConstant_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_ArrayConstant(const ASR::ArrayConstant_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_ArraySection(const ASR::ArraySection_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_ArrayReshape(const ASR::ArrayReshape_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_ArrayConstructor(const ASR::ArrayConstructor_t& x) {
        traverse_args(x.m_args, x.n_args);
    }

    void visit_ArrayTranspose(const ASR::ArrayTranspose_t& x) {
        check_for_var_if_array(x.m_matrix);
    }

    void visit_ArrayPack(const ASR::ArrayPack_t& x) {
        check_for_var_if_array(x.m_array);
        check_for_var_if_array(x.m_mask);
        check_for_var_if_array(x.m_vector);
    }

    void visit_ArrayItem(const ASR::ArrayItem_t& x) {
        if( ASR::is_a<ASR::StructInstanceMember_t>(*x.m_v) ) {
            return ;
        }
        ASR::BaseWalkVisitor<VerifySimplifierASROutput>::visit_ArrayItem(x);
    }

    void visit_StructStaticMember(const ASR::StructStaticMember_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_EnumStaticMember(const ASR::EnumStaticMember_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_UnionInstanceMember(const ASR::UnionInstanceMember_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_OverloadedCompare(const ASR::OverloadedCompare_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_OverloadedBinOp(const ASR::OverloadedBinOp_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_OverloadedBoolOp(const ASR::OverloadedBoolOp_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_OverloadedUnaryMinus(const ASR::OverloadedUnaryMinus_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_OverloadedStringConcat(const ASR::OverloadedStringConcat_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_ComplexRe(const ASR::ComplexRe_t& x) {
        check_for_var_if_array(x.m_arg);
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_ComplexIm(const ASR::ComplexIm_t& x) {
        check_for_var_if_array(x.m_arg);
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_ListSection(const ASR::ListSection_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_ListRepeat(const ASR::ListRepeat_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_DictPop(const ASR::DictPop_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_SetPop(const ASR::SetPop_t& x) {
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_RealSqrt(const ASR::RealSqrt_t& x) {
        check_for_var_if_array(x.m_arg);
        check_if_linked_to_target(x.base, x.m_type);
    }

    void visit_ArrayBound(const ASR::ArrayBound_t& x) {
        check_for_var_if_array(x.m_v);
        check_for_var_if_array(x.m_dim);

    }

    void visit_Variable(const ASR::Variable_t& x) {
        ASR::expr_t* initial = x.m_value ? x.m_value : x.m_symbolic_value;
        if( (ASRUtils::is_array(x.m_type) ||
            ASRUtils::is_aggregate_type(x.m_type)) &&
            !(check_if_ASR_owner_is_module(x.m_parent_symtab->asr_owner)) &&
            !(ASRUtils::is_tu_scope(x.m_parent_symtab)
                && x.m_type->type == ASR::ttypeType::StructType
                && initial != nullptr && ASRUtils::is_value_constant(initial)) &&
            !(check_if_ASR_owner_is_enum(x.m_parent_symtab->asr_owner)) &&
            !(check_if_ASR_owner_is_struct(x.m_parent_symtab->asr_owner)) &&
            // A variable in a common block keeps its static initial value,
            // and a HostAssociated variable denotes a host variable.
            ASRUtils::has_own_storage(x) &&
            !((x.m_storage == ASR::storage_typeType::Save ||
                    x.m_storage == ASR::storage_typeType::Threadprivate) &&
                x.m_symbolic_value &&
                ASRUtils::is_value_constant(x.m_symbolic_value)
            ) &&
            x.m_storage != ASR::storage_typeType::Parameter ) {
            LCOMPILERS_ASSERT(x.m_symbolic_value == nullptr);
            LCOMPILERS_ASSERT(x.m_value == nullptr);
        }
    }

    void visit_Allocate(const ASR::Allocate_t& x) {
        for( size_t i = 0; i < x.n_args; i++ ) {
            for( size_t j = 0; j < x.m_args[i].n_dims; j++ ) {
                ASR::dimension_t& alloc_dim = x.m_args[i].m_dims[j];
                LCOMPILERS_ASSERT(alloc_dim.m_length);
                Vec<ASR::exprType> vec;
                vec.reserve(al, 2);
                vec.push_back(al, ASR::exprType::Var);
                vec.push_back(al, ASR::exprType::FunctionCall);
                vec.push_back(al, ASR::exprType::IntrinsicElementalFunction);
                CheckNodeTypesInExpr check(vec);
                check.visit_expr(*alloc_dim.m_length);
                if( alloc_dim.m_start != nullptr ) {
                    check.visit_expr(*alloc_dim.m_start);
                }
            }
        }
    }

};

class InitialiseExprWithTarget: public ASR::BaseWalkVisitor<InitialiseExprWithTarget> {
    private:

    ExprsWithTargetType& exprs_with_target;

    public:

    InitialiseExprWithTarget(ExprsWithTargetType& exprs_with_target_):
        exprs_with_target(exprs_with_target_) {}

    void visit_Assignment(const ASR::Assignment_t& x) {
        if ( ASR::is_a<ASR::StringSection_t>(*x.m_value) && !ASRUtils::is_array(ASRUtils::expr_type(x.m_value)) ) {
            return;
        }
        // Do not link an array RHS directly to a polymorphic array target:
        // computing directly into the target bypasses polymorphic
        // (re)allocation and dynamic-type setup in array_op and can write
        // concrete elements onto the polymorphic descriptor. Preserve the
        // link for allocatable array function results, which
        // subroutine_from_function handles via move-allocation.
        ASR::ttype_t* target_type = ASRUtils::expr_type(x.m_target);
        if ( ASRUtils::is_array(target_type) &&
             ASRUtils::is_class_type(ASRUtils::extract_type(target_type)) &&
             !(ASR::is_a<ASR::FunctionCall_t>(*x.m_value) &&
               ASRUtils::is_allocatable(ASRUtils::expr_type(x.m_value))) ) {
            return;
        }
        exprs_with_target[x.m_value] = std::make_pair(const_cast<ASR::expr_t*>(x.m_target), targetType::OriginalTarget);
    }

};

// Elementwise access to designators of rank one
namespace VectorDesignator {

// The number of elements of a vector that is computed in scalars
static const int64_t max_size_in_scalars = 4;

static bool is_subscript(ASR::expr_t* x) {
    return x != nullptr && !ASRUtils::is_array(ASRUtils::expr_type(x)) &&
        PassUtils::is_reevaluable_integer_expr(x, true, true) &&
        ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(x)) == 4;
}

// Whether `x` is a variable, or a component of a scalar
static bool is_whole_array(ASR::expr_t* x) {
    return ASR::is_a<ASR::Var_t>(*x) ||
        (ASR::is_a<ASR::StructInstanceMember_t>(*x) &&
         !ASRUtils::is_array(ASRUtils::expr_type(
             ASR::down_cast<ASR::StructInstanceMember_t>(x)->m_v)));
}

// The subscripts of the vector `x`, a whole array or a selection of one,
// whose only subscript that is not a scalar is `args[dim]`. A whole array
// has no subscripts.
struct Vector {
    ASR::expr_t* base = nullptr;
    ASR::array_index_t* args = nullptr;
    size_t n_args = 0;
    size_t dim = 0;
};

static bool get_vector(ASR::expr_t* x, Vector& v) {
    x = ASRUtils::get_past_array_physical_cast(x);
    ASR::ttype_t* type = ASRUtils::expr_type(x);
    if( ASRUtils::is_assumed_rank_array(type) || ASRUtils::is_simd_array(x) ||
            ASRUtils::extract_n_dims_from_ttype(type) != 1 ||
            contains_function_reference(x) ) {
        return false;
    }
    if( is_whole_array(x) ) {
        v.base = x;
        return true;
    }
    if( ASR::is_a<ASR::ArraySection_t>(*x) ) {
        v.base = ASR::down_cast<ASR::ArraySection_t>(x)->m_v;
    } else if( ASR::is_a<ASR::ArrayItem_t>(*x) ) {
        v.base = ASR::down_cast<ASR::ArrayItem_t>(x)->m_v;
    } else {
        return false;
    }
    v.base = ASRUtils::get_past_array_physical_cast(v.base);
    if( !is_whole_array(v.base) ) {
        return false;
    }
    ASRUtils::extract_indices(x, v.args, v.n_args);
    size_t n_vectors = 0;
    for( size_t i = 0; i < v.n_args; i++ ) {
        ASR::array_index_t& arg = v.args[i];
        if( arg.m_right == nullptr ) {
            return false;
        }
        if( ASRUtils::is_array(ASRUtils::expr_type(arg.m_right)) ) {
            if( arg.m_left || arg.m_step || !is_whole_array(
                    ASRUtils::get_past_array_physical_cast(arg.m_right)) ||
                !ASRUtils::is_integer(*ASRUtils::expr_type(arg.m_right)) ) {
                return false;
            }
        } else if( !is_subscript(arg.m_right) ) {
            return false;
        } else if( arg.m_left == nullptr && arg.m_step == nullptr ) {
            continue;
        } else if( !is_subscript(arg.m_left) || !is_subscript(arg.m_step) ) {
            return false;
        }
        v.dim = i;
        n_vectors++;
    }
    return n_vectors == 1;
}

// The number of elements of `v` if it is known at compile time, or -1
static int64_t get_constant_size(const Vector& v) {
    if( v.args == nullptr ) {
        return ASRUtils::get_fixed_size_of_array(ASRUtils::expr_type(v.base));
    }
    ASR::array_index_t& arg = v.args[v.dim];
    if( ASRUtils::is_array(ASRUtils::expr_type(arg.m_right)) ) {
        return ASRUtils::get_fixed_size_of_array(ASRUtils::expr_type(arg.m_right));
    }
    int64_t start = 0, end = 0, step = 0;
    if( !ASRUtils::extract_value(ASRUtils::expr_value(arg.m_left), start) ||
            !ASRUtils::extract_value(ASRUtils::expr_value(arg.m_right), end) ||
            !ASRUtils::extract_value(ASRUtils::expr_value(arg.m_step), step) ||
            step == 0 ) {
        return -1;
    }
    return std::max<int64_t>(0, (end - start + step) / step);
}

static ASR::expr_t* get_size(const Vector& v, ASRUtils::ASRBuilder& b,
        ASRUtils::ExprStmtDuplicator& duplicator, ASR::ttype_t* index_type) {
    if( v.args == nullptr ) {
        return b.ArraySize(v.base, b.i32(1), index_type);
    }
    ASR::array_index_t& arg = v.args[v.dim];
    if( ASRUtils::is_array(ASRUtils::expr_type(arg.m_right)) ) {
        return b.ArraySize(ASRUtils::get_past_array_physical_cast(arg.m_right),
            b.i32(1), index_type);
    }
    return b.Div(b.Add(b.Sub(duplicator.duplicate_expr(arg.m_right),
        duplicator.duplicate_expr(arg.m_left)), duplicator.duplicate_expr(arg.m_step)),
        duplicator.duplicate_expr(arg.m_step));
}

// The element of `v` that `offset` elements precede
static ASR::expr_t* get_element(const Vector& v, ASR::expr_t* offset,
        ASRUtils::ASRBuilder& b, ASRUtils::ExprStmtDuplicator& duplicator) {
    ASR::expr_t* base = duplicator.duplicate_expr(v.base);
    if( v.args == nullptr ) {
        return b.ArrayItem_01(base, {b.Add(b.ArrayLBound(v.base, 1), offset)});
    }
    std::vector<ASR::expr_t*> subscripts;
    for( size_t i = 0; i < v.n_args; i++ ) {
        ASR::array_index_t& arg = v.args[i];
        if( i != v.dim ) {
            subscripts.push_back(duplicator.duplicate_expr(arg.m_right));
        } else if( ASRUtils::is_array(ASRUtils::expr_type(arg.m_right)) ) {
            ASR::expr_t* vector = ASRUtils::get_past_array_physical_cast(arg.m_right);
            subscripts.push_back(b.ArrayItem_01(duplicator.duplicate_expr(vector),
                {b.Add(b.ArrayLBound(vector, 1), offset)}));
        } else {
            subscripts.push_back(b.Add(duplicator.duplicate_expr(arg.m_left),
                b.Mul(offset, duplicator.duplicate_expr(arg.m_step))));
        }
    }
    return b.ArrayItem_01(base, subscripts);
}

} // namespace VectorDesignator

/*
Replaces a section that is a vector subscript, such as `idx(:n)` in

    s = sum(a(idx(:n)))

by a pointer to it,

    p => idx(:n)
    s = sum(a(p))

so that a reduction to a scalar reads the selection in place, as it does for a
subscript that is a whole array, instead of copying the subscript and the
selection. The same is done in the target and in the value of an array
assignment that cannot define the subscript, such as

    c(:,:) = x(:,faces(i:j))

with `c` real or `faces` a named constant.
*/
class ReplaceVectorSubscriptSection:
    public ASR::BaseExprReplacer<ReplaceVectorSubscriptSection> {
private:
    Allocator& al;
    bool inside_reduction = false;

    // Whether the array assignment to `target` cannot define an element of
    // the section `subscript`
    static bool is_unaffected_by_assignment(ASR::expr_t* subscript, ASR::expr_t* target) {
        ASR::symbol_t* root = get_root_var(subscript);
        root = root ? ASRUtils::symbol_get_past_external(root) : nullptr;
        return (root != nullptr && ASR::is_a<ASR::Variable_t>(*root) &&
                ASR::down_cast<ASR::Variable_t>(root)->m_storage ==
                    ASR::storage_typeType::Parameter) ||
            are_pointer_element_types_disjoint(ASRUtils::expr_type(target),
                ASRUtils::expr_type(subscript)) ||
            is_in_other_storage(subscript, target);
    }

    static bool is_in_other_storage(ASR::expr_t* subscript, ASR::expr_t* target) {
        ASR::symbol_t* component = nullptr;
        ASR::symbol_t* root = get_unaliased_assignment_root(target, component, true);
        return root != nullptr && !may_read_target_storage(subscript, root, component);
    }

    void bind_subscripts(ASR::expr_t* base, ASR::array_index_t* indices, size_t n_indices) {
        if( (!inside_reduction && target == nullptr) ||
            !VectorDesignator::is_whole_array(base) ) {
            return;
        }
        for( size_t i = 0; i < n_indices; i++ ) {
            ASR::expr_t* subscript = indices[i].m_right;
            if( indices[i].m_left || indices[i].m_step || subscript == nullptr ) {
                continue;
            }
            subscript = ASRUtils::get_past_array_physical_cast(subscript);
            if( !is_integer_section(subscript) ||
                (!inside_reduction && !is_unaffected_by_assignment(subscript, target)) ) {
                continue;
            }
            const Location& loc = subscript->base.loc;
            ASR::ttype_t* type = ASRUtils::TYPE(ASR::make_Pointer_t(al, loc,
                ASRUtils::create_array_type_with_empty_dims(al, 1,
                    ASRUtils::expr_type(subscript))));
            ASR::expr_t* pointer = create_temporary_variable_for_array(al, loc, scope,
                "_array_section_pointer_", type, subscript);
            associations.push_back(ASRUtils::STMT(ASR::make_Associate_t(al, loc,
                pointer, subscript, ASR::pointer_bounds_formType::NoPointerBounds)));
            indices[i].m_right = pointer;
        }
    }

    static bool is_integer_section(ASR::expr_t* x) {
        if( !ASR::is_a<ASR::ArraySection_t>(*x) ) {
            return false;
        }
        ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(x);
        return ASRUtils::is_integer(*ASRUtils::expr_type(x)) &&
            ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(x)) == 1 &&
            !ASRUtils::is_array_indexed_with_array_indices(section) &&
            VectorDesignator::is_whole_array(section->m_v) &&
            !contains_function_reference(x);
    }

public:
    SymbolTable* scope = nullptr;
    // The target of the array assignment, or nullptr
    ASR::expr_t* target = nullptr;
    std::vector<ASR::stmt_t*> associations;

    ReplaceVectorSubscriptSection(Allocator& al_): al(al_) {}

    void replace_IntrinsicArrayFunction(ASR::IntrinsicArrayFunction_t* x) {
        if( x->m_value != nullptr ) {
            return;
        }
        bool prev = inside_reduction;
        inside_reduction = inside_reduction || !ASRUtils::is_array(x->m_type);
        BaseExprReplacer::replace_IntrinsicArrayFunction(x);
        inside_reduction = prev;
    }

    void replace_ArrayItem(ASR::ArrayItem_t* x) {
        bind_subscripts(x->m_v, x->m_args, x->n_args);
    }

    void replace_ArraySection(ASR::ArraySection_t* x) {
        bind_subscripts(x->m_v, x->m_args, x->n_args);
    }

    // The subscripts in these may depend on the index of the loop, or may not
    // be evaluated
    void replace_ImpliedDoLoop(ASR::ImpliedDoLoop_t* /*x*/) {}
    void replace_IfExp(ASR::IfExp_t* /*x*/) {}
};

class VectorSubscriptSectionBinder:
    public PassUtils::PassVisitor<VectorSubscriptSectionBinder> {
private:
    ReplaceVectorSubscriptSection replacer;
    bool inside_where = false;

public:
    VectorSubscriptSectionBinder(Allocator& al_): PassVisitor(al_, nullptr), replacer(al_) {}

    void visit_Where(const ASR::Where_t& x) {
        bool prev = inside_where;
        inside_where = true;
        PassVisitor::visit_Where(x);
        inside_where = prev;
    }

    void visit_Assignment(const ASR::Assignment_t& x) {
        if( inside_where || current_scope == nullptr || is_device_scope(current_scope) ) {
            return;
        }
        ASR::Assignment_t& xx = const_cast<ASR::Assignment_t&>(x);
        replacer.scope = get_scope_for_temporaries(current_scope);
        replacer.associations.clear();
        replacer.target = ASRUtils::is_array(ASRUtils::expr_type(x.m_target)) &&
            x.m_overloaded == nullptr ? x.m_target : nullptr;
        replacer.current_expr = &xx.m_value;
        replacer.replace_expr(xx.m_value);
        if( replacer.target != nullptr ) {
            replacer.current_expr = &xx.m_target;
            replacer.replace_expr(xx.m_target);
        }
        if( replacer.associations.empty() ) {
            return;
        }
        pass_result.reserve(al, replacer.associations.size() + 1);
        for( ASR::stmt_t* association : replacer.associations ) {
            pass_result.push_back(al, association);
        }
        pass_result.push_back(al, &xx.base);
    }
};

/*
Computes the product of a matrix and a vector whose result has at most four
elements, a number known at compile time, in scalars:

    c(:,d) = matmul(a, x(d,idx))

becomes

    s1 = 0; s2 = 0
    do k = 1, size(idx)
        t = x(d,idx(k))
        s1 = s1 + a(1,k)*t; s2 = s2 + a(2,k)*t
    end do
    c(1,d) = s1; c(2,d) = s2

instead of copying the vector and the result into temporaries that may have to
be allocated. The target is assigned after the operands are read, so they may
overlap.
*/
class SmallMatMulLowering: public PassUtils::PassVisitor<SmallMatMulLowering> {
private:
    bool inside_where = false;

public:
    SmallMatMulLowering(Allocator& al_): PassVisitor(al_, nullptr) {}

    void visit_Where(const ASR::Where_t& x) {
        bool prev = inside_where;
        inside_where = true;
        PassVisitor::visit_Where(x);
        inside_where = prev;
    }

    void visit_Assignment(const ASR::Assignment_t& x) {
        using namespace VectorDesignator;
        ASR::expr_t* value = ASRUtils::get_past_array_physical_cast(x.m_value);
        ASR::ttype_t* type = ASRUtils::expr_type(x.m_target);
        if( inside_where || x.m_overloaded != nullptr || x.m_move_allocation ||
                current_scope == nullptr || !ASRUtils::is_array(type) ||
                ASRUtils::is_allocatable(type) ||
                !ASR::is_a<ASR::Real_t>(*ASRUtils::extract_type(type)) ||
                !ASR::is_a<ASR::IntrinsicArrayFunction_t>(*value) ||
                is_device_scope(current_scope) ) {
            return;
        }
        ASR::IntrinsicArrayFunction_t* matmul =
            ASR::down_cast<ASR::IntrinsicArrayFunction_t>(value);
        if( matmul->m_arr_intrinsic_id !=
                static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::MatMul) ||
                matmul->m_value != nullptr || matmul->n_args != 2 ) {
            return;
        }
        ASR::expr_t* matrix = ASRUtils::get_past_array_physical_cast(matmul->m_args[0]);
        ASR::ttype_t* matrix_type = ASRUtils::expr_type(matrix);
        Vector target, vector;
        if( !is_whole_array(matrix) || ASRUtils::is_assumed_rank_array(matrix_type) ||
                ASRUtils::extract_n_dims_from_ttype(matrix_type) != 2 ||
                contains_function_reference(matrix) ||
                !get_vector(x.m_target, target) ||
                !get_vector(matmul->m_args[1], vector) ) {
            return;
        }
        int64_t size = get_constant_size(target);
        ASR::ttype_t* element = ASRUtils::extract_type(type);
        int kind = ASRUtils::extract_kind_from_ttype_t(element);
        for( ASR::expr_t* operand : {matrix, vector.base} ) {
            ASR::ttype_t* t = ASRUtils::extract_type(ASRUtils::expr_type(operand));
            if( !ASR::is_a<ASR::Real_t>(*t) ||
                    ASRUtils::extract_kind_from_ttype_t(t) != kind ) {
                return;
            }
        }
        if( size < 1 || size > max_size_in_scalars ) {
            return;
        }

        const Location& loc = x.base.base.loc;
        ASRUtils::ASRBuilder b(al, loc);
        ASRUtils::ExprStmtDuplicator duplicator(al);
        ASR::ttype_t* index_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        SymbolTable* scope = get_scope_for_temporaries(current_scope);
        auto create_variable = [&](const std::string& prefix, ASR::ttype_t* t) {
            std::string name = scope->get_unique_name(prefix);
            return PassUtils::create_auxiliary_variable(loc, name, al, scope,
                ASRUtils::duplicate_type(al, t));
        };
        ASR::expr_t* k = create_variable("__libasr_matmul_index_", index_type);
        ASR::expr_t* factor = create_variable("__libasr_matmul_factor_", element);
        pass_result.reserve(al, 2 * size + 1);
        std::vector<ASR::stmt_t*> body = {b.Assignment(factor,
            get_element(vector, b.Sub(k, b.i32(1)), b, duplicator))};
        std::vector<ASR::expr_t*> sums;
        for( int64_t i = 0; i < size; i++ ) {
            ASR::expr_t* sum = create_variable("__libasr_matmul_sum_", element);
            sums.push_back(sum);
            pass_result.push_back(al, b.Assignment(sum, b.f_t(0.0, element)));
            ASR::expr_t* item = b.ArrayItem_01(duplicator.duplicate_expr(matrix),
                {b.Add(b.ArrayLBound(matrix, 1), b.i32(i)),
                 b.Add(b.ArrayLBound(matrix, 2), b.Sub(k, b.i32(1)))});
            body.push_back(b.Assignment(sum, b.Add(sum, b.Mul(item, factor))));
        }
        pass_result.push_back(al, b.DoLoop(k, b.i32(1),
            get_size(vector, b, duplicator, index_type), body));
        for( int64_t i = 0; i < size; i++ ) {
            pass_result.push_back(al, b.Assignment(
                get_element(target, b.i32(i), b, duplicator), sums[i]));
        }
    }
};

/*
Accumulates a SUM over the last dimension of a section into the target of the
assignment, instead of copying a section with a vector subscript and the
result of SUM into temporaries:

    c(:) = sum(x(:,idx), dim=2) / n

becomes

    c(:) = 0
    do k = 1, size(idx)
        c(:) = c(:) + x(:,idx(k))
    end do
    c(:) = c(:) / n

It requires that nothing else in the value reads the target. A target of rank
one that has at most four elements is computed element by element instead,

    do i = 1, size(c)
        s = 0
        do k = 1, size(idx)
            s = s + x(i,idx(k))
        end do
        c(i) = s / n
    end do

as each addition above waits for the previous one to be stored. The rest of
the value may then read the target itself, but no other part of its storage.
The elements are added in the same order as SUM adds them.
*/
class SumIntoTargetLowering: public PassUtils::PassVisitor<SumIntoTargetLowering> {
private:
    const DummiesSharingActualType& dummies_sharing_actual;
    bool inside_where = false;

    // The parts of the last subscript of the operand of SUM
    struct LastDimension {
        ASR::expr_t* vector = nullptr;
        ASR::expr_t* start = nullptr;
        ASR::expr_t* end = nullptr;
        ASR::expr_t* step = nullptr;
    };

    static bool is_subscript(ASR::expr_t* x) {
        return x != nullptr && PassUtils::is_reevaluable_integer_expr(x, true, true) &&
            ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(x)) == 4;
    }

    static bool get_last_dimension(ASR::expr_t* array, LastDimension& last) {
        if( !ASR::is_a<ASR::ArraySection_t>(*array) ) {
            return false;
        }
        ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(array);
        ASR::expr_t* base = ASRUtils::get_past_array_physical_cast(section->m_v);
        if( !(ASR::is_a<ASR::Var_t>(*base) ||
              (ASR::is_a<ASR::StructInstanceMember_t>(*base) &&
               !ASRUtils::is_array(ASRUtils::expr_type(
                   ASR::down_cast<ASR::StructInstanceMember_t>(base)->m_v)))) ) {
            return false;
        }
        for( size_t i = 0; i + 1 < section->n_args; i++ ) {
            ASR::array_index_t& index = section->m_args[i];
            if( !is_subscript(index.m_right) ||
                (index.m_left && !is_subscript(index.m_left)) ||
                (index.m_step && !is_subscript(index.m_step)) ) {
                return false;
            }
        }
        ASR::array_index_t& index = section->m_args[section->n_args - 1];
        if( index.m_right == nullptr ) {
            return false;
        }
        if( ASRUtils::is_array(ASRUtils::expr_type(index.m_right)) ) {
            last.vector = ASRUtils::get_past_array_physical_cast(index.m_right);
            return !index.m_left && !index.m_step &&
                ASRUtils::is_integer(*ASRUtils::expr_type(last.vector)) &&
                (ASR::is_a<ASR::Var_t>(*last.vector) ||
                 (ASR::is_a<ASR::StructInstanceMember_t>(*last.vector) &&
                  !ASRUtils::is_array(ASRUtils::expr_type(
                      ASR::down_cast<ASR::StructInstanceMember_t>(last.vector)->m_v))));
        }
        last.start = index.m_left;
        last.end = index.m_right;
        last.step = index.m_step;
        return is_subscript(last.start) && is_subscript(last.end) && is_subscript(last.step);
    }

    // Whether `x` is SUM of an array over its last dimension
    static ASR::IntrinsicArrayFunction_t* as_sum_over_last_dimension(ASR::expr_t* x,
            LastDimension& last) {
        x = ASRUtils::get_past_array_physical_cast(x);
        if( !ASR::is_a<ASR::IntrinsicArrayFunction_t>(*x) ) {
            return nullptr;
        }
        ASR::IntrinsicArrayFunction_t* sum = ASR::down_cast<ASR::IntrinsicArrayFunction_t>(x);
        int64_t dim = 0;
        if( sum->m_arr_intrinsic_id !=
                static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Sum) ||
            sum->m_value != nullptr || !ASRUtils::is_array(sum->m_type) ||
            sum->n_args != 2 || !sum->m_args[0] || !sum->m_args[1] ||
            ASRUtils::is_array(ASRUtils::expr_type(sum->m_args[1])) ||
            !ASRUtils::is_integer(*ASRUtils::expr_type(sum->m_args[1])) ||
            !ASRUtils::extract_value(ASRUtils::expr_value(sum->m_args[1]), dim) ) {
            return nullptr;
        }
        ASR::expr_t* array = ASRUtils::get_past_array_physical_cast(sum->m_args[0]);
        return dim == ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(array)) &&
            get_last_dimension(array, last) ? sum : nullptr;
    }

    // Finds the only SUM over a last dimension among the operands of the
    // elementwise operations of `x`. No other operand may read the storage of
    // the target, except as the designator of the target: then `reads_target`
    // is set.
    bool find_sum(ASR::expr_t*& x, ASR::expr_t* target, ASR::symbol_t* root,
            ASR::symbol_t* component, ASR::expr_t**& sum, LastDimension& last,
            bool& reads_target) {
        if( LastDimension d; as_sum_over_last_dimension(x, d) ) {
            if( sum != nullptr ) {
                return false;
            }
            sum = &x;
            last = d;
            return true;
        }
        ASR::expr_t* d = ASRUtils::get_past_array_physical_cast(x);
        switch( ASRUtils::is_array(ASRUtils::expr_type(d)) ? d->type : ASR::exprType::Var ) {
            case ASR::exprType::RealBinOp: {
                ASR::RealBinOp_t* op = ASR::down_cast<ASR::RealBinOp_t>(d);
                return find_sum(op->m_left, target, root, component, sum, last,
                        reads_target) &&
                    find_sum(op->m_right, target, root, component, sum, last,
                        reads_target);
            }
            case ASR::exprType::RealUnaryMinus: {
                return find_sum(ASR::down_cast<ASR::RealUnaryMinus_t>(d)->m_arg,
                    target, root, component, sum, last, reads_target);
            }
            default: {
                if( contains_function_reference(d) ) {
                    return false;
                }
                if( may_read_target_storage(d, root, component, &dummies_sharing_actual) ) {
                    reads_target = true;
                    return is_same_designator_as_target(d, target);
                }
                return true;
            }
        }
    }

    // The element of the elementwise operation `x` that `offset` elements
    // precede, with `sum_value` for that of its operand `sum`, or nullptr if
    // an operand cannot be indexed
    ASR::expr_t* get_element_of_operation(ASR::expr_t* x, ASR::expr_t* sum,
            ASR::expr_t* sum_value, ASR::expr_t* offset, ASR::ttype_t* element,
            ASRUtils::ASRBuilder& b, ASRUtils::ExprStmtDuplicator& duplicator) {
        if( x == sum ) {
            return sum_value;
        }
        ASR::expr_t* d = ASRUtils::get_past_array_broadcast(
            ASRUtils::get_past_array_physical_cast(x));
        if( !ASRUtils::is_array(ASRUtils::expr_type(d)) ) {
            return duplicator.duplicate_expr(d);
        }
        if( ASR::is_a<ASR::RealBinOp_t>(*d) ) {
            ASR::RealBinOp_t* op = ASR::down_cast<ASR::RealBinOp_t>(d);
            ASR::expr_t* left = get_element_of_operation(op->m_left, sum, sum_value,
                offset, element, b, duplicator);
            ASR::expr_t* right = get_element_of_operation(op->m_right, sum, sum_value,
                offset, element, b, duplicator);
            return left && right ? ASRUtils::EXPR(ASR::make_RealBinOp_t(al, d->base.loc,
                left, op->m_op, right, ASRUtils::duplicate_type(al, element), nullptr))
                : nullptr;
        }
        if( ASR::is_a<ASR::RealUnaryMinus_t>(*d) ) {
            ASR::expr_t* arg = get_element_of_operation(
                ASR::down_cast<ASR::RealUnaryMinus_t>(d)->m_arg, sum, sum_value,
                offset, element, b, duplicator);
            return arg ? ASRUtils::EXPR(ASR::make_RealUnaryMinus_t(al, d->base.loc,
                arg, ASRUtils::duplicate_type(al, element), nullptr)) : nullptr;
        }
        VectorDesignator::Vector vector;
        return VectorDesignator::get_vector(d, vector)
            ? VectorDesignator::get_element(vector, offset, b, duplicator) : nullptr;
    }

public:
    SumIntoTargetLowering(Allocator& al_,
            const DummiesSharingActualType& dummies_sharing_actual_):
        PassVisitor(al_, nullptr), dummies_sharing_actual(dummies_sharing_actual_) {}

    void visit_Where(const ASR::Where_t& x) {
        bool prev = inside_where;
        inside_where = true;
        PassVisitor::visit_Where(x);
        inside_where = prev;
    }

    void visit_Assignment(const ASR::Assignment_t& x) {
        ASR::ttype_t* type = ASRUtils::expr_type(x.m_target);
        if( inside_where || x.m_overloaded != nullptr || x.m_move_allocation ||
                current_scope == nullptr || !ASRUtils::is_array(type) ||
                ASRUtils::is_allocatable(type) || ASRUtils::is_simd_array(x.m_target) ||
                ASRUtils::is_assumed_rank_array(type) ||
                !ASR::is_a<ASR::Real_t>(*ASRUtils::extract_type(type)) ) {
            return;
        }
        if( is_device_scope(current_scope) ) {
            return;
        }
        ASR::symbol_t* component = nullptr;
        ASR::symbol_t* root = get_unaliased_assignment_root(x.m_target, component, true);
        if( root == nullptr ) {
            return;
        }
        ASR::expr_t** sum_ref = nullptr;
        LastDimension last;
        ASR::expr_t*& value = const_cast<ASR::Assignment_t&>(x).m_value;
        bool reads_target = false;
        if( !find_sum(value, x.m_target, root, component, sum_ref, last, reads_target) ||
                sum_ref == nullptr ) {
            return;
        }
        ASR::IntrinsicArrayFunction_t* sum = ASR::down_cast<ASR::IntrinsicArrayFunction_t>(
            ASRUtils::get_past_array_physical_cast(*sum_ref));
        ASR::expr_t* array = ASRUtils::get_past_array_physical_cast(sum->m_args[0]);
        ASR::ttype_t* element = ASRUtils::extract_type(type);
        int rank = ASRUtils::extract_n_dims_from_ttype(type);
        if( rank != ASRUtils::extract_n_dims_from_ttype(sum->m_type) ||
                !ASRUtils::types_equal(element, ASRUtils::extract_type(sum->m_type),
                    x.m_target, *sum_ref) ||
                !ASRUtils::types_equal(element,
                    ASRUtils::extract_type(ASRUtils::expr_type(array)), x.m_target, array) ||
                contains_function_reference(array) ||
                may_read_target_storage(array, root, component,
                    &dummies_sharing_actual) ) {
            return;
        }
        VectorDesignator::Vector target;
        bool in_scalars = rank == 1 && VectorDesignator::get_vector(x.m_target, target);
        int64_t size = in_scalars ? VectorDesignator::get_constant_size(target) : -1;
        if( size > VectorDesignator::max_size_in_scalars ) {
            in_scalars = false;
        }
        if( reads_target && !in_scalars ) {
            return;
        }

        const Location& loc = x.base.base.loc;
        ASRUtils::ASRBuilder b(al, loc);
        ASRUtils::ExprStmtDuplicator duplicator(al);
        ASR::ttype_t* index_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        SymbolTable* index_scope = get_scope_for_temporaries(current_scope);
        std::string k_name = index_scope->get_unique_name("__libasr_sum_index_");
        ASR::expr_t* k = PassUtils::create_auxiliary_variable(loc, k_name, al,
            index_scope, index_type);
        ASR::expr_t *count = nullptr, *index = nullptr;
        if( last.vector ) {
            count = b.ArraySize(last.vector, b.i32(1), index_type);
            index = b.ArrayItem_01(duplicator.duplicate_expr(last.vector),
                {b.Add(b.Sub(k, b.i32(1)), b.ArrayLBound(last.vector, 1))});
        } else {
            count = b.Div(b.Add(b.Sub(duplicator.duplicate_expr(last.end),
                duplicator.duplicate_expr(last.start)), duplicator.duplicate_expr(last.step)),
                duplicator.duplicate_expr(last.step));
            index = b.Add(duplicator.duplicate_expr(last.start), b.Mul(
                b.Sub(k, b.i32(1)), duplicator.duplicate_expr(last.step)));
        }

        // The section of the operand at the last subscript `index`
        ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(
            duplicator.duplicate_expr(array));
        ASR::array_index_t& last_index = section->m_args[section->n_args - 1];
        last_index.m_left = nullptr;
        last_index.m_right = index;
        last_index.m_step = nullptr;
        Vec<ASR::dimension_t> dims;
        dims.reserve(al, rank);
        for( int i = 0; i < rank; i++ ) {
            ASR::dimension_t dim;
            dim.loc = loc;
            dim.m_start = nullptr;
            dim.m_length = nullptr;
            dims.push_back(al, dim);
        }
        section->m_type = ASRUtils::make_Array_t_util(al, loc,
            ASRUtils::duplicate_type(al, element), dims.p, dims.size(),
            ASR::abiType::Source, false, ASR::array_physical_typeType::DescriptorArray, true);

        std::vector<ASR::stmt_t*> element_stmts;
        if( in_scalars ) {
            auto create_variable = [&](const std::string& prefix, ASR::ttype_t* t) {
                std::string name = index_scope->get_unique_name(prefix);
                return PassUtils::create_auxiliary_variable(loc, name, al, index_scope,
                    ASRUtils::duplicate_type(al, t));
            };
            // The dimension of the operand that the target runs over
            VectorDesignator::Vector operand;
            operand.base = section->m_v;
            operand.args = section->m_args;
            operand.n_args = section->n_args;
            for( size_t i = 0; i + 1 < section->n_args; i++ ) {
                if( section->m_args[i].m_left || section->m_args[i].m_step ) {
                    in_scalars = section->m_args[i].m_left && section->m_args[i].m_step;
                    operand.dim = i;
                }
            }
            ASR::expr_t* i = create_variable("__libasr_sum_element_", index_type);
            ASR::expr_t* acc = create_variable("__libasr_sum_acc_", element);
            ASR::expr_t* offset = b.Sub(i, b.i32(1));
            ASR::expr_t* element_value = in_scalars ? get_element_of_operation(value,
                *sum_ref, acc, offset, element, b, duplicator) : nullptr;
            if( element_value ) {
                ASR::expr_t* item = VectorDesignator::get_element(operand, offset, b,
                    duplicator);
                element_stmts.push_back(b.DoLoop(i, b.i32(1),
                    VectorDesignator::get_size(target, b, duplicator, index_type), {
                    b.Assignment(acc, b.f_t(0.0, element)),
                    b.DoLoop(k, b.i32(1), count, {b.Assignment(acc, b.Add(acc, item))}),
                    b.Assignment(VectorDesignator::get_element(target, offset, b,
                        duplicator), element_value)}));
            } else if( reads_target ) {
                return;
            }
        }
        pass_result.reserve(al, 3);
        if( !element_stmts.empty() && size >= 0 ) {
            pass_result.push_back(al, element_stmts[0]);
            return;
        }

        auto assign = [&](ASR::expr_t* v) {
            return ASRUtils::STMT(ASRUtils::make_Assignment_t_util(al, loc,
                duplicator.duplicate_expr(x.m_target), v, nullptr, false, false));
        };
        std::vector<ASR::stmt_t*> array_stmts;
        if( reads_target ) {
            array_stmts.push_back(duplicator.duplicate_stmt(
                const_cast<ASR::stmt_t*>(&x.base)));
        } else {
            array_stmts.push_back(assign(b.f_t(0.0, element)));
            ASR::ttype_t* value_type = ASRUtils::duplicate_type(al, sum->m_type);
            ASR::stmt_t* update = assign(ASRUtils::EXPR(ASR::make_RealBinOp_t(al, loc,
                duplicator.duplicate_expr(x.m_target), ASR::binopType::Add,
                &section->base, value_type, nullptr)));
            array_stmts.push_back(b.DoLoop(k, b.i32(1), count, {update}));
            if( sum_ref != &value ) {
                *sum_ref = duplicator.duplicate_expr(x.m_target);
                array_stmts.push_back(assign(value));
            }
        }
        if( !element_stmts.empty() ) {
            pass_result.push_back(al, b.If(b.LtE(
                VectorDesignator::get_size(target, b, duplicator, index_type),
                b.i32(VectorDesignator::max_size_in_scalars)), element_stmts, array_stmts));
            return;
        }
        for( ASR::stmt_t* stmt : array_stmts ) {
            pass_result.push_back(al, stmt);
        }
    }
};

class DisjointSectionAssignGuard: public PassUtils::PassVisitor<DisjointSectionAssignGuard> {
public:
    ExprsWithTargetType& exprs_with_target;
    DummiesSharingActualType& dummies_sharing_actual;
    std::set<ASR::stmt_t*>& disjoint_in_place_assignments;
    bool allow_pointer_disjoint_guard = true;
    bool inside_where = false;
    int64_t ptr_guard_counter = 0;

    DisjointSectionAssignGuard(Allocator &al_, ExprsWithTargetType& exprs_with_target_,
            DummiesSharingActualType& dummies_sharing_actual_,
            std::set<ASR::stmt_t*>& disjoint_in_place_assignments_,
            bool allow_pointer_disjoint_guard_)
        : PassVisitor(al_, nullptr),
          exprs_with_target(exprs_with_target_),
          dummies_sharing_actual(dummies_sharing_actual_),
          disjoint_in_place_assignments(disjoint_in_place_assignments_),
          allow_pointer_disjoint_guard(allow_pointer_disjoint_guard_) {}

    static ASR::ArraySection_t* as_unit_step_1d_var_section(ASR::expr_t* e) {
        if (e == nullptr) return nullptr;
        e = ASRUtils::get_past_array_physical_cast(e);
        if (!ASR::is_a<ASR::ArraySection_t>(*e)) return nullptr;
        auto* sec = ASR::down_cast<ASR::ArraySection_t>(e);
        if (sec->n_args != 1) return nullptr;
        if (!ASR::is_a<ASR::Var_t>(*sec->m_v)) return nullptr;
        const auto& idx = sec->m_args[0];
        if (idx.m_left == nullptr || idx.m_right == nullptr || idx.m_step == nullptr) {
            return nullptr;
        }
        int64_t step_val = 0;
        if (!ASRUtils::extract_value(idx.m_step, step_val) || step_val != 1) {
            return nullptr;
        }
        for (ASR::expr_t* subscript : {idx.m_left, idx.m_right, idx.m_step}) {
            if (!PassUtils::is_reevaluable_integer_expr(subscript, true) ||
                    ASRUtils::extract_kind_from_ttype_t(
                        ASRUtils::expr_type(subscript)) > 4) {
                return nullptr;
            }
        }
        return sec;
    }

    bool collect_disjoint_rhs_sections(ASR::expr_t* e, ASR::expr_t* target,
            ASR::expr_t* lhs_array_var,
            ASR::symbol_t* base_sym,
            std::vector<ASR::ArraySection_t*>& other_secs) {
        if (e == nullptr) return true;
        ASR::expr_t* d = ASRUtils::get_past_array_physical_cast(e);
        if (ASRUtils::is_value_constant(d)) return true;
        if (!ASRUtils::is_array(ASRUtils::expr_type(d))) {
            return !contains_function_reference(d) &&
                   !may_read_target_storage(d, base_sym, nullptr);
        }
        if (is_same_designator_as_target(d, target)) {
            return true;
        }
        if (ASR::ArraySection_t* sec = as_unit_step_1d_var_section(d)) {
            if (ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(sec->m_v)->m_v) == base_sym) {
                other_secs.push_back(sec);
                return true;
            }
        }
        auto operand = [&](ASR::expr_t* sub) {
            return collect_disjoint_rhs_sections(sub, target, lhs_array_var,
                base_sym, other_secs);
        };
        return ASRUtils::ElementwiseReduction::is_elementwise_operation_of(
                d, operand, true, false) ||
            (!contains_function_reference(d) &&
             !may_read_target_storage(d, base_sym, nullptr) &&
             !is_common_symbol_present_in_lhs_and_rhs(al, lhs_array_var, d,
                 dummies_sharing_actual));
    }

    void visit_Where(const ASR::Where_t& x) {
        bool saved = inside_where;
        inside_where = true;
        PassUtils::PassVisitor<DisjointSectionAssignGuard>::visit_Where(x);
        inside_where = saved;
    }

    static uint64_t element_byte_size(ASR::ttype_t* elem) {
        uint64_t k = ASRUtils::extract_kind_from_ttype_t(elem);
        if (ASR::is_a<ASR::Real_t>(*elem) && k == 10) {
            return 16;
        }
        if (ASR::is_a<ASR::Complex_t>(*elem)) {
            return (k == 10 ? 16 : k) * 2;
        }
        return k;
    }

    bool collect_disjoint_ptr_operands(ASR::expr_t* e, ASR::expr_t* target,
            std::vector<ASR::expr_t*>& candidates) {
        if (e == nullptr) return true;
        ASR::expr_t* d = ASRUtils::get_past_array_physical_cast(e);
        if (ASR::is_a<ASR::ArrayBroadcast_t>(*d) &&
            !ASRUtils::is_array(ASRUtils::expr_type(
                ASR::down_cast<ASR::ArrayBroadcast_t>(d)->m_array))) {
            d = ASR::down_cast<ASR::ArrayBroadcast_t>(d)->m_array;
        }
        if (!ASRUtils::is_array(ASRUtils::expr_type(d))) {
            return is_scalar_free_of_pointer_target(d);
        }
        if (is_same_designator_as_target(d, target)) {
            return true;
        }
        if (is_unaliased_designator(d)) {
            return true;
        }
        if (ASR::is_a<ASR::Var_t>(*d) || ASR::is_a<ASR::StructInstanceMember_t>(*d)) {
            ASR::Variable_t* d_root = get_reevaluable_pointer_root(d);
            if (d_root == nullptr) return false;
            if (are_pointer_targets_disjoint_by_type(target, d,
                    dummies_sharing_actual)) {
                return true;
            }
            ASR::ttype_t* d_elem = ASRUtils::type_get_past_array(
                ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(d)));
            if (d_elem == nullptr ||
                    !ASRUtils::ElementwiseReduction::has_elementwise_element_type(d)) {
                return false;
            }
            if (ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(d)) !=
                ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(target))) {
                return false;
            }
            for (ASR::expr_t* prev : candidates) {
                if (is_same_designator_as_target(d, prev)) return true;
            }
            candidates.push_back(d);
            return candidates.size() <= 3;
        }
        auto operand = [&](ASR::expr_t* sub) {
            return collect_disjoint_ptr_operands(sub, target, candidates);
        };
        return ASRUtils::ElementwiseReduction::is_elementwise_operation_of(
            d, operand, true, false);
    }

    void emit_array_addr_bbox(const Location& loc, ASRUtils::ASRBuilder& b,
            ASRUtils::ExprStmtDuplicator& dup, ASR::expr_t* arr, int n_dims,
            ASR::ttype_t* elem_t, ASR::ttype_t* u64_t, ASR::ttype_t* i64_t,
            ASR::ttype_t* bool_t, Vec<ASR::stmt_t*>& stmts,
            ASR::expr_t*& lo_var, ASR::expr_t*& hi_var, ASR::expr_t*& empty_var) {
        std::vector<ASR::expr_t*> lbs(n_dims), ubs(n_dims);
        empty_var = PassUtils::create_var(ptr_guard_counter++, "_disj_empty",
            loc, bool_t, al, current_scope);
        ASR::expr_t* empty_expr = nullptr;
        for (int k = 0; k < n_dims; k++) {
            lbs[k] = PassUtils::create_var(ptr_guard_counter++, "_disj_lb",
                loc, i64_t, al, current_scope);
            ubs[k] = PassUtils::create_var(ptr_guard_counter++, "_disj_ub",
                loc, i64_t, al, current_scope);
            ASR::expr_t* lb = PassUtils::get_bound(dup.duplicate_expr(arr), k + 1, "lbound", al);
            ASR::expr_t* ub = PassUtils::get_bound(dup.duplicate_expr(arr), k + 1, "ubound", al);
            if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(lb)) != 8) {
                lb = b.i2i_t(lb, i64_t);
            }
            if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(ub)) != 8) {
                ub = b.i2i_t(ub, i64_t);
            }
            stmts.push_back(al, b.Assignment(lbs[k], lb));
            stmts.push_back(al, b.Assignment(ubs[k], ub));
            ASR::expr_t* is_emp = b.Lt(ubs[k], lbs[k]);
            empty_expr = (empty_expr == nullptr) ? is_emp : b.Or(empty_expr, is_emp);
        }
        stmts.push_back(al, b.Assignment(empty_var, empty_expr));

        auto addr_at = [&](int hi_dim) -> ASR::expr_t* {
            Vec<ASR::array_index_t> args;
            args.reserve(al, n_dims);
            for (int k = 0; k < n_dims; k++) {
                ASR::array_index_t idx;
                idx.loc = loc;
                idx.m_left = nullptr;
                idx.m_right = (k == hi_dim) ? ubs[k] : lbs[k];
                idx.m_step = nullptr;
                args.push_back(al, idx);
            }
            ASR::expr_t* item = ASRUtils::EXPR(ASR::make_ArrayItem_t(
                al, loc, dup.duplicate_expr(arr), args.p, args.size(),
                elem_t, ASR::arraystorageType::ColMajor, nullptr, true));
            ASR::expr_t* ptr = ASRUtils::EXPR(ASR::make_GetPointer_t(
                al, loc, item, ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, elem_t)), nullptr));
            ASR::expr_t* cptr = ASRUtils::EXPR(ASR::make_PointerToCPtr_t(
                al, loc, ptr, ASRUtils::TYPE(ASR::make_CPtr_t(al, loc, ASR::cptr_kindType::CPointer)), nullptr));
            return ASRUtils::EXPR(ASR::make_Cast_t(
                al, loc, cptr, ASR::cast_kindType::CPtrToUnsignedInteger,
                u64_t, nullptr, nullptr));
        };

        ASR::expr_t* zero_u64 = ASRUtils::EXPR(ASR::make_UnsignedIntegerConstant_t(
            al, loc, 0, u64_t));
        ASR::expr_t* p0_var = PassUtils::create_var(ptr_guard_counter++, "_disj_p0",
            loc, u64_t, al, current_scope);
        lo_var = PassUtils::create_var(ptr_guard_counter++, "_disj_lo",
            loc, u64_t, al, current_scope);
        hi_var = PassUtils::create_var(ptr_guard_counter++, "_disj_hi",
            loc, u64_t, al, current_scope);
        stmts.push_back(al, b.Assignment(lo_var, zero_u64));
        stmts.push_back(al, b.Assignment(hi_var, zero_u64));

        Vec<ASR::stmt_t*> nonempty_body;
        nonempty_body.reserve(al, 3 + 2 * n_dims);
        nonempty_body.push_back(al, b.Assignment(p0_var, addr_at(-1)));
        nonempty_body.push_back(al, b.Assignment(lo_var, p0_var));
        nonempty_body.push_back(al, b.Assignment(hi_var, p0_var));

        for (int k = 0; k < n_dims; k++) {
            ASR::expr_t* pk_var = PassUtils::create_var(ptr_guard_counter++, "_disj_pk",
                loc, u64_t, al, current_scope);
            nonempty_body.push_back(al, b.Assignment(pk_var, addr_at(k)));
            // If pk < p0 (negative stride), lo -= (p0 - pk); else hi += (pk - p0).
            ASR::expr_t* neg_cond = ASRUtils::EXPR(ASR::make_UnsignedIntegerCompare_t(
                al, loc, pk_var, ASR::cmpopType::Lt, p0_var, bool_t, nullptr));
            ASR::expr_t* neg_diff = ASRUtils::EXPR(ASR::make_UnsignedIntegerBinOp_t(
                al, loc, p0_var, ASR::binopType::Sub, pk_var, u64_t, nullptr));
            ASR::expr_t* new_lo = ASRUtils::EXPR(ASR::make_UnsignedIntegerBinOp_t(
                al, loc, lo_var, ASR::binopType::Sub, neg_diff, u64_t, nullptr));
            ASR::expr_t* pos_diff = ASRUtils::EXPR(ASR::make_UnsignedIntegerBinOp_t(
                al, loc, pk_var, ASR::binopType::Sub, p0_var, u64_t, nullptr));
            ASR::expr_t* new_hi = ASRUtils::EXPR(ASR::make_UnsignedIntegerBinOp_t(
                al, loc, hi_var, ASR::binopType::Add, pos_diff, u64_t, nullptr));
            Vec<ASR::stmt_t*> neg_body; neg_body.reserve(al, 1);
            neg_body.push_back(al, b.Assignment(lo_var, new_lo));
            Vec<ASR::stmt_t*> pos_body; pos_body.reserve(al, 1);
            pos_body.push_back(al, b.Assignment(hi_var, new_hi));
            nonempty_body.push_back(al, ASRUtils::STMT(ASR::make_If_t(
                al, loc, nullptr, neg_cond,
                neg_body.p, neg_body.size(), pos_body.p, pos_body.size())));
        }

        stmts.push_back(al, ASRUtils::STMT(ASR::make_If_t(
            al, loc, nullptr, b.Not(empty_var),
            nonempty_body.p, nonempty_body.size(), nullptr, 0)));
    }

    void visit_Assignment(const ASR::Assignment_t& x) {
        if (inside_where || x.m_overloaded != nullptr || x.m_move_allocation) return;
        ASR::ArraySection_t* lhs_sec = as_unit_step_1d_var_section(x.m_target);
        if (lhs_sec == nullptr) {
            // Runtime bounding-box disjointness guard for pointer / pointer-component
            // whole-array elementwise assignments.
            if (!allow_pointer_disjoint_guard || current_scope == nullptr) return;
            ASR::expr_t* target_d = ASRUtils::get_past_array_physical_cast(x.m_target);
            if (!ASR::is_a<ASR::Var_t>(*target_d) &&
                    !ASR::is_a<ASR::StructInstanceMember_t>(*target_d)) {
                return;
            }
            ASR::ttype_t* target_t = ASRUtils::expr_type(target_d);
            if (!ASRUtils::is_array(target_t) || ASRUtils::is_allocatable(target_t) ||
                    ASRUtils::is_simd_array(x.m_target) ||
                    ASRUtils::is_simd_array(x.m_value) ||
                    ASRUtils::is_assumed_rank_array(target_t) ||
                    !ASRUtils::ElementwiseReduction::has_elementwise_element_type(target_d)) {
                return;
            }
            ASR::Variable_t* pointer_root = get_reevaluable_pointer_root(target_d);
            if (pointer_root == nullptr ||
                    may_read_target_through_other_name(pointer_root, target_d, x.m_value)) {
                return;
            }
            int n_dims = ASRUtils::extract_n_dims_from_ttype(target_t);
            if (n_dims < 1 || n_dims > 4) return;
            ASR::expr_t* lhs_array_var = ASRUtils::extract_array_variable(x.m_target);
            if (lhs_array_var == nullptr) return;
            std::set<ASR::expr_t*> already_in_place;
            if (reads_target_only_in_place(al, x.m_target, lhs_array_var, x.m_value,
                    already_in_place, dummies_sharing_actual)) {
                return;
            }
            ASR::ttype_t* target_elem = ASRUtils::type_get_past_array(
                ASRUtils::type_get_past_allocatable_pointer(target_t));
            if (target_elem == nullptr) return;
            std::vector<ASR::expr_t*> candidates;
            if (!collect_disjoint_ptr_operands(x.m_value, target_d, candidates) ||
                    candidates.empty()) {
                return;
            }
            uint64_t lhs_elem_bytes = element_byte_size(target_elem);
            const Location& loc = x.base.base.loc;
            ASRUtils::ExprStmtDuplicator dup(al);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t* u64_t = ASRUtils::TYPE(ASR::make_UnsignedInteger_t(al, loc, 8));
            ASR::ttype_t* i64_t = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            ASR::ttype_t* bool_t = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4));
            ASR::expr_t* lhs_elem_bytes_c = ASRUtils::EXPR(ASR::make_UnsignedIntegerConstant_t(
                al, loc, lhs_elem_bytes, u64_t));

            pass_result.reserve(al, 32);
            ASR::expr_t *lo_lhs = nullptr, *hi_lhs = nullptr, *emp_lhs = nullptr;
            emit_array_addr_bbox(loc, b, dup, target_d, n_dims, target_elem,
                u64_t, i64_t, bool_t, pass_result, lo_lhs, hi_lhs, emp_lhs);

            ASR::expr_t* cond = nullptr;
            for (ASR::expr_t* cand : candidates) {
                ASR::ttype_t* cand_elem = ASRUtils::type_get_past_array(
                    ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(cand)));
                uint64_t cand_elem_bytes = element_byte_size(cand_elem);
                ASR::expr_t* cand_elem_bytes_c = ASRUtils::EXPR(
                    ASR::make_UnsignedIntegerConstant_t(al, loc, cand_elem_bytes, u64_t));
                ASR::expr_t *lo_q = nullptr, *hi_q = nullptr, *emp_q = nullptr;
                emit_array_addr_bbox(loc, b, dup, cand, n_dims, cand_elem,
                    u64_t, i64_t, bool_t, pass_result, lo_q, hi_q, emp_q);
                // Overflow-free disjointness:
                // empty(lhs) .or. empty(q) .or.
                // (lo_q > hi_lhs .and. lo_q - hi_lhs >= lhs_elem_bytes) .or.
                // (lo_lhs > hi_q .and. lo_lhs - hi_q >= cand_elem_bytes)
                ASR::expr_t* q_after = b.And(
                    ASRUtils::EXPR(ASR::make_UnsignedIntegerCompare_t(
                        al, loc, lo_q, ASR::cmpopType::Gt, hi_lhs, bool_t, nullptr)),
                    ASRUtils::EXPR(ASR::make_UnsignedIntegerCompare_t(
                        al, loc,
                        ASRUtils::EXPR(ASR::make_UnsignedIntegerBinOp_t(
                            al, loc, lo_q, ASR::binopType::Sub, hi_lhs, u64_t, nullptr)),
                        ASR::cmpopType::GtE, lhs_elem_bytes_c, bool_t, nullptr)));
                ASR::expr_t* lhs_after = b.And(
                    ASRUtils::EXPR(ASR::make_UnsignedIntegerCompare_t(
                        al, loc, lo_lhs, ASR::cmpopType::Gt, hi_q, bool_t, nullptr)),
                    ASRUtils::EXPR(ASR::make_UnsignedIntegerCompare_t(
                        al, loc,
                        ASRUtils::EXPR(ASR::make_UnsignedIntegerBinOp_t(
                            al, loc, lo_lhs, ASR::binopType::Sub, hi_q, u64_t, nullptr)),
                        ASR::cmpopType::GtE, cand_elem_bytes_c, bool_t, nullptr)));
                ASR::expr_t* dis = b.Or(b.Or(emp_lhs, emp_q), b.Or(q_after, lhs_after));
                cond = (cond == nullptr) ? dis : b.And(cond, dis);
            }

            ASR::stmt_t* in_place_stmt = dup.duplicate_stmt(
                const_cast<ASR::stmt_t*>(&x.base));
            ASR::Assignment_t* in_place_assign = ASR::down_cast<ASR::Assignment_t>(in_place_stmt);
            disjoint_in_place_assignments.insert(in_place_stmt);
            exprs_with_target[in_place_assign->m_value] = std::make_pair(
                in_place_assign->m_target, targetType::OriginalTarget);

            Vec<ASR::stmt_t*> if_body; if_body.reserve(al, 1);
            if_body.push_back(al, in_place_stmt);
            Vec<ASR::stmt_t*> else_body; else_body.reserve(al, 1);
            else_body.push_back(al, const_cast<ASR::stmt_t*>(&x.base));
            pass_result.push_back(al, ASRUtils::STMT(ASR::make_If_t(
                al, loc, nullptr, cond,
                if_body.p, if_body.size(),
                else_body.p, else_body.size())));
            remove_original_stmt = true;
            return;
        }
        if (ASRUtils::is_allocatable(x.m_target) ||
                ASRUtils::is_simd_array(x.m_target) ||
                ASRUtils::is_simd_array(x.m_value) ||
                !ASRUtils::ElementwiseReduction::has_elementwise_element_type(x.m_target)) {
            return;
        }
        ASR::expr_t* v = ASRUtils::get_past_array_physical_cast(x.m_value);
        if (!ASRUtils::is_array(ASRUtils::expr_type(v)) ||
                is_same_designator_as_target(v, x.m_target) ||
                ASR::is_a<ASR::ArrayBroadcast_t>(*v)) {
            return;
        }
        ASR::symbol_t* component = nullptr;
        ASR::symbol_t* base_sym = get_unaliased_assignment_root(x.m_target, component);
        if (base_sym == nullptr || component != nullptr ||
                !ASR::is_a<ASR::Variable_t>(*base_sym)) {
            return;
        }
        ASR::Variable_t* root = ASR::down_cast<ASR::Variable_t>(base_sym);
        if (root->m_storage == ASR::storage_typeType::Parameter ||
                root->m_is_volatile) {
            return;
        }
        ASR::expr_t* lhs_array_var = ASRUtils::extract_array_variable(x.m_target);
        if (lhs_array_var == nullptr) return;
        std::vector<ASR::ArraySection_t*> other_secs;
        if (!collect_disjoint_rhs_sections(x.m_value, x.m_target, lhs_array_var,
                base_sym, other_secs) || other_secs.empty()) {
            return;
        }
        const Location& loc = x.base.base.loc;
        ASRUtils::ExprStmtDuplicator dup(al);
        ASRUtils::ASRBuilder b(al, loc);
        ASR::ttype_t* i64_t = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
        auto to_i64 = [&](ASR::expr_t* e) -> ASR::expr_t* {
            if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(e)) == 8) return e;
            return b.i2i_t(e, i64_t);
        };
        ASR::expr_t* cond = nullptr;
        for (ASR::ArraySection_t* rhs_sec : other_secs) {
            int64_t l1_v = 0, u1_v = 0, l2_v = 0, u2_v = 0;
            if (ASRUtils::extract_value(lhs_sec->m_args[0].m_left, l1_v) &&
                    ASRUtils::extract_value(lhs_sec->m_args[0].m_right, u1_v) &&
                    ASRUtils::extract_value(rhs_sec->m_args[0].m_left, l2_v) &&
                    ASRUtils::extract_value(rhs_sec->m_args[0].m_right, u2_v)) {
                if (!(u1_v < l2_v || u2_v < l1_v)) {
                    // Statically overlapping: always needs a temporary.
                    return;
                }
                // Statically disjoint: no runtime check needed for this section.
                continue;
            }
            ASR::expr_t* l1 = to_i64(dup.duplicate_expr(lhs_sec->m_args[0].m_left));
            ASR::expr_t* u1 = to_i64(dup.duplicate_expr(lhs_sec->m_args[0].m_right));
            ASR::expr_t* l2 = to_i64(dup.duplicate_expr(rhs_sec->m_args[0].m_left));
            ASR::expr_t* u2 = to_i64(dup.duplicate_expr(rhs_sec->m_args[0].m_right));
            ASR::expr_t* dis = b.Or(b.Lt(u1, l2), b.Lt(u2, l1));
            cond = (cond == nullptr) ? dis : b.And(cond, dis);
        }
        if (cond == nullptr) {
            // Every RHS section is statically disjoint from the LHS section.
            disjoint_in_place_assignments.insert(const_cast<ASR::stmt_t*>(&x.base));
            return;
        }
        ASR::stmt_t* in_place_stmt = dup.duplicate_stmt(
            const_cast<ASR::stmt_t*>(&x.base));
        ASR::Assignment_t* in_place_assign = ASR::down_cast<ASR::Assignment_t>(in_place_stmt);
        disjoint_in_place_assignments.insert(in_place_stmt);
        exprs_with_target[in_place_assign->m_value] = std::make_pair(
            in_place_assign->m_target, targetType::OriginalTarget);

        Vec<ASR::stmt_t*> if_body; if_body.reserve(al, 1);
        if_body.push_back(al, in_place_stmt);
        Vec<ASR::stmt_t*> else_body; else_body.reserve(al, 1);
        else_body.push_back(al, const_cast<ASR::stmt_t*>(&x.base));
        pass_result.reserve(al, 1);
        pass_result.push_back(al, ASRUtils::STMT(ASR::make_If_t(
            al, loc, nullptr, cond,
            if_body.p, if_body.size(),
            else_body.p, else_body.size())));
        remove_original_stmt = true;
    }
};

// Lower the common 1D-stored block transpose idiom:
//   dst_1d = reshape(transpose(reshape(src_1d, [r, c])), [n])
// directly into a zero-allocation nested DoLoop when dst and src cannot alias.
class FusedReshapeTransposeLowering
    : public PassUtils::PassVisitor<FusedReshapeTransposeLowering> {
private:
    bool inside_where = false;

    static bool is_unit_step(ASR::expr_t* step) {
        if (step == nullptr) return true;
        int64_t sv = 0;
        return ASRUtils::extract_value(step, sv) && sv == 1;
    }

    static bool is_simple_scalar_elem(ASR::ttype_t* t) {
        ASR::ttype_t* et = ASRUtils::extract_type(t);
        return et && (ASR::is_a<ASR::Integer_t>(*et) ||
                      ASR::is_a<ASR::Real_t>(*et) ||
                      ASR::is_a<ASR::Complex_t>(*et) ||
                      ASR::is_a<ASR::Logical_t>(*et));
    }

    struct Array1DView {
        ASR::expr_t* base_var = nullptr;
        ASR::Variable_t* sym = nullptr;
        ASR::expr_t* left = nullptr; // nullptr means lbound(base_var, 1)
    };

    static bool extract_1d_view(ASR::expr_t* e, bool allow_allocatable_whole,
            Array1DView& out) {
        e = ASRUtils::get_past_array_physical_cast(e);
        ASR::ttype_t* et = ASRUtils::expr_type(e);
        if (!ASRUtils::is_array(et) ||
                ASRUtils::extract_n_dims_from_ttype(et) != 1 ||
                !is_simple_scalar_elem(et)) {
            return false;
        }
        if (ASR::is_a<ASR::Var_t>(*e)) {
            if (!allow_allocatable_whole && ASRUtils::is_allocatable(et)) {
                return false;
            }
            ASR::symbol_t* s = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(e)->m_v);
            if (!ASR::is_a<ASR::Variable_t>(*s)) return false;
            out.base_var = e;
            out.sym = ASR::down_cast<ASR::Variable_t>(s);
            out.left = nullptr;
            return true;
        }
        if (ASR::is_a<ASR::ArraySection_t>(*e)) {
            auto* sec = ASR::down_cast<ASR::ArraySection_t>(e);
            if (sec->n_args != 1) return false;
            const auto& idx = sec->m_args[0];
            if (!is_unit_step(idx.m_step)) return false;
            ASR::expr_t* base = ASRUtils::get_past_array_physical_cast(sec->m_v);
            if (!ASR::is_a<ASR::Var_t>(*base)) return false;
            ASR::ttype_t* bt = ASRUtils::expr_type(base);
            if (!ASRUtils::is_array(bt) ||
                    ASRUtils::extract_n_dims_from_ttype(bt) != 1) {
                return false;
            }
            ASR::symbol_t* s = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(base)->m_v);
            if (!ASR::is_a<ASR::Variable_t>(*s)) return false;
            out.base_var = base;
            out.sym = ASR::down_cast<ASR::Variable_t>(s);
            out.left = idx.m_left;
            return true;
        }
        return false;
    }

    static bool cannot_alias(const ASR::Variable_t* dst,
            const ASR::Variable_t* src) {
        if (dst == nullptr || src == nullptr || dst == src) return false;
        if (dst->m_is_volatile || src->m_is_volatile) return false;
        if (dst->m_common_block != nullptr || src->m_common_block != nullptr) {
            return false;
        }
        // F2018 15.5.2.13: an INTENT(OUT) dummy cannot alias an INTENT(IN)
        // dummy (even if both have TARGET).
        if (dst->m_intent == ASR::intentType::Out &&
                src->m_intent == ASR::intentType::In &&
                !ASRUtils::is_pointer(dst->m_type) &&
                !ASRUtils::is_pointer(src->m_type)) {
            return true;
        }
        bool dst_can_alias = dst->m_target_attr || ASRUtils::is_pointer(dst->m_type);
        bool src_can_alias = src->m_target_attr || ASRUtils::is_pointer(src->m_type);
        return !dst_can_alias && !src_can_alias;
    }

    bool extract_2_int_shape(ASR::expr_t* shape_expr, const Location& loc,
            ASR::expr_t*& r_out, ASR::expr_t*& c_out) {
        shape_expr = ASRUtils::get_past_array_physical_cast(shape_expr);
        ASR::ttype_t* st = ASRUtils::expr_type(shape_expr);
        if (!ASRUtils::is_array(st) ||
                ASRUtils::extract_n_dims_from_ttype(st) != 1 ||
                !ASR::is_a<ASR::Integer_t>(*ASRUtils::extract_type(st))) {
            return false;
        }
        if (ASR::is_a<ASR::ArrayConstructor_t>(*shape_expr)) {
            auto* ac = ASR::down_cast<ASR::ArrayConstructor_t>(shape_expr);
            if (ac->n_args != 2) return false;
            if (ASRUtils::is_array(ASRUtils::expr_type(ac->m_args[0])) ||
                    ASRUtils::is_array(ASRUtils::expr_type(ac->m_args[1]))) {
                return false;
            }
            if (!ASR::is_a<ASR::Integer_t>(*ASRUtils::expr_type(ac->m_args[0])) ||
                    !ASR::is_a<ASR::Integer_t>(*ASRUtils::expr_type(ac->m_args[1]))) {
                return false;
            }
            r_out = ac->m_args[0];
            c_out = ac->m_args[1];
            return true;
        }
        if (ASR::is_a<ASR::ArrayConstant_t>(*shape_expr)) {
            auto* ac = ASR::down_cast<ASR::ArrayConstant_t>(shape_expr);
            int kind = ASRUtils::extract_kind_from_ttype_t(st);
            if ((kind != 4 && kind != 8) ||
                    ASRUtils::get_fixed_size_of_array(st) != 2 ||
                    ac->m_data == nullptr) {
                return false;
            }
            const char* raw = static_cast<const char*>(ac->m_data);
            int64_t rv = 0, cv = 0;
            if (kind == 4) {
                int32_t v0 = 0, v1 = 0;
                std::memcpy(&v0, raw, 4);
                std::memcpy(&v1, raw + 4, 4);
                rv = v0; cv = v1;
            } else {
                std::memcpy(&rv, raw, 8);
                std::memcpy(&cv, raw + 8, 8);
            }
            ASR::ttype_t* i64_t = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            r_out = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, rv, i64_t));
            c_out = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, cv, i64_t));
            return true;
        }
        return false;
    }

public:
    FusedReshapeTransposeLowering(Allocator& al_)
        : PassVisitor(al_, nullptr) {}

    void visit_Where(const ASR::Where_t& x) {
        bool prev = inside_where;
        inside_where = true;
        PassVisitor::visit_Where(x);
        inside_where = prev;
    }

    void visit_Assignment(const ASR::Assignment_t& x) {
        if (inside_where || x.m_overloaded != nullptr || x.m_move_allocation ||
                current_scope == nullptr) {
            return;
        }
        ASR::expr_t* rhs = ASRUtils::get_past_array_physical_cast(x.m_value);
        if (!ASR::is_a<ASR::ArrayReshape_t>(*rhs)) return;
        auto* outer_r = ASR::down_cast<ASR::ArrayReshape_t>(rhs);
        if (outer_r->m_pad != nullptr || outer_r->m_order != nullptr ||
                outer_r->m_value != nullptr) {
            return;
        }
        ASR::expr_t* mid = ASRUtils::get_past_array_physical_cast(outer_r->m_array);
        if (!ASR::is_a<ASR::IntrinsicArrayFunction_t>(*mid)) return;
        auto* tr = ASR::down_cast<ASR::IntrinsicArrayFunction_t>(mid);
        if (tr->m_arr_intrinsic_id !=
                static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Transpose) ||
                tr->n_args != 1 || tr->m_value != nullptr) {
            return;
        }
        ASR::expr_t* inner = ASRUtils::get_past_array_physical_cast(tr->m_args[0]);
        if (!ASR::is_a<ASR::ArrayReshape_t>(*inner)) return;
        auto* inner_r = ASR::down_cast<ASR::ArrayReshape_t>(inner);
        if (inner_r->m_pad != nullptr || inner_r->m_order != nullptr ||
                inner_r->m_value != nullptr) {
            return;
        }

        Array1DView dst_view, src_view;
        if (!extract_1d_view(x.m_target, false, dst_view) ||
                !extract_1d_view(inner_r->m_array, true, src_view)) {
            return;
        }
        if (!cannot_alias(dst_view.sym, src_view.sym)) return;

        ASR::ttype_t* dst_elem_t = ASRUtils::extract_type(
            ASRUtils::expr_type(dst_view.base_var));
        ASR::ttype_t* src_elem_t = ASRUtils::extract_type(
            ASRUtils::expr_type(src_view.base_var));
        if (!ASRUtils::check_equal_type(dst_elem_t, src_elem_t, nullptr, nullptr, false)) return;

        const Location& loc = x.base.base.loc;
        ASR::expr_t* r_expr = nullptr;
        ASR::expr_t* c_expr = nullptr;
        if (!extract_2_int_shape(inner_r->m_shape, loc, r_expr, c_expr)) return;

        ASRUtils::ASRBuilder b(al, loc);
        ASRUtils::ExprStmtDuplicator dup(al);
        ASR::ttype_t* i64_t = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
        auto to_i64 = [&](ASR::expr_t* e) -> ASR::expr_t* {
            if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(e)) == 8) {
                return e;
            }
            return b.i2i_t(e, i64_t);
        };
        auto make_local_i64 = [&](const std::string& hint) -> ASR::expr_t* {
            std::string name = current_scope->get_unique_name(hint);
            ASR::symbol_t* sym = ASR::down_cast<ASR::symbol_t>(
                ASRUtils::make_Variable_t_util(al, loc, current_scope,
                    s2c(al, name), nullptr, 0, ASR::intentType::Local,
                    nullptr, nullptr, ASR::storage_typeType::Default, i64_t,
                    nullptr, ASR::abiType::Source, ASR::accessType::Public,
                    ASR::presenceType::Required, false));
            current_scope->add_symbol(name, sym);
            return ASRUtils::EXPR(ASR::make_Var_t(al, loc, sym));
        };

        ASR::expr_t* r_var = make_local_i64("__tr_r");
        ASR::expr_t* c_var = make_local_i64("__tr_c");
        ASR::expr_t* d0_var = make_local_i64("__tr_d0");
        ASR::expr_t* s0_var = make_local_i64("__tr_s0");
        ASR::expr_t* i_var = make_local_i64("__tr_i");
        ASR::expr_t* j_var = make_local_i64("__tr_j");

        ASR::expr_t* d0_val = dst_view.left
            ? to_i64(dup.duplicate_expr(dst_view.left))
            : to_i64(b.ArrayLBound(dup.duplicate_expr(dst_view.base_var), 1));
        ASR::expr_t* s0_val = src_view.left
            ? to_i64(dup.duplicate_expr(src_view.left))
            : to_i64(b.ArrayLBound(dup.duplicate_expr(src_view.base_var), 1));

        pass_result.reserve(al, 5);
        pass_result.push_back(al, b.Assignment(r_var, to_i64(dup.duplicate_expr(r_expr))));
        pass_result.push_back(al, b.Assignment(c_var, to_i64(dup.duplicate_expr(c_expr))));
        pass_result.push_back(al, b.Assignment(d0_var, d0_val));
        pass_result.push_back(al, b.Assignment(s0_var, s0_val));

        // dst(d0 + i*c + j) = src(s0 + j*r + i)  for i = 0..r-1, j = 0..c-1
        ASR::expr_t* dst_idx = b.Add(b.Add(d0_var, b.Mul(i_var, c_var)), j_var);
        ASR::expr_t* src_idx = b.Add(b.Add(s0_var, b.Mul(j_var, r_var)), i_var);

        Vec<ASR::array_index_t> dst_idxs; dst_idxs.reserve(al, 1);
        ASR::array_index_t di; di.loc = loc; di.m_left = nullptr;
        di.m_right = dst_idx; di.m_step = nullptr;
        dst_idxs.push_back(al, di);
        ASR::expr_t* dst_item = ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(
            al, loc, dup.duplicate_expr(dst_view.base_var),
            dst_idxs.p, 1, dst_elem_t, ASR::arraystorageType::ColMajor, nullptr));

        Vec<ASR::array_index_t> src_idxs; src_idxs.reserve(al, 1);
        ASR::array_index_t si; si.loc = loc; si.m_left = nullptr;
        si.m_right = src_idx; si.m_step = nullptr;
        src_idxs.push_back(al, si);
        ASR::expr_t* src_item = ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(
            al, loc, dup.duplicate_expr(src_view.base_var),
            src_idxs.p, 1, src_elem_t, ASR::arraystorageType::ColMajor, nullptr));

        Vec<ASR::stmt_t*> inner_body; inner_body.reserve(al, 1);
        inner_body.push_back(al, b.Assignment(dst_item, src_item));

        ASR::expr_t* zero = b.i64(0);
        ASR::expr_t* one = b.i64(1);
        ASR::do_loop_head_t inner_head;
        inner_head.loc = loc;
        inner_head.m_v = j_var;
        inner_head.m_start = zero;
        inner_head.m_end = b.Sub(c_var, one);
        inner_head.m_increment = one;
        ASR::stmt_t* inner_loop = ASRUtils::STMT(ASR::make_DoLoop_t(
            al, loc, nullptr, inner_head, inner_body.p, inner_body.size(),
            nullptr, 0));

        Vec<ASR::stmt_t*> outer_body; outer_body.reserve(al, 1);
        outer_body.push_back(al, inner_loop);

        ASR::do_loop_head_t outer_head;
        outer_head.loc = loc;
        outer_head.m_v = i_var;
        outer_head.m_start = zero;
        outer_head.m_end = b.Sub(r_var, one);
        outer_head.m_increment = one;
        ASR::stmt_t* outer_loop = ASRUtils::STMT(ASR::make_DoLoop_t(
            al, loc, nullptr, outer_head, outer_body.p, outer_body.size(),
            nullptr, 0));

        pass_result.push_back(al, outer_loop);
        remove_original_stmt = true;
    }
};

// Fuse 2D x 2D numeric matmul(a, transpose(b)), matmul(transpose(a), b),
// and matmul(transpose(a), transpose(b)) into fused MatMul overloads
// (4 = A*B^T, 5 = A^T*B, 6 = A^T*B^T) before ArgSimplifier hoists Transpose
// into a temporary array.
class FusedMatMulTransposeRewriter
    : public ASR::BaseWalkVisitor<FusedMatMulTransposeRewriter> {
public:
    static ASR::expr_t* unwrap_transpose(ASR::expr_t* e) {
        ASR::expr_t* inner = ASRUtils::get_past_array_physical_cast(e);
        if (inner && ASR::is_a<ASR::IntrinsicArrayFunction_t>(*inner)) {
            ASR::IntrinsicArrayFunction_t* iaf =
                ASR::down_cast<ASR::IntrinsicArrayFunction_t>(inner);
            if (iaf->m_arr_intrinsic_id ==
                    static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Transpose) &&
                    iaf->n_args == 1 && iaf->m_value == nullptr &&
                    ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(iaf->m_args[0])) == 2) {
                return iaf->m_args[0];
            }
        }
        return nullptr;
    }

    void visit_IntrinsicArrayFunction(const ASR::IntrinsicArrayFunction_t& x) {
        ASR::IntrinsicArrayFunction_t& xx = const_cast<ASR::IntrinsicArrayFunction_t&>(x);
        if (xx.m_arr_intrinsic_id == static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::MatMul) &&
                xx.m_overload_id == 3 && xx.n_args == 2 && xx.m_value == nullptr &&
                !ASRUtils::is_logical(*xx.m_type)) {
            ASR::expr_t* a_unwrapped = unwrap_transpose(xx.m_args[0]);
            ASR::expr_t* b_unwrapped = unwrap_transpose(xx.m_args[1]);
            if (a_unwrapped || b_unwrapped) {
                if (a_unwrapped) xx.m_args[0] = a_unwrapped;
                if (b_unwrapped) xx.m_args[1] = b_unwrapped;
                xx.m_overload_id = (a_unwrapped && b_unwrapped) ? 6 : (a_unwrapped ? 5 : 4);
            }
        }
        ASR::BaseWalkVisitor<FusedMatMulTransposeRewriter>::visit_IntrinsicArrayFunction(x);
    }
};

void pass_array_struct_temporary(Allocator &al, ASR::TranslationUnit_t &unit,
                     const PassOptions &pass_options) {
    // TODO: Add a visitor in asdl_cpp.py which will replace
    // current_expr with its own `m_value` (if `m_value` is not nullptr)
    // Call the visitor here.
    ASRUtils::RemoveArrayProcessingNodeVisitor remove_array_processing_node_visitor(al);
    remove_array_processing_node_visitor.visit_TranslationUnit(unit);
    if (!pass_options.bounds_checking) {
        FusedReshapeTransposeLowering fused_reshape_transpose(al);
        fused_reshape_transpose.visit_TranslationUnit(unit);
    }
    FusedMatMulTransposeRewriter fused_matmul_transpose;
    fused_matmul_transpose.visit_TranslationUnit(unit);
    ElementalValueDummyCopy elemental_value_dummy_copy(al);
    elemental_value_dummy_copy.visit_unit(unit);
    ExprsWithTargetType exprs_with_target;
    DummiesSharingActualType dummies_sharing_actual;
    DummiesSharingActualCollector dummies_collector(dummies_sharing_actual);
    dummies_collector.visit_TranslationUnit(unit);
    EquivalenceCollector equivalence_collector(dummies_sharing_actual);
    equivalence_collector.visit_TranslationUnit(unit);
    if (!pass_options.bounds_checking) {
        VectorSubscriptSectionBinder subscript_sections(al);
        subscript_sections.visit_TranslationUnit(unit);
        SumIntoTargetLowering sum_into_target(al, dummies_sharing_actual);
        sum_into_target.visit_TranslationUnit(unit);
        SmallMatMulLowering small_matmul(al);
        small_matmul.visit_TranslationUnit(unit);
    }
    WhereArrayCallOrderer where_array_call_orderer(al, exprs_with_target,
        dummies_sharing_actual);
    FunctionArgumentCopyBack function_argument_copy_back(al, exprs_with_target,
        where_array_call_orderer.saved_allocatable_assignments);
    function_argument_copy_back.visit_TranslationUnit(unit);
    where_array_call_orderer.visit_TranslationUnit(unit);
    ConditionalCopyLowering conditional_copies(al);
    conditional_copies.visit_TranslationUnit(unit);
    InitialiseExprWithTarget init_expr_with_target(exprs_with_target);
    init_expr_with_target.visit_TranslationUnit(unit);
    TransformVariableInitialiser a(al, exprs_with_target);
    a.visit_TranslationUnit(unit);
    FunctionCallPreparation call_preparation;
    std::set<ASR::expr_t*> sections_read_in_place;
    std::set<ASR::stmt_t*> disjoint_in_place_assignments;
    DisjointSectionAssignGuard disjoint_guard(al, exprs_with_target,
        dummies_sharing_actual, disjoint_in_place_assignments,
        !pass_options.gpu_offload_metal && !pass_options.gpu_offload_cuda);
    disjoint_guard.visit_TranslationUnit(unit);
    ArgSimplifier b(al, exprs_with_target, pass_options.realloc_lhs_arrays,
        call_preparation, sections_read_in_place, pass_options.bounds_checking,
        dummies_sharing_actual, pass_options.stack_arrays,
        pass_options.fast && !pass_options.openmp && !pass_options.coarray &&
        !pass_options.gpu_offload_metal && !pass_options.gpu_offload_cuda);
    b.disjoint_in_place_assignments = &disjoint_in_place_assignments;
    b.where_assignments_in_place = &where_array_call_orderer.assignments_in_place;
    b.visit_TranslationUnit(unit);
    ReplaceExprWithTemporaryVisitor c(al, exprs_with_target,
        pass_options.realloc_lhs_arrays, call_preparation, sections_read_in_place,
        dummies_sharing_actual, pass_options.stack_arrays);
    c.assignments_reading_target_in_place = &b.assignments_reading_target_in_place;
    c.where_assignments_in_place = &where_array_call_orderer.assignments_in_place;
    c.where_saved_allocatable_assignments =
        &where_array_call_orderer.saved_allocatable_assignments;
    c.visit_TranslationUnit(unit);
    PassUtils::UpdateDependenciesVisitor d(al);
    d.visit_TranslationUnit(unit);
    #if defined(WITH_LFORTRAN_ASSERT)
    VerifySimplifierASROutput e(al, exprs_with_target, sections_read_in_place);
    e.visit_TranslationUnit(unit);
    #endif
}


} // namespace LCompilers
