#include <libasr/asr.h>
#include <libasr/asr_builder.h>
#include <libasr/asr_utils.h>
#include <libasr/utils.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/gpu_decline.h>
#include <libasr/pass/gpu_device_struct_storage.h>
#include <libasr/codegen/gpu_utils.h>
#include <libasr/containers.h>
#include <map>
#include <set>

#include <libasr/pass/intrinsic_function_registry.h>

namespace LCompilers {

// The dimensions of an allocation of device code, with every inquiry about
// the shape of a local array of an explicit shape replaced by that shape.
// A device routine knows the shape of such an array when it is entered, so
// an allocation sized from it -- the temporary a shared pass sizes from
// another temporary it created -- has a shape known on entry too.
class ExplicitShapeInquiryResolver:
    public ASR::BaseExprReplacer<ExplicitShapeInquiryResolver> {
    private:

        Allocator& al;

        static ASR::Array_t* explicit_local_shape(ASR::expr_t* e) {
            e = ASRUtils::get_past_array_physical_cast(e);
            if( !ASR::is_a<ASR::Var_t>(*e) ) {
                return nullptr;
            }
            ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(e)->m_v;
            if( !ASR::is_a<ASR::Variable_t>(*sym) ) {
                return nullptr;
            }
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
            if( var->m_intent != ASR::intentType::Local ||
                !ASR::is_a<ASR::Array_t>(*var->m_type) ) {
                return nullptr;
            }
            ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(var->m_type);
            for( size_t i = 0; i < arr->n_dims; i++ ) {
                if( arr->m_dims[i].m_length == nullptr ) {
                    return nullptr;
                }
            }
            return arr;
        }

        ASR::expr_t* copy(ASR::expr_t* e, ASR::ttype_t* type) {
            ASRUtils::ExprStmtDuplicator duplicator(al);
            duplicator.allow_procedure_calls = true;
            duplicator.success = true;
            ASR::expr_t* c = duplicator.duplicate_expr(e);
            if( !duplicator.success ) {
                return nullptr;
            }
            ASRUtils::ASRBuilder b(al, e->base.loc);
            return b.i2i_t(c, type);
        }

        ASR::expr_t* lower_bound(ASR::Array_t* arr, size_t d,
            ASR::ttype_t* type) {
            if( arr->m_dims[d].m_start ) {
                return copy(arr->m_dims[d].m_start, type);
            }
            return ASRUtils::make_IntegerConstant_util(al,
                arr->m_dims[d].loc, 1, type, ASR::integerbozType::Decimal);
        }

        bool dimension(ASR::expr_t* dim, size_t rank, size_t& d) {
            int64_t value = 0;
            if( dim == nullptr || !ASRUtils::extract_value(
                    ASRUtils::expr_value(dim), value) ||
                value < 1 || (size_t) value > rank ) {
                return false;
            }
            d = (size_t) value - 1;
            return true;
        }

    public:

        bool resolved = true;

        ExplicitShapeInquiryResolver(Allocator& al_): al(al_) {}

        void replace_ArraySize(ASR::ArraySize_t* x) {
            ASR::Array_t* arr = explicit_local_shape(x->m_v);
            if( arr == nullptr ) {
                ASR::BaseExprReplacer<
                    ExplicitShapeInquiryResolver>::replace_ArraySize(x);
                return;
            }
            ASRUtils::ASRBuilder b(al, x->base.base.loc);
            ASR::expr_t* size = nullptr;
            size_t first = 0, last = arr->n_dims;
            if( x->m_dim ) {
                if( !dimension(x->m_dim, arr->n_dims, first) ) {
                    resolved = false;
                    return;
                }
                last = first + 1;
            }
            for( size_t d = first; d < last; d++ ) {
                ASR::expr_t* length = copy(arr->m_dims[d].m_length,
                    x->m_type);
                if( length == nullptr ) {
                    resolved = false;
                    return;
                }
                size = size ? b.Mul(size, length) : length;
            }
            *current_expr = size;
        }

        void replace_ArrayBound(ASR::ArrayBound_t* x) {
            ASR::Array_t* arr = explicit_local_shape(x->m_v);
            size_t d = 0;
            if( arr == nullptr || !dimension(x->m_dim, arr->n_dims, d) ) {
                ASR::BaseExprReplacer<
                    ExplicitShapeInquiryResolver>::replace_ArrayBound(x);
                return;
            }
            ASRUtils::ASRBuilder b(al, x->base.base.loc);
            ASR::expr_t* lower = lower_bound(arr, d, x->m_type);
            if( x->m_bound == ASR::arrayboundType::LBound ) {
                *current_expr = lower;
                return;
            }
            ASR::expr_t* length = copy(arr->m_dims[d].m_length, x->m_type);
            if( lower == nullptr || length == nullptr ) {
                resolved = false;
                return;
            }
            *current_expr = b.Sub(b.Add(lower, length),
                b.i_t(1, x->m_type));
        }

        // The dimensions `dims` with every such inquiry resolved, or
        // nullptr when one cannot be.
        ASR::dimension_t* resolve(ASR::dimension_t* dims, size_t n_dims) {
            Vec<ASR::dimension_t> out;
            out.reserve(al, n_dims);
            ASRUtils::ExprStmtDuplicator duplicator(al);
            duplicator.allow_procedure_calls = true;
            resolved = true;
            for( size_t i = 0; i < n_dims; i++ ) {
                ASR::dimension_t dim = dims[i];
                ASR::expr_t** parts[2] = {&dim.m_start, &dim.m_length};
                for( ASR::expr_t** part: parts ) {
                    if( *part == nullptr ) {
                        continue;
                    }
                    duplicator.success = true;
                    *part = duplicator.duplicate_expr(*part);
                    if( !duplicator.success ) {
                        return nullptr;
                    }
                    current_expr = part;
                    replace_expr(*part);
                }
                out.push_back(al, dim);
            }
            return resolved ? out.p : nullptr;
        }
};


// The shape an allocation of device code gives, as the routine `fn` has it
// on entry: every inquiry about the shape of a local array of an explicit
// shape resolved, then written over what does not change during the call
// (see gpu_write_extents_at_entry): `intent(in)` dummy arguments that are
// not pointers, named constants, and locals the routine binds once, with
// no other name through which they could be defined. `on_entry` tells
// whether that could be done; the dimensions are left as they are when it
// could not. A shape written that way has one value for the whole call,
// whichever allocation states it, so it is the shape the array is given
// on entry.
static ASR::dimension_t* device_allocation_dims(Allocator& al,
        ASR::Function_t* fn, const ASR::alloc_arg_t& alloc_arg,
        bool& on_entry) {
    ExplicitShapeInquiryResolver resolver(al);
    ASR::dimension_t* dims = resolver.resolve(alloc_arg.m_dims,
        alloc_arg.n_dims);
    if( dims == nullptr ) {
        dims = alloc_arg.m_dims;
    }
    on_entry = false;
    if( fn == nullptr ) {
        return dims;
    }
    Vec<ASR::dimension_t> written;
    written.reserve(al, alloc_arg.n_dims);
    ASRUtils::ExprStmtDuplicator duplicator(al);
    duplicator.allow_procedure_calls = true;
    for( size_t i = 0; i < alloc_arg.n_dims; i++ ) {
        ASR::dimension_t dim = dims[i];
        duplicator.success = true;
        if( dim.m_start ) dim.m_start = duplicator.duplicate_expr(dim.m_start);
        if( dim.m_length ) dim.m_length = duplicator.duplicate_expr(dim.m_length);
        if( !duplicator.success ) {
            return dims;
        }
        written.push_back(al, dim);
    }
    if( gpu_write_extents_at_entry(al, *fn, written.p, written.size()) ) {
        on_entry = true;
        return written.p;
    }
    return dims;
}

// Finds a pointer variable or a pointer component in an expression.
class PointerReadFinder: public ASR::BaseWalkVisitor<PointerReadFinder> {
    public:

        bool found = false;

        void visit_Var(const ASR::Var_t& x) {
            if( ASR::is_a<ASR::Variable_t>(*ASRUtils::symbol_get_past_external(x.m_v)) &&
                ASRUtils::is_pointer(ASRUtils::symbol_type(x.m_v)) ) {
                found = true;
            }
        }

        void visit_StructInstanceMember(const ASR::StructInstanceMember_t& x) {
            if( ASRUtils::is_pointer(ASRUtils::symbol_type(x.m_m)) ) {
                found = true;
            }
            ASR::BaseWalkVisitor<PointerReadFinder>::visit_StructInstanceMember(x);
        }
};

// Whether a bound reads a pointer or its target. They can change between the
// entry to the procedure and the ALLOCATE statement, also if the pointer is an
// INTENT(IN) argument.
static bool is_pointer_read(ASR::dimension_t* m_dims, size_t n_dims) {
    PointerReadFinder finder;
    for( size_t i = 0; i < n_dims; i++ ) {
        for( ASR::expr_t* bound: {m_dims[i].m_start, m_dims[i].m_length} ) {
            if( bound != nullptr ) {
                finder.visit_expr(*bound);
            }
        }
    }
    return finder.found;
}

class IsAllocatedCalled: public ASR::CallReplacerOnExpressionsVisitor<IsAllocatedCalled> {
    public:

        std::map<SymbolTable*, std::vector<ASR::symbol_t*>>& scope2var;
        std::map<ASR::symbol_t*, int> alloc_count;
        std::map<ASR::symbol_t*, std::vector<ASR::dimension_t>> alloc_shape;
        // Whether the first allocation's shape was written on entry.
        std::map<ASR::symbol_t*, bool> alloc_on_entry;
        bool device_only;
        bool in_device;
        Allocator* al;
        ASR::Function_t* current_function = nullptr;

        IsAllocatedCalled(std::map<SymbolTable*, std::vector<ASR::symbol_t*>>& scope2var_,
            bool device_only_=false, Allocator* al_=nullptr):
            scope2var(scope2var_), device_only(device_only_), in_device(false),
            al(al_) {}

        void visit_Function(const ASR::Function_t& x) {
            bool in_device_copy = in_device;
            ASR::Function_t* function_copy = current_function;
            if( device_only && ASRUtils::runs_on_device(x) ) {
                in_device = true;
            }
            current_function = const_cast<ASR::Function_t*>(&x);
            ASR::CallReplacerOnExpressionsVisitor<
                IsAllocatedCalled>::visit_Function(x);
            in_device = in_device_copy;
            current_function = function_copy;
        }

        // Push symbol to all scopes from current_scope up to and including the
        // scope where the symbol is defined. This handles cases where operations
        // like reallocate happen inside nested scopes (e.g., associate blocks)
        // but the variable is defined in an outer scope.
        void push_to_scopes_until_symbol_scope(ASR::symbol_t* sym) {
            SymbolTable* sym_scope = ASRUtils::symbol_parent_symtab(sym);
            SymbolTable* scope = current_scope;
            while (scope != nullptr) {
                scope2var[scope].push_back(sym);
                if (scope->get_counter() == sym_scope->get_counter()) {
                    break;
                }
                scope = scope->parent;
            }
        }

        void visit_IntrinsicImpureFunction(const ASR::IntrinsicImpureFunction_t& x) {
            if( x.m_impure_intrinsic_id == static_cast<int64_t>(
                ASRUtils::IntrinsicImpureFunctions::Allocated) ) {
                LCOMPILERS_ASSERT(x.n_args == 1);
                if( ASR::is_a<ASR::Var_t>(*x.m_args[0]) ) {
                    ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(x.m_args[0])->m_v;
                    push_to_scopes_until_symbol_scope(sym);
                }
            }
        }

        void visit_FunctionCall(const ASR::FunctionCall_t& x) {
            // An argument can itself ask whether an array is allocated,
            // as in `call s(allocated(a))`.
            ASR::CallReplacerOnExpressionsVisitor<IsAllocatedCalled>::visit_FunctionCall(x);
            ASR::FunctionType_t* func_type = ASRUtils::get_FunctionType(x.m_name);
            size_t n = std::min(x.n_args, func_type->n_arg_types);
            for( size_t i = 0; i < n; i++ ) {
                if( x.m_args[i].m_value &&
                    (ASR::is_a<ASR::Allocatable_t>(*func_type->m_arg_types[i]) ||
                    ASR::is_a<ASR::Pointer_t>(*func_type->m_arg_types[i])) ) {
                    if( ASR::is_a<ASR::Var_t>(*x.m_args[i].m_value) ) {
                        ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(x.m_args[i].m_value)->m_v;
                        push_to_scopes_until_symbol_scope(sym);
                    }
                }
            }
        }

        void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
            // An argument can itself ask whether an array is allocated,
            // as in `call s(allocated(a))`.
            ASR::CallReplacerOnExpressionsVisitor<IsAllocatedCalled>::visit_SubroutineCall(x);
            ASR::FunctionType_t* func_type = ASRUtils::get_FunctionType(x.m_name);
            size_t n = std::min(x.n_args, func_type->n_arg_types);
            for( size_t i = 0; i < n; i++ ) {
                if( x.m_args[i].m_value &&
                    (ASR::is_a<ASR::Allocatable_t>(*func_type->m_arg_types[i]) ||
                    ASR::is_a<ASR::Pointer_t>(*func_type->m_arg_types[i])) ) {
                    if( ASR::is_a<ASR::Var_t>(*x.m_args[i].m_value) ) {
                        ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(x.m_args[i].m_value)->m_v;
                        push_to_scopes_until_symbol_scope(sym);
                    }
                }
            }
        }

        // The internal procedures of a host can allocate and deallocate an
        // allocatable that a member of its frame refers to.
        void visit_BindReference(const ASR::BindReference_t& x) {
            if( ASR::is_a<ASR::Var_t>(*x.m_variable) &&
                    ASRUtils::is_allocatable(ASRUtils::expr_type(x.m_variable)) ) {
                push_to_scopes_until_symbol_scope(
                    ASR::down_cast<ASR::Var_t>(x.m_variable)->m_v);
            }
            ASR::CallReplacerOnExpressionsVisitor<IsAllocatedCalled>::visit_BindReference(x);
        }

        void visit_ReAlloc(const ASR::ReAlloc_t& x) {
            // A device has no heap: a reallocation there gives the array
            // the one shape it can have, as an allocation does.
            if( in_device ) {
                for( size_t i = 0; i < x.n_args; i++ ) {
                    check_allocation(x.m_args[i]);
                }
                return;
            }
            for( size_t i = 0; i < x.n_args; i++ ) {
                if( ASR::is_a<ASR::Allocatable_t>(*ASRUtils::expr_type(x.m_args[i].m_a)) ||
                    ASR::is_a<ASR::Pointer_t>(*ASRUtils::expr_type(x.m_args[i].m_a)) ) {
                    if( ASR::is_a<ASR::Var_t>(*x.m_args[i].m_a) ) {
                        ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(x.m_args[i].m_a)->m_v;
                        push_to_scopes_until_symbol_scope(sym);
                    }
                }
            }
        }

        bool is_array_size_called_on_pointer(ASR::dimension_t* m_dims, size_t n_dims) {
            for( size_t i = 0; i < n_dims; i++ ) {
                #define check_pointer_in_array_size(expr) if( expr && ASR::is_a<ASR::ArraySize_t>(*expr) ) { \
                    ASR::ArraySize_t* array_size_t = ASR::down_cast<ASR::ArraySize_t>(expr); \
                    if( ASRUtils::is_pointer(ASRUtils::expr_type(array_size_t->m_v)) ) { \
                        return true; \
                    } \
                } \

                check_pointer_in_array_size(m_dims[i].m_start)
                check_pointer_in_array_size(m_dims[i].m_length)

            }

            return false;
        }

        // Whether a bound calls a function. An ALLOCATE statement calls it
        // once, when it is executed. As an extent of an array type it would
        // be called on entry, where it can have another value, and again
        // wherever the extent is needed.
        static bool is_function_called(ASR::dimension_t* m_dims, size_t n_dims) {
            PassUtils::FunctionCallFinder finder;
            for( size_t i = 0; i < n_dims; i++ ) {
                if( m_dims[i].m_start ) {
                    finder.visit_expr(*m_dims[i].m_start);
                }
                if( m_dims[i].m_length ) {
                    finder.visit_expr(*m_dims[i].m_length);
                }
            }
            return finder.found;
        }

        void check_allocation(const ASR::alloc_arg_t& alloc_arg) {
            ASR::dimension_t* dims = alloc_arg.m_dims;
            bool on_entry = false;
            if( in_device && al != nullptr ) {
                dims = device_allocation_dims(*al, current_function,
                    alloc_arg, on_entry);
            }
            if( ASR::is_a<ASR::Var_t>(*alloc_arg.m_a) ) {
                ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(alloc_arg.m_a)->m_v;
                alloc_count[sym] += 1;
                // A device has no heap: an array of device code allocated
                // more than once with the one shape, as shared lowering
                // allocates a temporary and then reallocates it to the
                // shape it already has, has that shape on entry. Only shapes
                // written as their values on entry are compared, so that the
                // same expression is the same shape at every allocation: an
                // extent reading a value the routine changes between them,
                // `n = n + 4` or through an associate name, is never one.
                bool same_shape = false;
                if( alloc_count[sym] == 1 ) {
                    alloc_shape[sym] = std::vector<ASR::dimension_t>(
                        dims, dims + alloc_arg.n_dims);
                    alloc_on_entry[sym] = on_entry;
                } else if( in_device && on_entry && alloc_on_entry[sym] ) {
                    const std::vector<ASR::dimension_t>& first = alloc_shape[sym];
                    same_shape = first.size() == alloc_arg.n_dims;
                    // An allocation that states no lower bound starts at 1.
                    auto same_start = [](ASR::expr_t* a, ASR::expr_t* b) {
                        int64_t value = 0;
                        if( a == nullptr || b == nullptr ) {
                            ASR::expr_t* given = a ? a : b;
                            return given == nullptr || (ASRUtils::extract_value(
                                ASRUtils::expr_value(given), value) &&
                                value == 1);
                        }
                        return PassUtils::same_expression(a, b);
                    };
                    for( size_t i = 0; same_shape && i < first.size(); i++ ) {
                        same_shape = same_start(first[i].m_start,
                                dims[i].m_start) &&
                            PassUtils::same_expression(
                                first[i].m_length, dims[i].m_length);
                    }
                }
                if( alloc_count[sym] > 1 && !same_shape ) {
                    push_to_scopes_until_symbol_scope(sym);
                }
            }
            bool sized = in_device ? on_entry :
                ASRUtils::is_dimension_dependent_only_on_arguments(
                    dims, alloc_arg.n_dims, true, false) &&
                !is_function_called(dims, alloc_arg.n_dims);
            if( !sized ||
                is_array_size_called_on_pointer(dims, alloc_arg.n_dims) ||
                (!in_device && is_pointer_read(dims, alloc_arg.n_dims)) ) {
                if( ASR::is_a<ASR::Var_t>(*alloc_arg.m_a) ) {
                    ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(alloc_arg.m_a)->m_v;
                    push_to_scopes_until_symbol_scope(sym);
                }
            }
        }

        void visit_Allocate(const ASR::Allocate_t& x) {
            // An Allocate with STAT=, ERRMSG=, or SOURCE= has observable
            // runtime side effects (setting status/errmsg, reporting double
            // allocation or OOM, or copying SOURCE=) that would be lost if
            // the Allocate statement were promoted away.
            if (x.m_stat != nullptr || x.m_errmsg != nullptr || x.m_source != nullptr) {
                for( size_t i = 0; i < x.n_args; i++ ) {
                    if( ASR::is_a<ASR::Var_t>(*x.m_args[i].m_a) ) {
                        ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(x.m_args[i].m_a)->m_v;
                        push_to_scopes_until_symbol_scope(sym);
                    }
                }
                return;
            }
            for( size_t i = 0; i < x.n_args; i++ ) {
                check_allocation(x.m_args[i]);
            }
        }

        // A device has no heap, so a deallocation there frees nothing and
        // does not stop the variable from becoming an array of a fixed shape.
        template <typename T>
        void collect_deallocated(const T& x) {
            if( in_device ) {
                return;
            }
            for( size_t i = 0; i < x.n_vars; i++ ) {
                if( ASR::is_a<ASR::Var_t>(*x.m_vars[i]) ) {
                    ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(x.m_vars[i])->m_v;
                    push_to_scopes_until_symbol_scope(sym);
                }
            }
        }

        void visit_ExplicitDeallocate(const ASR::ExplicitDeallocate_t& x) {
            collect_deallocated(x);
        }

        void visit_ImplicitDeallocate(const ASR::ImplicitDeallocate_t& x) {
            collect_deallocated(x);
        }

        void visit_Assignment(const ASR::Assignment_t& x) {
            ASR::CallReplacerOnExpressionsVisitor<IsAllocatedCalled>::visit_Assignment(x);
            // A device has no heap, so moving an allocation there is a copy
            // between two arrays of the same shape.
            if (x.m_move_allocation && !in_device) {
                if( ASR::is_a<ASR::Var_t>(*x.m_target) ) {
                    ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(x.m_target)->m_v;
                    push_to_scopes_until_symbol_scope(sym);
                }
                if( ASR::is_a<ASR::Var_t>(*x.m_value) ) {
                    ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(x.m_value)->m_v;
                    push_to_scopes_until_symbol_scope(sym);
                }
            }
            // Assigning a reshape whose shape is known only at run time gives
            // an allocatable target the shape of the reshape, so the target
            // cannot become an array of a fixed shape.
            if( ASR::is_a<ASR::Var_t>(*x.m_target) &&
                ASRUtils::is_allocatable(ASRUtils::expr_type(x.m_target)) &&
                ASR::is_a<ASR::ArrayReshape_t>(*x.m_value) &&
                !ASRUtils::is_fixed_size_array(ASRUtils::expr_type(x.m_value)) ) {
                ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(x.m_target)->m_v;
                push_to_scopes_until_symbol_scope(sym);
            }
        }

};

class PromoteAllocatableToNonAllocatable:
    public ASR::CallReplacerOnExpressionsVisitor<PromoteAllocatableToNonAllocatable>
{
    private:

        Allocator& al;
        bool remove_original_statement;
        // When true, only allocatables of GPU device code are promoted. A
        // device has no heap, so an allocatable there has to become an array
        // whose shape is known when the routine is entered.
        bool device_only;
        bool in_device;
        ASR::Function_t* current_function = nullptr;

    public:

        std::map<SymbolTable*, std::vector<ASR::symbol_t*>>& scope2var;
        std::set<ASR::symbol_t*> promoted_symbols;
        // Functions whose result variable was promoted. Their signature and
        // every call to them have to be rebuilt from the new result type.
        std::set<ASR::symbol_t*> promoted_result_functions;

        PromoteAllocatableToNonAllocatable(Allocator& al_,
            std::map<SymbolTable*, std::vector<ASR::symbol_t*>>& scope2var_,
            bool device_only_=false):
            al(al_), remove_original_statement(false),
            device_only(device_only_), in_device(false),
            scope2var(scope2var_) {}

        void visit_Function(const ASR::Function_t& x) {
            bool in_device_copy = in_device;
            ASR::Function_t* function_copy = current_function;
            if( device_only && ASRUtils::runs_on_device(x) ) {
                in_device = true;
            }
            current_function = const_cast<ASR::Function_t*>(&x);
            ASR::CallReplacerOnExpressionsVisitor<
                PromoteAllocatableToNonAllocatable>::visit_Function(x);
            current_function = function_copy;
            if( in_device && x.m_return_var &&
                ASR::is_a<ASR::Var_t>(*x.m_return_var) &&
                promoted_symbols.count(
                    ASR::down_cast<ASR::Var_t>(x.m_return_var)->m_v) > 0 ) {
                promoted_result_functions.insert((ASR::symbol_t*) &x.base);
            }
            in_device = in_device_copy;
        }

        void visit_Allocate(const ASR::Allocate_t& x) {
            if (x.m_stat != nullptr || x.m_errmsg != nullptr || x.m_source != nullptr) {
                return;
            }
            promote_allocation(const_cast<ASR::Allocate_t&>(x));
        }

        // A device has no heap: a reallocation there gives the array the
        // one shape it can have, as an allocation does.
        void visit_ReAlloc(const ASR::ReAlloc_t& x) {
            if( in_device ) {
                promote_allocation(const_cast<ASR::ReAlloc_t&>(x));
            }
        }

        // Whether every lower bound and extent of `dims` is known at
        // compile time.
        static bool is_compile_time_shape(ASR::dimension_t* dims,
                size_t n_dims) {
            for( size_t i = 0; i < n_dims; i++ ) {
                int64_t value = 0;
                if( dims[i].m_start && !ASRUtils::extract_value(
                        ASRUtils::expr_value(dims[i].m_start), value) ) {
                    return false;
                }
            }
            return ASRUtils::is_fixed_size_array(dims, n_dims);
        }

        template <typename T>
        void promote_allocation(T& xx) {
            const T& x = xx;
            Vec<ASR::alloc_arg_t> x_args;
            x_args.reserve(al, x.n_args);
            for( size_t i = 0; i < x.n_args; i++ ) {
                ASR::alloc_arg_t alloc_arg = x.m_args[i];
                bool on_entry = false;
                if( in_device ) {
                    alloc_arg.m_dims = device_allocation_dims(al,
                        current_function, x.m_args[i], on_entry);
                }
                bool is_allocatable_array = ASR::is_a<ASR::Allocatable_t>(
                    *ASRUtils::expr_type(alloc_arg.m_a)) &&
                    ASRUtils::is_array(ASRUtils::expr_type(alloc_arg.m_a));
                bool is_deferred_len_character_array = false;
                bool is_class_array = false;
                if (is_allocatable_array) {
                    ASR::ttype_t* element_type = ASRUtils::type_get_past_array(
                        ASRUtils::type_get_past_allocatable(
                            ASRUtils::expr_type(alloc_arg.m_a)));
                    if (ASRUtils::is_character(*element_type)) {
                        ASR::String_t* str = ASR::down_cast<ASR::String_t>(element_type);
                        is_deferred_len_character_array =
                            str->m_len_kind == ASR::string_length_kindType::DeferredLength;
                    }
                    is_class_array = ASRUtils::is_class_type(element_type);
                }
                ASR::symbol_t* var_sym = nullptr;
                if( ASR::is_a<ASR::Var_t>(*alloc_arg.m_a) ) {
                    var_sym = ASR::down_cast<ASR::Var_t>(alloc_arg.m_a)->m_v;
                }
                // Only a procedure's or a program's own variable can be
                // promoted. A module variable, and a variable declared in the
                // translation unit (an interactive cell's, which has no symbol
                // owner), outlive the procedure that allocates them.
                ASR::symbol_t* owner = (var_sym != nullptr
                        && ASR::is_a<ASR::Variable_t>(*var_sym))
                    ? ASRUtils::get_asr_owner(var_sym) : nullptr;
                bool is_global = owner == nullptr
                    || ASR::is_a<ASR::Module_t>(*owner);
                SymbolTable* var_scope = (var_sym != nullptr)
                    ? ASRUtils::symbol_parent_symtab(var_sym) : nullptr;
                // A SAVE variable keeps its value between calls, so it can
                // only become an array of a shape known at compile time,
                // which has static storage. An array whose shape is taken
                // from the arguments would be created anew on every call.
                // Device code has no heap, so an allocatable there is
                // promoted whatever its storage.
                bool is_saved_with_runtime_shape = !in_device &&
                    var_sym != nullptr &&
                    ASR::is_a<ASR::Variable_t>(*var_sym) &&
                    ASR::down_cast<ASR::Variable_t>(var_sym)->m_storage ==
                        ASR::storage_typeType::Save &&
                    !is_compile_time_shape(alloc_arg.m_dims,
                        alloc_arg.n_dims);
                bool var_disqualified = var_sym != nullptr && (
                    std::find(scope2var[current_scope].begin(),
                        scope2var[current_scope].end(), var_sym) !=
                        scope2var[current_scope].end() ||
                    (var_scope != nullptr &&
                     std::find(scope2var[var_scope].begin(),
                        scope2var[var_scope].end(), var_sym) !=
                        scope2var[var_scope].end()));
                if( var_sym != nullptr &&
                    is_allocatable_array &&
                    !is_deferred_len_character_array &&
                    !is_class_array &&
                    ASR::is_a<ASR::Variable_t>(*var_sym) &&
                    // A HostAssociated variable is the allocatable of the
                    // host, whose allocation outlives this procedure.
                    ASRUtils::has_own_storage(*ASR::down_cast<ASR::Variable_t>(
                        var_sym)) &&
                    !is_global &&
                    !is_saved_with_runtime_shape &&
                    (!device_only || in_device) &&
                    (ASRUtils::expr_intent(alloc_arg.m_a) == ASRUtils::intent_local ||
                     (in_device && ASRUtils::expr_intent(alloc_arg.m_a) ==
                        ASRUtils::intent_return_var)) &&
                    (in_device ? on_entry :
                        ASRUtils::is_dimension_dependent_only_on_arguments(
                            alloc_arg.m_dims, alloc_arg.n_dims, false,
                            false)) &&
                    !var_disqualified ) {
                    ASR::Variable_t* alloc_variable = ASR::down_cast<ASR::Variable_t>(
                        ASR::down_cast<ASR::Var_t>(alloc_arg.m_a)->m_v);
                    ASR::ttype_t* array_type /*Array's type*/  = ASRUtils::duplicate_type(al,
                        ASRUtils::type_get_past_array(
                            ASRUtils::type_get_past_allocatable(alloc_variable->m_type)));
                        // Set length of String type -> e.g. `character(:), allocatable :: arr(:)`
                        if(ASRUtils::is_character(*array_type) && 
                            ASR::down_cast<ASR::String_t>(array_type)->m_len_kind ==
                            ASR::string_length_kindType::DeferredLength){
                            array_type = ASRUtils::with_changed<ASR::String_t>(al, array_type,
                                [&](ASR::String_t &str) {
                                    str.m_len = alloc_arg.m_len_expr;
                                    str.m_len_kind = ASR::string_length_kindType::ExpressionLength;
                                });
                        }
                    alloc_variable->m_type = ASRUtils::make_Array_t_util(al, x.base.base.loc,
                    array_type, alloc_arg.m_dims, alloc_arg.n_dims);
                    promoted_symbols.insert(ASR::down_cast<ASR::Var_t>(alloc_arg.m_a)->m_v);
                } else if( ASR::is_a<ASR::Allocatable_t>(*ASRUtils::expr_type(alloc_arg.m_a)) ||
                           ASR::is_a<ASR::Pointer_t>(*ASRUtils::expr_type(alloc_arg.m_a)) ) {
                    x_args.push_back(al, alloc_arg);
                }
            }
            if( x_args.size() > 0 ) {
                xx.m_args = x_args.p;
                xx.n_args = x_args.size();
            } else {
                remove_original_statement = true;
            }
        }

        template <typename T>
        void visit_Deallocate(const T& x) {
            T& xx = const_cast<T&>(x);
            Vec<ASR::expr_t*> x_args;
            x_args.reserve(al, x.n_vars);
            for( size_t i = 0; i < x.n_vars; i++ ) {
                if( ASR::is_a<ASR::Allocatable_t>(
                        *ASRUtils::expr_type(x.m_vars[i])) ||
                    ASR::is_a<ASR::Pointer_t>(
                        *ASRUtils::expr_type(x.m_vars[i])) ) {
                    x_args.push_back(al, x.m_vars[i]);
                }
            }
            if( x_args.size() > 0 ) {
                xx.m_vars = x_args.p;
                xx.n_vars = x_args.size();
            } else {
                remove_original_statement = true;
            }
        }

        void visit_ExplicitDeallocate(const ASR::ExplicitDeallocate_t& x) {
            visit_Deallocate(x);
        }

        void visit_ImplicitDeallocate(const ASR::ImplicitDeallocate_t& x) {
            visit_Deallocate(x);
        }

        void transform_stmts(ASR::stmt_t **&m_body, size_t &n_body) {
            bool remove_original_statement_copy = remove_original_statement;
            Vec<ASR::stmt_t*> body;
            body.reserve(al, n_body);
            for (size_t i = 0; i < n_body; i++) {
                remove_original_statement = false;
                visit_stmt(*m_body[i]);
                if( !remove_original_statement ) {
                    body.push_back(al, m_body[i]);
                }
            }
            m_body = body.p;
            n_body = body.size();
            remove_original_statement = remove_original_statement_copy;
        }

};

class FixArrayPhysicalCast: public ASR::BaseExprReplacer<FixArrayPhysicalCast> {
    private:
        Allocator& al;

    public:

        FixArrayPhysicalCast(Allocator& al_): al(al_) {}

        void replace_ArrayPhysicalCast(ASR::ArrayPhysicalCast_t* x) {
            ASR::BaseExprReplacer<FixArrayPhysicalCast>::replace_ArrayPhysicalCast(x);
            if( x->m_old != ASRUtils::extract_physical_type(ASRUtils::expr_type(x->m_arg)) ) {
                x->m_old = ASRUtils::extract_physical_type(ASRUtils::expr_type(x->m_arg));
            }
            if( (x->m_old == x->m_new &&
                x->m_old != ASR::array_physical_typeType::DescriptorArray) ||
                (x->m_old == x->m_new && x->m_old == ASR::array_physical_typeType::DescriptorArray &&
                (ASR::is_a<ASR::Allocatable_t>(*ASRUtils::expr_type(x->m_arg)) ||
                ASR::is_a<ASR::Pointer_t>(*ASRUtils::expr_type(x->m_arg))) ) ) {
                *current_expr = x->m_arg;
            } else if( x->m_new == ASR::array_physical_typeType::DescriptorArray &&
                x->m_old != ASR::array_physical_typeType::AssumedRankArray ) {
                ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(
                    ASRUtils::type_get_past_allocatable_pointer(x->m_type));
                ASR::Array_t* src_arr = ASR::down_cast<ASR::Array_t>(
                    ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(x->m_arg)));
                if( ASRUtils::is_dimension_empty(arr->m_dims, arr->n_dims) &&
                    arr->n_dims <= src_arr->n_dims &&
                    !ASRUtils::is_dimension_empty(src_arr->m_dims, src_arr->n_dims) ) {
                    ASR::dimension_t* dims = ASRUtils::duplicate_dimensions(
                        al, src_arr->m_dims, src_arr->n_dims);
                    size_t n_dims = src_arr->n_dims;
                    x->m_type = ASRUtils::with_changed<ASR::Array_t>(al,
                        x->m_type, [&](ASR::Array_t &a) {
                            a.m_dims = dims;
                            a.n_dims = n_dims;
                        });
                }
            }
        }

        void replace_ComplexRe(ASR::ComplexRe_t* x) {
            ASR::BaseExprReplacer<FixArrayPhysicalCast>::replace_ComplexRe(x);
            PassUtils::restore_complex_part_array_descriptor(al, x);
        }

        void replace_ComplexIm(ASR::ComplexIm_t* x) {
            ASR::BaseExprReplacer<FixArrayPhysicalCast>::replace_ComplexIm(x);
            PassUtils::restore_complex_part_array_descriptor(al, x);
        }

        void replace_FunctionCall(ASR::FunctionCall_t* x) {
            ASR::BaseExprReplacer<FixArrayPhysicalCast>::replace_FunctionCall(x);
            ASR::expr_t* call = ASRUtils::EXPR(ASRUtils::make_FunctionCall_t_util(
                al, x->base.base.loc, x->m_name, x->m_original_name, x->m_args,
                x->n_args, x->m_type, x->m_value, x->m_dt));
            ASR::FunctionCall_t* function_call = ASR::down_cast<ASR::FunctionCall_t>(call);
            x->m_args = function_call->m_args;
            x->n_args = function_call->n_args;
        }

        void replace_ArrayReshape(ASR::ArrayReshape_t* x) {
            ASR::BaseExprReplacer<FixArrayPhysicalCast>::replace_ArrayReshape(x);
            if( ASRUtils::extract_physical_type(ASRUtils::expr_type(x->m_array)) ==
                ASR::array_physical_typeType::FixedSizeArray &&
                ASRUtils::extract_physical_type(x->m_type) !=
                ASR::array_physical_typeType::FixedSizeArray ) {
                // A result of constant shape is stored inline like its
                // source. One whose shape is only known at run time cannot
                // be, so it is reshaped from a descriptor of the source.
                if( ASRUtils::is_fixed_size_array(x->m_type) ) {
                    x->m_type = ASRUtils::duplicate_type(al, x->m_type, nullptr,
                        ASR::array_physical_typeType::FixedSizeArray, true);
                } else {
                    ASR::ttype_t* array_type = ASRUtils::expr_type(x->m_array);
                    x->m_array = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                        al, x->m_array->base.loc, x->m_array,
                        ASR::array_physical_typeType::FixedSizeArray,
                        ASR::array_physical_typeType::DescriptorArray,
                        ASRUtils::duplicate_type(al, array_type, nullptr,
                            ASR::array_physical_typeType::DescriptorArray, true),
                        nullptr));
                }
            }
        }
};

class FixArrayPhysicalCastVisitor: public ASR::CallReplacerOnExpressionsVisitor<FixArrayPhysicalCastVisitor> {
    public:

        Allocator& al;
        FixArrayPhysicalCast replacer;
        bool remove_original_stmt;
        const std::set<ASR::symbol_t*>& promoted_symbols;

        FixArrayPhysicalCastVisitor(Allocator& al_,
            const std::set<ASR::symbol_t*>& promoted_symbols_):
            al(al_), replacer(al_), remove_original_stmt(false),
            promoted_symbols(promoted_symbols_) {}

        void call_replacer() {
            replacer.current_expr = current_expr;
            replacer.replace_expr(*current_expr);
        }

        void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
            ASR::CallReplacerOnExpressionsVisitor<FixArrayPhysicalCastVisitor>::visit_SubroutineCall(x);
            ASR::stmt_t* call = ASRUtils::STMT(ASRUtils::make_SubroutineCall_t_util(
                al, x.base.base.loc, x.m_name, x.m_original_name, x.m_args,
                x.n_args, x.m_dt, nullptr, false));
            ASR::SubroutineCall_t* subrout_call = ASR::down_cast<ASR::SubroutineCall_t>(call);
            ASR::SubroutineCall_t& xx = const_cast<ASR::SubroutineCall_t&>(x);
            xx.m_args = subrout_call->m_args;
            xx.n_args = subrout_call->n_args;
        }

        // Casts `arg` to a descriptor if it refers to a promoted variable,
        // which is now a fixed-size array, while the expression containing it
        // still yields a descriptor (an array section or a reshape that a
        // pointer is associated with).
        void cast_promoted_to_descriptor(ASR::expr_t*& arg,
                ASR::ttype_t* containing_type) {
            ASR::ttype_t* arg_type = ASRUtils::expr_type(arg);
            if( ASR::is_a<ASR::Var_t>(*arg) &&
                promoted_symbols.count(ASR::down_cast<ASR::Var_t>(arg)->m_v) > 0 &&
                ASRUtils::is_fixed_size_array(arg_type) &&
                ASRUtils::extract_physical_type(containing_type) ==
                    ASR::array_physical_typeType::DescriptorArray ) {
                arg = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                    al, arg->base.loc, arg,
                    ASRUtils::extract_physical_type(arg_type),
                    ASR::array_physical_typeType::DescriptorArray,
                    ASRUtils::duplicate_type(al, arg_type,
                        nullptr, ASR::array_physical_typeType::DescriptorArray, true),
                    nullptr));
            }
        }

        void visit_Associate(const ASR::Associate_t& x) {
            ASR::CallReplacerOnExpressionsVisitor<FixArrayPhysicalCastVisitor>::visit_Associate(x);
            if( ASR::is_a<ASR::ArrayReshape_t>(*x.m_value) ) {
                ASR::ArrayReshape_t* reshape = ASR::down_cast<ASR::ArrayReshape_t>(
                    x.m_value);
                cast_promoted_to_descriptor(reshape->m_array, reshape->m_type);
            }
            if( ASRUtils::is_fixed_size_array(
                    ASRUtils::expr_type(x.m_value)) &&
                !ASR::is_a<ASR::ArraySection_t>(*x.m_value) ) {
                ASR::Associate_t& xx = const_cast<ASR::Associate_t&>(x);
                xx.m_value = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                    al, x.m_value->base.loc, xx.m_value,
                    ASRUtils::extract_physical_type(ASRUtils::expr_type(xx.m_value)),
                    ASR::array_physical_typeType::DescriptorArray,
                    ASRUtils::duplicate_type(al, ASRUtils::expr_type(x.m_value),
                    nullptr, ASR::array_physical_typeType::DescriptorArray, true), nullptr));
            } else if (ASR::is_a<ASR::ArraySection_t>(*x.m_value)) {
                ASR::ArraySection_t* as = ASR::down_cast<ASR::ArraySection_t>(
                    const_cast<ASR::expr_t*>(x.m_value));
                cast_promoted_to_descriptor(as->m_v, as->m_type);
            } else if( ASRUtils::is_fixed_size_array(
                        ASRUtils::expr_type(x.m_target)) ) {
                remove_original_stmt = true;
            }
        }

        void transform_stmts(ASR::stmt_t **&m_body, size_t &n_body) {
            bool remove_original_stmt_copy = remove_original_stmt;
            Vec<ASR::stmt_t*> body;
            body.reserve(al, n_body);
            for (size_t i = 0; i < n_body; i++) {
                remove_original_stmt = false;
                visit_stmt(*m_body[i]);
                if( !remove_original_stmt ) {
                    body.push_back(al, m_body[i]);
                    remove_original_stmt = false;
                }
            }
            m_body = body.p;
            n_body = body.size();
            remove_original_stmt = remove_original_stmt_copy;
        }
};

class FixMoveAssignment: public ASR::CallReplacerOnExpressionsVisitor<FixMoveAssignment> {
    public:

        Allocator& al;

        FixMoveAssignment(Allocator& al_):
            al(al_) {}

        void visit_Assignment(const ASR::Assignment_t& x) {
            ASR::Assignment_t& xx = const_cast<ASR::Assignment_t&>(x);

            if (x.m_move_allocation &&
                    !ASRUtils::is_move_allocation_pair(x.m_target, x.m_value)) {
                xx.m_move_allocation = false;
            }
        }
};

// Collect explicit allocations, including those in BLOCK/ASSOCIATE bodies.
class AllocatedSymbolCollector:
    public ASRUtils::BlockBodyWalkVisitor<AllocatedSymbolCollector> {
    public:

        std::set<ASR::symbol_t*>& syms;

        AllocatedSymbolCollector(std::set<ASR::symbol_t*>& syms_): syms(syms_) {}

        void visit_Allocate(const ASR::Allocate_t& x) {
            for( size_t i = 0; i < x.n_args; i++ ) {
                if( ASR::is_a<ASR::Var_t>(*x.m_args[i].m_a) ) {
                    syms.insert(ASR::down_cast<ASR::Var_t>(x.m_args[i].m_a)->m_v);
                }
            }
        }

        void visit_Function(const ASR::Function_t& /*x*/) {
            // Nested routines allocate their own variables.
        }
};

// Fortran reallocates the left hand side of an array assignment when it is an
// allocatable of a different shape. A device has no heap, so the shape has to
// be known when the routine is entered: make it explicit by giving the
// variable the Allocate statement the assignment implies, which
// PromoteAllocatableToNonAllocatable then turns into the array's declared
// shape.
class DeviceImplicitAllocInserter:
    public PassUtils::PassVisitor<DeviceImplicitAllocInserter> {
    private:

        bool in_device;
        std::set<ASR::symbol_t*> explicitly_allocated;

    public:

        DeviceImplicitAllocInserter(Allocator& al_):
            PassVisitor(al_, nullptr), in_device(false) {
            pass_result.n = 0;
            pass_result.reserve(al_, 0);
        }

        void visit_Function(const ASR::Function_t& x) {
            bool in_device_copy = in_device;
            std::set<ASR::symbol_t*> allocated_copy = explicitly_allocated;
            if( ASRUtils::runs_on_device(x) ) {
                in_device = true;
            }
            if( in_device ) {
                explicitly_allocated.clear();
                AllocatedSymbolCollector collector(explicitly_allocated);
                for( size_t i = 0; i < x.n_body; i++ ) {
                    collector.visit_stmt(*x.m_body[i]);
                }
            }
            PassUtils::PassVisitor<DeviceImplicitAllocInserter>::visit_Function(x);
            in_device = in_device_copy;
            explicitly_allocated = allocated_copy;
        }

        // The shape an assignment gives its target has to be readable where
        // the target is declared, so only a value whose extents come from a
        // variable can be used: the variable itself, or the one an
        // elementwise expression (`2*c`) takes its shape from.
        ASR::expr_t* shape_source(ASR::expr_t* value) {
            ASR::expr_t* v = ASRUtils::get_past_array_physical_cast(value);
            while( v && !ASR::is_a<ASR::Var_t>(*v) &&
                    !ASR::is_a<ASR::StructInstanceMember_t>(*v) &&
                    !ASR::is_a<ASR::ArraySection_t>(*v) ) {
                v = gpu_elementwise_shape_source(v);
            }
            return v;
        }

        // The variable an argument passes, past a physical cast, when it is a
        // local of device code that no Allocate gives a shape to.
        ASR::symbol_t* unshaped_local(ASR::expr_t* arg) {
            if( arg == nullptr ) {
                return nullptr;
            }
            ASR::expr_t* v = ASRUtils::get_past_array_physical_cast(arg);
            if( !ASR::is_a<ASR::Var_t>(*v) ) {
                return nullptr;
            }
            ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(v)->m_v;
            if( !ASR::is_a<ASR::Variable_t>(*sym) ||
                explicitly_allocated.count(sym) > 0 ) {
                return nullptr;
            }
            ASR::ttype_t* type = ASRUtils::symbol_type(sym);
            if( !ASRUtils::is_allocatable(type) || !ASRUtils::is_array(type) ||
                ASRUtils::is_character(*ASRUtils::extract_type(type)) ) {
                return nullptr;
            }
            return sym;
        }

        // A routine that returns an array of an explicit shape gives that
        // shape to the variable it writes its result into.
        void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
            if( !in_device ) {
                return;
            }
            ASR::symbol_t* fn = ASRUtils::symbol_get_past_StructMethodDeclaration(
                ASRUtils::symbol_get_past_external(x.m_name));
            if( !ASR::is_a<ASR::Function_t>(*fn) ) {
                return;
            }
            ASR::FunctionType_t* ftype = ASRUtils::get_FunctionType(fn);
            size_t n = std::min(x.n_args, ftype->n_arg_types);
            for( size_t i = 0; i < n; i++ ) {
                ASR::symbol_t* sym = unshaped_local(x.m_args[i].m_value);
                if( sym == nullptr ) {
                    continue;
                }
                // The shape the call expects, taken from the cast the
                // argument already carries, or from the routine's own
                // parameter type with the arguments substituted in.
                ASR::ttype_t* shape =
                    ASR::is_a<ASR::ArrayPhysicalCast_t>(*x.m_args[i].m_value)
                    ? ASRUtils::expr_type(x.m_args[i].m_value)
                    : ftype->m_arg_types[i];
                if( ASRUtils::is_allocatable(shape) ||
                    !ASRUtils::is_array(shape) ) {
                    continue;
                }
                ASR::dimension_t* shape_dims = nullptr;
                size_t n_shape_dims = ASRUtils::extract_dimensions_from_ttype(
                    shape, shape_dims);
                if( n_shape_dims == 0 ||
                    n_shape_dims != (size_t) ASRUtils::extract_n_dims_from_ttype(
                        ASRUtils::symbol_type(sym)) ) {
                    continue;
                }
                ASRUtils::ReplaceFunctionParamWithArg replacer(
                    al, x.m_args, x.n_args);
                ASRUtils::ExprStmtDuplicator duplicator(al);
                duplicator.allow_procedure_calls = true;
                Vec<ASR::dimension_t> dims;
                dims.reserve(al, n_shape_dims);
                bool complete = true;
                for( size_t d = 0; d < n_shape_dims; d++ ) {
                    if( shape_dims[d].m_length == nullptr ) {
                        complete = false;
                        break;
                    }
                    ASR::dimension_t dim;
                    dim.loc = shape_dims[d].loc;
                    duplicator.success = true;
                    dim.m_length = duplicator.duplicate_expr(
                        replacer.replace_FunctionParam_with_arg(
                            shape_dims[d].m_length));
                    dim.m_start = shape_dims[d].m_start
                        ? duplicator.duplicate_expr(
                            replacer.replace_FunctionParam_with_arg(
                                shape_dims[d].m_start))
                        : nullptr;
                    if( !duplicator.success ) {
                        complete = false;
                        break;
                    }
                    dims.push_back(al, dim);
                }
                if( !complete ) {
                    continue;
                }
                insert_allocate(x.base.base.loc, ASRUtils::EXPR(
                    ASR::make_Var_t(al, x.base.base.loc, sym)),
                    dims.p, dims.size());
                explicitly_allocated.insert(sym);
            }
        }

        void insert_allocate(const Location& loc, ASR::expr_t* target,
            ASR::dimension_t* dims, size_t n_dims) {
            Vec<ASR::alloc_arg_t> alloc_args;
            alloc_args.reserve(al, 1);
            ASR::alloc_arg_t alloc_arg;
            alloc_arg.loc = loc;
            alloc_arg.m_a = target;
            alloc_arg.m_dims = ASRUtils::dimensions_copy(al, dims, n_dims);
            alloc_arg.n_dims = n_dims;
            alloc_arg.m_codims = nullptr;
            alloc_arg.n_codims = 0;
            alloc_arg.m_len_expr = nullptr;
            alloc_arg.m_type = nullptr;
            alloc_arg.m_sym_subclass = nullptr;
            alloc_args.push_back(al, alloc_arg);
            pass_result.push_back(al, ASRUtils::STMT(ASR::make_Allocate_t(
                al, loc, alloc_args.p, alloc_args.size(), nullptr, nullptr,
                nullptr)));
            retain_original_stmt = true;
        }

        // A function whose result has an explicit shape gives that shape,
        // with the call's actual arguments written over its dummies, to the
        // variable its result is assigned to, as a routine does to the
        // variable it writes its result into (see visit_SubroutineCall).
        bool call_result_shape(const ASR::Assignment_t& x, size_t n_dims) {
            ASR::expr_t* value = ASRUtils::get_past_array_physical_cast(
                x.m_value);
            if( !ASR::is_a<ASR::FunctionCall_t>(*value) ) {
                return false;
            }
            ASR::FunctionCall_t* call = ASR::down_cast<ASR::FunctionCall_t>(
                value);
            ASR::symbol_t* fn = ASRUtils::symbol_get_past_StructMethodDeclaration(
                ASRUtils::symbol_get_past_external(call->m_name));
            if( !ASR::is_a<ASR::Function_t>(*fn) ) {
                return false;
            }
            ASR::ttype_t* type = ASRUtils::get_FunctionType(fn)->m_return_var_type;
            if( type == nullptr || ASRUtils::is_allocatable(type) ||
                ASRUtils::is_pointer(type) ) {
                return false;
            }
            ASR::dimension_t* result_dims = nullptr;
            if( (size_t) ASRUtils::extract_dimensions_from_ttype(type,
                    result_dims) != n_dims ) {
                return false;
            }
            // The extents are read from the actual arguments themselves,
            // past the physical cast a call gives them.
            Vec<ASR::call_arg_t> shape_args;
            shape_args.reserve(al, call->n_args);
            for( size_t i = 0; i < call->n_args; i++ ) {
                ASR::call_arg_t shape_arg = call->m_args[i];
                if( shape_arg.m_value ) {
                    shape_arg.m_value = ASRUtils::get_past_array_physical_cast(
                        shape_arg.m_value);
                }
                shape_args.push_back(al, shape_arg);
            }
            ASRUtils::ReplaceFunctionParamWithArg replacer(
                al, shape_args.p, shape_args.size());
            ASRUtils::ExprStmtDuplicator duplicator(al);
            duplicator.allow_procedure_calls = true;
            Vec<ASR::dimension_t> dims;
            dims.reserve(al, n_dims);
            for( size_t i = 0; i < n_dims; i++ ) {
                if( result_dims[i].m_length == nullptr ) {
                    return false;
                }
                duplicator.success = true;
                ASR::dimension_t dim;
                dim.loc = result_dims[i].loc;
                dim.m_length = duplicator.duplicate_expr(
                    replacer.replace_FunctionParam_with_arg(
                        result_dims[i].m_length));
                dim.m_start = result_dims[i].m_start
                    ? duplicator.duplicate_expr(
                        replacer.replace_FunctionParam_with_arg(
                            result_dims[i].m_start))
                    : nullptr;
                if( !duplicator.success ) {
                    return false;
                }
                dims.push_back(al, dim);
            }
            insert_allocate(x.base.base.loc, x.m_target, dims.p, dims.size());
            explicitly_allocated.insert(
                ASR::down_cast<ASR::Var_t>(x.m_target)->m_v);
            return true;
        }

        void visit_Assignment(const ASR::Assignment_t& x) {
            if( !in_device ) {
                return;
            }
            if( !ASR::is_a<ASR::Var_t>(*x.m_target) ) {
                return;
            }
            ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(x.m_target)->m_v;
            if( !ASR::is_a<ASR::Variable_t>(*sym) ||
                explicitly_allocated.count(sym) > 0 ) {
                return;
            }
            ASR::ttype_t* target_type = ASRUtils::expr_type(x.m_target);
            if( !ASRUtils::is_allocatable(target_type) ||
                !ASRUtils::is_array(target_type) ||
                ASRUtils::is_character(*ASRUtils::extract_type(target_type)) ) {
                return;
            }
            size_t n_dims = ASRUtils::extract_n_dims_from_ttype(target_type);
            if( n_dims > 0 && call_result_shape(x, n_dims) ) {
                return;
            }
            ASR::expr_t* source = shape_source(x.m_value);
            if( source == nullptr ) {
                return;
            }
            if( n_dims == 0 ||
                (size_t) ASRUtils::extract_n_dims_from_ttype(
                    ASRUtils::expr_type(source)) != n_dims ) {
                return;
            }
            const Location& loc = x.base.base.loc;
            ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            ASRUtils::ExprStmtDuplicator duplicator(al);
            duplicator.allow_procedure_calls = true;
            Vec<ASR::dimension_t> dims;
            dims.reserve(al, n_dims);
            for( size_t i = 0; i < n_dims; i++ ) {
                duplicator.success = true;
                ASR::expr_t* source_copy = duplicator.duplicate_expr(source);
                if( !duplicator.success ) {
                    return;
                }
                ASR::dimension_t dim;
                dim.loc = loc;
                dim.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                    al, loc, 1, int_type, ASR::integerbozType::Decimal));
                dim.m_length = ASRUtils::EXPR(ASR::make_ArraySize_t(al, loc,
                    source_copy, ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                        al, loc, i + 1, int_type, ASR::integerbozType::Decimal)),
                    int_type, nullptr));
                dims.push_back(al, dim);
            }
            ExplicitShapeInquiryResolver resolver(al);
            ASR::dimension_t* resolved = resolver.resolve(dims.p, dims.size());
            if( resolved == nullptr ||
                !ASRUtils::is_dimension_dependent_only_on_arguments(
                    resolved, dims.size(), false, true) ) {
                return;
            }
            insert_allocate(loc, x.m_target, dims.p, dims.size());
            explicitly_allocated.insert(sym);
        }
};

// A promoted result variable changes the function's signature, so the type
// every call to it reports has to be recomputed from the new signature.
class FixPromotedResultCalls:
    public ASR::CallReplacerOnExpressionsVisitor<FixPromotedResultCalls> {
    public:

        Allocator& al;
        const std::set<ASR::symbol_t*>& promoted_result_functions;

        FixPromotedResultCalls(Allocator& al_,
            const std::set<ASR::symbol_t*>& promoted_result_functions_):
            al(al_), promoted_result_functions(promoted_result_functions_) {}

        void visit_FunctionCall(const ASR::FunctionCall_t& x) {
            ASR::CallReplacerOnExpressionsVisitor<
                FixPromotedResultCalls>::visit_FunctionCall(x);
            ASR::symbol_t* fn = ASRUtils::symbol_get_past_external(x.m_name);
            if( promoted_result_functions.count(fn) == 0 ) {
                return;
            }
            ASR::FunctionType_t* ftype = ASRUtils::get_FunctionType(fn);
            if( ftype->m_return_var_type == nullptr ) {
                return;
            }
            // The bounds of the copy are set below.
            ASR::ttype_t* return_type = ASRUtils::duplicate_type_mutable(
                al, ftype->m_return_var_type);
            ASR::dimension_t* dims = nullptr;
            size_t n_dims = ASRUtils::extract_dimensions_from_ttype(
                return_type, dims);
            // The extents of the result come from the actual arguments. Take
            // them from the argument itself rather than from a physical cast
            // of it, so that the result type carries no cast of its own.
            Vec<ASR::call_arg_t> shape_args;
            shape_args.reserve(al, x.n_args);
            for( size_t i = 0; i < x.n_args; i++ ) {
                ASR::call_arg_t shape_arg = x.m_args[i];
                if( shape_arg.m_value ) {
                    shape_arg.m_value = ASRUtils::get_past_array_physical_cast(
                        shape_arg.m_value);
                }
                shape_args.push_back(al, shape_arg);
            }
            ASRUtils::ReplaceFunctionParamWithArg replacer(
                al, shape_args.p, shape_args.size());
            for( size_t i = 0; i < n_dims; i++ ) {
                if( dims[i].m_length ) {
                    dims[i].m_length = replacer.replace_FunctionParam_with_arg(
                        dims[i].m_length);
                }
                if( dims[i].m_start ) {
                    dims[i].m_start = replacer.replace_FunctionParam_with_arg(
                        dims[i].m_start);
                }
            }
            ASR::FunctionCall_t& xx = const_cast<ASR::FunctionCall_t&>(x);
            xx.m_type = ASR::intern_ttype_tree(al, return_type);
        }
};

// Rebuilds the signature of every function whose result variable was promoted.
inline void rebuild_promoted_signatures(Allocator& al,
    const std::set<ASR::symbol_t*>& promoted_result_functions) {
    for( ASR::symbol_t* sym: promoted_result_functions ) {
        ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(sym);
        fn->m_function_signature = ASRUtils::TYPE(
            ASRUtils::make_FunctionType_t_util(al, fn->base.base.loc,
                fn->m_args, fn->n_args, fn->m_return_var,
                ASRUtils::get_FunctionType(fn), fn->m_symtab));
    }
}

// Promotes the allocatables of GPU device code to arrays of an explicit
// shape. This is what lets the shared array_op and intrinsic_function passes
// lower device code: an array operation there expands into a loop over the
// array's extents, and a device has no runtime descriptor to read them from.
void pass_promote_device_allocatable(
    Allocator &al, ASR::TranslationUnit_t &unit,
    const PassOptions &pass_options) {
    if (!gpu_device_capabilities(pass_options).device_selected()) return;
    // An allocation can be sized from another allocatable of the routine,
    // or from a component of a derived-type local, which only has a shape
    // on entry once it is promoted or stored itself, so the promotion is
    // repeated until it promotes and stores nothing more.
    while( true ) {
        bool stored = gpu_give_struct_component_storage(al, unit);
        DeviceImplicitAllocInserter implicit_alloc(al);
        implicit_alloc.visit_TranslationUnit(unit);
        std::map<SymbolTable*, std::vector<ASR::symbol_t*>> scope2var;
        IsAllocatedCalled is_allocated_called(scope2var, true, &al);
        is_allocated_called.visit_TranslationUnit(unit);
        PromoteAllocatableToNonAllocatable promoter(al, scope2var, true);
        promoter.visit_TranslationUnit(unit);
        // What cannot be promoted because its shape is only known where
        // it is allocated -- inside a loop -- is given a buffer sized by an
        // upper bound known on entry instead.
        bool buffered = promoter.promoted_symbols.empty() &&
            gpu_bind_allocations_to_buffers(al, unit);
        if( promoter.promoted_symbols.empty() && !stored && !buffered ) {
            return;
        }
        rebuild_promoted_signatures(al, promoter.promoted_result_functions);
        FixPromotedResultCalls fix_calls(al, promoter.promoted_result_functions);
        fix_calls.visit_TranslationUnit(unit);
        FixArrayPhysicalCastVisitor fix_array_physical_cast(
            al, promoter.promoted_symbols);
        fix_array_physical_cast.visit_TranslationUnit(unit);
        FixMoveAssignment fix_move_assignment(al);
        fix_move_assignment.visit_TranslationUnit(unit);
        PassUtils::UpdateDependenciesVisitor u(al);
        u.visit_TranslationUnit(unit);
    }
}

void pass_promote_allocatable_to_nonallocatable(
    Allocator &al, ASR::TranslationUnit_t &unit,
    const PassOptions &/*pass_options*/) {
    std::map<SymbolTable*, std::vector<ASR::symbol_t*>> scope2var;
    IsAllocatedCalled is_allocated_called(scope2var);
    is_allocated_called.visit_TranslationUnit(unit);
    PromoteAllocatableToNonAllocatable promoter(al, scope2var);
    promoter.visit_TranslationUnit(unit);
    promoter.visit_TranslationUnit(unit);
    FixArrayPhysicalCastVisitor fix_array_physical_cast(al, promoter.promoted_symbols);
    fix_array_physical_cast.visit_TranslationUnit(unit);
    FixMoveAssignment fix_move_assignment(al);
    fix_move_assignment.visit_TranslationUnit(unit);
    PassUtils::UpdateDependenciesVisitor u(al);
    u.visit_TranslationUnit(unit);
}

} // namespace LCompilers
