#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/asr_builder.h>
#include <libasr/pass/array_struct_temporary.h>
#include <libasr/pass/replace_implied_do_loops.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <libasr/pass/intrinsic_array_function_registry.h>
#include <libasr/pass/symbol_expr_substitution.h>
#include <libasr/diagnostics.h>

#include <algorithm>
#include <map>
#include <memory>
#include <set>
#include <string>
#include <vector>


namespace LCompilers {

using ASR::down_cast;
using ASR::is_a;

// Whether an item of an implied-do loop is an array or references a function
// or a constructor, which array_struct_temporary evaluates into a temporary
class NeedsTemporaryVisitor: public ASR::BaseWalkVisitor<NeedsTemporaryVisitor> {
private:
    bool found = false;

public:
    NeedsTemporaryVisitor() {
        visit_compile_time_value = false;
    }

    static bool check(ASR::ImpliedDoLoop_t* idl) {
        NeedsTemporaryVisitor visitor;
        for( size_t i = 0; i < idl->n_values; i++ ) {
            visitor.check_item(idl->m_values[i]);
        }
        return visitor.found;
    }

    void check_item(ASR::expr_t* item) {
        found = found || ASRUtils::is_array(ASRUtils::expr_type(item));
        visit_expr(*item);
    }

    void visit_ImpliedDoLoop(const ASR::ImpliedDoLoop_t& x) {
        for( size_t i = 0; i < x.n_values; i++ ) {
            check_item(x.m_values[i]);
        }
    }

    void visit_FunctionCall(const ASR::FunctionCall_t& x) {
        found = found || x.m_value == nullptr;
    }

    void visit_IntrinsicArrayFunction(const ASR::IntrinsicArrayFunction_t& x) {
        found = found || x.m_value == nullptr;
    }

    void visit_ArrayConstructor(const ASR::ArrayConstructor_t& x) {
        found = found || x.m_value == nullptr;
    }

    void visit_ttype(const ASR::ttype_t& /*x*/) {}
};

class ReplaceArrayConstant: public ASR::BaseExprReplacer<ReplaceArrayConstant> {

    public:

    Allocator& al;
    Vec<ASR::stmt_t*>& pass_result;
    bool& remove_original_statement;

    SymbolTable* current_scope;
    ASR::expr_t* result_var;
    int result_counter;
    // The start of the names of temporaries. `create_var` reuses a variable
    // of the same name and type.
    std::string name_prefix;
    std::map<ASR::expr_t*, ASR::expr_t*>& resultvar2value;
    bool realloc_lhs, allocate_target;
    bool inside_where = false;
    bool assignment_realloc_lhs = false;
    bool assignment_move_allocation = false;
    const LCompilers::PassOptions& pass_options;
    // Index variables of the enclosing FORALL statements
    std::vector<ASR::symbol_t*> forall_indices;

    int get_index_kind() const {
        return pass_options.descriptor_index_64 ? 8 : 4;
    }

    // Partial sizes of an array constructor are summed and multiplied
    // together, so all of them use the index kind. Sizes are created in the
    // index kind where possible; this only converts values that are exact in
    // their own kind (dimension lengths, implied-do trip counts).
    ASR::expr_t* to_index_kind(ASR::expr_t* size) {
        ASR::ttype_t* size_type = ASRUtils::expr_type(size);
        if( ASRUtils::extract_kind_from_ttype_t(size_type) == get_index_kind() ) {
            return size;
        }
        ASRUtils::ASRBuilder builder(al, size->base.loc);
        return builder.i2i_t(size, ASRUtils::TYPE(ASR::make_Integer_t(al,
            size->base.loc, get_index_kind())));
    }

    ASR::expr_t* get_index_kind_size(ASR::expr_t* array, bool for_type) {
        return to_index_kind(ASRUtils::get_size(array, al, for_type,
            get_index_kind()));
    }

    ASR::expr_t* get_first_scalar_expr(ASR::expr_t* expr) {
        // Visitor to replace loop variable with its starting value in an expression
        class ReplaceLoopVarWithStart : public ASR::BaseExprReplacer<ReplaceLoopVarWithStart> {
        public:
            Allocator& al;
            ASR::symbol_t* loop_var_sym;
            ASR::expr_t* start_value;

            ReplaceLoopVarWithStart(Allocator& al_, ASR::symbol_t* loop_var_sym_, ASR::expr_t* start_value_)
                : al(al_), loop_var_sym(loop_var_sym_), start_value(start_value_) {}

            void replace_Var(ASR::Var_t* x) {
                if (x->m_v == loop_var_sym) {
                    *current_expr = start_value;
                }
            }
        };
        if( expr == nullptr ) {
            return nullptr;
        }
        if( ASR::is_a<ASR::ImpliedDoLoop_t>(*expr) ) {
            ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(expr);
            for( size_t i = 0; i < idl->n_values; i++ ) {
                // Replace loop variable with its starting value in the expression
                ASR::expr_t* value_expr = idl->m_values[i];
                
                // Get the loop variable symbol
                if (ASR::is_a<ASR::Var_t>(*idl->m_var)) {
                    ASR::Var_t* var = ASR::down_cast<ASR::Var_t>(idl->m_var);
                    ASR::symbol_t* loop_var_sym = var->m_v;
                    
                    // Create a copy of the expression and replace the loop var with start value
                    value_expr = ASRUtils::expr_value(value_expr);
                    if (value_expr == nullptr) {
                        value_expr = idl->m_values[i];
                    }

                    ASRUtils::ExprStmtDuplicator duplicator(al);
                    value_expr = duplicator.duplicate_expr(value_expr);
                    
                    ReplaceLoopVarWithStart replacer(al, loop_var_sym, idl->m_start);
                    replacer.current_expr = &value_expr;
                    replacer.replace_expr(value_expr);
                }
                
                ASR::expr_t* candidate = get_first_scalar_expr(value_expr);
                if( candidate != nullptr ) {
                    return candidate;
                }
            }
            return nullptr;
        } else if( ASR::is_a<ASR::ArrayConstructor_t>(*expr) ) {
            ASR::ArrayConstructor_t* arr_cons = ASR::down_cast<ASR::ArrayConstructor_t>(expr);
            for( size_t i = 0; i < arr_cons->n_args; i++ ) {
                ASR::expr_t* candidate = get_first_scalar_expr(arr_cons->m_args[i]);
                if( candidate != nullptr ) {
                    return candidate;
                }
            }
            return nullptr;
        } else if( ASR::is_a<ASR::ArrayConstant_t>(*expr) ) {
            ASR::ArrayConstant_t* arr_const = ASR::down_cast<ASR::ArrayConstant_t>(expr);
            int64_t array_size = ASRUtils::get_fixed_size_of_array(arr_const->m_type);
            if( array_size <= 0 ) {
                return nullptr;
            }
            return ASRUtils::fetch_ArrayConstant_value(al, arr_const, 0);
        }
        return expr;
    }

    ASR::expr_t* get_string_source_len(ASR::expr_t* expr) {
        // Derive a conservative element length without evaluating indices (e.g., trim(lines(iii)) uses declared length).
        if (!expr) return nullptr;
        if (ASR::is_a<ASR::IntrinsicElementalFunction_t>(*expr)) {
            ASR::IntrinsicElementalFunction_t* f = ASR::down_cast<ASR::IntrinsicElementalFunction_t>(expr);
            if (f->m_intrinsic_id == static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::StringTrim) && f->n_args >= 1) {
                return get_string_source_len(f->m_args[0]);
            } else if (f->m_intrinsic_id == static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::StringConcat) && f->n_args > 1) {
                ASR::expr_t* total_len = nullptr;
                for (size_t i = 0; i < f->n_args; i++) {
                    ASR::expr_t* arg_len = get_string_source_len(f->m_args[i]);
                    if (arg_len == nullptr) {
                        return nullptr;
                    }
                    if (total_len == nullptr) {
                        total_len = arg_len;
                    } else {
                        ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, expr->base.loc, 4));
                        total_len = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, expr->base.loc,
                            total_len, ASR::binopType::Add, arg_len,
                            int_type, nullptr));
                    }
                }
                return total_len;
            }
        }

        ASR::ttype_t* t = ASRUtils::expr_type(expr);
        t = ASRUtils::extract_type(t);
        if (ASR::is_a<ASR::String_t>(*t)) {
            ASR::String_t* st = ASR::down_cast<ASR::String_t>(t);
            if (st->m_len && ASRUtils::is_value_constant(st->m_len)) {
                return st->m_len;
            } else {
                return ASRUtils::EXPR(ASR::make_StringLen_t(al, expr->base.loc,
                    expr, ASRUtils::TYPE(ASR::make_Integer_t(al, expr->base.loc, 4)), nullptr));
            }
        }
        return nullptr;
    }

    ReplaceArrayConstant(Allocator& al_, Vec<ASR::stmt_t*>& pass_result_,
        bool& remove_original_statement_,
        std::map<ASR::expr_t*, ASR::expr_t*>& resultvar2value_,
        bool realloc_lhs_, bool allocate_target_,
        const LCompilers::PassOptions& pass_options_) :
    al(al_), pass_result(pass_result_),
    remove_original_statement(remove_original_statement_),
    current_scope(nullptr),
    result_var(nullptr), result_counter(0),
    resultvar2value(resultvar2value_),
    realloc_lhs(realloc_lhs_), allocate_target(allocate_target_),
    pass_options(pass_options_) {}

    // Given an array expression (e.g. elemental function call, binop on
    // arrays), return the size of the array without referencing the
    // implied-do loop variable.  We first check the expression's type for
    // explicit dimension lengths; if they are absent (DescriptorArray with
    // deferred dims) we drill into operands/arguments to find an
    // ArraySection or Var whose size can be computed from bounds alone.
    ASR::expr_t* get_array_expr_size(ASR::expr_t* expr) {
        expr = ASRUtils::get_past_array_physical_cast(expr);
        ASR::ttype_t* type = ASRUtils::type_get_past_allocatable(
            ASRUtils::type_get_past_pointer(ASRUtils::expr_type(expr)));

        // Fixed-size arrays: known at compile time
        if( ASRUtils::is_fixed_size_array(type) ) {
            return make_ConstantWithKind(make_IntegerConstant_t, make_Integer_t,
                ASRUtils::get_fixed_size_of_array(type), get_index_kind(),
                expr->base.loc);
        }

        // If the type carries explicit dimension lengths, compute the
        // product directly — these typically reference ArrayBound on the
        // original arrays and do NOT reference the loop variable.
        ASR::dimension_t* m_dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, m_dims);
        if( n_dims > 0 && m_dims[0].m_length != nullptr ) {
            // An extent is zero if the upper bound is below the lower bound
            auto extent = [&](size_t d) {
                return to_index_kind(ASRUtils::Max::create_extent(al,
                    m_dims[d].m_length));
            };
            ASR::expr_t* size = extent(0);
            for( size_t d = 1; d < n_dims; d++ ) {
                if( m_dims[d].m_length == nullptr ) break;
                ASRUtils::ASRBuilder b(al, expr->base.loc);
                size = b.Mul(size, extent(d));
            }
            return size;
        }

        // Otherwise, find the first array operand whose size is
        // representable without the loop variable. Prefer non-broadcast
        // array operands because RemoveArrayProcessingNodeVisitor strips
        // ArrayBroadcast back to its scalar operand in array_struct_temporary.
        auto first_array_arg = [&](ASR::expr_t** args, size_t n) -> ASR::expr_t* {
            for( size_t j = 0; j < n; j++ ) {
                if( args[j] ) {
                    ASR::expr_t* inner = ASRUtils::get_past_array_physical_cast(args[j]);
                    if( ASRUtils::is_array(ASRUtils::expr_type(inner)) &&
                        !ASR::is_a<ASR::ArrayBroadcast_t>(*inner) ) {
                        return args[j];
                    }
                }
            }
            for( size_t j = 0; j < n; j++ ) {
                if( args[j] && ASRUtils::is_array(ASRUtils::expr_type(args[j])) ) {
                    return args[j];
                }
            }
            return nullptr;
        };

        if( ASR::is_a<ASR::ArrayBroadcast_t>(*expr) ) {
            auto* bc = ASR::down_cast<ASR::ArrayBroadcast_t>(expr);
            if( ASRUtils::is_array(ASRUtils::expr_type(bc->m_array)) ) {
                ASR::expr_t* r = get_array_expr_size(bc->m_array);
                if( r ) return r;
            }
            if( bc->m_shape && ASR::is_a<ASR::IntrinsicArrayFunction_t>(*bc->m_shape) ) {
                auto* af = ASR::down_cast<ASR::IntrinsicArrayFunction_t>(bc->m_shape);
                if( af->m_arr_intrinsic_id == static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Shape) &&
                    af->n_args >= 1 && ASRUtils::is_array(ASRUtils::expr_type(af->m_args[0])) ) {
                    ASR::expr_t* r = get_array_expr_size(af->m_args[0]);
                    if( r ) return r;
                }
            }
        } else if( ASR::is_a<ASR::FunctionCall_t>(*expr) ) {
            ASR::FunctionCall_t* fc = ASR::down_cast<ASR::FunctionCall_t>(expr);
            for( size_t pass = 0; pass < 2; pass++ ) {
                for( size_t j = 0; j < fc->n_args; j++ ) {
                    ASR::expr_t* arg = fc->m_args[j].m_value;
                    if( !arg ) continue;
                    ASR::expr_t* inner = ASRUtils::get_past_array_physical_cast(arg);
                    if( !ASRUtils::is_array(ASRUtils::expr_type(inner)) ) continue;
                    if( pass == 0 && ASR::is_a<ASR::ArrayBroadcast_t>(*inner) ) continue;
                    ASR::expr_t* r = get_array_expr_size(arg);
                    if( r ) return r;
                }
            }
        } else if( ASR::is_a<ASR::IntrinsicElementalFunction_t>(*expr) ) {
            auto* ef = ASR::down_cast<ASR::IntrinsicElementalFunction_t>(expr);
            ASR::expr_t* a = first_array_arg(ef->m_args, ef->n_args);
            if( a ) { ASR::expr_t* r = get_array_expr_size(a); if( r ) return r; }
        } else if( ASRUtils::is_binop_expr(expr) ) {
            ASR::expr_t* ops[2] = {
                ASRUtils::extract_member_from_binop(expr, 0),
                ASRUtils::extract_member_from_binop(expr, 1)
            };
            ASR::expr_t* a = first_array_arg(ops, 2);
            if( a ) { ASR::expr_t* r = get_array_expr_size(a); if( r ) return r; }
        } else if( ASRUtils::is_unaryop_expr(expr) ) {
            ASR::expr_t* r = get_array_expr_size(ASRUtils::extract_member_from_unaryop(expr));
            if( r ) return r;
        } else if( ASR::is_a<ASR::Cast_t>(*expr) ) {
            auto* c = ASR::down_cast<ASR::Cast_t>(expr);
            if( ASRUtils::is_array(ASRUtils::expr_type(c->m_arg)) ) {
                ASR::expr_t* r = get_array_expr_size(c->m_arg);
                if( r ) return r;
            }
        } else if( ASR::is_a<ASR::ComplexRe_t>(*expr) ) {
            auto* c = ASR::down_cast<ASR::ComplexRe_t>(expr);
            if( ASRUtils::is_array(ASRUtils::expr_type(c->m_arg)) ) {
                ASR::expr_t* r = get_array_expr_size(c->m_arg);
                if( r ) return r;
            }
        } else if( ASR::is_a<ASR::ComplexIm_t>(*expr) ) {
            auto* c = ASR::down_cast<ASR::ComplexIm_t>(expr);
            if( ASRUtils::is_array(ASRUtils::expr_type(c->m_arg)) ) {
                ASR::expr_t* r = get_array_expr_size(c->m_arg);
                if( r ) return r;
            }
        }

        // Leaf array expressions (ArraySection, Var, etc.)
        return get_index_kind_size(expr, false);
    }

    // The number of elements of `implied_doloop`; `stmts` and `clamp` as for
    // ASRUtils::get_ImpliedDoLoop_size.
    ASR::expr_t* get_ImpliedDoLoop_size(ASR::ImpliedDoLoop_t* implied_doloop,
            ASRUtils::ArraySizeStatements* stmts, bool clamp) {
        const Location& loc = implied_doloop->base.base.loc;
        ASRUtils::ASRBuilder builder(al, loc);
        ASR::expr_t* start = implied_doloop->m_start;
        ASR::expr_t* end = implied_doloop->m_end;
        ASR::expr_t* d = implied_doloop->m_increment;
        ASR::expr_t* implied_doloop_size = nullptr;
        // As in ASRUtils::get_triplet_extent, the trip count is computed in
        // the widest of the loop and index kinds; only the resulting sizes
        // are converted to the index kind.
        int kind = std::max(get_index_kind(), std::max(
            ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(start)),
            ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(end))));
        if( d != nullptr ) {
            kind = std::max(kind, ASRUtils::extract_kind_from_ttype_t(
                ASRUtils::expr_type(d)));
        }
        ASR::ttype_t* trip_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, kind));
        if( ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(end)) != kind ) {
            end = builder.i2i_t(end, trip_type);
        }
        start = builder.i2i_t(start, trip_type);
        if( d == nullptr ) {
            implied_doloop_size = ASRUtils::compute_length_from_start_end(al, start, end);
        } else if( clamp ) {
            // max(0, (end - start + step) / step), as in
            // ASRUtils::get_ImpliedDoLoop_size.
            d = builder.i2i_t(d, trip_type);
            implied_doloop_size = ASRUtils::compute_length_from_start_end_step(
                al, start, end, d);
        } else {
            d = builder.i2i_t(d, trip_type);
            implied_doloop_size = builder.Add(builder.Div(
                builder.Sub(end, start), d),
                builder.i_t(1, trip_type));
        }
        if( clamp ) {
            implied_doloop_size = ASRUtils::Max::create_extent(al, implied_doloop_size);
        }
        int64_t const_elements = 0;
        ASR::expr_t* implied_doloop_size_ = nullptr;
        // The number of elements of one iteration, `const_elements` and
        // `implied_doloop_size_` (nullptr if there are none). False if the
        // size of a nested loop or constructor can only be computed with
        // statements and `iteration_stmts` is nullptr.
        auto iteration_size = [&](ASRUtils::ArraySizeStatements* iteration_stmts,
                bool clamp_sizes) -> bool {
            const_elements = 0;
            implied_doloop_size_ = nullptr;
            for( size_t i = 0; i < implied_doloop->n_values; i++ ) {
                if( ASR::is_a<ASR::ImpliedDoLoop_t>(*implied_doloop->m_values[i]) ) {
                    ASR::expr_t* idl_size = get_ImpliedDoLoop_size(
                        ASR::down_cast<ASR::ImpliedDoLoop_t>(implied_doloop->m_values[i]),
                        iteration_stmts, clamp_sizes);
                    if( idl_size == nullptr ) {
                        return false;
                    }
                    if( implied_doloop_size_ == nullptr ) {
                        implied_doloop_size_ = idl_size;
                    } else {
                        implied_doloop_size_ = builder.Add(idl_size,
                            implied_doloop_size_);
                    }
                } else if( ASR::is_a<ASR::ArrayConstructor_t>(*implied_doloop->m_values[i]) ) {
                    bool is_alloc_inner = false;
                    ASR::expr_t* ac_size = get_ArrayConstructor_size(
                        ASR::down_cast<ASR::ArrayConstructor_t>(implied_doloop->m_values[i]),
                        is_alloc_inner, iteration_stmts, clamp_sizes);
                    if( ac_size == nullptr ) {
                        return false;
                    }
                    if( implied_doloop_size_ == nullptr ) {
                        implied_doloop_size_ = ac_size;
                    } else {
                        implied_doloop_size_ = builder.Add(ac_size, implied_doloop_size_);
                    }
                } else {
                    ASR::ttype_t* element_type = ASRUtils::type_get_past_allocatable(
                        ASRUtils::type_get_past_pointer(
                            ASRUtils::expr_type(implied_doloop->m_values[i])));
                    if( ASRUtils::is_array(element_type) ) {
                        if( ASRUtils::is_fixed_size_array(element_type) ) {
                            const_elements += ASRUtils::get_fixed_size_of_array(element_type);
                        } else {
                            ASR::expr_t* element_array_size = to_index_kind(
                                get_array_expr_size(implied_doloop->m_values[i]));
                            // Passes replace expressions in place, so the size
                            // does not share any with the value.
                            ASRUtils::ExprStmtDuplicator duplicator(al);
                            element_array_size = duplicator.duplicate_expr(
                                element_array_size);
                            if( implied_doloop_size_ == nullptr ) {
                                implied_doloop_size_ = element_array_size;
                            } else {
                                implied_doloop_size_ = builder.Add(element_array_size,
                                    implied_doloop_size_);
                            }
                        }
                    } else {
                        const_elements += 1;
                    }
                }
            }
            return true;
        };
        bool sized = iteration_size(nullptr, clamp);

        ASR::symbol_t* loop_var_sym = nullptr;
        if (ASR::is_a<ASR::Var_t>(*implied_doloop->m_var)) {
            loop_var_sym = ASR::down_cast<ASR::Var_t>(implied_doloop->m_var)->m_v;
        }
        // The size of a value can depend on the variable, as in `(a(i:), i = 1, n)`:
        // a loop then counts the elements. A nested size that needs
        // statements is taken to depend on it: its statements are put in the
        // loop that counts the elements.
        bool inner_depends_on_var = (loop_var_sym != nullptr && (!sized ||
            (implied_doloop_size_ != nullptr &&
             ASRUtils::expr_references_symbol(implied_doloop_size_, loop_var_sym))));

        if (inner_depends_on_var) {
            if (stmts == nullptr) {
                return nullptr;
            }
            ASR::ttype_t* index_type = ASRUtils::TYPE(ASR::make_Integer_t(al,
                loc, get_index_kind()));
            return ASRUtils::count_ImpliedDoLoop_elements(al, implied_doloop,
                index_type, *stmts, [&](ASRUtils::ArraySizeStatements& body) {
                    [[maybe_unused]] bool iteration_sized = iteration_size(&body, true);
                    LCOMPILERS_ASSERT(iteration_sized);
                    ASR::expr_t* scalars = make_ConstantWithKind(
                        make_IntegerConstant_t, make_Integer_t, const_elements,
                        get_index_kind(), loc);
                    if( implied_doloop_size_ == nullptr ) {
                        return scalars;
                    }
                    return const_elements > 0 ? builder.Add(scalars,
                        implied_doloop_size_) : implied_doloop_size_;
                });
        } else {
            if( !sized ) {
                if( stmts == nullptr ) {
                    return nullptr;
                }
                iteration_size(stmts, clamp);
            }
            implied_doloop_size = to_index_kind(implied_doloop_size);
            int index_kind = get_index_kind();
            if( const_elements > 0 ) {
                if( implied_doloop_size_ == nullptr ) {
                    implied_doloop_size_ = make_ConstantWithKind(make_IntegerConstant_t,
                        make_Integer_t, const_elements, index_kind, loc);
                } else {
                    implied_doloop_size_ = builder.Add(
                        make_ConstantWithKind(make_IntegerConstant_t,
                            make_Integer_t, const_elements, index_kind, loc),
                        implied_doloop_size_);
                }
            }
            if( implied_doloop_size_ ) {
                implied_doloop_size = builder.Mul(implied_doloop_size_, implied_doloop_size);
            }
        }
        return implied_doloop_size;
    }

    size_t get_constant_ArrayConstant_size(ASR::ArrayConstant_t* x) {
        return ASRUtils::get_fixed_size_of_array(x->m_type);
    }

    // The number of elements of `x`; `stmts` and `clamp` as for
    // ASRUtils::get_ImpliedDoLoop_size.
    ASR::expr_t* get_ArrayConstructor_size(ASR::ArrayConstructor_t* x, bool& is_allocatable,
            ASRUtils::ArraySizeStatements* stmts, bool clamp) {
        ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, x->base.base.loc, get_index_kind()));
        ASR::expr_t* array_size = nullptr;
        int64_t constant_size = 0;
        const Location& loc = x->base.base.loc;
        ASRUtils::ASRBuilder builder(al, loc);
        for( size_t i = 0; i < x->n_args; i++ ) {
            ASR::expr_t* element = x->m_args[i];
            if( ASR::is_a<ASR::ArrayConstant_t>(*element) ) {
                if( ASRUtils::is_value_constant(element) ) {
                    constant_size += get_constant_ArrayConstant_size(
                        ASR::down_cast<ASR::ArrayConstant_t>(element));
                } else {
                    ASR::expr_t* element_array_size = get_ArrayConstant_size(
                        ASR::down_cast<ASR::ArrayConstant_t>(element));
                    if( array_size == nullptr ) {
                        array_size = element_array_size;
                    } else {
                        array_size = builder.Add(array_size,
                                        element_array_size);
                    }
                }
            } else if( ASR::is_a<ASR::ArrayConstructor_t>(*element) ) {
                ASR::expr_t* element_array_size = get_ArrayConstructor_size(
                    ASR::down_cast<ASR::ArrayConstructor_t>(element), is_allocatable,
                    stmts, clamp);
                if( element_array_size == nullptr ) {
                    return nullptr;
                }
                if( array_size == nullptr ) {
                    array_size = element_array_size;
                } else {
                    array_size = builder.Add(array_size,
                                    element_array_size);
                }
            } else if ( ASR::is_a<ASR::ArrayItem_t>(*element) ) {
                ASR::ArrayItem_t* array_item = ASR::down_cast<ASR::ArrayItem_t>(element);
                if ( ASR::is_a<ASR::Array_t>(*array_item->m_type) ) {
                    if ( ASRUtils::is_fixed_size_array(array_item->m_type) ) {
                        ASR::Array_t* array_type = ASR::down_cast<ASR::Array_t>(array_item->m_type);
                        constant_size += ASRUtils::get_fixed_size_of_array(array_type->m_dims, array_type->n_dims);
                    } else {
                        ASR::expr_t* element_array_size = get_index_kind_size(element, false);
                        if( array_size == nullptr ) {
                            array_size = element_array_size;
                        } else {
                            array_size = builder.Add(array_size,
                                            element_array_size);
                        }
                    }
                } else {
                    constant_size += 1;
                }
            } else if( ASR::is_a<ASR::Var_t>(*element) ) {
                ASR::ttype_t* element_type = ASRUtils::type_get_past_allocatable(
                    ASRUtils::expr_type(element));
                if( ASRUtils::is_array(element_type) ) {
                    if( ASRUtils::is_fixed_size_array(element_type) ) {
                        ASR::dimension_t* m_dims = nullptr;
                        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(element_type, m_dims);
                        constant_size += ASRUtils::get_fixed_size_of_array(m_dims, n_dims);
                    } else {
                        ASR::expr_t* element_array_size = get_index_kind_size(element, true);
                        if( array_size == nullptr ) {
                            array_size = element_array_size;
                        } else {
                            array_size = builder.Add(array_size,
                                            element_array_size);
                        }
                    }
                } else {
                    constant_size += 1;
                }
            } else if( ASR::is_a<ASR::ImpliedDoLoop_t>(*element) ) {
                ASR::expr_t* implied_doloop_size = get_ImpliedDoLoop_size(
                    ASR::down_cast<ASR::ImpliedDoLoop_t>(element), stmts, clamp);
                if( implied_doloop_size == nullptr ) {
                    return nullptr;
                }
                if( array_size ) {
                    array_size = builder.Add(implied_doloop_size, array_size);
                } else {
                    array_size = implied_doloop_size;
                }
            } else if( ASR::is_a<ASR::ArraySection_t>(*element) ) {
                ASR::ArraySection_t* array_section_t = ASR::down_cast<ASR::ArraySection_t>(element);
                ASR::expr_t* array_section_size = nullptr;
                for( size_t j = 0; j < array_section_t->n_args; j++ ) {
                    ASR::expr_t* start = array_section_t->m_args[j].m_left;
                    ASR::expr_t* end = array_section_t->m_args[j].m_right;
                    ASR::expr_t* d = array_section_t->m_args[j].m_step;
                    if( d == nullptr ) {
                        continue;
                    }
                    ASR::expr_t* dim_size = ASRUtils::get_triplet_extent(al,
                        loc, start, end, d, int_type, clamp);
                    if( array_section_size == nullptr ) {
                        array_section_size = dim_size;
                    } else {
                        array_section_size = builder.Mul(array_section_size, dim_size);
                    }
                }
                if( array_size == nullptr ) {
                    array_size = array_section_size;
                } else {
                    array_size = builder.Add(array_section_size, array_size);
                }
            } else if( ASR::is_a<ASR::IntrinsicElementalFunction_t>(*element) &&
                       ASRUtils::is_array(ASRUtils::expr_type(element)) ) {
                ASR::IntrinsicElementalFunction_t* intrinsic_element_t = ASR::down_cast<ASR::IntrinsicElementalFunction_t>(element);
                if( ASRUtils::is_fixed_size_array(intrinsic_element_t->m_type) ) {
                    constant_size += ASRUtils::get_fixed_size_of_array(intrinsic_element_t->m_type);
                } else {
                    ASR::expr_t* element_array_size = get_index_kind_size(element, false);
                    if( array_size == nullptr ) {
                        array_size = element_array_size;
                    } else {
                        array_size = builder.Add(array_size,
                                        element_array_size);
                    }
                }
            } else if( ASR::is_a<ASR::FunctionCall_t>(*element)  &&
                       ASRUtils::is_array(ASRUtils::expr_type(element)) ) {
                ASR::FunctionCall_t* fc_element_t = ASR::down_cast<ASR::FunctionCall_t>(element);
                if( ASRUtils::is_fixed_size_array(fc_element_t->m_type) ) {
                    constant_size += ASRUtils::get_fixed_size_of_array(fc_element_t->m_type);
                } else {
                    ASR::expr_t* element_array_size = get_index_kind_size(element, false);
                    if( array_size == nullptr ) {
                        array_size = element_array_size;
                    } else {
                        array_size = builder.Add(array_size,
                                        element_array_size);
                    }
                }
            } else if( ASR::is_a<ASR::IntrinsicArrayFunction_t>(*element)  &&
                       ASRUtils::is_array(ASRUtils::expr_type(element)) ) {
                ASR::IntrinsicArrayFunction_t* intrinsic_element_t = ASR::down_cast<ASR::IntrinsicArrayFunction_t>(element);
                if( ASRUtils::is_fixed_size_array(intrinsic_element_t->m_type) ) {
                    constant_size += ASRUtils::get_fixed_size_of_array(intrinsic_element_t->m_type);
                } else {
                    ASR::expr_t* element_array_size = get_index_kind_size(element, false);
                    if( array_size == nullptr ) {
                        array_size = element_array_size;
                    } else {
                        array_size = builder.Add(array_size,
                                        element_array_size);
                    }
                }
            } else if( (ASR::is_a<ASR::RealBinOp_t>(*element) || ASR::is_a<ASR::IntegerBinOp_t>(*element) ||
                       ASR::is_a<ASR::RealUnaryMinus_t>(*element) || ASR::is_a<ASR::IntegerUnaryMinus_t>(*element)) &&
                       ASRUtils::is_array(ASRUtils::expr_type(element)) ) {
                ASR::ttype_t* arr_type = ASRUtils::expr_type(element);
                if( ASRUtils::is_fixed_size_array(arr_type) ) {
                    constant_size += ASRUtils::get_fixed_size_of_array(arr_type);
                } else {
                    ASR::expr_t* element_array_size = get_index_kind_size(element, false);
                    if( array_size == nullptr ) {
                        array_size = element_array_size;
                    } else {
                        array_size = builder.Add(array_size,
                                        element_array_size);
                    }
                }
            } else if (ASR::is_a<ASR::ImpliedDoLoop_t>(*element)) {
                ASR::expr_t* implied_doloop_size = ASRUtils::get_ImpliedDoLoop_size(al,
                    ASR::down_cast<ASR::ImpliedDoLoop_t>(element));
                if (array_size) {
                    array_size = builder.Add(implied_doloop_size, array_size);
                } else {
                    array_size = implied_doloop_size;
                }
            } else {
                ASR::ttype_t* element_type = ASRUtils::type_get_past_allocatable(
                    ASRUtils::type_get_past_pointer(ASRUtils::expr_type(element)));
                if( ASRUtils::is_array(element_type) ) {
                    if( ASRUtils::is_fixed_size_array(element_type) ) {
                        constant_size += ASRUtils::get_fixed_size_of_array(element_type);
                    } else {
                        ASR::expr_t* element_array_size = get_index_kind_size(element, false);
                        if( array_size == nullptr ) {
                            array_size = element_array_size;
                        } else {
                            array_size = builder.Add(array_size, element_array_size);
                        }
                    }
                } else {
                    constant_size += 1;
                }
            }
        }
        ASR::expr_t* constant_size_asr = nullptr;
        if (constant_size == 0 && array_size == nullptr) {
            constant_size = ASRUtils::get_fixed_size_of_array(x->m_type);
        }
        if( constant_size > 0 ) {
            constant_size_asr = make_ConstantWithType(make_IntegerConstant_t,
                                    constant_size, int_type, x->base.base.loc);
            if( array_size == nullptr ) {
                return constant_size_asr;
            }
        }
        if( constant_size_asr ) {
            array_size = builder.Add(array_size, constant_size_asr);
        }
        is_allocatable = true;
        if( array_size == nullptr ) {
            array_size = make_ConstantWithKind(make_IntegerConstant_t,
                make_Integer_t, 0, get_index_kind(), x->base.base.loc);
        }
        return array_size;
    }

    ASR::expr_t* get_ArrayConstant_size(ASR::ArrayConstant_t* x) {
        ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, x->base.base.loc, get_index_kind()));
        return make_ConstantWithType(make_IntegerConstant_t,
                ASRUtils::get_fixed_size_of_array(x->m_type), int_type, x->base.base.loc);
    }

    void replace_ImpliedDoLoop(ASR::ImpliedDoLoop_t* /*x*/) {
        // Do not descend into ImpliedDoLoop, as it has its own scope for loop variables.
        // Any ArrayConstructor inside will be handled by create_do_loop during ImpliedDoLoop expansion.
    }

    bool depends_on_forall_index(ASR::expr_t* x) {
        for (ASR::symbol_t* index: forall_indices) {
            if (ASRUtils::expr_references_symbol(x, index)) {
                return true;
            }
        }
        return false;
    }

    // Whether the constructor's string length may differ from the target's
    bool string_length_may_differ(ASR::ttype_t* target_type,
            ASR::ttype_t* constructor_type) {
        ASR::ttype_t* target_elem = ASRUtils::extract_type(target_type);
        ASR::ttype_t* constructor_elem = ASRUtils::extract_type(constructor_type);
        if (!ASR::is_a<ASR::String_t>(*target_elem) ||
                !ASR::is_a<ASR::String_t>(*constructor_elem)) {
            return false;
        }
        ASR::expr_t* target_len = ASR::down_cast<ASR::String_t>(target_elem)->m_len;
        ASR::expr_t* constructor_len =
            ASR::down_cast<ASR::String_t>(constructor_elem)->m_len;
        if (constructor_len == nullptr) {
            return false;
        }
        int64_t target_len_value = -1, constructor_len_value = -1;
        return !(target_len &&
            ASRUtils::extract_value(ASRUtils::expr_value(target_len), target_len_value) &&
            ASRUtils::extract_value(ASRUtils::expr_value(constructor_len),
                constructor_len_value) &&
            target_len_value == constructor_len_value);
    }

    bool is_assumed_length_string(ASR::ttype_t* type) {
        ASR::ttype_t* elem = ASRUtils::extract_type(type);
        return ASR::is_a<ASR::String_t>(*elem) &&
            ASR::down_cast<ASR::String_t>(elem)->m_len_kind ==
                ASR::string_length_kindType::AssumedLength;
    }

    // Whether `len` uses the variable of an implied-do loop in `values`
    bool uses_implied_do_variable(ASR::expr_t* len, ASR::expr_t** values,
            size_t n_values) {
        for (size_t i = 0; i < n_values; i++) {
            if (values[i] == nullptr || !ASR::is_a<ASR::ImpliedDoLoop_t>(*values[i])) {
                continue;
            }
            ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(values[i]);
            if ((ASR::is_a<ASR::Var_t>(*idl->m_var) && ASRUtils::expr_references_symbol(
                    len, ASR::down_cast<ASR::Var_t>(idl->m_var)->m_v)) ||
                    uses_implied_do_variable(len, idl->m_values, idl->n_values)) {
                return true;
            }
        }
        return false;
    }

    // Maps the variable of each implied-do loop in `values` to the value it
    // has in the first iteration: its start, with the variables of the
    // enclosing loops replaced by their first values
    void collect_implied_do_first_values(ASR::expr_t** values, size_t n_values,
            std::map<ASR::symbol_t*, ASR::expr_t*>& first_values) {
        for (size_t i = 0; i < n_values; i++) {
            if (values[i] == nullptr || !ASR::is_a<ASR::ImpliedDoLoop_t>(*values[i])) {
                continue;
            }
            ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(values[i]);
            if (ASR::is_a<ASR::Var_t>(*idl->m_var)) {
                ASR::symbol_t* var = ASR::down_cast<ASR::Var_t>(idl->m_var)->m_v;
                if (first_values.find(var) == first_values.end()) {
                    ASRUtils::ExprStmtDuplicator duplicator(al);
                    ASR::expr_t* start = duplicator.duplicate_expr(idl->m_start);
                    AssociateVarResolver resolver(al, first_values);
                    resolver.current_expr = &start;
                    resolver.replace_expr(start);
                    first_values[var] = start;
                }
            }
            collect_implied_do_first_values(idl->m_values, idl->n_values,
                first_values);
        }
    }

    // The string length `len` of the elements of `x` evaluated for its first
    // element, with no implied-do variable in it: the temporary is allocated
    // before the loops that set these variables
    ASR::expr_t* first_element_length(ASR::expr_t* len, ASR::ArrayConstructor_t* x) {
        std::map<ASR::symbol_t*, ASR::expr_t*> first_values;
        collect_implied_do_first_values(x->m_args, x->n_args, first_values);
        ASRUtils::ExprStmtDuplicator duplicator(al);
        ASR::expr_t* first_len = duplicator.duplicate_expr(len);
        AssociateVarResolver resolver(al, first_values);
        resolver.current_expr = &first_len;
        resolver.replace_expr(first_len);
        return first_len;
    }

    // With --openmp this pass runs twice. The second run must not take the
    // temporaries of the first one, which can still be in use.
    void skip_used_result_names(const std::string& suffix) {
        while (current_scope->get_symbol("__libasr__created__var__" +
                std::to_string(result_counter) + "_" + suffix)) {
            result_counter++;
        }
    }

    bool should_defer_array_constructor_arg(ASR::expr_t* arg) {
        if( arg == nullptr ) return false;
        if( ASR::is_a<ASR::ArrayConstructor_t>(*arg) ) {
            ASR::ArrayConstructor_t* nested = ASR::down_cast<ASR::ArrayConstructor_t>(arg);
            for( size_t i = 0; i < nested->n_args; i++ ) {
                if( should_defer_array_constructor_arg(nested->m_args[i]) ) {
                    return true;
                }
            }
            return false;
        }
        if( ASR::is_a<ASR::ImpliedDoLoop_t>(*arg) ) {
            return false;
        }
        ASR::ttype_t* arg_type = ASRUtils::expr_type(arg);
        if( !ASRUtils::is_array(arg_type) ) {
            return false;
        }
        if( ASR::is_a<ASR::FunctionCall_t>(*arg) ||
            ASR::is_a<ASR::IntrinsicElementalFunction_t>(*arg) ||
            ASR::is_a<ASR::IntrinsicArrayFunction_t>(*arg) ) {
            return true;
        }
        ASR::expr_t* inner = ASRUtils::get_past_array_physical_cast(arg);
        while( ASR::is_a<ASR::Cast_t>(*inner) &&
               ASRUtils::is_array(ASRUtils::expr_type(
                   ASR::down_cast<ASR::Cast_t>(inner)->m_arg)) ) {
            inner = ASRUtils::get_past_array_physical_cast(
                ASR::down_cast<ASR::Cast_t>(inner)->m_arg);
        }
        // An element of an array component of an array, as in `w(2:3)%u(1)`,
        // is shaped like `w(2:3)`. array_struct_temporary copies it.
        if( ASR::is_a<ASR::ArrayItem_t>(*inner) &&
            ASRUtils::struct_base_lending_shape(
                ASR::down_cast<ASR::ArrayItem_t>(inner)) != nullptr ) {
            return true;
        }
        // For rank >= 2 array expressions that are not directly indexable
        // (e.g. unary minus `-b`, binary ops `a * 2.0`), PassUtils::visit_ArrayConstructor
        // cannot index them directly with ArrayItem. Defer to array_struct_temporary
        // + array_op which materialize them into a temporary variable first.
        if( ASRUtils::extract_n_dims_from_ttype(arg_type) > 1 ) {
            if( !ASR::is_a<ASR::Var_t>(*inner) &&
                !ASR::is_a<ASR::ArrayConstant_t>(*inner) &&
                !ASR::is_a<ASR::ArraySection_t>(*inner) &&
                !ASR::is_a<ASR::ArrayItem_t>(*inner) &&
                !ASR::is_a<ASR::StructInstanceMember_t>(*inner) ) {
                return true;
            }
        }
        return false;
    }

    // Replaces each implied-do loop with an item that needs a temporary in
    // the constructor `x`, which is left to array_struct_temporary, by a
    // temporary. That pass evaluates such an item once, in front of the
    // loop, where the variable of the loop is not defined. The constructors
    // in the other items are replaced for the same reason.
    void replace_loops_with_array_items(ASR::ArrayConstructor_t* x) {
        for( size_t i = 0; i < x->n_args; i++ ) {
            if( ASR::is_a<ASR::ArrayConstructor_t>(*x->m_args[i]) ) {
                replace_loops_with_array_items(
                    ASR::down_cast<ASR::ArrayConstructor_t>(x->m_args[i]));
                continue;
            }
            if( !ASR::is_a<ASR::ImpliedDoLoop_t>(*x->m_args[i]) ) {
                // The constructors in the operands or arguments of the item
                ASR::expr_t** current_expr_copy = current_expr;
                bool allocate_target_copy = allocate_target;
                current_expr = &(x->m_args[i]);
                allocate_target = false;
                self().replace_expr(x->m_args[i]);
                allocate_target = allocate_target_copy;
                current_expr = current_expr_copy;
                continue;
            }
            if( !NeedsTemporaryVisitor::check(ASR::down_cast<ASR::ImpliedDoLoop_t>(x->m_args[i])) ) {
                continue;
            }
            Vec<ASR::expr_t*> args;
            args.reserve(al, 1);
            args.push_back(al, x->m_args[i]);
            ASR::expr_t* loop = ASRUtils::EXPR(ASR::make_ArrayConstructor_t(al,
                x->m_args[i]->base.loc, args.p, args.size(), x->m_type, nullptr,
                x->m_storage_format, x->m_struct_var));
            ASR::expr_t** current_expr_copy = current_expr;
            bool allocate_target_copy = allocate_target;
            current_expr = &(x->m_args[i]);
            // The target of an assignment gets the size of `x`
            allocate_target = false;
            replace_ArrayConstructor(ASR::down_cast<ASR::ArrayConstructor_t>(loop));
            allocate_target = allocate_target_copy;
            current_expr = current_expr_copy;
        }
    }

    static bool is_simple_intrinsic_element_type(ASR::ttype_t* elem_t) {
        return elem_t != nullptr && (
            ASR::is_a<ASR::Integer_t>(*elem_t) ||
            ASR::is_a<ASR::Real_t>(*elem_t) ||
            ASR::is_a<ASR::Complex_t>(*elem_t) ||
            ASR::is_a<ASR::Logical_t>(*elem_t) ||
            ASR::is_a<ASR::UnsignedInteger_t>(*elem_t));
    }

    struct InPlaceAliasChecker : public ASR::BaseWalkVisitor<InPlaceAliasChecker> {
        ASR::symbol_t* target_sym;
        bool target_is_target_or_global;
        bool references_target = false;
        bool unsafe = false;

        InPlaceAliasChecker(ASR::symbol_t* target_sym_, bool target_is_target_or_global_)
            : target_sym(target_sym_), target_is_target_or_global(target_is_target_or_global_) {
            visit_compile_time_value = false;
        }

        void visit_ttype(const ASR::ttype_t& /*x*/) {}

        void visit_FunctionCall(const ASR::FunctionCall_t& /*x*/) {
            unsafe = true;
        }

        void visit_IntrinsicImpureFunction(const ASR::IntrinsicImpureFunction_t& /*x*/) {
            unsafe = true;
        }

        void visit_Var(const ASR::Var_t& x) {
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(x.m_v);
            if (sym == target_sym) {
                references_target = true;
                return;
            }
            if (ASR::is_a<ASR::Variable_t>(*sym)) {
                ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
                // Any pointer (including ASSOCIATE names) could alias target_sym.
                if (ASRUtils::is_pointer(v->m_type)) {
                    unsafe = true;
                } else if (target_is_target_or_global && v->m_target_attr) {
                    unsafe = true;
                }
            }
        }

        void visit_StructInstanceMember(const ASR::StructInstanceMember_t& x) {
            if (ASRUtils::is_pointer(x.m_type)) {
                unsafe = true;
            }
            ASR::BaseWalkVisitor<InPlaceAliasChecker>::visit_StructInstanceMember(x);
        }
    };

    // Whether `target = [arg_0, ..., arg_{k-1}]` can be lowered directly into
    // `target` in forward index order without allocating a temporary array.
    // Self-references are only allowed as the first constructor item (`k == 0`)
    // when it is either `target` itself or a 1D slice `target(start:end:step)`
    // with compile-time constant `step >= 1`, because every read at index
    // `start + j * step` is >= the write index `lbound(target, 1) + j`.
    bool can_lower_array_constructor_in_place(ASR::ArrayConstructor_t* x, ASR::expr_t* target) {
        if (pass_options.bounds_checking || inside_where || !forall_indices.empty() ||
                assignment_move_allocation || x->n_args == 0) {
            return false;
        }
        if (target == nullptr || ASR::is_a<ASR::ImpliedDoLoop_t>(*target) ||
                resultvar2value.find(target) == resultvar2value.end() ||
                resultvar2value[target] != &(x->base)) {
            return false;
        }
        if (!ASR::is_a<ASR::Var_t>(*target)) {
            return false;
        }
        ASR::symbol_t* target_sym = ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::Var_t>(target)->m_v);
        if (!ASR::is_a<ASR::Variable_t>(*target_sym)) {
            return false;
        }
        ASR::Variable_t* target_var = ASR::down_cast<ASR::Variable_t>(target_sym);
        if (target_var->m_storage != ASR::storage_typeType::Default ||
                target_var->m_is_volatile ||
                may_be_storage_associated(target_var)) {
            return false;
        }
        ASR::ttype_t* target_type = ASRUtils::expr_type(target);
        if (!ASRUtils::is_array(target_type) ||
                ASRUtils::is_pointer(target_type) ||
                ASRUtils::is_assumed_rank_array(target_type) ||
                ASRUtils::is_simd_array(target) ||
                ASRUtils::extract_n_dims_from_ttype(target_type) != 1) {
            return false;
        }
        ASR::ttype_t* target_elem = ASRUtils::extract_type(target_type);
        ASR::ttype_t* ctor_elem = ASRUtils::extract_type(x->m_type);
        if (!is_simple_intrinsic_element_type(target_elem) ||
                !is_simple_intrinsic_element_type(ctor_elem) ||
                !ASRUtils::types_equal(target_elem, ctor_elem, nullptr, nullptr)) {
            return false;
        }
        bool target_is_target_or_global = target_var->m_target_attr ||
            (target_var->m_parent_symtab != current_scope);
        for (size_t k = 0; k < x->n_args; k++) {
            ASR::expr_t* arg = x->m_args[k];
            InPlaceAliasChecker checker(target_sym, target_is_target_or_global);
            checker.visit_expr(*arg);
            if (checker.unsafe) {
                return false;
            }
            if (!checker.references_target) {
                continue;
            }
            if (k != 0) {
                return false;
            }
            if (ASR::is_a<ASR::Var_t>(*arg)) {
                ASR::symbol_t* arg_sym = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(arg)->m_v);
                if (arg_sym != target_sym) {
                    return false;
                }
            } else if (ASR::is_a<ASR::ArraySection_t>(*arg)) {
                ASR::ArraySection_t* sec = ASR::down_cast<ASR::ArraySection_t>(arg);
                ASR::expr_t* base = ASRUtils::get_past_array_physical_cast(sec->m_v);
                if (!ASR::is_a<ASR::Var_t>(*base) ||
                        ASRUtils::symbol_get_past_external(
                            ASR::down_cast<ASR::Var_t>(base)->m_v) != target_sym) {
                    return false;
                }
                if (sec->n_args != 1 ||
                        sec->m_args[0].m_left == nullptr ||
                        sec->m_args[0].m_right == nullptr ||
                        sec->m_args[0].m_step == nullptr) {
                    return false;
                }
                for (ASR::expr_t* bound : {sec->m_args[0].m_left,
                                           sec->m_args[0].m_right,
                                           sec->m_args[0].m_step}) {
                    InPlaceAliasChecker bcheck(target_sym, target_is_target_or_global);
                    bcheck.visit_expr(*bound);
                    if (bcheck.unsafe || bcheck.references_target) {
                        return false;
                    }
                }
                int64_t step_val = 0;
                if (!ASRUtils::extract_value(
                        ASRUtils::expr_value(sec->m_args[0].m_step), step_val) ||
                        step_val < 1) {
                    return false;
                }
            } else {
                return false;
            }
        }
        return true;
    }

    void replace_ArrayConstructor(ASR::ArrayConstructor_t* x) {
        // The statements that evaluate a constructor are put in front of
        // the FORALL, where its indices are not defined. A constructor that
        // depends on them is lowered by the forall pass, when the FORALL is
        // a loop.
        if (depends_on_forall_index(&x->base)) {
            return;
        }
        // Skip ArrayConstructor replacement when any argument is a function
        // call returning an array or a rank >= 2 non-directly-addressable
        // array expression (e.g. `-b`, `a * 2.0`). The implied_do_loop pass
        // would expand these into invalid do-loops (e.g. lbound(expr, ...) or
        // ArrayItem on an expression). The downstream passes
        // (array_struct_temporary + array_op) handle these cases properly.
        // Only its implied-do loops with array items are evaluated here.
        for( size_t i = 0; i < x->n_args; i++ ) {
            if( should_defer_array_constructor_arg(x->m_args[i]) ) {
                replace_loops_with_array_items(x);
                return;
            }
        }
        if (can_lower_array_constructor_in_place(x, result_var)) {
            const Location& loc = x->base.base.loc;
            ASR::expr_t* target = result_var;
            bool needs_alloc_guard = ASRUtils::is_allocatable(ASRUtils::expr_type(target)) &&
                (realloc_lhs || assignment_realloc_lhs);

            // Replace any nested constructors inside scalar/section/item
            // arguments before lowering (with result_var cleared so nested
            // constructors do not target `target`).
            result_var = nullptr;
            for (size_t i = 0; i < x->n_args; i++) {
                if (!ASRUtils::is_array(ASRUtils::expr_type(x->m_args[i])) ||
                        ASR::is_a<ASR::ArrayItem_t>(*x->m_args[i]) ||
                        ASR::is_a<ASR::ArraySection_t>(*x->m_args[i]) ||
                        ASR::is_a<ASR::FunctionCall_t>(*x->m_args[i])) {
                    ASR::expr_t** temp = current_expr;
                    current_expr = &(x->m_args[i]);
                    self().replace_expr(x->m_args[i]);
                    current_expr = temp;
                }
            }

            if (!needs_alloc_guard) {
                PassUtils::ReplacerUtils::replace_ArrayConstructor_(al, x, target,
                    &pass_result, current_scope, false,
                    ASR::cast_kindType::IntegerToInteger, nullptr);
                remove_original_statement = true;
                result_var = target;
                return;
            }

            bool tmp_is_allocatable = false;
            ASRUtils::ArraySizeStatements size_stmts{&pass_result, current_scope};
            ASR::expr_t* ctor_size = get_ArrayConstructor_size(x, tmp_is_allocatable,
                &size_stmts, true);
            if (ctor_size != nullptr) {
                ASRUtils::ExprStmtDuplicator dup(al);
                ASRUtils::ASRBuilder builder(al, loc);
                ASR::ttype_t* int_type = ASRUtils::TYPE(
                    ASR::make_Integer_t(al, loc, get_index_kind()));
                ASR::ttype_t* bool_type = ASRUtils::TYPE(
                    ASR::make_Logical_t(al, loc, 4));

                skip_used_result_names(name_prefix + "_array_ctor_inplace_");
                ASR::expr_t* in_place_ok = PassUtils::create_var(
                    result_counter, name_prefix + "_array_ctor_inplace_",
                    loc, bool_type, al, current_scope);
                result_counter += 1;

                pass_result.push_back(al, builder.Assignment(in_place_ok, builder.logical_false()));

                Vec<ASR::expr_t*> allocated_args;
                allocated_args.reserve(al, 1);
                allocated_args.push_back(al, dup.duplicate_expr(target));
                ASR::expr_t* is_allocated = ASRUtils::EXPR(
                    ASR::make_IntrinsicImpureFunction_t(al, loc,
                        static_cast<int64_t>(ASRUtils::IntrinsicImpureFunctions::Allocated),
                        allocated_args.p, allocated_args.n, 0, bool_type, nullptr));

                ASR::expr_t* target_size = builder.ArraySize(
                    dup.duplicate_expr(target), builder.i32(1), int_type);
                ASR::expr_t* same_size = builder.Eq(target_size, dup.duplicate_expr(ctor_size));

                Vec<ASR::stmt_t*> set_true_body;
                set_true_body.reserve(al, 1);
                set_true_body.push_back(al, builder.Assignment(in_place_ok, builder.logical_true()));

                Vec<ASR::stmt_t*> alloc_check_body;
                alloc_check_body.reserve(al, 1);
                alloc_check_body.push_back(al, ASRUtils::STMT(ASR::make_If_t(
                    al, loc, nullptr, same_size,
                    set_true_body.p, set_true_body.size(), nullptr, 0)));

                pass_result.push_back(al, ASRUtils::STMT(ASR::make_If_t(
                    al, loc, nullptr, is_allocated,
                    alloc_check_body.p, alloc_check_body.size(), nullptr, 0)));

                // Fast path: fill target directly in-place.
                ASR::ArrayConstructor_t* x_fast = ASR::down_cast<ASR::ArrayConstructor_t>(
                    dup.duplicate_expr(&x->base));
                Vec<ASR::stmt_t*> then_body;
                then_body.reserve(al, 4);
                PassUtils::ReplacerUtils::replace_ArrayConstructor_(al, x_fast,
                    dup.duplicate_expr(target), &then_body, current_scope, false,
                    ASR::cast_kindType::IntegerToInteger, nullptr);

                // Slow path: allocate temporary, fill it, and assign to target.
                Vec<ASR::stmt_t*> else_body;
                else_body.reserve(al, 6);
                ASR::ttype_t* tmp_type = ASRUtils::TYPE(ASR::make_Allocatable_t(
                    al, x->m_type->base.loc,
                    ASRUtils::type_get_past_allocatable_pointer(
                        ASRUtils::duplicate_type_with_empty_dims(al, x->m_type))));
                skip_used_result_names(name_prefix + "_array_constructor_");
                ASR::expr_t* temp_var = PassUtils::create_var(
                    result_counter, name_prefix + "_array_constructor_",
                    loc, tmp_type, al, current_scope);
                result_counter += 1;

                Vec<ASR::dimension_t> tmp_dims;
                tmp_dims.reserve(al, 1);
                ASR::dimension_t dim;
                dim.loc = loc;
                dim.m_start = ASRUtils::make_IntegerConstant_util(al, loc, 1, int_type);
                dim.m_length = dup.duplicate_expr(ctor_size);
                tmp_dims.push_back(al, dim);

                Vec<ASR::expr_t*> to_dealloc;
                to_dealloc.reserve(al, 1);
                to_dealloc.push_back(al, temp_var);
                else_body.push_back(al, ASRUtils::STMT(ASR::make_ExplicitDeallocate_t(
                    al, loc, to_dealloc.p, to_dealloc.size(), nullptr, nullptr)));

                Vec<ASR::alloc_arg_t> alloc_args;
                alloc_args.reserve(al, 1);
                ASR::alloc_arg_t alloc_arg;
                alloc_arg.loc = temp_var->base.loc;
                alloc_arg.m_a = temp_var;
                alloc_arg.m_dims = tmp_dims.p;
                alloc_arg.n_dims = tmp_dims.size();
                alloc_arg.m_codims = nullptr;
                alloc_arg.n_codims = 0;
                alloc_arg.m_len_expr = nullptr;
                alloc_arg.m_type = nullptr;
                alloc_arg.m_sym_subclass = nullptr;
                alloc_args.push_back(al, alloc_arg);
                else_body.push_back(al, ASRUtils::STMT(ASR::make_Allocate_t(
                    al, loc, alloc_args.p, alloc_args.size(), nullptr, nullptr, nullptr)));

                PassUtils::ReplacerUtils::replace_ArrayConstructor_(al, x, temp_var,
                    &else_body, current_scope, false,
                    ASR::cast_kindType::IntegerToInteger, nullptr);

                else_body.push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                    al, loc, dup.duplicate_expr(target), temp_var, nullptr,
                    realloc_lhs || assignment_realloc_lhs, false)));

                pass_result.push_back(al, ASRUtils::STMT(ASR::make_If_t(
                    al, loc, nullptr, in_place_ok,
                    then_body.p, then_body.size(),
                    else_body.p, else_body.size())));

                remove_original_statement = true;
                result_var = target;
                return;
            }
            result_var = target;
        }
        const Location& loc = x->base.base.loc;
        ASR::expr_t* result_var_copy = result_var;
        bool is_result_var_fixed_size = false;
        if (result_var != nullptr && !ASR::is_a<ASR::ImpliedDoLoop_t>(*result_var) &&
            resultvar2value.find(result_var) != resultvar2value.end() &&
            resultvar2value[result_var] == &(x->base)) {
            is_result_var_fixed_size = ASRUtils::is_fixed_size_array(ASRUtils::expr_type(result_var));
        }
        if (is_result_var_fixed_size) {
            ASR::ttype_t* constructor_elem = ASRUtils::extract_type(x->m_type);
            ASR::expr_t* constructor_len = ASR::is_a<ASR::String_t>(*constructor_elem) ?
                ASR::down_cast<ASR::String_t>(constructor_elem)->m_len : nullptr;
            // A length set inside an implied-do loop cannot size the temporary
            if (!(constructor_len && uses_implied_do_variable(constructor_len,
                    x->m_args, x->n_args)) &&
                    (is_assumed_length_string(ASRUtils::expr_type(result_var)) ||
                    string_length_may_differ(ASRUtils::expr_type(result_var), x->m_type))) {
                is_result_var_fixed_size = false;
            }
        }
        ASR::ttype_t* result_type_ = nullptr;
        bool is_allocatable = false;
        // The statements that count the elements of a nested implied-do loop
        // whose values have sizes that depend on its variable go before the
        // allocation.
        ASRUtils::ArraySizeStatements size_stmts{&pass_result, current_scope};
        ASR::expr_t* array_constructor = get_ArrayConstructor_size(x, is_allocatable,
            &size_stmts, false);

        // Case: `keywords = [character(len=ii) :: value]`
        // For runtime-dependent string lengths, defer evaluation and use allocatable results with per-element runtime allocation.
        ASR::ttype_t* element_type = ASRUtils::extract_type(x->m_type);
        ASR::expr_t* declared_len_expr = nullptr;
        if (element_type && ASRUtils::is_character(*element_type)) {
            ASR::String_t* string_type = ASR::down_cast<ASR::String_t>(element_type);
            declared_len_expr = string_type->m_len;
            bool len_is_constant = ASRUtils::is_value_constant(declared_len_expr);
            if( !len_is_constant ) {
                is_allocatable = true;
            }
        }
        Vec<ASR::dimension_t> dims;
        dims.reserve(al, 1);
        ASR::dimension_t dim;
        dim.loc = loc;
        dim.m_start = ASRUtils::make_IntegerConstant_util(al, loc, 1,
                        ASRUtils::type_get_past_pointer(
                            ASRUtils::type_get_past_allocatable(
                                ASRUtils::expr_type(array_constructor))));
        dim.m_length = array_constructor;
        dims.push_back(al, dim);
        remove_original_statement = false;
        if( is_result_var_fixed_size ) {
            result_type_ = ASRUtils::expr_type(result_var);
            is_allocatable = false;
        } else {
            if( is_allocatable ) {
                result_type_ = ASRUtils::TYPE(ASR::make_Allocatable_t(al, x->m_type->base.loc,
                    ASRUtils::type_get_past_allocatable_pointer(
                        ASRUtils::duplicate_type_with_empty_dims(al, x->m_type))));
                // Always defer string length for runtime-sized strings
                if (element_type && ASRUtils::is_character(*element_type)) {
                    result_type_ = ASRUtils::with_changed<ASR::String_t>(al,
                        result_type_, [](ASR::String_t &s) {
                            s.m_len = nullptr;
                            s.m_len_kind = ASR::string_length_kindType::DeferredLength;
                        });
                }
            } else {
                result_type_ = ASRUtils::duplicate_type(al,
                    ASRUtils::type_get_past_allocatable_pointer(x->m_type), &dims);
                // Keep fixed-size type as is; allocation will handle string length.
            }
        }
        if( !is_allocatable && ASRUtils::can_be_fixed_size_local_array(result_type_) ) {
            result_type_ = ASRUtils::duplicate_type(al, result_type_, nullptr,
                ASR::array_physical_typeType::FixedSizeArray, true);
        }
        ASR::expr_t* struct_var = nullptr;
        if (x->m_struct_var) {
            struct_var = x->m_struct_var;
        } else if (x->n_args > 0 && x->m_args[0]) {
            struct_var = x->m_args[0];
        }
        skip_used_result_names(name_prefix + "_array_constructor_");
        result_var = PassUtils::create_var(result_counter, name_prefix + "_array_constructor_",
                        loc, result_type_, al, current_scope, struct_var);
        result_counter += 1;
        *current_expr = result_var;

        // Try to derive a safe element string length for allocation
        ASR::expr_t* elem_len_expr_for_alloc = nullptr;
        if (element_type && ASRUtils::is_character(*element_type)) {
            // Default to declared length if available; override with a derived source length when safe.
            elem_len_expr_for_alloc = declared_len_expr;
            if (declared_len_expr && uses_implied_do_variable(declared_len_expr,
                    x->m_args, x->n_args)) {
                elem_len_expr_for_alloc = first_element_length(declared_len_expr, x);
            }
            if (!declared_len_expr && x->n_args > 0) {
                ASR::expr_t* sample_expr_any = get_first_scalar_expr(x->m_args[0]);
                ASR::expr_t* derived_len = get_string_source_len(sample_expr_any);
                if (derived_len) elem_len_expr_for_alloc = derived_len;
            }
        }

        Vec<ASR::alloc_arg_t> alloc_args;
        alloc_args.reserve(al, 1);
        ASR::alloc_arg_t arg;
        // Prefer declared source length if available; else fall back to previously detected expr
        arg.m_len_expr = elem_len_expr_for_alloc;
        
        // If we're allocating a deferred-length string but have no length expression,
        // we cannot proceed. In this case, revert to non-deferred type.
        if (is_allocatable && element_type && ASRUtils::is_character(*element_type) && 
            !arg.m_len_expr) {
            is_allocatable = false;
            result_type_ = ASRUtils::duplicate_type(al,
                ASRUtils::type_get_past_allocatable(x->m_type), &dims);
        }
        arg.m_type = nullptr;
        arg.m_sym_subclass = nullptr;
        arg.m_dims = dims.p;
        arg.n_dims = dims.size();
        arg.m_codims = nullptr;
        arg.n_codims = 0;
        if( is_allocatable ) {
            arg.loc = result_var->base.loc;
            arg.m_a = result_var;
            alloc_args.push_back(al, arg);
            Vec<ASR::expr_t*> to_be_deallocated;
            to_be_deallocated.reserve(al, alloc_args.size());
            for( size_t i = 0; i < alloc_args.size(); i++ ) {
                to_be_deallocated.push_back(al, alloc_args.p[i].m_a);
            }
            pass_result.push_back(al, ASRUtils::STMT(ASR::make_ExplicitDeallocate_t(
                al, loc, to_be_deallocated.p, to_be_deallocated.size(), nullptr, nullptr)));
            ASR::stmt_t* allocate_stmt = ASRUtils::STMT(ASR::make_Allocate_t(
                al, loc, alloc_args.p, alloc_args.size(), nullptr, nullptr, nullptr));
            pass_result.push_back(al, allocate_stmt);
        }
        if ( allocate_target && realloc_lhs ) {
            allocate_target = false;
            arg.loc = result_var_copy->base.loc;
            arg.m_a = result_var_copy;
            alloc_args.push_back(al, arg);
            Vec<ASR::expr_t*> to_be_deallocated;
            to_be_deallocated.reserve(al, alloc_args.size());
            for( size_t i = 0; i < alloc_args.size(); i++ ) {
                to_be_deallocated.push_back(al, alloc_args.p[i].m_a);
            }
            pass_result.push_back(al, ASRUtils::STMT(ASR::make_ExplicitDeallocate_t(
                al, loc, to_be_deallocated.p, to_be_deallocated.size(), nullptr, nullptr)));
            ASR::stmt_t* allocate_stmt = ASRUtils::STMT(ASR::make_Allocate_t(
                al, loc, alloc_args.p, alloc_args.size(), nullptr, nullptr, nullptr));
            pass_result.push_back(al, allocate_stmt);
        }
        for (size_t i = 0; i < x->n_args; i++) {
            // The constructors in a scalar item, as in `[a, sum([(f(i), i=1, n)])]`,
            // are evaluated before it
            if (!ASRUtils::is_array(ASRUtils::expr_type(x->m_args[i])) ||
                    ASR::is_a<ASR::ArrayItem_t>(*x->m_args[i]) ||
                    ASR::is_a<ASR::ArraySection_t>(*x->m_args[i]) ||
                    ASR::is_a<ASR::FunctionCall_t>(*x->m_args[i])) {
                ASR::expr_t** temp = current_expr;
                current_expr = &(x->m_args[i]);
                self().replace_expr(x->m_args[i]);
                current_expr = temp;
            }
        }
        LCOMPILERS_ASSERT(result_var != nullptr);
        Vec<ASR::stmt_t*>* result_vec = &pass_result;
        PassUtils::ReplacerUtils::replace_ArrayConstructor_(al, x, result_var,
            result_vec, current_scope, false, ASR::cast_kindType::IntegerToInteger,
            nullptr);
        result_var = result_var_copy;
    }

    void replace_StructConstant(ASR::StructConstant_t* /*x*/) {
        // A StructConstant is emitted as static data, so its array
        // arguments stay constants and are never expanded into temporaries
    }

    // A rank one constant of intrinsic numeric or logical type that is the
    // whole value of an assignment is named as a named constant (parameter),
    // which backends keep as static data. Filling a temporary with it
    // instead takes code for each element, for every such assignment.
    bool is_named_array_constant(ASR::ArrayConstant_t* x, bool is_assignment_value) {
        if (!is_assignment_value || !PassUtils::is_nameable_array_constant(x)) {
            return false;
        }
        ASR::ttype_t* element_type = ASRUtils::extract_type(x->m_type);
        return ASR::is_a<ASR::Integer_t>(*element_type) ||
            ASR::is_a<ASR::Real_t>(*element_type) ||
            ASR::is_a<ASR::Complex_t>(*element_type) ||
            ASR::is_a<ASR::Logical_t>(*element_type);
    }

    void replace_ArrayConstant(ASR::ArrayConstant_t* x) {
        const Location& loc = x->base.base.loc;
        ASR::expr_t* result_var_copy = result_var;
        bool is_result_var_fixed_size = false;
        bool is_assignment_value = false;
        if (result_var != nullptr &&
            resultvar2value.find(result_var) != resultvar2value.end() &&
            resultvar2value[result_var] == &(x->base)) {
            is_assignment_value = true;
            is_result_var_fixed_size = ASRUtils::is_fixed_size_array(ASRUtils::expr_type(result_var));
        }
        // A temporary cannot have an assumed length
        if (is_result_var_fixed_size &&
                is_assumed_length_string(ASRUtils::expr_type(result_var))) {
            is_result_var_fixed_size = false;
        }
        bool is_named_constant = is_named_array_constant(x, is_assignment_value);
        ASR::ttype_t* result_type_ = nullptr;
        bool is_allocatable = false;
        ASR::expr_t* array_constant_size = get_ArrayConstant_size(x);
        ASR::dimension_t* orig_m_dims = nullptr;
        size_t orig_n_dims = ASRUtils::extract_dimensions_from_ttype(x->m_type, orig_m_dims);
        Vec<ASR::dimension_t> dims;
        if (orig_n_dims > 1 && ASRUtils::is_fixed_size_array(x->m_type)) {
            dims.reserve(al, orig_n_dims);
            for (size_t i = 0; i < orig_n_dims; i++) {
                dims.push_back(al, orig_m_dims[i]);
            }
        } else {
            dims.reserve(al, 1);
            ASR::dimension_t dim;
            dim.loc = loc;
            dim.m_start = ASRUtils::make_IntegerConstant_util(al, loc, 1,
                            ASRUtils::type_get_past_pointer(
                                ASRUtils::type_get_past_allocatable(
                                    ASRUtils::expr_type(array_constant_size))));
            dim.m_length = array_constant_size;
            dims.push_back(al, dim);
        }
        remove_original_statement = false;
        if( is_result_var_fixed_size ) {
            result_type_ = ASRUtils::expr_type(result_var);
            is_allocatable = false;
        } else {
            if( is_allocatable ) {
                result_type_ = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(al, x->m_type->base.loc,
                    ASRUtils::type_get_past_allocatable(
                        ASRUtils::duplicate_type_with_empty_dims(al, x->m_type))));
            } else {
                result_type_ = ASRUtils::duplicate_type(al,
                    ASRUtils::type_get_past_allocatable(x->m_type), &dims);
            }
        }
        if( !is_allocatable && ASRUtils::can_be_fixed_size_local_array(result_type_) ) {
            result_type_ = ASRUtils::duplicate_type(al, result_type_, nullptr,
                ASR::array_physical_typeType::FixedSizeArray, true);
        }
        // A temporary of a derived type is declared by the type's symbol, so
        // an expression naming that type is passed along.
        ASR::expr_t* struct_expr = nullptr;
        if (ASRUtils::is_struct(*result_type_)) {
            struct_expr = ASRUtils::EXPR((ASR::asr_t*) x);
        }
        if (is_named_constant) {
            result_var = PassUtils::create_named_array_constant(al, x, current_scope);
        } else {
            skip_used_result_names(name_prefix + "_array_constant_");
            result_var = PassUtils::create_var(result_counter, name_prefix + "_array_constant_",
                            loc, result_type_, al, current_scope, struct_expr);
        }
        result_counter += 1;
        *current_expr = result_var;

        Vec<ASR::alloc_arg_t> alloc_args;
        alloc_args.reserve(al, 1);
        ASR::alloc_arg_t arg;
        arg.m_len_expr = nullptr;
        arg.m_type = nullptr;
        arg.m_sym_subclass = nullptr;
        arg.m_dims = dims.p;
        arg.n_dims = dims.size();
        arg.m_codims = nullptr;
        arg.n_codims = 0;
        if( is_allocatable ) {
            arg.loc = result_var->base.loc;
            arg.m_a = result_var;
            alloc_args.push_back(al, arg);
            Vec<ASR::expr_t*> to_be_deallocated;
            to_be_deallocated.reserve(al, alloc_args.size());
            for( size_t i = 0; i < alloc_args.size(); i++ ) {
                to_be_deallocated.push_back(al, alloc_args.p[i].m_a);
            }
            pass_result.push_back(al, ASRUtils::STMT(ASR::make_ExplicitDeallocate_t(
                al, loc, to_be_deallocated.p, to_be_deallocated.size(), nullptr, nullptr)));
            ASR::stmt_t* allocate_stmt = ASRUtils::STMT(ASR::make_Allocate_t(
                al, loc, alloc_args.p, alloc_args.size(), nullptr, nullptr, nullptr));
            pass_result.push_back(al, allocate_stmt);
        }
        if ( allocate_target && realloc_lhs ) {
            allocate_target = false;
            arg.loc = result_var_copy->base.loc;
            arg.m_a = result_var_copy;
            alloc_args.push_back(al, arg);
            Vec<ASR::expr_t*> to_be_deallocated;
            to_be_deallocated.reserve(al, alloc_args.size());
            for( size_t i = 0; i < alloc_args.size(); i++ ) {
                to_be_deallocated.push_back(al, alloc_args.p[i].m_a);
            }
            pass_result.push_back(al, ASRUtils::STMT(ASR::make_ExplicitDeallocate_t(
                al, loc, to_be_deallocated.p, to_be_deallocated.size(), nullptr, nullptr)));
            ASR::stmt_t* allocate_stmt = ASRUtils::STMT(ASR::make_Allocate_t(
                al, loc, alloc_args.p, alloc_args.size(), nullptr, nullptr, nullptr));
            pass_result.push_back(al, allocate_stmt);
        }
        LCOMPILERS_ASSERT(result_var != nullptr);
        if (!is_named_constant) {
            Vec<ASR::stmt_t*>* result_vec = &pass_result;
            PassUtils::ReplacerUtils::replace_ArrayConstant(x, this,
                remove_original_statement, result_vec);
        }
        result_var = result_var_copy;
    }

    void replace_ArrayPhysicalCast(ASR::ArrayPhysicalCast_t* x) {
        [[maybe_unused]] bool is_arr_construct_arg = ASR::is_a<ASR::ArrayConstructor_t>(*x->m_arg);
        ASR::BaseExprReplacer<ReplaceArrayConstant>::replace_ArrayPhysicalCast(x);
        if (!ASRUtils::is_array(ASRUtils::expr_type(x->m_arg))) {
            return;
        }
        if( x->m_old != ASRUtils::extract_physical_type(ASRUtils::expr_type(x->m_arg)) ) {
            x->m_old = ASRUtils::extract_physical_type(ASRUtils::expr_type(x->m_arg));
        }
        if( (is_arr_construct_arg && ASRUtils::is_fixed_size_array(ASRUtils::expr_type(x->m_arg))
                && x->m_old == x->m_new) ){
            *current_expr = x->m_arg;
            return;
        }

        bool will_collapse = (x->m_old == x->m_new &&
             x->m_old != ASR::array_physical_typeType::DescriptorArray) ||
            (x->m_old == x->m_new && x->m_old == ASR::array_physical_typeType::DescriptorArray &&
            (ASR::is_a<ASR::Allocatable_t>(*ASRUtils::expr_type(x->m_arg)) ||
            ASR::is_a<ASR::Pointer_t>(*ASRUtils::expr_type(x->m_arg)))) ||
            x->m_old != ASRUtils::extract_physical_type(ASRUtils::expr_type(x->m_arg));
        if (will_collapse) {
            *current_expr = x->m_arg;
        } else {
            x->m_old = ASRUtils::extract_physical_type(ASRUtils::expr_type(x->m_arg));
        }
    }

    void replace_ArrayBroadcast(ASR::ArrayBroadcast_t* x) {
        ASR::expr_t** current_expr_copy_161 = current_expr;
        current_expr = &(x->m_array);
        replace_expr(x->m_array);
        current_expr = current_expr_copy_161;
    }

    void replace_BitCast(ASR::BitCast_t* x) {
        ASR::BaseExprReplacer<ReplaceArrayConstant>::replace_BitCast(x);
        // BitCast constructs its own result type whose dimension length may
        // reference an ArrayConstructor (e.g. transfer((/ a(1:n) /), mold))
        // that must still be lowered into a temporary.
        ASR::BaseExprReplacer<ReplaceArrayConstant>::replace_ttype(x->m_type);
    }

    void replace_ttype(ASR::ttype_t* /*x*/) {
        // Do nothing. Array constants that appear inside type metadata
        // (e.g. FunctionType argument dimensions or dynamic-length strings)
        // are not executable statements, and type nodes may be shared across
        // scopes. Replacing them here creates local variables in the wrong
        // scope or dangling references.
    }

};

class ArrayConstantVisitor : public ASR::CallReplacerOnExpressionsVisitor<ArrayConstantVisitor>
{
    private:

        Allocator& al;
        bool remove_original_statement, allocate_target = false;
        ASR::expr_t* m_unit = nullptr;
        ASR::expr_t* m_iomsg = nullptr;
        ASR::expr_t* m_iostat = nullptr;
        ASR::expr_t* m_decimal = nullptr;
        ASR::expr_t* m_delim = nullptr;
        Vec<ASR::stmt_t*> pass_result;
        // Statements to put after the statement being visited
        Vec<ASR::stmt_t*> pass_result_after;
        Vec<ASR::stmt_t*>* parent_body;
        std::map<ASR::expr_t*, ASR::expr_t*> resultvar2value;
        const LCompilers::PassOptions& pass_options;

    public:

        ReplaceArrayConstant replacer;

        int get_index_kind() const {
            return pass_options.descriptor_index_64 ? 8 : 4;
        }

        ArrayConstantVisitor(Allocator& al_, const LCompilers::PassOptions& pass_options_) :
        al(al_), remove_original_statement(false),
        parent_body(nullptr), pass_options(pass_options_),
        replacer(al_, pass_result, remove_original_statement,
            resultvar2value, pass_options_.realloc_lhs_arrays, allocate_target, pass_options_) {
            call_replacer_on_value = false;
            replacer.call_replacer_on_value = false;
            pass_result.n = 0;
            pass_result.reserve(al, 0);
            pass_result_after.n = 0;
            pass_result_after.reserve(al, 0);
            m_unit = nullptr;
            m_iomsg = nullptr;
            m_iostat = nullptr;
            m_decimal = nullptr;
            m_delim = nullptr;
        }

        void visit_Variable(const ASR::Variable_t& /*x*/) {
            // Do nothing, already handled in init_expr pass
        }

        void visit_OMPRegion(const ASR::OMPRegion_t &x) {
            if (pass_options.openmp &&
                    x.m_exec_target != ASR::exec_targetType::ExecDevice &&
                    x.m_exec_target != ASR::exec_targetType::ExecSerial) {
                return;
            }
            ASR::CallReplacerOnExpressionsVisitor<ArrayConstantVisitor>::visit_OMPRegion(x);
        }

        void visit_StructConstant(const ASR::StructConstant_t& /*x*/) {
            // Its arguments are constants emitted as static data
        }

        void visit_ttype(const ASR::ttype_t& /*x*/) {
            // Do nothing. Array constants that appear inside type metadata
            // (e.g. dynamic-length strings) are not executable statements.
            // Replacing them here creates dangling local variables.
        }

        void call_replacer() {
            replacer.current_expr = current_expr;
            replacer.current_scope = current_scope;
            replacer.replace_expr(*current_expr);
        }

        static bool has_function_call(ASR::expr_t* expr) {
            class HasFunctionCall : public ASR::BaseWalkVisitor<HasFunctionCall> {
                public:
                bool found = false;
                void visit_FunctionCall(const ASR::FunctionCall_t &/*x*/) {
                    found = true;
                }
            };
            HasFunctionCall has_call;
            has_call.visit_expr(*expr);
            return has_call.found;
        }

        // Whether `test` holds for a value of `idl` or of a loop nested in it.
        template <typename Test>
        static bool any_value(ASR::ImpliedDoLoop_t* idl, const Test& test) {
            for (size_t i = 0; i < idl->n_values; i++) {
                ASR::expr_t* value = idl->m_values[i];
                if (ASR::is_a<ASR::ImpliedDoLoop_t>(*value)
                        ? any_value(ASR::down_cast<ASR::ImpliedDoLoop_t>(value), test)
                        : test(value)) {
                    return true;
                }
            }
            return false;
        }

        static void collect_character_items(ASR::ImpliedDoLoop_t* idl,
                std::vector<ASR::expr_t*>& items) {
            for (size_t i = 0; i < idl->n_values; i++) {
                ASR::expr_t* value = idl->m_values[i];
                if (ASR::is_a<ASR::ImpliedDoLoop_t>(*value)) {
                    collect_character_items(
                        ASR::down_cast<ASR::ImpliedDoLoop_t>(value), items);
                } else if (ASR::is_a<ASR::String_t>(*ASRUtils::extract_type(
                        ASRUtils::expr_type(value)))) {
                    items.push_back(value);
                }
            }
        }

        // Whether the run time length of the character value `item` is known
        // to be the same in every iteration of the loops with the variables
        // `loop_vars`.
        static bool string_length_is_loop_invariant(ASR::expr_t* item,
                const std::set<ASR::symbol_t*>& loop_vars) {
            if (has_function_call(item)) return false;
            if (ASR::is_a<ASR::Var_t>(*item)) return true;
            // The elements of one array share their length
            ASR::expr_t* object = nullptr;
            if (ASR::is_a<ASR::ArrayItem_t>(*item)) {
                object = ASR::down_cast<ASR::ArrayItem_t>(item)->m_v;
            } else if (ASR::is_a<ASR::ArraySection_t>(*item)) {
                object = ASR::down_cast<ASR::ArraySection_t>(item)->m_v;
            } else if (ASR::is_a<ASR::StructInstanceMember_t>(*item)) {
                object = ASR::down_cast<ASR::StructInstanceMember_t>(item)->m_v;
            }
            if (object && !references_any(object, loop_vars)) return true;
            ASR::expr_t* len = ASR::down_cast<ASR::String_t>(
                ASRUtils::extract_type(ASRUtils::expr_type(item)))->m_len;
            return len && !references_any(len, loop_vars);
        }

        // Check if the character values of an implied do loop, those of its
        // nested loops included, may have different lengths, either from one
        // value to the next or from one iteration to the next. Such a loop
        // must not be gathered into a temporary array: an array has a single
        // element length, so every character value would be padded (or
        // truncated) to it. Each value has to be emitted at its own length
        // instead.
        bool implied_do_loop_has_varying_string_length(ASR::ImpliedDoLoop_t* idl) {
            std::vector<ASR::expr_t*> items;
            collect_character_items(idl, items);
            std::vector<ASR::symbol_t*> vars;
            implied_do_variables(idl, vars);
            std::set<ASR::symbol_t*> loop_vars(vars.begin(), vars.end());
            int64_t common_len = -1;
            for (ASR::expr_t* item : items) {
                ASR::expr_t* len = ASR::down_cast<ASR::String_t>(
                    ASRUtils::extract_type(ASRUtils::expr_type(item)))->m_len;
                int64_t len_value = -1;
                if (len == nullptr ||
                    !ASRUtils::extract_value(ASRUtils::expr_value(len), len_value)) {
                    // A length known only at runtime cannot be shown to agree
                    // with the lengths of the other values.
                    if (items.size() > 1 ||
                            !string_length_is_loop_invariant(item, loop_vars)) {
                        return true;
                    }
                } else if (common_len == -1) {
                    common_len = len_value;
                } else if (common_len != len_value) {
                    return true;
                }
            }
            return false;
        }

        // Appends the statements of `pass_result` to `body`. The loop that
        // evaluates a constructor can have constructors in its items, as in
        // `[(sum([(i*k, i=1, n)]), k=1, m)]`. Its body is visited like that of
        // any other loop, so that they are evaluated in every iteration, where
        // the variable of the loop is defined.
        void add_generated_statements(Vec<ASR::stmt_t*> &body) {
            Vec<ASR::stmt_t*> generated;
            generated.from_pointer_n_copy(al, pass_result.p, pass_result.size());
            for (size_t j = 0; j < generated.size(); j++) {
                if (ASR::is_a<ASR::DoLoop_t>(*generated[j])) {
                    pass_result.n = 0;
                    pass_result.reserve(al, 1);
                    Vec<ASR::stmt_t*>* parent_body_copy = parent_body;
                    parent_body = &body;
                    // The bounds of the loop can be shared with the size in
                    // the allocation of the temporary, which must not get
                    // the constructors that are replaced here
                    ASRUtils::ExprStmtDuplicator duplicator(al);
                    duplicator.success = true;
                    ASR::stmt_t* copy = duplicator.duplicate_stmt(generated[j]);
                    if (duplicator.success) {
                        generated.p[j] = copy;
                    }
                    visit_stmt(*generated[j]);
                    parent_body = parent_body_copy;
                }
                body.push_back(al, generated[j]);
            }
        }

        void transform_stmts(ASR::stmt_t **&m_body, size_t &n_body) {
            Vec<ASR::stmt_t*> body;
            body.reserve(al, n_body);
            if( parent_body ) {
                add_generated_statements(*parent_body);
            }

            for (size_t i = 0; i < n_body; i++) {
                pass_result.n = 0;
                pass_result.reserve(al, 1);
                pass_result_after.n = 0;
                remove_original_statement = false;
                replacer.result_var = nullptr;
                Vec<ASR::stmt_t*>* parent_body_copy = parent_body;
                parent_body = &body;
                visit_stmt(*m_body[i]);
                parent_body = parent_body_copy;
                bool keep_original_statement = !remove_original_statement;
                Vec<ASR::stmt_t*> after;
                after.from_pointer_n_copy(al, pass_result_after.p, pass_result_after.size());
                add_generated_statements(body);
                if( keep_original_statement ) {
                    body.push_back(al, m_body[i]);
                }
                for (size_t j = 0; j < after.size(); j++) {
                    body.push_back(al, after[j]);
                }
                pass_result_after.n = 0;
                remove_original_statement = false;
            }
            m_body = body.p;
            n_body = body.size();
            replacer.result_var = nullptr;
            pass_result.n = 0;
            pass_result.reserve(al, 0);
        }

        // The condition of a DO WHILE is evaluated before every iteration, so
        // the statements that evaluate its constructors go into the loop:
        // `do while (sum([n, n]) < 10)` becomes `do while (.true.)`, these
        // statements and `if (.not. (sum(t) < 10)) exit`.
        void visit_WhileLoop(const ASR::WhileLoop_t &x) {
            ASR::WhileLoop_t& xx = const_cast<ASR::WhileLoop_t&>(x);
            Vec<ASR::stmt_t*> body;
            body.reserve(al, x.n_body + 1);
            pass_result.n = 0;
            pass_result.reserve(al, 1);
            ASR::expr_t** current_expr_copy = current_expr;
            current_expr = &xx.m_test;
            this->call_replacer();
            current_expr = current_expr_copy;
            this->visit_expr(*x.m_test);
            add_generated_statements(body);
            pass_result.n = 0;
            transform_stmts(xx.m_body, xx.n_body);
            transform_stmts(xx.m_orelse, xx.n_orelse);
            if (body.empty()) {
                return;
            }
            const Location& loc = x.base.base.loc;
            ASRUtils::ASRBuilder builder(al, loc);
            Vec<ASR::stmt_t*> exit_body;
            exit_body.from_pointer_n_copy(al, x.m_orelse, x.n_orelse);
            exit_body.push_back(al, ASRUtils::STMT(ASR::make_Exit_t(al, loc, x.m_name)));
            body.push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
                builder.Not(x.m_test), exit_body.p, exit_body.size(), nullptr, 0)));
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
            bool prev_inside_where = replacer.inside_where;
            replacer.inside_where = true;
            ASR::CallReplacerOnExpressionsVisitor<ArrayConstantVisitor>::visit_Where(x);
            replacer.inside_where = prev_inside_where;
        }

        void visit_ForAllSingle(const ASR::ForAllSingle_t &x) {
            visit_do_loop_head(x.m_head);
            replacer.forall_indices.push_back(
                ASR::down_cast<ASR::Var_t>(x.m_head.m_v)->m_v);
            visit_stmt(*x.m_assign_stmt);
            replacer.forall_indices.pop_back();
        }

        // A shape check only reads the shapes of its operands; a constructor
        // there carries its size in its type and is never evaluated
        void visit_DebugCheckArrayBounds(const ASR::DebugCheckArrayBounds_t& /*x*/) {
        }

        void visit_Assignment(const ASR::Assignment_t &x) {
            if( ASR::is_a<ASR::Pointer_t>(*ASRUtils::expr_type(x.m_target)) &&
                ASR::is_a<ASR::GetPointer_t>(*x.m_value) ) {
                return ;
            }

            if( ASR::is_a<ASR::ArrayReshape_t>(*x.m_value) ) {
                ASR::ArrayReshape_t* reshape = ASR::down_cast<ASR::ArrayReshape_t>(x.m_value);
                if( ASR::is_a<ASR::ArrayConstructor_t>(*reshape->m_array) ) {
                    ASR::ArrayConstructor_t* arr_con =
                        ASR::down_cast<ASR::ArrayConstructor_t>(reshape->m_array);
                    bool has_implied_do = false;
                    for( size_t i = 0; i < arr_con->n_args; i++ ) {
                        if( ASR::is_a<ASR::ImpliedDoLoop_t>(*arr_con->m_args[i]) ) {
                            has_implied_do = true;
                            break;
                        }
                    }
                    if( has_implied_do ) {
                        ASR::expr_t* result_var_copy = replacer.result_var;
                        replacer.result_var = nullptr;
                        ASR::expr_t** current_expr_copy = current_expr;
                        current_expr = &(const_cast<ASR::ArrayReshape_t*>(reshape)->m_array);
                        this->call_replacer();
                        current_expr = current_expr_copy;
                        replacer.result_var = result_var_copy;
                    }
                }
                return ;
            }

            if (x.m_overloaded) {
                this->visit_stmt(*x.m_overloaded);
                remove_original_statement = false;
                return ;
            }

            if (ASRUtils::is_allocatable(x.m_target) &&
                    ASR::is_a<ASR::ArrayConstant_t>(*x.m_value)) {
                allocate_target = true;
            }
            bool prev_assign_realloc_lhs = replacer.assignment_realloc_lhs;
            bool prev_assign_move_alloc = replacer.assignment_move_allocation;
            replacer.assignment_realloc_lhs = x.m_realloc_lhs;
            replacer.assignment_move_allocation = x.m_move_allocation;
            replacer.result_var = x.m_target;
            resultvar2value[replacer.result_var] = x.m_value;
            ASR::expr_t** current_expr_copy_9 = current_expr;
            current_expr = const_cast<ASR::expr_t**>(&(x.m_value));
            this->call_replacer();
            current_expr = const_cast<ASR::expr_t**>(&(x.m_target));
            this->call_replacer();
            current_expr = current_expr_copy_9;
            replacer.assignment_realloc_lhs = prev_assign_realloc_lhs;
            replacer.assignment_move_allocation = prev_assign_move_alloc;
            if( !remove_original_statement ) {
                this->visit_expr(*x.m_value);
            }
        }

        template <typename T>
        ASR::asr_t* create_array_constant(const T& x, ASR::expr_t* value) {
            // wrap the implied do loop in an array constant
            Vec<ASR::expr_t*> args;
            args.reserve(al, 1);
            args.push_back(al, value);

            Vec<ASR::dimension_t> dim;
            dim.reserve(al, 1);

            ASR::dimension_t d;
            d.loc = value->base.loc;

            ASR::ttype_t *index_type = ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc, get_index_kind()));
            ASR::expr_t* one = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, x.base.base.loc, 1, index_type));

            d.m_start = one;
            d.m_length = one;

            dim.push_back(al, d);

            ASR::ttype_t* array_type;
            if (ASRUtils::is_array(ASRUtils::expr_type(value))) {
                array_type = ASRUtils::expr_type(value);
            } else {
                array_type = ASRUtils::TYPE(ASR::make_Array_t(al, value->base.loc, ASRUtils::expr_type(value), dim.p, dim.size(), ASR::array_physical_typeType::FixedSizeArray, ASR::memory_spaceType::Global));
            }
            ASR::asr_t* array_constant = ASRUtils::make_ArrayConstructor_t_util(al, value->base.loc,
                                        args.p, args.n, array_type, ASR::arraystorageType::ColMajor);
            return array_constant;
        }

        // The values of `idl` with the loop variables replaced by their
        // values (see `ASRUtils::expand_implied_do_loop`), if it can be
        // expanded at compile time.
        bool expand_implied_do_loop_flat(ASR::ImpliedDoLoop_t* idl, Vec<ASR::expr_t*>& result,
                uint64_t max_values = std::numeric_limits<uint64_t>::max()) {
            return ASRUtils::expand_implied_do_loop(al, idl, result, max_values).blocker ==
                ASRUtils::ImpliedDoExpansionBlocker::None;
        }

        // The items that one implied do loop of an output list transfers, as
        // an array with an element for each iteration (see store_io_items).
        struct IoItemArray {
            ASR::ImpliedDoLoop_t* loop = nullptr;
            // The values of one iteration. A nested loop is nullptr here and
            // its array is in `nested`.
            std::vector<ASR::expr_t*> values;
            std::vector<std::unique_ptr<IoItemArray>> nested;
            // An element: the value itself, or a derived type `struct_sym`
            // with a component for each value.
            ASR::ttype_t* element_type = nullptr;
            ASR::symbol_t* type_declaration = nullptr;
            bool is_struct = false;
        };

        ASR::ttype_t* allocatable_vector(const Location& loc, ASR::ttype_t* element_type,
                int rank = 1) {
            Vec<ASR::dimension_t> dims;
            dims.reserve(al, rank);
            for (int i = 0; i < rank; i++) {
                ASR::dimension_t dim;
                dim.loc = loc;
                dim.m_start = nullptr;
                dim.m_length = nullptr;
                dims.push_back(al, dim);
            }
            return ASRUtils::TYPE(ASR::make_Allocatable_t(al, loc,
                ASRUtils::make_Array_t_util(al, loc, element_type, dims.p, dims.size(),
                    ASR::abiType::Source, false,
                    ASR::array_physical_typeType::DescriptorArray, true)));
        }

        // The type that stores the scalar or array output item `value` at its
        // own shape and character length, and the declaration of its derived
        // type.
        ASR::ttype_t* io_item_type(ASR::expr_t* value, ASR::symbol_t*& type_declaration) {
            const Location& loc = value->base.loc;
            ASR::ttype_t* type = ASRUtils::expr_type(value);
            ASR::ttype_t* element_type = ASRUtils::extract_type(type);
            bool deferred_length = false;
            type_declaration = nullptr;
            if (ASR::is_a<ASR::String_t>(*element_type)) {
                ASR::String_t* str = ASR::down_cast<ASR::String_t>(element_type);
                int64_t len = 0;
                deferred_length = !str->m_len ||
                    !ASRUtils::extract_value(ASRUtils::expr_value(str->m_len), len);
                element_type = ASRUtils::TYPE(ASR::make_String_t(al, loc, str->m_kind,
                    deferred_length ? nullptr
                        : ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, len,
                            ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
                    deferred_length ? ASR::DeferredLength : ASR::ExpressionLength,
                    ASR::DescriptorString));
            } else {
                if (ASR::is_a<ASR::StructType_t>(*element_type)) {
                    type_declaration = ASRUtils::get_struct_sym_from_struct_expr(value);
                    if (!ASRUtils::is_visible_from(type_declaration, current_scope)) {
                        type_declaration = ASRUtils::import_symbol(al, type_declaration,
                            current_scope, ASR::accessType::Private, "1_");
                    }
                }
                element_type = ASRUtils::duplicate_type(al, element_type);
            }
            if (ASRUtils::is_array(type)) {
                return allocatable_vector(loc, element_type,
                    ASRUtils::extract_n_dims_from_ttype(type));
            }
            return deferred_length ? ASRUtils::TYPE(ASR::make_Allocatable_t(al, loc,
                element_type)) : element_type;
        }

        std::unique_ptr<IoItemArray> make_io_item_array(ASR::ImpliedDoLoop_t* idl) {
            const Location& loc = idl->base.base.loc;
            std::unique_ptr<IoItemArray> array = std::make_unique<IoItemArray>();
            array->loop = idl;
            for (size_t i = 0; i < idl->n_values; i++) {
                ASR::expr_t* value = idl->m_values[i];
                bool is_loop = ASR::is_a<ASR::ImpliedDoLoop_t>(*value);
                array->values.push_back(is_loop ? nullptr : value);
                array->nested.push_back(is_loop ? make_io_item_array(
                    ASR::down_cast<ASR::ImpliedDoLoop_t>(value)) : nullptr);
            }

            std::vector<ASR::ttype_t*> types;
            std::vector<ASR::symbol_t*> declarations;
            for (size_t i = 0; i < array->values.size(); i++) {
                ASR::symbol_t* declaration = nullptr;
                if (array->nested[i]) {
                    declaration = array->nested[i]->type_declaration;
                    types.push_back(allocatable_vector(loc, array->nested[i]->element_type));
                } else {
                    types.push_back(io_item_type(array->values[i], declaration));
                }
                declarations.push_back(declaration);
            }
            if (types.size() == 1 && !ASRUtils::is_allocatable(types[0])) {
                array->element_type = types[0];
                array->type_declaration = declarations[0];
                return array;
            }

            SymbolTable* members_scope = al.make_new<SymbolTable>(current_scope);
            ASRUtils::ASRBuilder b(al, loc);
            Vec<char*> members;
            members.reserve(al, types.size());
            std::set<std::string> dependency_names;
            for (size_t i = 0; i < types.size(); i++) {
                std::string member = "item_" + std::to_string(i + 1);
                b.Variable(members_scope, member, types[i], ASR::Local, declarations[i]);
                members.push_back(al, s2c(al, member));
                if (declarations[i]) {
                    dependency_names.insert(ASRUtils::symbol_name(declarations[i]));
                }
            }
            SetChar dependencies;
            dependencies.reserve(al, dependency_names.size());
            for (const std::string &name : dependency_names) {
                dependencies.push_back(al, s2c(al, name));
            }
            std::string name = current_scope->get_unique_name(
                "~io_items_" + std::to_string(current_scope->counter));
            // The ABI tells the backend that the components of the type are
            // output items, so that an array component stands for its elements
            array->type_declaration = ASR::down_cast<ASR::symbol_t>(ASR::make_Struct_t(al,
                loc, members_scope, s2c(al, name), nullptr, dependencies.p,
                dependencies.size(), members.p, members.size(), nullptr, 0,
                ASR::Intrinsic, ASR::Public, false, false, false, nullptr, 0,
                nullptr, nullptr, nullptr, 0, nullptr));
            array->is_struct = true;
            array->element_type = ASRUtils::make_StructType_t_util(al, loc,
                array->type_declaration, true);
            ASR::down_cast<ASR::Struct_t>(array->type_declaration)->m_struct_signature =
                array->element_type;
            current_scope->add_symbol(name, array->type_declaration);
            return array;
        }

        ASR::expr_t* io_item_variable(const Location& loc, const std::string& prefix,
                ASR::ttype_t* type, ASR::symbol_t* type_declaration = nullptr) {
            ASRUtils::ASRBuilder b(al, loc);
            return b.Variable(current_scope, current_scope->get_unique_name(prefix), type,
                ASR::Local, type_declaration);
        }

        // Appends to `body` the statements that store the items of the loop
        // of `items` in the unallocated array `target`:
        //
        //     allocate(target(n))        ! n is the number of iterations
        //     do k = 1, n
        //         var = start + (k - 1)*step
        //         target(k)%item_1 = value_1
        //         target(k)%item_2 = value_2
        //         ...
        //     end do
        //     var = start + n*step
        //
        // Every value is evaluated once, in the order of the output list. An
        // array value allocates its component, and a nested loop is stored in
        // its component in the same way.
        void store_io_items(const IoItemArray& items, ASR::expr_t* target,
                Vec<ASR::stmt_t*>& body) {
            ASR::ImpliedDoLoop_t* idl = items.loop;
            const Location& loc = idl->base.base.loc;
            ASRUtils::ASRBuilder b(al, loc);
            ASRUtils::ExprStmtDuplicator duplicator(al);
            ASR::ttype_t* var_type = ASRUtils::extract_type(ASRUtils::expr_type(idl->m_var));
            int kind = std::max(replacer.get_index_kind(),
                ASRUtils::extract_kind_from_ttype_t(var_type));
            ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, kind));
            auto convert = [&](ASR::expr_t* expr, ASR::ttype_t* type) {
                return ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(expr)) ==
                    ASRUtils::extract_kind_from_ttype_t(type) ? expr : b.i2i_t(expr, type);
            };
            // A bound or step is evaluated once, in the type of the variable
            auto evaluate = [&](ASR::expr_t* expr) {
                if (!expr) return b.i_t(1, int_type);
                if (ASR::expr_t* value = ASRUtils::expr_value(expr)) {
                    return convert(value, int_type);
                }
                ASR::expr_t* var = io_item_variable(loc, "__implied_do_bound", int_type);
                body.push_back(al, b.Assignment(var, convert(convert(
                    duplicator.duplicate_expr(expr), var_type), int_type)));
                return var;
            };
            ASR::expr_t* start = evaluate(idl->m_start);
            ASR::expr_t* end = evaluate(idl->m_end);
            ASR::expr_t* step = evaluate(idl->m_increment);
            ASR::expr_t* n = io_item_variable(loc, "__implied_do_trips", int_type);
            body.push_back(al, b.Assignment(n, ASRUtils::get_triplet_extent(al, loc,
                start, end, step, int_type, true)));

            Vec<ASR::dimension_t> dims;
            dims.reserve(al, 1);
            ASR::dimension_t dim;
            dim.loc = loc;
            dim.m_start = b.i_t(1, int_type);
            dim.m_length = n;
            dims.push_back(al, dim);
            ASR::expr_t* len = nullptr;
            if (ASR::is_a<ASR::String_t>(*items.element_type)) {
                len = ASR::down_cast<ASR::String_t>(items.element_type)->m_len;
            }
            body.push_back(al, b.Allocate(target, dims.p, dims.size(), len));

            ASR::expr_t* k = io_item_variable(loc, "__implied_do_trip", int_type);
            auto set_variable = [&](ASR::expr_t* trip) {
                return b.Assignment(idl->m_var, convert(b.Add(start,
                    b.Mul(trip, step)), var_type));
            };
            std::vector<ASR::stmt_t*> loop_body;
            loop_body.push_back(set_variable(b.Sub(k, b.i_t(1, int_type))));
            ASR::expr_t* element = b.ArrayItem_01(target, {k});
            for (size_t i = 0; i < items.values.size(); i++) {
                ASR::expr_t* item = element;
                if (items.is_struct) {
                    ASR::Struct_t* type = ASR::down_cast<ASR::Struct_t>(items.type_declaration);
                    item = ASRUtils::EXPR(ASRUtils::getStructInstanceMember_t(al, loc,
                        (ASR::asr_t*) element, items.type_declaration,
                        type->m_symtab->get_symbol(type->m_members[i]), current_scope));
                }
                if (items.nested[i]) {
                    Vec<ASR::stmt_t*> nested_body;
                    nested_body.reserve(al, 8);
                    store_io_items(*items.nested[i], item, nested_body);
                    loop_body.insert(loop_body.end(), nested_body.p,
                        nested_body.p + nested_body.size());
                } else {
                    loop_body.push_back(ASRUtils::STMT(ASRUtils::make_Assignment_t_util(al,
                        loc, item, items.values[i], nullptr,
                        ASRUtils::is_allocatable(ASRUtils::expr_type(item)), false)));
                }
            }
            body.push_back(al, b.DoLoop(k, b.i_t(1, int_type), n, loop_body));
            body.push_back(al, set_variable(n));
        }

        // Adds `body` before the current statement. The array constructors in
        // it are replaced as in the statements of the program.
        void add_before_statement(Vec<ASR::stmt_t*>& body) {
            ASR::stmt_t** stmts = body.p;
            size_t n_stmts = body.size();
            Vec<ASR::stmt_t*> saved_result = pass_result, saved_after = pass_result_after;
            Vec<ASR::stmt_t*>* saved_parent_body = parent_body;
            ASR::expr_t* saved_result_var = replacer.result_var;
            bool saved_remove = remove_original_statement;
            bool saved_realloc_lhs = replacer.realloc_lhs;
            pass_result.reserve(al, 1);
            pass_result_after.reserve(al, 1);
            parent_body = nullptr;
            replacer.realloc_lhs = true;
            transform_stmts(stmts, n_stmts);
            replacer.realloc_lhs = saved_realloc_lhs;
            remove_original_statement = saved_remove;
            replacer.result_var = saved_result_var;
            parent_body = saved_parent_body;
            pass_result_after = saved_after;
            pass_result = saved_result;
            for (size_t i = 0; i < n_stmts; i++) {
                pass_result.push_back(al, stmts[i]);
            }
        }

        // Whether `value` has an array constructor with an implied do loop that
        // calls a function, as in `[(f(l), l=1, i)]`.
        static bool has_loop_with_function_call(ASR::expr_t* value) {
            class HasLoop : public ASR::BaseWalkVisitor<HasLoop> {
                public:
                bool found = false;
                void visit_ImpliedDoLoop(const ASR::ImpliedDoLoop_t &x) {
                    found = found || has_function_call(const_cast<ASR::expr_t*>(&x.base));
                }
            };
            HasLoop has_loop;
            has_loop.visit_expr(*value);
            return has_loop.found;
        }

        // Whether `value` calls a function with an array result.
        static bool has_array_function_call(ASR::expr_t* value) {
            class HasArrayCall : public ASR::BaseWalkVisitor<HasArrayCall> {
                public:
                bool found = false;
                void visit_FunctionCall(const ASR::FunctionCall_t &x) {
                    found = found || ASRUtils::is_array(x.m_type);
                    ASR::BaseWalkVisitor<HasArrayCall>::visit_FunctionCall(x);
                }
            };
            HasArrayCall has_call;
            has_call.visit_expr(*value);
            return has_call.found;
        }

        // Whether `value` cannot be evaluated in the output statement: it has
        // an array constructor with an implied do loop that calls a function,
        // or it is one of character values, such as the substrings
        // `c(:)(1:i)`, whose type has their number and length, in which an
        // expansion does not replace the loop variable.
        static bool has_to_be_stored(ASR::expr_t* value) {
            if (has_loop_with_function_call(value)) {
                return true;
            }
            if (!ASR::is_a<ASR::ArrayConstructor_t>(*value) ||
                    !ASRUtils::is_character(*ASRUtils::expr_type(value))) {
                return false;
            }
            ASR::ArrayConstructor_t* array = ASR::down_cast<ASR::ArrayConstructor_t>(value);
            return array->n_args == 1 && ASR::is_a<ASR::ImpliedDoLoop_t>(*array->m_args[0]);
        }

        // Whether the values of `idl` cannot be the values of one array
        // constructor: values of different types, character values of
        // different lengths, values of rank 2 or more, or array results of
        // functions, which would also be called to size the array. The latter
        // stay in the constructor if the backend cannot write stored items.
        bool needs_separate_values(ASR::ImpliedDoLoop_t* idl) {
            return ASR::is_a<ASR::Tuple_t>(*idl->m_type) ||
                implied_do_loop_has_varying_string_length(idl) ||
                any_value(idl, [&](ASR::expr_t* value) {
                    int rank = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(value));
                    return rank > 1 || (rank == 1 && has_array_function_call(value) &&
                        !has_loop_with_function_call(value) &&
                        pass_options.supports_stored_io_items);
                });
        }

        // Reports the output loop `idl`, which is neither expanded nor stored.
        ASR::expr_t* report_unsupported_io_items(ASR::expr_t* idl) {
            std::string msg = "output of this implied-do loop is not supported "
                "by this backend yet";
            if (pass_options.diagnostics == nullptr) {
                throw LCompilersException(msg);
            }
            pass_options.diagnostics->message_label(msg, {idl->base.loc},
                "its items have different types, shapes or character lengths, "
                "and it is not expanded at compile time",
                diag::Level::Error, diag::Stage::ASRPass);
            return idl;
        }

        // How many values an output loop may have to be expanded into them.
        // The compile time grows faster than linearly with their number.
        // A loop that cannot be stored, or not be written by the backend when
        // it is, or that calls functions, which would run before those of the
        // items in front of it, has no limit.
        uint64_t max_expanded_values(ASR::ImpliedDoLoop_t* idl) {
            if (!ASR::is_a<ASR::Tuple_t>(*idl->m_type)) {
                return ASRUtils::implied_do_loop_folded_bounds_expansion_limit;
            }
            return pass_options.supports_stored_io_items &&
                    ASRUtils::can_store_io_items(idl) && !any_value(idl, has_function_call)
                ? ASRUtils::implied_do_loop_expansion_limit
                : std::numeric_limits<uint64_t>::max();
        }

        // The items of an implied do loop of an output list that one array
        // cannot hold, because they have different types, shapes or character
        // lengths, are stored before the statement in an array of a derived
        // type with a component for each item (see store_io_items):
        //
        //     print *, 'x', (k, a(:, k), k = 1, n)
        //
        // becomes
        //
        //     type :: items
        //         integer :: item_1
        //         real, allocatable :: item_2(:)
        //     end type
        //     type(items), allocatable :: t(:)
        //     ! store the items in `t`
        //     print *, 'x', t
        //
        // so that the statement remains one data transfer. The runtime
        // library takes the values from the components, in order.
        ASR::expr_t* stored_io_items(ASR::ImpliedDoLoop_t* idl) {
            const Location& loc = idl->base.base.loc;
            ASRUtils::ASRBuilder b(al, loc);
            std::unique_ptr<IoItemArray> items = make_io_item_array(idl);
            ASR::expr_t* target = io_item_variable(loc, "__implied_do_items",
                allocatable_vector(loc, items->element_type), items->type_declaration);
            Vec<ASR::stmt_t*> body;
            body.reserve(al, 8);
            // The statement may run more than once
            body.push_back(al, b.Deallocate(target));
            store_io_items(*items, target, body);

            add_before_statement(body);
            return target;
        }

        // A part of the record of an unformatted WRITE that is split into
        // several statements (see split_unformatted_write). A part with an
        // empty `end` (no record terminator) leaves the record open for the
        // next part; the last part completes it.
        ASR::stmt_t* unformatted_write_part(const Location& loc, int64_t label,
                Vec<ASR::expr_t*>& values, ASR::expr_t* rec, ASR::expr_t* pos,
                bool continues_record) {
            ASR::expr_t* end = nullptr;
            if (continues_record) {
                ASR::ttype_t* end_type = ASRUtils::TYPE(ASR::make_String_t(
                    al, loc, 1, ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                        al, loc, 0, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
                    ASR::string_length_kindType::ExpressionLength,
                    ASR::string_physical_typeType::DescriptorString));
                end = ASRUtils::EXPR(ASR::make_StringConstant_t(al, loc,
                    s2c(al, ""), end_type));
            }
            return ASRUtils::STMT(ASR::make_FileWrite_t(al, loc, label, m_unit,
                m_iomsg, m_iostat, nullptr, values.p, values.size(), nullptr,
                end, nullptr, false, nullptr, rec, pos, nullptr, m_decimal,
                m_delim));
        }

        // A part after the first one of a split unformatted WRITE runs only
        // while IOSTAT= reports no error: an error condition in any part (for
        // example from POS=, which only the first part has) terminates the
        // statement (F2023 12.11), so no later part may complete the record.
        // The first part always runs and sets IOSTAT=. Without IOSTAT= an
        // error condition has already stopped the program.
        ASR::stmt_t* unless_write_failed(const Location& loc,
                ASR::stmt_t* part) {
            if (!m_iostat) return part;
            ASR::ttype_t* iostat_type = ASRUtils::extract_type(
                ASRUtils::expr_type(m_iostat));
            ASR::expr_t* no_error = ASRUtils::EXPR(ASR::make_IntegerCompare_t(
                al, loc, m_iostat, ASR::cmpopType::Eq,
                ASRUtils::make_IntegerConstant_util(al, loc, 0, iostat_type),
                ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
            Vec<ASR::stmt_t*> body;
            body.reserve(al, 1);
            body.push_back(al, part);
            return ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr, no_error,
                body.p, body.size(), nullptr, 0));
        }

        // The DO loop of an implied do loop of an unformatted WRITE: every
        // iteration writes its items, in order, to the open record.
        ASR::stmt_t* create_do_loop_unformatted_idl(ASR::ImpliedDoLoop_t* x) {
            ASR::do_loop_head_t do_loop_head;
            do_loop_head.loc = x->base.base.loc; do_loop_head.m_v = x->m_var;
            do_loop_head.m_start = x->m_start; do_loop_head.m_end = x->m_end;
            do_loop_head.m_increment = x->m_increment;

            Vec<ASR::stmt_t*> do_loop_body; do_loop_body.reserve(al, 1);

            Vec<ASR::expr_t*> args;
            args.reserve(al, x->n_values);
            for (size_t i = 0; i < x->n_values; i++ ) {
                if ( ASR::is_a<ASR::ImpliedDoLoop_t>(*x->m_values[i]) ) {
                    if (args.size() > 0) {
                        do_loop_body.push_back(al, unless_write_failed(
                            x->base.base.loc, unformatted_write_part(
                            x->base.base.loc, 0, args, nullptr, nullptr, true)));
                        args.reserve(al, x->n_values);
                    }
                    do_loop_body.push_back(al, create_do_loop_unformatted_idl(
                        ASR::down_cast<ASR::ImpliedDoLoop_t>(x->m_values[i])));
                } else {
                    args.push_back(al, x->m_values[i]);
                }
            }

            if (args.size() > 0) {
                do_loop_body.push_back(al, unless_write_failed(
                    x->base.base.loc, unformatted_write_part(
                    x->base.base.loc, 0, args, nullptr, nullptr, true)));
            }

            return ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, x->base.base.loc, nullptr,
                do_loop_head, do_loop_body.p, do_loop_body.size(), nullptr, 0));
        }

        // An unformatted WRITE transfers one record (F2023 12.6.4.5.2). An
        // implied do loop of items of different types whose bounds are not
        // known at compile time can neither be expanded nor become one array,
        // so the statement becomes a sequence of parts that write to the same
        // record: the items before such a loop, the DO loop of its items, and
        // so on, and a last part with the remaining items (possibly none) that
        // completes the record. Only the first part positions the unit, and
        // with IOSTAT= a first part is always written, possibly without items,
        // so that IOSTAT= is set before any later part checks it. The unit is
        // identified once per statement (F2023 12.6.4.1): a unit expression
        // other than a variable or a constant, such as a function reference,
        // is evaluated once into a variable before the parts, which all use
        // that variable.
        void split_unformatted_write(const ASR::FileWrite_t &x) {
            const Location& loc = x.base.base.loc;
            if (m_unit && !ASR::is_a<ASR::Var_t>(*m_unit)
                    && !ASRUtils::expr_value(m_unit)) {
                std::string name = current_scope->get_unique_name(
                    "__implied_do_unit");
                ASR::stmt_t* assign = nullptr;
                m_unit = PassUtils::create_auxiliary_variable_for_expr(m_unit,
                    name, al, current_scope, assign);
                pass_result.push_back(al, assign);
            }
            bool first_part = true;
            Vec<ASR::expr_t*> part;
            part.reserve(al, x.n_values);
            for (size_t i = 0; i < x.n_values; i++) {
                if (!ASR::is_a<ASR::ImpliedDoLoop_t>(*x.m_values[i])) {
                    part.push_back(al, x.m_values[i]);
                    continue;
                }
                if (first_part) {
                    if (part.size() > 0 || x.m_rec || x.m_pos || x.m_iostat) {
                        pass_result.push_back(al, unformatted_write_part(loc,
                            x.m_label, part, x.m_rec, x.m_pos, true));
                        part.reserve(al, x.n_values);
                    }
                    first_part = false;
                } else if (part.size() > 0) {
                    pass_result.push_back(al, unless_write_failed(loc,
                        unformatted_write_part(loc, 0, part, nullptr, nullptr,
                        true)));
                    part.reserve(al, x.n_values);
                }
                pass_result.push_back(al, create_do_loop_unformatted_idl(
                    ASR::down_cast<ASR::ImpliedDoLoop_t>(x.m_values[i])));
            }
            pass_result.push_back(al, unless_write_failed(loc,
                unformatted_write_part(loc, 0, part, nullptr, nullptr, false)));
            remove_original_statement = true;
        }

        // Collects the variables of `idl` and of the implied do loops nested
        // in it.
        static void implied_do_variables(ASR::ImpliedDoLoop_t* idl,
                std::vector<ASR::symbol_t*>& vars) {
            if (ASR::is_a<ASR::Var_t>(*idl->m_var)) {
                vars.push_back(ASR::down_cast<ASR::Var_t>(idl->m_var)->m_v);
            }
            for (size_t i = 0; i < idl->n_values; i++) {
                if (ASR::is_a<ASR::ImpliedDoLoop_t>(*idl->m_values[i])) {
                    implied_do_variables(
                        ASR::down_cast<ASR::ImpliedDoLoop_t>(idl->m_values[i]), vars);
                }
            }
        }

        // Whether the heads of `idl` and of the implied do loops nested in it
        // give the same iterations when they are evaluated again after the
        // statement: no bound calls a function, which must be called only
        // once, no loop has the variable of a loop enclosing it (not
        // conforming), and the bounds of a nested loop use no variable of
        // `nest` but those of the loops `enclosing` it. Those of the
        // outermost loop are evaluated before the statement.
        bool can_run_implied_do_again(ASR::ImpliedDoLoop_t* idl,
                const std::vector<ASR::symbol_t*>& nest,
                std::vector<ASR::symbol_t*>& enclosing) {
            if (!ASR::is_a<ASR::Var_t>(*idl->m_var)) return false;
            ASR::symbol_t* var = ASR::down_cast<ASR::Var_t>(idl->m_var)->m_v;
            if (std::find(enclosing.begin(), enclosing.end(), var) != enclosing.end()) {
                return false;
            }
            for (ASR::expr_t* bound : {idl->m_start, idl->m_end, idl->m_increment}) {
                if (!bound) continue;
                if (has_function_call(bound)) return false;
                if (enclosing.empty()) continue;
                for (ASR::symbol_t* var : nest) {
                    if (std::find(enclosing.begin(), enclosing.end(), var) == enclosing.end()
                            && ASRUtils::expr_references_symbol(bound, var)) {
                        return false;
                    }
                }
            }
            enclosing.push_back(var);
            for (size_t i = 0; i < idl->n_values; i++) {
                if (ASR::is_a<ASR::ImpliedDoLoop_t>(*idl->m_values[i])
                        && !can_run_implied_do_again(
                            ASR::down_cast<ASR::ImpliedDoLoop_t>(idl->m_values[i]),
                            nest, enclosing)) {
                    return false;
                }
            }
            enclosing.pop_back();
            return true;
        }

        // The value of `expr`, evaluated before the statement into a variable
        // unless it is a constant.
        ASR::expr_t* value_before_statement(ASR::expr_t* expr) {
            if (ASRUtils::expr_value(expr)) return ASRUtils::expr_value(expr);
            std::string name = current_scope->get_unique_name("__implied_do_value");
            ASR::stmt_t* assign = nullptr;
            ASRUtils::ExprStmtDuplicator duplicator(al);
            ASR::expr_t* var = PassUtils::create_auxiliary_variable_for_expr(
                duplicator.duplicate_expr(expr), name, al, current_scope, assign);
            pass_result.push_back(al, assign);
            return var;
        }

        // A DO loop nest with the heads of `idl` and of the implied do loops
        // nested in it, and no other statements.
        ASR::stmt_t* implied_do_variable_loop(ASR::ImpliedDoLoop_t* idl, bool outermost) {
            Vec<ASR::stmt_t*> body;
            body.reserve(al, 1);
            for (size_t i = 0; i < idl->n_values; i++) {
                if (ASR::is_a<ASR::ImpliedDoLoop_t>(*idl->m_values[i])) {
                    body.push_back(al, implied_do_variable_loop(
                        ASR::down_cast<ASR::ImpliedDoLoop_t>(idl->m_values[i]), false));
                }
            }
            ASRUtils::ExprStmtDuplicator duplicator(al);
            ASR::do_loop_head_t head;
            head.loc = idl->base.base.loc;
            head.m_v = idl->m_var;
            if (outermost) {
                head.m_start = value_before_statement(idl->m_start);
                head.m_end = value_before_statement(idl->m_end);
                head.m_increment = idl->m_increment
                    ? value_before_statement(idl->m_increment) : nullptr;
            } else {
                head.m_start = duplicator.duplicate_expr(idl->m_start);
                head.m_end = duplicator.duplicate_expr(idl->m_end);
                head.m_increment = idl->m_increment
                    ? duplicator.duplicate_expr(idl->m_increment) : nullptr;
            }
            return ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, idl->base.base.loc,
                nullptr, head, body.p, body.size(), nullptr, 0));
        }

        // Replaces variables by their values, but not where the address of
        // the variable is taken (`c_loc(j)`, `loc(j)`).
        class ReplaceVariablesByValues :
                public ASR::BaseExprReplacer<ReplaceVariablesByValues> {
        public:
            Allocator& al;
            const std::map<ASR::symbol_t*, ASR::expr_t*>& value_of;

            ReplaceVariablesByValues(Allocator& al_,
                const std::map<ASR::symbol_t*, ASR::expr_t*>& value_of_) :
                al(al_), value_of(value_of_) {}

            void replace_Var(ASR::Var_t* x) {
                auto value = value_of.find(x->m_v);
                if (value == value_of.end()) return;
                ASRUtils::ExprStmtDuplicator duplicator(al);
                *current_expr = duplicator.duplicate_expr(value->second);
            }

            void replace_GetPointer(ASR::GetPointer_t* x) {
                if (ASR::is_a<ASR::Var_t>(*x->m_arg)) return;
                ASR::BaseExprReplacer<ReplaceVariablesByValues>::replace_GetPointer(x);
            }

            void replace_CLoc(ASR::CLoc_t* x) {
                if (ASR::is_a<ASR::Var_t>(*x->m_arg)) return;
                ASR::BaseExprReplacer<ReplaceVariablesByValues>::replace_CLoc(x);
            }
        };

        // A copy of `expr` in which each variable of `value_of` is replaced by
        // its value.
        ASR::expr_t* replace_variables(ASR::expr_t* expr,
                std::map<ASR::symbol_t*, ASR::expr_t*>& value_of) {
            if (!expr || value_of.empty()) return expr;
            ASRUtils::ExprStmtDuplicator duplicator(al);
            ASR::expr_t* copy = duplicator.duplicate_expr(expr);
            ReplaceVariablesByValues replacer(al, value_of);
            replacer.current_expr = &copy;
            replacer.replace_expr(copy);
            return copy;
        }

        // The value of the variable of `idl` after the loop from `m` to `n`
        // with step `s`, `m + max((n - m + s) / s, 0) * s`, or nullptr if it
        // is not known before the statement: a bound calls a function, which
        // must be called only once, or uses one of the `unknown` variables,
        // or the variable has 8 bytes.
        // It is computed with 8 byte integers, because `n - m` and the value
        // can be outside the range of the kind of the variable.
        ASR::expr_t* value_after_loop(ASR::ImpliedDoLoop_t* idl,
                const std::set<ASR::symbol_t*>& unknown) {
            ASR::ttype_t* type = ASRUtils::expr_type(idl->m_var);
            if (!ASR::is_a<ASR::Var_t>(*idl->m_var) ||
                    ASRUtils::extract_kind_from_ttype_t(type) >= 8) {
                return nullptr;
            }
            for (ASR::expr_t* bound : {idl->m_start, idl->m_end, idl->m_increment}) {
                if (bound && (has_function_call(bound) || references_any(bound, unknown))) {
                    return nullptr;
                }
            }
            ASRUtils::ASRBuilder b(al, idl->base.base.loc);
            ASRUtils::ExprStmtDuplicator dup(al);
            ASR::ttype_t* type_int64 = ASRUtils::TYPE(
                ASR::make_Integer_t(al, idl->base.base.loc, 8));
            auto as_int64 = [&](ASR::expr_t* bound) {
                return bound ? b.i2i_t(dup.duplicate_expr(bound), type_int64)
                    : b.i64(1);
            };
            ASR::expr_t* length = b.Sub(as_int64(idl->m_end), as_int64(idl->m_start));
            ASR::expr_t* trips = b.Max(b.Div(b.Add(length, as_int64(idl->m_increment)),
                as_int64(idl->m_increment)), b.i64(0));
            return b.i2i_t(b.Add(as_int64(idl->m_start),
                b.Mul(trips, as_int64(idl->m_increment))), ASRUtils::extract_type(type));
        }

        // The unit, REC=, POS= and the format of an output statement are
        // evaluated before the items are transferred, so they see the
        // variables `vars` of the implied do loops as they are before the
        // statement.
        void set_implied_do_variables_of_specifier(ASR::expr_t*& specifier,
                const std::vector<ASR::symbol_t*>& vars) {
            if (!specifier) return;
            std::map<ASR::symbol_t*, ASR::expr_t*> value_of;
            for (ASR::symbol_t* var : vars) {
                if (value_of.count(var) == 0 &&
                        ASRUtils::expr_references_symbol(specifier, var)) {
                    value_of[var] = value_before_statement(ASRUtils::EXPR(
                        ASR::make_Var_t(al, specifier->base.loc, var)));
                }
            }
            specifier = replace_variables(specifier, value_of);
        }

        // Collects the variables of all implied do loops of an output list.
        static void output_list_variables(ASR::expr_t** values, size_t n_values,
                std::vector<ASR::symbol_t*>& vars) {
            for (size_t i = 0; i < n_values; i++) {
                if (ASR::is_a<ASR::StringFormat_t>(*values[i])) {
                    ASR::StringFormat_t* format = ASR::down_cast<ASR::StringFormat_t>(values[i]);
                    output_list_variables(format->m_args, format->n_args, vars);
                } else if (ASR::is_a<ASR::ImpliedDoLoop_t>(*values[i])) {
                    implied_do_variables(
                        ASR::down_cast<ASR::ImpliedDoLoop_t>(values[i]), vars);
                }
            }
        }

        // Whether the bounds of the implied do loop `idl` refer to `var`.
        static bool bounds_reference(ASR::expr_t* idl, ASR::symbol_t* var) {
            ASR::ImpliedDoLoop_t* loop = ASR::down_cast<ASR::ImpliedDoLoop_t>(idl);
            return ASRUtils::expr_references_symbol(loop->m_start, var) ||
                ASRUtils::expr_references_symbol(loop->m_end, var) ||
                ASRUtils::expr_references_symbol(loop->m_increment, var);
        }

        // The items of an output list are evaluated in order: an item before
        // an implied do loop has the value that the variable of the loop had
        // before, and an item after it the value that the loop leaves. This
        // pass evaluates the loops before the statement or expands them, so
        // the value that an item outside of a loop needs is stored in a
        // variable before the statement.
        void set_implied_do_variables_of_items(ASR::expr_t** values, size_t n_values) {
            std::vector<std::vector<ASR::symbol_t*>> nests(n_values);
            for (size_t i = 0; i < n_values; i++) {
                if (ASR::is_a<ASR::StringFormat_t>(*values[i])) {
                    ASR::StringFormat_t* format = ASR::down_cast<ASR::StringFormat_t>(values[i]);
                    std::vector<ASR::symbol_t*> vars;
                    output_list_variables(format->m_args, format->n_args, vars);
                    set_implied_do_variables_of_specifier(format->m_fmt, vars);
                    set_implied_do_variables_of_items(format->m_args, format->n_args);
                } else if (ASR::is_a<ASR::ImpliedDoLoop_t>(*values[i])) {
                    implied_do_variables(
                        ASR::down_cast<ASR::ImpliedDoLoop_t>(values[i]), nests[i]);
                }
            }
            // The values at item `i` of the variables of implied do loops
            std::map<ASR::symbol_t*, ASR::expr_t*> value_of;
            // The variables of earlier loops whose value is not known
            std::set<ASR::symbol_t*> unknown;
            for (size_t i = 0; i < n_values; i++) {
                // Item `i` can use the variable of a later loop, and the bounds
                // of a loop its own variable (`j = j, n`)
                for (size_t j = i; j < n_values; j++) {
                    for (ASR::symbol_t* var : nests[j]) {
                        if (value_of.count(var) == 0 && unknown.count(var) == 0 &&
                                (j == i ? bounds_reference(values[i], var)
                                : ASRUtils::expr_references_symbol(values[i], var))) {
                            value_of[var] = value_before_statement(ASRUtils::EXPR(
                                ASR::make_Var_t(al, values[i]->base.loc, var)));
                        }
                    }
                }
                if (!ASR::is_a<ASR::ImpliedDoLoop_t>(*values[i])) {
                    values[i] = replace_variables(values[i], value_of);
                    continue;
                }
                if (!value_of.empty()) {
                    ASRUtils::ExprStmtDuplicator duplicator(al);
                    values[i] = duplicator.duplicate_expr(values[i]);
                }
                ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(values[i]);
                idl->m_start = replace_variables(idl->m_start, value_of);
                idl->m_end = replace_variables(idl->m_end, value_of);
                idl->m_increment = replace_variables(idl->m_increment, value_of);
                std::set<ASR::symbol_t*> unknown_before = unknown;
                for (ASR::symbol_t* var : nests[i]) {
                    value_of.erase(var);
                    unknown.insert(var);
                }
                for (size_t j = 0; j < idl->n_values; j++) {
                    idl->m_values[j] = replace_variables(idl->m_values[j], value_of);
                }
                ASR::expr_t* value = value_after_loop(idl, unknown_before);
                if (!value) continue;
                ASR::symbol_t* var = ASR::down_cast<ASR::Var_t>(idl->m_var)->m_v;
                for (size_t j = i + 1; j < n_values; j++) {
                    if (ASRUtils::expr_references_symbol(values[j], var)) {
                        value_of[var] = value_before_statement(value);
                        unknown.erase(var);
                        break;
                    }
                }
            }
        }

        // An implied do loop of an output list leaves its variable at its
        // final value (F2023 12.6.3). The values may be written without a
        // loop, expanded at compile time, so the loops run again, without
        // values, after the statement, and the backends set the variables as
        // for any DO loop.
        void set_implied_do_variables_after(ASR::expr_t** values, size_t n_values) {
            for (size_t i = 0; i < n_values; i++) {
                if (ASR::is_a<ASR::StringFormat_t>(*values[i])) {
                    ASR::StringFormat_t* format = ASR::down_cast<ASR::StringFormat_t>(values[i]);
                    set_implied_do_variables_after(format->m_args, format->n_args);
                } else if (ASR::is_a<ASR::ImpliedDoLoop_t>(*values[i])) {
                    ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(values[i]);
                    std::vector<ASR::symbol_t*> nest, enclosing;
                    implied_do_variables(idl, nest);
                    if (can_run_implied_do_again(idl, nest, enclosing)) {
                        pass_result_after.push_back(al, implied_do_variable_loop(idl, true));
                    }
                }
            }
        }

        void visit_Print(const ASR::Print_t &x) {
            set_implied_do_variables_of_items(const_cast<ASR::expr_t**>(&x.m_text), 1);
            set_implied_do_variables_after(const_cast<ASR::expr_t**>(&x.m_text), 1);
            /*
                integer :: i
                print *, (i, i=1, 10)

                TO

                integer :: i
                print *, [(i, i=1, 10)]
            */
            if(ASR::is_a<ASR::String_t>(*ASRUtils::extract_type(ASRUtils::expr_type(x.m_text)))){
                ASR::Print_t* print_stmt = const_cast<ASR::Print_t*>(&x);
                ASR::expr_t** current_expr_copy_9 = current_expr;
                current_expr = const_cast<ASR::expr_t**>(&(print_stmt->m_text));
                this->call_replacer();
                current_expr = current_expr_copy_9;
                if( !remove_original_statement ) {
                    this->visit_expr(*print_stmt->m_text);
                }
            } else {
                LCOMPILERS_ASSERT_MSG(false, "print should support stringFormat or single string");
            }
        }

        void visit_StringFormat(const ASR::StringFormat_t &x) {
            /*
                integer :: i
                write(*, '(i)') (i, i=1, 10)

                TO

                integer :: i
                write(*, '(i)') [(i, i=1, 10)]
            */
            ASR::StringFormat_t* string_format_stmt = const_cast<ASR::StringFormat_t*>(&x);
            for(size_t i = 0; i < x.n_args; i++) {
                ASR::expr_t* value = x.m_args[i];
                if (ASR::is_a<ASR::ImpliedDoLoop_t>(*value)) {
                    ASR::ImpliedDoLoop_t* implied_do_loop = ASR::down_cast<ASR::ImpliedDoLoop_t>(value);
                    // Expand a loop whose values one temporary array cannot
                    // hold into its values, unless it is long or has bounds
                    // that are not known, and otherwise store the values.
                    if (needs_separate_values(implied_do_loop)) {
                        Vec<ASR::expr_t*> values;
                        values.reserve(al, 16);
                        if (any_value(implied_do_loop, has_to_be_stored) ||
                                !expand_implied_do_loop_flat(implied_do_loop, values,
                                    max_expanded_values(implied_do_loop))) {
                            values.n = 0;
                            values.push_back(al, pass_options.supports_stored_io_items ?
                                stored_io_items(implied_do_loop) :
                                report_unsupported_io_items(value));
                        }
                        Vec<ASR::expr_t*> new_args;
                        new_args.reserve(al, x.n_args + values.size());
                        for (size_t j = 0; j < i; j++) {
                            new_args.push_back(al, x.m_args[j]);
                        }
                        for (size_t j = 0; j < values.size(); j++) {
                            new_args.push_back(al, values[j]);
                        }
                        for (size_t j = i + 1; j < x.n_args; j++) {
                            new_args.push_back(al, x.m_args[j]);
                        }
                        string_format_stmt->m_args = new_args.p;
                        string_format_stmt->n_args = new_args.size();
                        i = i + values.size() - 1;
                        continue;
                    }
                    ASR::asr_t* array_constant = create_array_constant(x, value);
                    string_format_stmt->m_args[i] = ASRUtils::EXPR(array_constant);

                    replacer.result_var = value;
                    resultvar2value[replacer.result_var] = ASRUtils::EXPR(array_constant);
                    ASR::expr_t** current_expr_copy_9 = current_expr;
                    current_expr = const_cast<ASR::expr_t**>(&(string_format_stmt->m_args[i]));
                    this->call_replacer();
                    current_expr = current_expr_copy_9;
                    if( !remove_original_statement ) {
                        this->visit_expr(*string_format_stmt->m_args[i]);
                    }
                } else {
                    ASR::expr_t** current_expr_copy_9 = current_expr;
                    current_expr = const_cast<ASR::expr_t**>(&(string_format_stmt->m_args[i]));
                    this->call_replacer();
                    current_expr = current_expr_copy_9;
                    if( !remove_original_statement ) {
                        this->visit_expr(*string_format_stmt->m_args[i]);
                    }
                }
            }
        }

        // Collects the variables an expression refers to.
        class VariablesOf : public ASR::BaseWalkVisitor<VariablesOf> {
        public:
            std::set<ASR::symbol_t*> &syms;
            VariablesOf(std::set<ASR::symbol_t*> &syms_) : syms(syms_) {}
            void visit_Var(const ASR::Var_t &x) {
                syms.insert(x.m_v);
            }
        };

        // Whether `e` refers to a variable of `syms`.
        static bool references_any(ASR::expr_t *e,
                const std::set<ASR::symbol_t*> &syms) {
            if (e == nullptr) return false;
            for (ASR::symbol_t *sym : syms) {
                if (ASRUtils::expr_references_symbol(e, sym)) return true;
            }
            return false;
        }

        // A copy of `e` in which the variable of an earlier implied DO loop
        // is replaced by the value it has after its loop.
        ASR::expr_t *with_values_after_loops(ASR::expr_t *e,
                std::map<ASR::symbol_t*, ASR::expr_t*> &after_loop) {
            if (after_loop.empty()) return e;
            ASRUtils::ExprStmtDuplicator dup(al);
            ASR::expr_t *copy = dup.duplicate_expr(e);
            AssociateVarResolver resolver(al, after_loop);
            resolver.current_expr = &copy;
            resolver.replace_expr(copy);
            return copy;
        }

        // The array `a` of `(a(i), i = m, n, s)`, a rank 1 array indexed by
        // the loop variable, or nullptr.
        static ASR::expr_t *implied_do_array(ASR::ImpliedDoLoop_t *idl) {
            if (idl->n_values != 1 || !ASR::is_a<ASR::ArrayItem_t>(*idl->m_values[0])) {
                return nullptr;
            }
            ASR::ArrayItem_t *item = ASR::down_cast<ASR::ArrayItem_t>(idl->m_values[0]);
            if (item->n_args != 1 || item->m_args[0].m_left || item->m_args[0].m_step ||
                    item->m_args[0].m_right == nullptr ||
                    !ASR::is_a<ASR::Var_t>(*item->m_args[0].m_right) ||
                    !ASR::is_a<ASR::Var_t>(*idl->m_var) ||
                    ASR::down_cast<ASR::Var_t>(item->m_args[0].m_right)->m_v !=
                        ASR::down_cast<ASR::Var_t>(idl->m_var)->m_v ||
                    ASRUtils::extract_n_dims_from_ttype(
                        ASRUtils::expr_type(item->m_v)) != 1) {
                return nullptr;
            }
            return item->m_v;
        }

        // A formatted READ from an internal file transfers its items in one
        // call, which reads the record from its start, so its implied DO
        // loops cannot be read one iteration at a time. When every one is
        // `(a(i), i = m, n, s)`, it reads the section `a(m:n:s)` instead,
        // and afterwards `i` has the value it has after the loop,
        // `m + max((n - m + s) / s, 0) * s`. The section is taken before the
        // statement, so a variable of an earlier implied DO loop in its
        // bounds (or in a subscript of a later item) stands for the value it
        // has after that loop, and when its bounds use a variable that an
        // earlier item of the statement reads, the whole array `a` is read
        // instead.
        void read_internal_implied_do_loops(const ASR::FileRead_t &x) {
            ASR::expr_t **values = x.m_values;
            size_t n_values = x.n_values;
            if (ASR::is_a<ASR::IntegerConstant_t>(*x.m_fmt) && n_values == 1 &&
                    ASR::is_a<ASR::StringFormat_t>(*values[0])) {
                ASR::StringFormat_t *sf = ASR::down_cast<ASR::StringFormat_t>(values[0]);
                values = sf->m_args;
                n_values = sf->n_args;
            }
            bool has_implied_do = false;
            for (size_t i = 0; i < n_values; i++) {
                if (ASR::is_a<ASR::ImpliedDoLoop_t>(*values[i])) {
                    if (implied_do_array(ASR::down_cast<ASR::ImpliedDoLoop_t>(
                            values[i])) == nullptr) {
                        return;
                    }
                    has_implied_do = true;
                }
            }
            if (!has_implied_do) return;
            std::set<ASR::symbol_t*> items_read;
            // The value that the variable of an earlier implied DO loop
            // has after its loop, in terms of values before the statement.
            std::map<ASR::symbol_t*, ASR::expr_t*> after_loop;
            // The variables of earlier implied DO loops.
            std::set<ASR::symbol_t*> loop_vars;
            std::vector<ASR::expr_t*> new_values(values, values + n_values);
            std::vector<ASR::stmt_t*> loop_variables;
            for (size_t i = 0; i < n_values; i++) {
                if (!ASR::is_a<ASR::ImpliedDoLoop_t>(*values[i])) {
                    // A loop variable is set after the statement, so a
                    // later item can only use one in a subscript, as the
                    // value it has after its loop.
                    if (ASR::is_a<ASR::Var_t>(*values[i]) && loop_vars.count(
                            ASR::down_cast<ASR::Var_t>(values[i])->m_v)) {
                        return;
                    }
                    for (ASR::symbol_t *var : loop_vars) {
                        if (ASRUtils::expr_references_symbol(values[i], var) &&
                                (after_loop.count(var) == 0 ||
                                references_any(after_loop[var], items_read))) {
                            return;
                        }
                    }
                    new_values[i] = with_values_after_loops(values[i], after_loop);
                    VariablesOf(items_read).visit_expr(*values[i]);
                    continue;
                }
                ASR::ImpliedDoLoop_t *idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(values[i]);
                const Location &loc = idl->base.base.loc;
                ASRUtils::ASRBuilder b(al, loc);
                ASR::expr_t *array = with_values_after_loops(implied_do_array(idl),
                    after_loop);
                ASR::ttype_t *int_type = ASRUtils::expr_type(idl->m_var);
                ASR::symbol_t *var = ASR::down_cast<ASR::Var_t>(idl->m_var)->m_v;
                ASR::expr_t *step = idl->m_increment ? idl->m_increment
                    : b.i_t(1, int_type);
                ASR::expr_t *start = with_values_after_loops(idl->m_start, after_loop);
                ASR::expr_t *end = with_values_after_loops(idl->m_end, after_loop);
                step = with_values_after_loops(step, after_loop);
                bool bounds_read = references_any(start, items_read) ||
                    references_any(end, items_read) ||
                    references_any(step, items_read);
                VariablesOf(items_read).visit_expr(*array);
                loop_vars.insert(var);
                if (bounds_read) {
                    return;
                } else {
                    ASRUtils::ExprStmtDuplicator dup(al);
                    after_loop[var] = b.Add(dup.duplicate_expr(start),
                        b.Mul(b.Max(b.Div(b.Add(b.Sub(dup.duplicate_expr(end),
                            dup.duplicate_expr(start)), dup.duplicate_expr(step)),
                            dup.duplicate_expr(step)), b.i_t(0, int_type)),
                            dup.duplicate_expr(step)));
                    items_read.erase(var);
                    Vec<ASR::array_index_t> args; args.reserve(al, 1);
                    ASR::array_index_t ai;
                    ai.loc = loc;
                    ai.m_left = start;
                    ai.m_right = end;
                    ai.m_step = step;
                    args.push_back(al, ai);
                    Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
                    dims.push_back(al, b.set_dim(nullptr, nullptr));
                    ASR::ttype_t *section_type = ASRUtils::make_Array_t_util(al, loc,
                        ASRUtils::duplicate_type(al, ASRUtils::extract_type(
                            ASRUtils::expr_type(array))), dims.p, dims.size());
                    new_values[i] = ASRUtils::EXPR(ASR::make_ArraySection_t(al, loc,
                        array, args.p, args.size(), section_type, nullptr));
                }
                ASRUtils::ExprStmtDuplicator dup(al);
                ASR::expr_t *loop_step = idl->m_increment ? idl->m_increment
                    : b.i_t(1, int_type);
                ASR::expr_t *trip_count = b.Max(b.Div(b.Add(b.Sub(
                    dup.duplicate_expr(idl->m_end), dup.duplicate_expr(idl->m_start)),
                    dup.duplicate_expr(loop_step)), dup.duplicate_expr(loop_step)),
                    b.i_t(0, int_type));
                loop_variables.push_back(b.Assignment(dup.duplicate_expr(idl->m_var),
                    b.Add(dup.duplicate_expr(idl->m_start),
                        b.Mul(trip_count, dup.duplicate_expr(loop_step)))));
            }
            for (size_t i = 0; i < n_values; i++) {
                values[i] = new_values[i];
            }
            remove_original_statement = true;
            pass_result.push_back(al, const_cast<ASR::stmt_t*>(&x.base));
            for (ASR::stmt_t *s : loop_variables) {
                pass_result.push_back(al, s);
            }
        }

        // One variable, and the components selected from it. An empty
        // `members` is the whole variable. `pointer_component` is set when a
        // selected component has the POINTER attribute: that component's
        // target may be any compatible target object, or any compatible
        // component of this one. `type` is the type of the designated object.
        struct StorageRef {
            ASR::symbol_t *root = nullptr;
            std::vector<ASR::symbol_t*> members;
            ASR::ttype_t *type = nullptr;
            bool pointer_component = false;
        };

        // A whole variable overlaps every component of itself. Otherwise the
        // paths overlap when one is a prefix of the other. Distinct
        // components of one object, such as `b%n` and `b%iz`, do not.
        static bool component_paths_overlap(const std::vector<ASR::symbol_t*> &a,
                const std::vector<ASR::symbol_t*> &b) {
            size_t n = std::min(a.size(), b.size());
            for (size_t i = 0; i < n; i++) {
                if (a[i] != b[i]) return false;
            }
            return true;
        }

        static void append_array_indices(std::vector<ASR::expr_t*> &dst,
                ASR::array_index_t *args, size_t n_args) {
            for (size_t i = 0; i < n_args; i++) {
                if (args[i].m_left) dst.push_back(args[i].m_left);
                if (args[i].m_right) dst.push_back(args[i].m_right);
                if (args[i].m_step) dst.push_back(args[i].m_step);
            }
        }

        // The variable and component path that the data designator `e`
        // names, and the expressions used to address it (subscripts and
        // substring bounds). Returns false if `e` is not a variable,
        // element, section, component or substring, or has a vector subscript.
        static bool decode_data_designator(ASR::expr_t *e, StorageRef &ref,
                std::vector<ASR::expr_t*> &indices) {
            ASR::ttype_t *orig_type = e ? ASRUtils::expr_type(e) : nullptr;
            std::vector<ASR::symbol_t*> members;
            bool pointer_component = false;
            while (e) {
                if (is_a<ASR::Var_t>(*e)) {
                    ref.root = ASRUtils::symbol_get_past_external(
                        down_cast<ASR::Var_t>(e)->m_v);
                    std::reverse(members.begin(), members.end());
                    ref.members = members;
                    ref.type = orig_type;
                    ref.pointer_component = pointer_component;
                    return true;
                } else if (is_a<ASR::ArrayItem_t>(*e)) {
                    ASR::ArrayItem_t *a = down_cast<ASR::ArrayItem_t>(e);
                    if (ASRUtils::is_array_indexed_with_array_indices(a)) return false;
                    append_array_indices(indices, a->m_args, a->n_args);
                    e = a->m_v;
                } else if (is_a<ASR::ArraySection_t>(*e)) {
                    ASR::ArraySection_t *a = down_cast<ASR::ArraySection_t>(e);
                    if (ASRUtils::is_array_indexed_with_array_indices(a)) return false;
                    append_array_indices(indices, a->m_args, a->n_args);
                    e = a->m_v;
                } else if (is_a<ASR::StructInstanceMember_t>(*e)) {
                    ASR::StructInstanceMember_t *m = down_cast<ASR::StructInstanceMember_t>(e);
                    ASR::symbol_t *mem = ASRUtils::symbol_get_past_external(m->m_m);
                    members.push_back(mem);
                    if (is_a<ASR::Variable_t>(*mem) && is_a<ASR::Pointer_t>(
                            *down_cast<ASR::Variable_t>(mem)->m_type)) {
                        pointer_component = true;
                    }
                    e = m->m_v;
                } else if (is_a<ASR::StringItem_t>(*e)) {
                    ASR::StringItem_t *si = down_cast<ASR::StringItem_t>(e);
                    if (si->m_idx) indices.push_back(si->m_idx);
                    e = si->m_arg;
                } else if (is_a<ASR::StringSection_t>(*e)) {
                    ASR::StringSection_t *ss = down_cast<ASR::StringSection_t>(e);
                    if (ss->m_start) indices.push_back(ss->m_start);
                    if (ss->m_end) indices.push_back(ss->m_end);
                    if (ss->m_step) indices.push_back(ss->m_step);
                    e = ss->m_arg;
                } else {
                    return false;
                }
            }
            return false;
        }

        // Whether the variables `a` and `b` may share storage: they are the
        // same, either is a pointer (which includes an ASSOCIATE name and
        // EQUIVALENCE outside common blocks), both have TARGET, or they are
        // in one common block, but not both members of the same view of it,
        // whose members are laid out one after another.
        static bool may_share_storage(ASR::symbol_t *a, ASR::symbol_t *b) {
            if (a == b) return true;
            if (!is_a<ASR::Variable_t>(*a) || !is_a<ASR::Variable_t>(*b)) return false;
            ASR::Variable_t *u = down_cast<ASR::Variable_t>(a);
            ASR::Variable_t *v = down_cast<ASR::Variable_t>(b);
            if (is_a<ASR::Pointer_t>(*u->m_type) || is_a<ASR::Pointer_t>(*v->m_type) ||
                    (u->m_target_attr && v->m_target_attr)) {
                return true;
            }
            ASR::CommonBlock_t *uc = ASRUtils::get_common_block(u);
            ASR::CommonBlock_t *vc = ASRUtils::get_common_block(v);
            auto is_member = [&](ASR::CommonBlock_t *c, ASR::symbol_t *s) {
                return std::find(c->m_members, c->m_members + c->n_members, s) !=
                    c->m_members + c->n_members;
            };
            return uc && vc && std::string(uc->m_link_name) == vc->m_link_name &&
                (uc != vc || !is_member(uc, a) || !is_member(vc, b));
        }

        // Whether two types are distinct intrinsic types (or distinct kinds
        // of the same intrinsic type) that cannot alias through Fortran
        // pointer association. Real(k) and Complex(k) of the same kind can
        // alias via %re / %im.
        static bool intrinsic_types_disjoint(ASR::ttype_t *a, ASR::ttype_t *b) {
            if (!a || !b) return false;
            ASR::ttype_t *ta = ASRUtils::extract_type(a);
            ASR::ttype_t *tb = ASRUtils::extract_type(b);
            auto is_intrinsic = [](ASR::ttype_t *t) {
                return is_a<ASR::Integer_t>(*t) || is_a<ASR::Real_t>(*t) ||
                    is_a<ASR::Complex_t>(*t) || is_a<ASR::Logical_t>(*t) ||
                    is_a<ASR::String_t>(*t);
            };
            if (!is_intrinsic(ta) || !is_intrinsic(tb)) return false;
            if (ta->type == tb->type) {
                return ASRUtils::extract_kind_from_ttype_t(ta) !=
                    ASRUtils::extract_kind_from_ttype_t(tb);
            }
            if ((is_a<ASR::Real_t>(*ta) && is_a<ASR::Complex_t>(*tb)) ||
                    (is_a<ASR::Complex_t>(*ta) && is_a<ASR::Real_t>(*tb))) {
                return ASRUtils::extract_kind_from_ttype_t(ta) !=
                    ASRUtils::extract_kind_from_ttype_t(tb);
            }
            return true;
        }

        // Whether `ref` could be the target of a Fortran POINTER component.
        // A local non-TARGET, non-POINTER variable not in a COMMON block
        // cannot be pointed to by any Fortran pointer component.
        static bool may_be_pointer_target(const StorageRef &ref) {
            if (ref.pointer_component) return true;
            if (!ref.root || !is_a<ASR::Variable_t>(*ref.root)) return true;
            ASR::Variable_t *v = down_cast<ASR::Variable_t>(ref.root);
            if (is_a<ASR::Pointer_t>(*v->m_type) || v->m_target_attr ||
                    ASRUtils::get_common_block(v) != nullptr) {
                return true;
            }
            if (v->m_intent != ASR::intentType::Local) {
                return true;
            }
            SymbolTable *scope = v->m_parent_symtab;
            if (scope == nullptr || scope->asr_owner == nullptr ||
                    is_a<ASR::unit_t>(*scope->asr_owner)) {
                return true;
            }
            if (is_a<ASR::symbol_t>(*scope->asr_owner) &&
                    is_a<ASR::Module_t>(*down_cast<ASR::symbol_t>(scope->asr_owner))) {
                return true;
            }
            return false;
        }

        // Whether a reference `ptr_ref` that traverses a Fortran POINTER
        // component may alias `other` through that pointer's target.
        // Unlike root pointer variables (which also represent ASSOCIATE and
        // EQUIVALENCE in ASR), a derived-type POINTER component is always a
        // Fortran pointer and can only associate with a compatible target.
        static bool pointer_component_may_alias(const StorageRef &ptr_ref,
                const StorageRef &other) {
            if (!may_be_pointer_target(other)) return false;
            bool other_may_type_pun = false;
            if (other.root && is_a<ASR::Variable_t>(*other.root)) {
                ASR::Variable_t *v = down_cast<ASR::Variable_t>(other.root);
                if (ASRUtils::get_common_block(v) != nullptr ||
                        (other.members.empty() && is_a<ASR::Pointer_t>(*v->m_type))) {
                    other_may_type_pun = true;
                }
            }
            if (!other_may_type_pun &&
                    intrinsic_types_disjoint(ptr_ref.type, other.type)) {
                return false;
            }
            return true;
        }

        // Whether defining `item` can change a value `use` reads. The same
        // variable overlaps when one component path is a prefix of the other.
        // A pointer component may target any compatible target object. A
        // different variable overlaps when the variables themselves may share
        // storage, or when a non-pointer component of the item may (a target
        // component, compared with that variable).
        static bool storage_refs_conflict(const StorageRef &item, const StorageRef &use) {
            if (item.root == use.root &&
                    component_paths_overlap(item.members, use.members)) {
                return true;
            }
            if (item.pointer_component && pointer_component_may_alias(item, use)) {
                return true;
            }
            if (use.pointer_component && pointer_component_may_alias(use, item)) {
                return true;
            }
            if (item.root == use.root) {
                return false;
            }
            if (may_share_storage(item.root, use.root)) return true;
            for (ASR::symbol_t *m : item.members) {
                if (is_a<ASR::Variable_t>(*m) &&
                        !is_a<ASR::Pointer_t>(*down_cast<ASR::Variable_t>(m)->m_type) &&
                        may_share_storage(m, use.root)) {
                    return true;
                }
            }
            return false;
        }

        // Collects the variables that the input items `values` define, and
        // what is evaluated before any value is read: the bounds of their
        // implied DO loops and the subscripts of the items. Returns false
        // for an item that the backend cannot read in a READ with nested
        // implied DO loops: in a loop, anything but a scalar of intrinsic
        // type; anywhere, a real or complex item of a kind other than 4 and
        // 8, which the runtime stores as one of those, a vector-subscripted
        // item, whose copy would be read instead (#15410), or an
        // allocatable scalar that is not a character, which a formatted
        // READ does not store (#15698).
        static bool collect_read_items(ASR::expr_t **values, size_t n_values,
                bool in_loop, std::vector<StorageRef> &items,
                std::vector<ASR::expr_t*> &uses) {
            for (size_t i = 0; i < n_values; i++) {
                if (is_a<ASR::ImpliedDoLoop_t>(*values[i])) {
                    ASR::ImpliedDoLoop_t *idl = down_cast<ASR::ImpliedDoLoop_t>(values[i]);
                    uses.insert(uses.end(), {idl->m_var, idl->m_start, idl->m_end,
                        idl->m_increment});
                    if (!collect_read_items(idl->m_values, idl->n_values, true,
                            items, uses)) {
                        return false;
                    }
                    continue;
                }
                ASR::ttype_t *type = ASRUtils::expr_type(values[i]);
                ASR::ttype_t *t = ASRUtils::extract_type(type);
                bool is_real = is_a<ASR::Real_t>(*t) || is_a<ASR::Complex_t>(*t);
                int kind = is_real ? ASRUtils::extract_kind_from_ttype_t(t) : 4;
                bool is_scalar = !ASRUtils::is_array(type) &&
                    !is_a<ASR::Allocatable_t>(*type) && !is_a<ASR::Pointer_t>(*type);
                bool is_intrinsic = is_real || is_a<ASR::Integer_t>(*t) ||
                    is_a<ASR::Logical_t>(*t) || is_a<ASR::String_t>(*t);
                if ((kind != 4 && kind != 8) ||
                        (in_loop && !(is_scalar && is_intrinsic)) ||
                        (is_a<ASR::Allocatable_t>(*type) && !ASRUtils::is_array(type) &&
                            !is_a<ASR::String_t>(*t))) {
                    return false;
                }
                StorageRef item;
                std::vector<ASR::expr_t*> indices;
                if (!decode_data_designator(values[i], item, indices)) return false;
                items.push_back(item);
                uses.insert(uses.end(), indices.begin(), indices.end());
            }
            return true;
        }

        // The variables that expressions use, and whether they call a
        // procedure that is not intrinsic, which may use any variable.
        // A component reference is that component, not the whole variable.
        class StorageUseCollector : public ASR::BaseWalkVisitor<StorageUseCollector> {
        public:
            std::vector<StorageRef> refs;
            bool calls_procedure = false;

            StorageUseCollector() { visit_compile_time_value = false; }

            void record(const ASR::expr_t *e) {
                ASR::expr_t *expr = const_cast<ASR::expr_t*>(e);
                StorageRef ref;
                std::vector<ASR::expr_t*> indices;
                if (ArrayConstantVisitor::decode_data_designator(expr, ref, indices)) {
                    refs.push_back(ref);
                    for (ASR::expr_t *index : indices) {
                        visit_expr(*index);
                    }
                    return;
                }
                visit_expr_fallback(expr);
            }

            void visit_expr_fallback(ASR::expr_t *e) {
                switch (e->type) {
                    case ASR::exprType::ArrayItem:
                        ASR::BaseWalkVisitor<StorageUseCollector>::visit_ArrayItem(
                            *down_cast<ASR::ArrayItem_t>(e));
                        break;
                    case ASR::exprType::ArraySection:
                        ASR::BaseWalkVisitor<StorageUseCollector>::visit_ArraySection(
                            *down_cast<ASR::ArraySection_t>(e));
                        break;
                    case ASR::exprType::StructInstanceMember:
                        ASR::BaseWalkVisitor<StorageUseCollector>::visit_StructInstanceMember(
                            *down_cast<ASR::StructInstanceMember_t>(e));
                        break;
                    case ASR::exprType::StringItem:
                        ASR::BaseWalkVisitor<StorageUseCollector>::visit_StringItem(
                            *down_cast<ASR::StringItem_t>(e));
                        break;
                    case ASR::exprType::StringSection:
                        ASR::BaseWalkVisitor<StorageUseCollector>::visit_StringSection(
                            *down_cast<ASR::StringSection_t>(e));
                        break;
                    default:
                        visit_expr(*e);
                        break;
                }
            }

            void visit_Var(const ASR::Var_t &x) { record(&x.base); }
            void visit_ArrayItem(const ASR::ArrayItem_t &x) { record(&x.base); }
            void visit_ArraySection(const ASR::ArraySection_t &x) { record(&x.base); }
            void visit_StructInstanceMember(const ASR::StructInstanceMember_t &x) {
                record(&x.base);
            }
            void visit_StringItem(const ASR::StringItem_t &x) { record(&x.base); }
            void visit_StringSection(const ASR::StringSection_t &x) { record(&x.base); }
            // A bound of an array is not its value, which a READ defines,
            // but the subscripts and calls that designate the array are
            // used.
            void visit_ArrayBound(const ASR::ArrayBound_t &x) {
                StorageRef ref;
                std::vector<ASR::expr_t*> indices;
                if (ArrayConstantVisitor::decode_data_designator(x.m_v, ref, indices)) {
                    for (ASR::expr_t *index : indices) {
                        visit_expr(*index);
                    }
                } else {
                    visit_expr(*x.m_v);
                }
                if (x.m_dim) visit_expr(*x.m_dim);
            }
            void visit_FunctionCall(const ASR::FunctionCall_t &x) {
                ASR::symbol_t *fn = ASRUtils::symbol_get_past_external(x.m_name);
                calls_procedure = calls_procedure || !is_a<ASR::Function_t>(*fn) ||
                    !ASRUtils::is_intrinsic_function2(down_cast<ASR::Function_t>(fn));
                ASR::BaseWalkVisitor<StorageUseCollector>::visit_FunctionCall(x);
            }
        };

        // The backend does a formatted READ with a nested implied DO loop
        // as one data transfer: it runs each implied DO loop of the input
        // list first, collecting the addresses of its items, and then reads
        // the values. So the READ must not define anything those loops use,
        // and the items have to be ones that it can read. Report any other
        // such READ as not yet supported.
        void check_nested_implied_do_read(const ASR::FileRead_t &x) {
            ASR::expr_t **values = x.m_values;
            size_t n_values = x.n_values;
            if (ASR::is_a<ASR::IntegerConstant_t>(*x.m_fmt) && n_values == 1 &&
                    ASR::is_a<ASR::StringFormat_t>(*values[0])) {
                ASR::StringFormat_t *sf = ASR::down_cast<ASR::StringFormat_t>(values[0]);
                values = sf->m_args;
                n_values = sf->n_args;
            }
            if (!ASRUtils::has_nested_implied_do_loop(values, n_values)) return;
            std::vector<StorageRef> items;
            std::vector<ASR::expr_t*> uses;
            bool supported = collect_read_items(values, n_values, false, items, uses);
            StorageUseCollector used;
            for (ASR::expr_t *e : uses) {
                if (e) used.visit_expr(*e);
            }
            supported = supported && !used.calls_procedure;
            for (const StorageRef &item : items) {
                for (const StorageRef &var : used.refs) {
                    supported = supported && !storage_refs_conflict(item, var);
                }
            }
            if (supported) return;
            std::string msg = "this formatted READ with nested implied-do loops "
                "is not yet supported";
            if (pass_options.diagnostics == nullptr) {
                throw LCompilersException(msg);
            }
            pass_options.diagnostics->message_label(msg, {x.base.base.loc},
                "an item may share storage with a loop bound or subscript, "
                "or has a type or kind it cannot read yet",
                diag::Level::Error, diag::Stage::ASRPass);
        }

        ASR::expr_t* to_index_kind(ASR::expr_t* expr) {
            int ikind = get_index_kind();
            ASR::ttype_t* et = ASRUtils::expr_type(expr);
            if (ASRUtils::extract_kind_from_ttype_t(et) == ikind) {
                return expr;
            }
            ASRUtils::ASRBuilder b(al, expr->base.loc);
            return b.i2i_t(expr, ASRUtils::TYPE(ASR::make_Integer_t(
                al, expr->base.loc, ikind)));
        }

        // Decompose a rank-1 vector subscript expression `vec` into loop
        // bounds (`start`, `end`, `step`) over loop variable `iv`, and return
        // the scalar element expression for iteration `iv` (or nullptr if
        // `vec` is not directly indexable).
        ASR::expr_t* decompose_vector_subscript(ASR::expr_t* vec,
                ASR::expr_t* iv, ASR::expr_t*& start, ASR::expr_t*& end,
                ASR::expr_t*& step, const Location& loc) {
            while (ASR::is_a<ASR::ArrayPhysicalCast_t>(*vec)) {
                vec = ASR::down_cast<ASR::ArrayPhysicalCast_t>(vec)->m_arg;
            }
            int ikind = get_index_kind();
            ASRUtils::ExprStmtDuplicator dup(al);
            if (ASR::is_a<ASR::ArraySection_t>(*vec)) {
                ASR::ArraySection_t* sec = ASR::down_cast<ASR::ArraySection_t>(vec);
                int triplets = 0;
                int triplet_pos = -1;
                int vectors = 0;
                int vector_pos = -1;
                for (size_t i = 0; i < sec->n_args; i++) {
                    const ASR::array_index_t& arg = sec->m_args[i];
                    bool indexed = arg.m_left == nullptr && arg.m_right != nullptr &&
                        arg.m_step == nullptr;
                    if (indexed && ASRUtils::is_array(ASRUtils::expr_type(arg.m_right))) {
                        vectors++;
                        vector_pos = static_cast<int>(i);
                    } else if (!indexed) {
                        triplets++;
                        triplet_pos = static_cast<int>(i);
                    }
                }
                if (vectors == 1 && triplets == 0) {
                    ASR::expr_t* inner_elem = decompose_vector_subscript(
                        sec->m_args[vector_pos].m_right, iv, start, end, step, loc);
                    if (!inner_elem) return nullptr;
                    Vec<ASR::array_index_t> args;
                    args.reserve(al, sec->n_args);
                    for (size_t i = 0; i < sec->n_args; i++) {
                        ASR::array_index_t arg = sec->m_args[i];
                        if (static_cast<int>(i) == vector_pos) {
                            arg.m_left = nullptr;
                            arg.m_right = inner_elem;
                            arg.m_step = nullptr;
                        }
                        args.push_back(al, arg);
                    }
                    ASR::ttype_t* elem_type = ASRUtils::duplicate_type(al,
                        ASRUtils::extract_type(ASRUtils::expr_type(vec)));
                    return ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(
                        al, loc, sec->m_v, args.p, args.size(), elem_type,
                        ASR::arraystorageType::ColMajor, nullptr));
                }
                if (vectors == 0 && triplets == 1) {
                    const ASR::array_index_t& triplet = sec->m_args[triplet_pos];
                    start = triplet.m_left
                        ? to_index_kind(dup.duplicate_expr(triplet.m_left))
                        : PassUtils::get_bound(dup.duplicate_expr(sec->m_v),
                            triplet_pos + 1, "lbound", al, ikind);
                    end = triplet.m_right
                        ? to_index_kind(dup.duplicate_expr(triplet.m_right))
                        : PassUtils::get_bound(dup.duplicate_expr(sec->m_v),
                            triplet_pos + 1, "ubound", al, ikind);
                    step = triplet.m_step
                        ? to_index_kind(dup.duplicate_expr(triplet.m_step))
                        : nullptr;
                    Vec<ASR::array_index_t> args;
                    args.reserve(al, sec->n_args);
                    for (size_t i = 0; i < sec->n_args; i++) {
                        ASR::array_index_t arg = sec->m_args[i];
                        if (static_cast<int>(i) == triplet_pos) {
                            arg.m_left = nullptr;
                            arg.m_right = iv;
                            arg.m_step = nullptr;
                        }
                        args.push_back(al, arg);
                    }
                    ASR::ttype_t* elem_type = ASRUtils::duplicate_type(al,
                        ASRUtils::extract_type(ASRUtils::expr_type(vec)));
                    return ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(
                        al, loc, sec->m_v, args.p, args.size(), elem_type,
                        ASR::arraystorageType::ColMajor, nullptr));
                }
                return nullptr;
            }
            if (ASR::is_a<ASR::ArrayItem_t>(*vec)) {
                ASR::ArrayItem_t* inner = ASR::down_cast<ASR::ArrayItem_t>(vec);
                if (!ASRUtils::is_array_indexed_with_array_indices(
                        inner->m_args, inner->n_args)) {
                    return nullptr;
                }
                int vectors = 0;
                int vector_pos = -1;
                for (size_t i = 0; i < inner->n_args; i++) {
                    const ASR::array_index_t& arg = inner->m_args[i];
                    if (arg.m_left == nullptr && arg.m_right != nullptr &&
                            arg.m_step == nullptr &&
                            ASRUtils::is_array(ASRUtils::expr_type(arg.m_right))) {
                        vectors++;
                        vector_pos = static_cast<int>(i);
                    }
                }
                if (vectors != 1) return nullptr;
                ASR::expr_t* inner_elem = decompose_vector_subscript(
                    inner->m_args[vector_pos].m_right, iv, start, end, step, loc);
                if (!inner_elem) return nullptr;
                Vec<ASR::array_index_t> args;
                args.reserve(al, inner->n_args);
                for (size_t i = 0; i < inner->n_args; i++) {
                    ASR::array_index_t arg = inner->m_args[i];
                    if (static_cast<int>(i) == vector_pos) {
                        arg.m_left = nullptr;
                        arg.m_right = inner_elem;
                        arg.m_step = nullptr;
                    }
                    args.push_back(al, arg);
                }
                ASR::ttype_t* elem_type = ASRUtils::duplicate_type(al,
                    ASRUtils::extract_type(ASRUtils::expr_type(vec)));
                return ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(
                    al, loc, inner->m_v, args.p, args.size(), elem_type,
                    ASR::arraystorageType::ColMajor, nullptr));
            }
            if (ASR::is_a<ASR::Var_t>(*vec) ||
                    ASR::is_a<ASR::StructInstanceMember_t>(*vec)) {
                start = PassUtils::get_bound(dup.duplicate_expr(vec), 1,
                    "lbound", al, ikind);
                end = PassUtils::get_bound(dup.duplicate_expr(vec), 1,
                    "ubound", al, ikind);
                step = nullptr;
                Vec<ASR::array_index_t> args;
                args.reserve(al, 1);
                ASR::array_index_t arg;
                arg.loc = loc;
                arg.m_left = nullptr;
                arg.m_right = iv;
                arg.m_step = nullptr;
                args.push_back(al, arg);
                ASR::ttype_t* elem_type = ASRUtils::duplicate_type(al,
                    ASRUtils::extract_type(ASRUtils::expr_type(vec)));
                return ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(
                    al, loc, vec, args.p, args.size(), elem_type,
                    ASR::arraystorageType::ColMajor, nullptr));
            }
            return nullptr;
        }

        // Adds the variables that `x` refers to to `variables`.
        static void add_variables(ASR::expr_t* x, std::set<ASR::symbol_t*>& variables) {
            class Collector : public ASR::BaseWalkVisitor<Collector> {
                std::set<ASR::symbol_t*>& variables;
            public:
                Collector(std::set<ASR::symbol_t*>& variables_) : variables(variables_) {}
                void visit_Var(const ASR::Var_t& x) {
                    variables.insert(x.m_v);
                }
            } collector(variables);
            collector.visit_expr(*x);
        }

        // The items of the READ input list before the one that is being
        // expanded, and the variables of the implied DO loops around it
        std::vector<ASR::expr_t*> read_items_before;
        std::set<ASR::symbol_t*> read_loop_variables;

        static bool has_pointer_component(ASR::expr_t* x) {
            class PointerComponent : public ASR::BaseWalkVisitor<PointerComponent> {
            public:
                bool found = false;
                void visit_StructInstanceMember(const ASR::StructInstanceMember_t& x) {
                    found = found || ASRUtils::is_pointer(ASRUtils::symbol_type(x.m_m));
                    ASR::BaseWalkVisitor<PointerComponent>::visit_StructInstanceMember(x);
                }
            } component;
            component.visit_expr(*x);
            return component.found;
        }

        // Whether only procedures with host access to it can refer to the
        // variable of the input item `item` by themselves; adds the scope of
        // the variable to `scopes`. False for a variable of a module or a
        // common block, a pointer, a target and a component.
        static bool is_local_read_item(ASR::expr_t* item, std::set<SymbolTable*>& scopes) {
            if (ASR::is_a<ASR::ImpliedDoLoop_t>(*item)) {
                ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(item);
                for (size_t i = 0; i < idl->n_values; i++) {
                    if (!is_local_read_item(idl->m_values[i], scopes)) return false;
                }
                return true;
            }
            if (ASR::is_a<ASR::ArrayItem_t>(*item)) {
                item = ASR::down_cast<ASR::ArrayItem_t>(item)->m_v;
            } else if (ASR::is_a<ASR::ArraySection_t>(*item)) {
                item = ASR::down_cast<ASR::ArraySection_t>(item)->m_v;
            }
            if (!ASR::is_a<ASR::Var_t>(*item)) return false;
            ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(item)->m_v;
            if (!ASR::is_a<ASR::Variable_t>(*sym)) return false;
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
            if (var->m_target_attr || ASRUtils::is_pointer(var->m_type)) return false;
            ASR::asr_t* owner = var->m_parent_symtab->asr_owner;
            if (!owner || !ASR::is_a<ASR::symbol_t>(*owner) ||
                    !(ASR::is_a<ASR::Function_t>(*ASR::down_cast<ASR::symbol_t>(owner)) ||
                      ASR::is_a<ASR::Block_t>(*ASR::down_cast<ASR::symbol_t>(owner)) ||
                      ASR::is_a<ASR::Program_t>(*ASR::down_cast<ASR::symbol_t>(owner)))) {
                return false;
            }
            scopes.insert(var->m_parent_symtab);
            return true;
        }

        // Whether a function that `x` refers to may read a variable that an
        // item of `read_items_before` defines, other than as its argument.
        bool functions_may_read_items(ASR::expr_t* x) {
            class Callees : public ASR::BaseWalkVisitor<Callees> {
            public:
                std::vector<ASR::symbol_t*> names;
                void visit_FunctionCall(const ASR::FunctionCall_t& x) {
                    names.push_back(x.m_name);
                    ASR::BaseWalkVisitor<Callees>::visit_FunctionCall(x);
                }
                void visit_Var(const ASR::Var_t& x) {
                    // A procedure that is an argument may be called
                    if (!ASR::is_a<ASR::Variable_t>(
                            *ASRUtils::symbol_get_past_external(x.m_v))) {
                        names.push_back(x.m_v);
                    }
                }
            } callees;
            callees.visit_expr(*x);
            if (callees.names.empty()) return false;
            std::set<SymbolTable*> scopes;
            for (ASR::expr_t* item : read_items_before) {
                if (!is_local_read_item(item, scopes)) return true;
            }
            for (ASR::symbol_t* name : callees.names) {
                ASR::symbol_t* callee = ASRUtils::symbol_get_past_external(name);
                if (!ASR::is_a<ASR::Function_t>(*callee)) return true;
                for (SymbolTable* scope = ASRUtils::symbol_parent_symtab(callee);
                        scope; scope = scope->parent) {
                    if (scopes.count(scope) > 0) return true;
                }
            }
            return false;
        }

        // Whether the READ statement itself may define a variable that the
        // value of `x` depends on, so that `x` cannot be evaluated before
        // the statement (Fortran 2023 12.6.4.5.1).
        bool may_depend_on_read_items(ASR::expr_t* x) {
            if (references_any(x, read_loop_variables)) return true;
            if (read_items_before.empty()) return false;
            if (functions_may_read_items(x) || has_pointer_component(x)) return true;
            std::set<ASR::symbol_t*> read, defined;
            add_variables(x, read);
            for (ASR::expr_t* item : read_items_before) {
                add_variables(item, defined);
            }
            bool reads_variable = false;
            for (ASR::symbol_t* sym : read) {
                ASR::symbol_t* s = ASRUtils::symbol_get_past_external(sym);
                if (!ASR::is_a<ASR::Variable_t>(*s)) continue;
                reads_variable = true;
                ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(s);
                if (defined.count(sym) > 0 || var->m_target_attr ||
                        ASRUtils::is_pointer(var->m_type)) {
                    return true;
                }
            }
            if (!reads_variable) return false;
            // A pointer may be another name for a variable that `x` reads.
            // Associate names and equivalenced variables are pointers here,
            // also for variables without the TARGET attribute.
            for (ASR::symbol_t* sym : defined) {
                ASR::symbol_t* s = ASRUtils::symbol_get_past_external(sym);
                if (ASR::is_a<ASR::Variable_t>(*s) && ASRUtils::is_pointer(
                        ASR::down_cast<ASR::Variable_t>(s)->m_type)) {
                    return true;
                }
            }
            for (ASR::expr_t* item : read_items_before) {
                if (has_pointer_component(item)) return true;
            }
            return false;
        }

        // Evaluates the vector subscript `vec`, e.g. `[(i, i=n,1,-1)]` or
        // `n - v`, into an array before the READ statement and returns that
        // array, or nullptr if this could change its value.
        ASR::expr_t* evaluate_vector_subscript(ASR::expr_t* vec, const Location& loc) {
            if (may_depend_on_read_items(vec)) return nullptr;
            if (ASR::is_a<ASR::FunctionCall_t>(*vec) &&
                    !ASRUtils::is_allocatable(ASRUtils::expr_type(vec))) {
                // A function stores its result directly into the target of
                // an assignment, which would have to be allocated before.
                // An operand is returned into a temporary instead.
                ASR::expr_t* zero = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                    al, loc, 0, ASRUtils::extract_type(ASRUtils::expr_type(vec))));
                ASRUtils::make_ArrayBroadcast_t_util(al, loc, vec, zero);
                vec = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, loc, vec,
                    ASR::binopType::Add, zero, ASRUtils::expr_type(vec), nullptr));
            }
            ASR::ttype_t* type = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(
                al, loc, ASRUtils::create_array_type_with_empty_dims(al, 1,
                    ASRUtils::expr_type(vec))));
            std::string name = current_scope->get_unique_name("__vsub_");
            ASR::expr_t* array = PassUtils::create_auxiliary_variable(
                loc, name, al, current_scope, type);
            ASR::stmt_t* assign = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                al, loc, array, vec, nullptr, true, false));
            visit_stmt(*assign);
            if (!remove_original_statement) {
                pass_result.push_back(al, assign);
            }
            remove_original_statement = false;
            return array;
        }

        struct LoopSpec {
            ASR::expr_t* iv;
            ASR::expr_t* start;
            ASR::expr_t* end;
            ASR::expr_t* step;
        };

        // Return the scalar element of the section or vector-subscripted
        // selection `expr` for one iteration of the loops, which are appended
        // to `loops` from the innermost to the outermost, or nullptr if a
        // vector subscript is not directly indexable.
        ASR::expr_t* index_selection(ASR::expr_t* expr,
                std::vector<LoopSpec>& loops) {
            ASR::array_index_t* m_args = nullptr;
            size_t n_args = 0;
            ASRUtils::extract_indices(expr, m_args, n_args);
            ASR::expr_t* base = ASR::is_a<ASR::ArraySection_t>(*expr)
                ? ASR::down_cast<ASR::ArraySection_t>(expr)->m_v
                : ASR::down_cast<ASR::ArrayItem_t>(expr)->m_v;
            const Location& loc = expr->base.loc;
            int ikind = get_index_kind();
            ASR::ttype_t* int_type = ASRUtils::TYPE(
                ASR::make_Integer_t(al, loc, ikind));
            ASRUtils::ExprStmtDuplicator dup(al);

            Vec<ASR::array_index_t> scalar_args;
            scalar_args.reserve(al, n_args);

            for (size_t a = 0; a < n_args; a++) {
                ASR::array_index_t arg = m_args[a];
                bool single = arg.m_left == nullptr && arg.m_step == nullptr &&
                    arg.m_right != nullptr;
                if (single && !ASRUtils::is_array(ASRUtils::expr_type(arg.m_right))) {
                    scalar_args.push_back(al, arg);
                } else if (single) {
                    std::string name = current_scope->get_unique_name("__vsub_idx_");
                    ASR::expr_t* iv = PassUtils::create_auxiliary_variable(
                        loc, name, al, current_scope, int_type);
                    ASR::expr_t *start = nullptr, *end = nullptr, *step = nullptr;
                    ASR::expr_t* elem_idx = decompose_vector_subscript(
                        arg.m_right, iv, start, end, step, loc);
                    if (!elem_idx) {
                        ASR::expr_t* vec = evaluate_vector_subscript(arg.m_right, loc);
                        if (!vec) {
                            return nullptr;
                        }
                        elem_idx = decompose_vector_subscript(vec, iv, start, end, step, loc);
                    }
                    arg.m_left = nullptr;
                    arg.m_right = elem_idx;
                    arg.m_step = nullptr;
                    scalar_args.push_back(al, arg);
                    loops.push_back({iv, start, end, step});
                } else {
                    std::string name = current_scope->get_unique_name("__vsub_idx_");
                    ASR::expr_t* iv = PassUtils::create_auxiliary_variable(
                        loc, name, al, current_scope, int_type);
                    ASR::expr_t* start = arg.m_left
                        ? to_index_kind(dup.duplicate_expr(arg.m_left))
                        : PassUtils::get_bound(dup.duplicate_expr(base),
                            a + 1, "lbound", al, ikind);
                    ASR::expr_t* end = arg.m_right
                        ? to_index_kind(dup.duplicate_expr(arg.m_right))
                        : PassUtils::get_bound(dup.duplicate_expr(base),
                            a + 1, "ubound", al, ikind);
                    ASR::expr_t* step = arg.m_step
                        ? to_index_kind(dup.duplicate_expr(arg.m_step))
                        : nullptr;
                    arg.m_left = nullptr;
                    arg.m_right = iv;
                    arg.m_step = nullptr;
                    scalar_args.push_back(al, arg);
                    loops.push_back({iv, start, end, step});
                }
            }

            ASR::ttype_t* elem_type = ASRUtils::duplicate_type(al,
                ASRUtils::type_get_past_array(
                    ASRUtils::type_get_past_allocatable_pointer(
                        ASRUtils::expr_type(expr))));
            return ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(
                al, loc, base, scalar_args.p, scalar_args.size(),
                elem_type, ASR::arraystorageType::ColMajor, nullptr));
        }

        // Same as `index_selection`, for a whole array: a variable or an
        // array component of a scalar.
        ASR::expr_t* index_whole_array(ASR::expr_t* array,
                std::vector<LoopSpec>& loops) {
            const Location& loc = array->base.loc;
            int ikind = get_index_kind();
            ASR::ttype_t* int_type = ASRUtils::TYPE(
                ASR::make_Integer_t(al, loc, ikind));
            ASRUtils::ExprStmtDuplicator dup(al);
            int rank = ASRUtils::extract_n_dims_from_ttype(
                ASRUtils::expr_type(array));
            Vec<ASR::expr_t*> indices;
            indices.reserve(al, rank);
            for (int dim = 1; dim <= rank; dim++) {
                std::string name = current_scope->get_unique_name("__component_idx_");
                ASR::expr_t* iv = PassUtils::create_auxiliary_variable(
                    loc, name, al, current_scope, int_type);
                indices.push_back(al, iv);
                loops.push_back({iv,
                    PassUtils::get_bound(dup.duplicate_expr(array), dim,
                        "lbound", al, ikind),
                    PassUtils::get_bound(dup.duplicate_expr(array), dim,
                        "ubound", al, ikind), nullptr});
            }
            return PassUtils::create_array_ref(array, indices, al, current_scope);
        }

        // Same as `index_selection`, for a component of each element of an
        // array, such as `a%n`, `a(:, 1)%x(2)` or `a(k)%b%n`: index the array
        // that gives the reference its shape and select the component of that
        // element. Return nullptr for any other expression.
        ASR::expr_t* index_component_of_array(ASR::expr_t* expr,
                std::vector<LoopSpec>& loops) {
            if (!ASRUtils::is_array(ASRUtils::expr_type(expr))) {
                return nullptr;
            }
            ASR::ArrayItem_t* item = nullptr;
            ASR::expr_t* component = expr;
            if (ASR::is_a<ASR::ArrayItem_t>(*expr)) {
                item = ASR::down_cast<ASR::ArrayItem_t>(expr);
                component = item->m_v;
            }
            ASR::expr_t* part = ASRUtils::get_struct_member_chain_array_part(component);
            if (part == component) {
                return nullptr;
            }
            ASR::expr_t* elem = nullptr;
            if (ASR::is_a<ASR::ArraySection_t>(*part) ||
                    ASRUtils::is_vector_subscripted_selection(part)) {
                elem = index_selection(part, loops);
            } else if (ASR::is_a<ASR::Var_t>(*part) ||
                    ASR::is_a<ASR::StructInstanceMember_t>(*part)) {
                elem = index_whole_array(part, loops);
            } else {
                elem = index_component_of_array(part, loops);
            }
            if (!elem) {
                return nullptr;
            }
            elem = PassUtils::rebuild_struct_member_chain(al, component, part, elem);
            if (elem && item) {
                elem = ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(
                    al, item->base.base.loc, elem, item->m_args, item->n_args,
                    ASRUtils::extract_type(item->m_type),
                    item->m_storage_format, nullptr));
            }
            return elem;
        }

        // Whether any subscript, section bound/step, or substring bound of
        // `expr` may depend on a value read by an earlier input item.
        bool expr_subscripts_depend_on_read_items(ASR::expr_t* expr) {
            if (!expr) return false;
            switch (expr->type) {
                case ASR::exprType::ArraySection: {
                    ASR::ArraySection_t* sec = ASR::down_cast<ASR::ArraySection_t>(expr);
                    for (size_t i = 0; i < sec->n_args; i++) {
                        if ((sec->m_args[i].m_left && may_depend_on_read_items(sec->m_args[i].m_left)) ||
                                (sec->m_args[i].m_right && may_depend_on_read_items(sec->m_args[i].m_right)) ||
                                (sec->m_args[i].m_step && may_depend_on_read_items(sec->m_args[i].m_step))) {
                            return true;
                        }
                    }
                    return expr_subscripts_depend_on_read_items(sec->m_v);
                }
                case ASR::exprType::ArrayItem: {
                    ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(expr);
                    for (size_t i = 0; i < item->n_args; i++) {
                        if ((item->m_args[i].m_left && may_depend_on_read_items(item->m_args[i].m_left)) ||
                                (item->m_args[i].m_right && may_depend_on_read_items(item->m_args[i].m_right)) ||
                                (item->m_args[i].m_step && may_depend_on_read_items(item->m_args[i].m_step))) {
                            return true;
                        }
                    }
                    return expr_subscripts_depend_on_read_items(item->m_v);
                }
                case ASR::exprType::StructInstanceMember:
                    return expr_subscripts_depend_on_read_items(
                        ASR::down_cast<ASR::StructInstanceMember_t>(expr)->m_v);
                case ASR::exprType::StringSection: {
                    ASR::StringSection_t* s = ASR::down_cast<ASR::StringSection_t>(expr);
                    if ((s->m_start && may_depend_on_read_items(s->m_start)) ||
                            (s->m_end && may_depend_on_read_items(s->m_end)) ||
                            (s->m_step && may_depend_on_read_items(s->m_step))) {
                        return true;
                    }
                    return expr_subscripts_depend_on_read_items(s->m_arg);
                }
                case ASR::exprType::StringItem: {
                    ASR::StringItem_t* s = ASR::down_cast<ASR::StringItem_t>(expr);
                    if (s->m_idx && may_depend_on_read_items(s->m_idx)) {
                        return true;
                    }
                    return expr_subscripts_depend_on_read_items(s->m_arg);
                }
                case ASR::exprType::ComplexRe:
                    return expr_subscripts_depend_on_read_items(
                        ASR::down_cast<ASR::ComplexRe_t>(expr)->m_arg);
                case ASR::exprType::ComplexIm:
                    return expr_subscripts_depend_on_read_items(
                        ASR::down_cast<ASR::ComplexIm_t>(expr)->m_arg);
                case ASR::exprType::ArrayPhysicalCast:
                    return expr_subscripts_depend_on_read_items(
                        ASR::down_cast<ASR::ArrayPhysicalCast_t>(expr)->m_arg);
                default:
                    return false;
            }
        }

        // Expand an item of a READ input list that is a vector-subscripted
        // selection, a component of each element of an array, or an array
        // section whose subscripts/bounds depend on an earlier item of the
        // same READ into nested ImpliedDoLoops over its scalar elements in
        // column-major order, so that they are evaluated and read in order
        // without hoisting a section pointer before the READ statement.
        ASR::expr_t* expand_noncontiguous_read_item(ASR::expr_t* expr) {
            std::vector<LoopSpec> loops;
            ASR::expr_t* result = nullptr;
            if (ASRUtils::is_vector_subscripted_selection(expr)) {
                result = index_selection(expr, loops);
            } else if (ASR::is_a<ASR::ArraySection_t>(*expr) &&
                    expr_subscripts_depend_on_read_items(expr)) {
                result = index_selection(expr, loops);
            } else if ((ASR::is_a<ASR::ComplexRe_t>(*expr) ||
                        ASR::is_a<ASR::ComplexIm_t>(*expr)) &&
                    ASRUtils::is_array(ASRUtils::expr_type(expr))) {
                ASR::expr_t* inner = ASR::is_a<ASR::ComplexRe_t>(*expr)
                    ? ASR::down_cast<ASR::ComplexRe_t>(expr)->m_arg
                    : ASR::down_cast<ASR::ComplexIm_t>(expr)->m_arg;
                if (ASR::is_a<ASR::ArraySection_t>(*inner) &&
                        expr_subscripts_depend_on_read_items(inner)) {
                    ASR::expr_t* elem = index_selection(inner, loops);
                    if (elem && !loops.empty()) {
                        ASR::ttype_t* elem_type = ASRUtils::duplicate_type(al,
                            ASRUtils::extract_type(ASRUtils::expr_type(expr)));
                        result = ASR::is_a<ASR::ComplexRe_t>(*expr)
                            ? ASRUtils::EXPR(ASR::make_ComplexRe_t(
                                al, expr->base.loc, elem, elem_type, nullptr))
                            : ASRUtils::EXPR(ASR::make_ComplexIm_t(
                                al, expr->base.loc, elem, elem_type, nullptr));
                    }
                }
            } else {
                result = index_component_of_array(expr, loops);
            }
            if (!result || loops.empty()) {
                return expr;
            }
            ASR::ttype_t* elem_type = ASRUtils::expr_type(result);
            for (const LoopSpec& loop : loops) {
                Vec<ASR::expr_t*> idl_vals;
                idl_vals.reserve(al, 1);
                idl_vals.push_back(al, result);
                result = ASRUtils::EXPR(ASR::make_ImpliedDoLoop_t(
                    al, expr->base.loc, idl_vals.p, idl_vals.size(),
                    loop.iv, loop.start, loop.end, loop.step,
                    elem_type, nullptr));
            }
            return result;
        }

        bool expand_noncontiguous_read_items(ASR::expr_t** values,
                size_t n_values) {
            bool changed = false;
            for (size_t i = 0; i < n_values; i++) {
                if (!values[i]) continue;
                if (ASR::is_a<ASR::ImpliedDoLoop_t>(*values[i])) {
                    ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(values[i]);
                    // An item of the loop follows all of them, of the
                    // iteration before
                    size_t n_before = read_items_before.size();
                    std::set<ASR::symbol_t*> loop_variables = read_loop_variables;
                    add_variables(idl->m_var, read_loop_variables);
                    read_items_before.insert(read_items_before.end(),
                        idl->m_values, idl->m_values + idl->n_values);
                    bool loop_changed = expand_noncontiguous_read_items(
                        idl->m_values, idl->n_values);
                    read_items_before.resize(n_before);
                    read_loop_variables = loop_variables;
                    if (loop_changed) {
                        changed = true;
                        if (idl->n_values == 1) {
                            idl->m_type = ASRUtils::expr_type(idl->m_values[0]);
                        } else if (ASR::is_a<ASR::Tuple_t>(*idl->m_type)) {
                            ASR::Tuple_t* tup = ASR::down_cast<ASR::Tuple_t>(idl->m_type);
                            if (tup->n_type == idl->n_values) {
                                Vec<ASR::ttype_t*> new_types;
                                new_types.reserve(al, idl->n_values);
                                for (size_t j = 0; j < idl->n_values; j++) {
                                    new_types.push_back(al, ASRUtils::expr_type(idl->m_values[j]));
                                }
                                idl->m_type = ASRUtils::TYPE(ASR::make_Tuple_t(
                                    al, idl->base.base.loc, new_types.p, new_types.size()));
                            }
                        }
                    }
                } else {
                    ASR::expr_t* expanded = expand_noncontiguous_read_item(values[i]);
                    if (expanded != values[i]) {
                        values[i] = expanded;
                        changed = true;
                    }
                }
                read_items_before.push_back(values[i]);
            }
            return changed;
        }

        void expand_noncontiguous_read(ASR::FileRead_t& x) {
            ASR::expr_t** values = x.m_values;
            size_t n_values = x.n_values;
            if (x.m_fmt && ASR::is_a<ASR::IntegerConstant_t>(*x.m_fmt) &&
                    n_values == 1 && ASR::is_a<ASR::StringFormat_t>(*values[0])) {
                ASR::StringFormat_t* sf = ASR::down_cast<ASR::StringFormat_t>(values[0]);
                values = sf->m_args;
                n_values = sf->n_args;
            }
            read_items_before.clear();
            expand_noncontiguous_read_items(values, n_values);
            read_items_before.clear();
        }

        // The status of the READ statement that is lowered, or nullptr if an
        // error in it ends the program.
        ASR::expr_t* read_status = nullptr;

        // The position of the subscript `i` in the only item `a(i)` of the
        // loop `(a(i), i=m,n,s)` of a READ, where `a(i)` can have other
        // subscripts and components before it. -1 if there is none, or if the
        // array or another subscript can change in the loop.
        int64_t read_loop_subscript(const ASR::ImpliedDoLoop_t* idl) {
            if (idl->n_values != 1 || !ASR::is_a<ASR::ArrayItem_t>(*idl->m_values[0]) ||
                    ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(
                        ASRUtils::expr_type(idl->m_values[0])))) {
                return -1;
            }
            PassUtils::FunctionCallFinder calls;
            calls.visit_expr(*idl->m_values[0]);
            if (calls.found) return -1;
            std::set<ASR::symbol_t*> changes;
            changes.insert(ASR::down_cast<ASR::Var_t>(idl->m_var)->m_v);
            int64_t position = -1;
            // The subscripts that must not change in the loop
            std::vector<ASR::expr_t*> subscripts;
            ASR::expr_t* object = idl->m_values[0];
            while (!ASR::is_a<ASR::Var_t>(*object)) {
                if (ASR::is_a<ASR::StructInstanceMember_t>(*object)) {
                    object = ASR::down_cast<ASR::StructInstanceMember_t>(object)->m_v;
                    continue;
                }
                if (!ASR::is_a<ASR::ArrayItem_t>(*object)) return -1;
                ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(object);
                for (size_t i = 0; i < item->n_args; i++) {
                    ASR::expr_t* subscript = item->m_args[i].m_right;
                    if (position < 0 && object == idl->m_values[0] &&
                            ASR::is_a<ASR::Var_t>(*subscript) &&
                            changes.count(ASR::down_cast<ASR::Var_t>(subscript)->m_v) > 0) {
                        position = i;
                    } else {
                        subscripts.push_back(subscript);
                    }
                }
                object = item->m_v;
            }
            changes.insert(ASR::down_cast<ASR::Var_t>(object)->m_v);
            for (ASR::expr_t* subscript : subscripts) {
                if (references_any(subscript, changes)) return -1;
            }
            return position;
        }

        ASR::expr_t* integer_of_type(ASR::expr_t* x, ASR::ttype_t* type) {
            type = ASRUtils::type_get_past_allocatable_pointer(type);
            if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(x)) ==
                    ASRUtils::extract_kind_from_ttype_t(type)) {
                return x;
            }
            return ASRUtils::ASRBuilder(al, x->base.loc).i2i_t(x, type);
        }

        // `x` with the integer type `type`, evaluated by `stmts` unless it is
        // a constant.
        ASR::expr_t* read_value_before(ASR::expr_t* x, ASR::ttype_t* type,
                std::vector<ASR::stmt_t*>& stmts) {
            ASRUtils::ASRBuilder b(al, x->base.loc);
            int64_t value = 0;
            if (ASRUtils::extract_value(ASRUtils::expr_value(x), value)) {
                return b.i_t(value, type);
            }
            std::string name = current_scope->get_unique_name("__read_value_");
            ASR::expr_t* var = PassUtils::create_auxiliary_variable(
                x->base.loc, name, al, current_scope, type);
            stmts.push_back(b.Assignment(var, integer_of_type(x, type)));
            return var;
        }

        // Appends the statements that transfer the input item `item`.
        void transfer_read_item(ASR::expr_t* item, std::vector<ASR::stmt_t*>& stmts) {
            const Location& loc = item->base.loc;
            if (!ASR::is_a<ASR::ImpliedDoLoop_t>(*item)) {
                stmts.push_back(ASRUtils::STMT(ASR::make_FileReadItem_t(al, loc, item,
                    nullptr, nullptr)));
                return;
            }
            ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(item);
            ASRUtils::ASRBuilder b(al, loc);
            ASRUtils::ExprStmtDuplicator dup(al);
            ASR::ttype_t* type = ASRUtils::type_get_past_allocatable_pointer(
                ASRUtils::expr_type(idl->m_var));
            // An item can define a variable of a bound, which is evaluated
            // once, before the loop
            auto bound = [&](ASR::expr_t* x) {
                return x ? read_value_before(x, type, stmts) : b.i_t(1, type);
            };
            int64_t position = read_loop_subscript(idl);
            ASR::expr_t* start = bound(idl->m_start);
            ASR::expr_t* end = bound(idl->m_end);
            ASR::expr_t* step = bound(idl->m_increment);
            if (position >= 0) {
                // Neither the iteration count nor the distance to the last
                // element may fit in the type of the variable
                ASR::ttype_t* count_type = ASRUtils::expr_type(b.i64(0));
                auto wide = [&](ASR::expr_t* x) {
                    return integer_of_type(dup.duplicate_expr(x), count_type);
                };
                auto element = [&](ASR::expr_t* index) {
                    ASR::expr_t* item = dup.duplicate_expr(idl->m_values[0]);
                    ASR::down_cast<ASR::ArrayItem_t>(item)->m_args[position].m_right = index;
                    return item;
                };
                auto compare_bounds = [&](bool upwards) {
                    ASR::expr_t* left = dup.duplicate_expr(start);
                    ASR::expr_t* right = dup.duplicate_expr(end);
                    return upwards ? b.LtE(left, right) : b.GtE(left, right);
                };
                ASR::expr_t* not_empty = nullptr;
                int64_t step_value = 0;
                if (ASRUtils::extract_value(step, step_value) && step_value != 0) {
                    not_empty = compare_bounds(step_value > 0);
                } else {
                    ASR::expr_t* zero = b.i_t(0, type);
                    not_empty = b.Or(
                        b.And(b.Gt(dup.duplicate_expr(step), zero), compare_bounds(true)),
                        b.And(b.Lt(dup.duplicate_expr(step), zero), compare_bounds(false)));
                }
                // The step is not added before the division, which could
                // overflow
                std::vector<ASR::stmt_t*> body;
                ASR::expr_t* one = b.i64(1);
                ASR::expr_t* count = b.Sub(wide(end), wide(start));
                ASR::expr_t* last = nullptr;
                ASR::expr_t* after = nullptr;
                if (step_value == 1) {
                    count = b.Add(count, one);
                    last = dup.duplicate_expr(end);
                    after = b.Add(dup.duplicate_expr(end), b.i_t(1, type));
                } else {
                    auto value_after = [&](ASR::expr_t* n) {
                        return integer_of_type(b.Add(wide(start), b.Mul(n, wide(step))), type);
                    };
                    count = read_value_before(b.Add(b.Div(count, wide(step)), one),
                        count_type, body);
                    last = value_after(b.Sub(wide(count), one));
                    after = value_after(wide(count));
                }
                body.push_back(b.Assignment(dup.duplicate_expr(idl->m_var), after));
                body.push_back(ASRUtils::STMT(ASR::make_FileReadItem_t(al, loc,
                    element(dup.duplicate_expr(start)), element(last), wide(count))));
                stmts.push_back(b.Assignment(idl->m_var, dup.duplicate_expr(start)));
                stmts.push_back(b.If(not_empty, body, {}));
                return;
            }
            std::vector<ASR::stmt_t*> body;
            transfer_read_items(idl->m_values, idl->n_values, true, body);
            if (read_status) {
                body.push_back(b.If(b.NotEq(dup.duplicate_expr(read_status),
                    b.i32(0)), {b.Exit()}, {}));
            }
            stmts.push_back(b.DoLoop(idl->m_var, start, end, body, step));
        }

        // Whether the integer `x`, a subscript or a bound, can be evaluated
        // after an error, too. With bounds checking it must not depend on what
        // the statement reads: it only uses constants and `loop_vars`, the
        // variables of loops with such bounds.
        bool can_evaluate_after_error(ASR::expr_t* x,
                const std::set<ASR::symbol_t*>& loop_vars) {
            int64_t value;
            if (!x || ASRUtils::extract_value(ASRUtils::expr_value(x), value)) return true;
            if (ASR::is_a<ASR::Var_t>(*x)) {
                ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(x)->m_v;
                if (loop_vars.count(sym) > 0) return true;
                ASR::symbol_t* var = ASRUtils::symbol_get_past_external(sym);
                return !pass_options.bounds_checking && ASR::is_a<ASR::Variable_t>(*var) &&
                    ASR::is_a<ASR::Integer_t>(*ASRUtils::symbol_type(var)) &&
                    ASR::down_cast<ASR::Variable_t>(var)->m_presence !=
                        ASR::presenceType::Optional;
            }
            if (ASR::is_a<ASR::Cast_t>(*x)) {
                ASR::Cast_t* cast = ASR::down_cast<ASR::Cast_t>(x);
                return cast->m_kind == ASR::cast_kindType::IntegerToInteger &&
                    can_evaluate_after_error(cast->m_arg, loop_vars);
            }
            if (!ASR::is_a<ASR::IntegerBinOp_t>(*x)) return false;
            ASR::IntegerBinOp_t* op = ASR::down_cast<ASR::IntegerBinOp_t>(x);
            return (op->m_op == ASR::binopType::Add || op->m_op == ASR::binopType::Sub ||
                    op->m_op == ASR::binopType::Mul) &&
                can_evaluate_after_error(op->m_left, loop_vars) &&
                can_evaluate_after_error(op->m_right, loop_vars);
        }

        // Whether the input item `item` needs no test of the status: the
        // runtime ignores a transfer after an error, and nothing else of the
        // item can fail or define a variable. This holds for variables, for
        // elements of arrays of intrinsic type that are not pointers and, with
        // bounds checking, have constant bounds, and for loops of such items,
        // which end after their first iteration.
        bool can_transfer_after_error(ASR::expr_t* item,
                std::set<ASR::symbol_t*> loop_vars) {
            if (ASR::is_a<ASR::Var_t>(*item)) return true;
            if (ASR::is_a<ASR::ImpliedDoLoop_t>(*item)) {
                ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(item);
                for (ASR::expr_t* bound : {idl->m_start, idl->m_end, idl->m_increment}) {
                    if (!can_evaluate_after_error(bound, loop_vars)) return false;
                }
                loop_vars.insert(ASR::down_cast<ASR::Var_t>(idl->m_var)->m_v);
                for (size_t i = 0; i < idl->n_values; i++) {
                    if (!can_transfer_after_error(idl->m_values[i], loop_vars)) return false;
                }
                return true;
            }
            if (!ASR::is_a<ASR::ArrayItem_t>(*item)) return false;
            ASR::ArrayItem_t* element = ASR::down_cast<ASR::ArrayItem_t>(item);
            if (!ASR::is_a<ASR::Var_t>(*element->m_v) ||
                    ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(element->m_type)) ||
                    ASRUtils::is_pointer(ASRUtils::expr_type(element->m_v)) ||
                    (pass_options.bounds_checking && !ASRUtils::is_fixed_size_array(
                        ASRUtils::expr_type(element->m_v)))) {
                return false;
            }
            for (size_t i = 0; i < element->n_args; i++) {
                if (ASRUtils::is_array(ASRUtils::expr_type(element->m_args[i].m_right)) ||
                        !can_evaluate_after_error(element->m_args[i].m_right, loop_vars)) {
                    return false;
                }
            }
            return true;
        }

        // Appends the statements that transfer the items in order. After an
        // error nothing of a later item is evaluated that could fail.
        // `no_error` tells whether there is none before the first item.
        void transfer_read_items(ASR::expr_t** items, size_t n_items, bool no_error,
                std::vector<ASR::stmt_t*>& stmts) {
            for (size_t i = 0; i < n_items; i++) {
                if (!read_status || (i == 0 && no_error) ||
                        can_transfer_after_error(items[i], {})) {
                    transfer_read_item(items[i], stmts);
                    continue;
                }
                ASRUtils::ASRBuilder b(al, items[i]->base.loc);
                ASRUtils::ExprStmtDuplicator dup(al);
                std::vector<ASR::stmt_t*> item_stmts;
                transfer_read_item(items[i], item_stmts);
                stmts.push_back(b.If(b.Eq(dup.duplicate_expr(read_status),
                    b.i32(0)), item_stmts, {}));
            }
        }

        // Turns the input list of an unformatted or list-directed READ into
        // statements that are executed in the order of the items:
        //
        //     read(u, iostat=stat) n, (a(i), i=1,n), (b(i), c(i), i=1,n)
        //
        // becomes a FileRead with IOSTAT=status and the body
        //
        //     read item n
        //     if (status == 0) then
        //         m = n
        //         i = 1
        //         if (1 <= m) then
        //             i = m + 1
        //             read item a(1), ..., a(m)
        //         end if
        //     end if
        //     if (status == 0) then
        //         m = n
        //         do i = 1, m
        //             read item b(i)
        //             if (status == 0) read item c(i)
        //             if (status /= 0) exit
        //         end do
        //     end if
        //
        // followed by `stat = status`.
        void lower_read(ASR::FileRead_t& x) {
            ASRUtils::ASRBuilder b(al, x.base.base.loc);
            ASRUtils::ExprStmtDuplicator dup(al);
            ASR::expr_t* iostat = x.m_iostat;
            ASR::expr_t* read_status_copy = read_status;
            read_status = nullptr;
            if (iostat) {
                // One variable is enough for all the READ statements of a scope
                std::string name = "__read_status_";
                if (ASR::symbol_t* status = current_scope->get_symbol(name)) {
                    read_status = b.Var(status);
                } else {
                    read_status = PassUtils::create_auxiliary_variable(
                        x.base.base.loc, name, al, current_scope,
                        ASRUtils::expr_type(b.i32(0)));
                }
                x.m_iostat = dup.duplicate_expr(read_status);
                // An item can define a variable of a subscript of IOSTAT=
                std::vector<ASR::stmt_t*> before;
                for (ASR::expr_t* object = iostat; !ASR::is_a<ASR::Var_t>(*object);) {
                    if (ASR::is_a<ASR::StructInstanceMember_t>(*object)) {
                        object = ASR::down_cast<ASR::StructInstanceMember_t>(object)->m_v;
                    } else if (ASR::is_a<ASR::ArrayItem_t>(*object)) {
                        ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(object);
                        for (size_t i = 0; i < item->n_args; i++) {
                            ASR::expr_t*& subscript = item->m_args[i].m_right;
                            subscript = read_value_before(subscript,
                                ASRUtils::expr_type(subscript), before);
                        }
                        object = item->m_v;
                    } else {
                        break;
                    }
                }
                for (ASR::stmt_t* stmt : before) pass_result.push_back(al, stmt);
            }
            std::vector<ASR::stmt_t*> stmts;
            transfer_read_items(x.m_values, x.n_values, false, stmts);
            Vec<ASR::stmt_t*> body;
            body.from_pointer_n_copy(al, stmts.data(), stmts.size());
            x.m_values = nullptr;
            x.n_values = 0;
            x.m_body = body.p;
            x.n_body = body.size();
            transform_stmts(x.m_body, x.n_body);
            if (iostat) {
                pass_result_after.push_back(al, b.Assignment(iostat,
                    integer_of_type(read_status, ASRUtils::expr_type(iostat))));
            }
            read_status = read_status_copy;
        }

        void visit_FileReadItem(const ASR::FileReadItem_t &x) {
            if (x.m_count) return;
            ASR::expr_t* item = expand_noncontiguous_read_item(x.m_value);
            if (item == x.m_value) {
                // Only what is in the item is evaluated. An array constructor
                // stands for an array substring, which is defined in place.
                if (!ASR::is_a<ASR::ArrayConstructor_t>(*item)) {
                    visit_expr(*item);
                }
                return;
            }
            std::vector<ASR::stmt_t*> stmts;
            transfer_read_item(item, stmts);
            for (ASR::stmt_t* stmt : stmts) {
                pass_result.push_back(al, stmt);
            }
            remove_original_statement = true;
        }

        void visit_FileRead(const ASR::FileRead_t &x) {
            if (x.m_overloaded) {
                this->visit_stmt(*x.m_overloaded);
                remove_original_statement = false;
                return;
            }
            if (!x.m_fmt && !x.m_nml && x.n_values > 0) {
                lower_read(const_cast<ASR::FileRead_t&>(x));
                return;
            }
            if (x.m_fmt) {
                check_nested_implied_do_read(x);
            }
            expand_noncontiguous_read(const_cast<ASR::FileRead_t&>(x));
            if (x.m_fmt && x.m_unit &&
                    ASRUtils::is_character(*ASRUtils::expr_type(x.m_unit))) {
                read_internal_implied_do_loops(x);
            }
        }

        void visit_FileWrite(const ASR::FileWrite_t &x) {
            if (!x.m_overloaded) {
                std::vector<ASR::symbol_t*> vars;
                output_list_variables(x.m_values, x.n_values, vars);
                ASR::FileWrite_t& write = const_cast<ASR::FileWrite_t&>(x);
                for (ASR::expr_t** specifier : {&write.m_unit, &write.m_rec, &write.m_pos}) {
                    set_implied_do_variables_of_specifier(*specifier, vars);
                }
                set_implied_do_variables_of_items(x.m_values, x.n_values);
            }
            set_implied_do_variables_after(x.m_values, x.n_values);
            m_unit = x.m_unit;
            m_iomsg = x.m_iomsg;
            m_iostat = x.m_iostat;
            m_decimal = x.m_decimal;
            m_delim = x.m_delim;
            if (x.m_overloaded) {
                this->visit_stmt(*x.m_overloaded);
                remove_original_statement = false;
                return;
            }

            /*
                integer :: i
                write(*,*) (i, i=1, 10)

                TO

                integer :: i
                write(*,*) [(i, i=1, 10)]
            */
            ASR::FileWrite_t* write_stmt = const_cast<ASR::FileWrite_t*>(&x);
            bool split_record = false;
            for(size_t i = 0; i < x.n_values; i++) {
                ASR::expr_t* value = x.m_values[i];
                if (ASR::is_a<ASR::ImpliedDoLoop_t>(*value)) {
                    ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(value);
                    if (ASR::is_a<ASR::Tuple_t>(*idl->m_type) ||
                            (!x.m_is_formatted && (ASRUtils::is_array(idl->m_type) ||
                                ASR::is_a<ASR::String_t>(*ASRUtils::extract_type(idl->m_type))))) {
                        Vec<ASR::expr_t*> expanded_values;
                        expanded_values.reserve(al, 16);
                        if (expand_implied_do_loop_flat(idl, expanded_values)) {
                            Vec<ASR::expr_t*> new_values;
                            new_values.reserve(al, x.n_values + expanded_values.size());
                            for (size_t j = 0; j < i; j++) {
                                new_values.push_back(al, x.m_values[j]);
                            }
                            for (size_t j = 0; j < expanded_values.size(); j++) {
                                new_values.push_back(al, expanded_values.p[j]);
                            }
                            for (size_t j = i + 1; j < x.n_values; j++) {
                                new_values.push_back(al, x.m_values[j]);
                            }
                            write_stmt->m_values = new_values.p;
                            write_stmt->n_values = new_values.size();
                            i = i + expanded_values.size() - 1;
                            continue;
                        }
                        LCOMPILERS_ASSERT(!x.m_is_formatted);
                        split_record = true;
                        continue;
                    }
                    ASR::asr_t* array_constant = create_array_constant(x, value);

                    write_stmt->m_values[i] = ASRUtils::EXPR(array_constant);

                    replacer.result_var = value;
                    resultvar2value[replacer.result_var] = ASRUtils::EXPR(array_constant);
                    ASR::expr_t** current_expr_copy_9 = current_expr;
                    current_expr = const_cast<ASR::expr_t**>(&(write_stmt->m_values[i]));
                    this->call_replacer();
                    current_expr = current_expr_copy_9;
                    if( !remove_original_statement ) {
                        this->visit_expr(*write_stmt->m_values[i]);
                    }
                } else {
                    ASR::expr_t** current_expr_copy_9 = current_expr;
                    current_expr = const_cast<ASR::expr_t**>(&(write_stmt->m_values[i]));
                    this->call_replacer();
                    current_expr = current_expr_copy_9;
                    if( !remove_original_statement ) {
                        this->visit_expr(*write_stmt->m_values[i]);
                    }
                }
            }
            if (split_record) {
                split_unformatted_write(x);
            }
        }

        void visit_CPtrToPointer(const ASR::CPtrToPointer_t& x) {
            if (x.m_shape) {
                ASR::expr_t** current_expr_copy = current_expr;
                current_expr = const_cast<ASR::expr_t**>(&(x.m_shape));
                this->call_replacer();
                current_expr = current_expr_copy;
                if( x.m_shape )
                this->visit_expr(*x.m_shape);
            }
        }

        void visit_ArrayBroadcast(const ASR::ArrayBroadcast_t& x) {
            ASR::expr_t** current_expr_copy_269 = current_expr;
            current_expr = const_cast<ASR::expr_t**>(&(x.m_array));
            call_replacer();
            current_expr = current_expr_copy_269;
            if( x.m_array ) {
                visit_expr(*x.m_array);
            }
        }

};

void pass_replace_implied_do_loops(Allocator &al,
    ASR::TranslationUnit_t &unit,
    const LCompilers::PassOptions& pass_options) {
    ArrayConstantVisitor v(al, pass_options);
    v.visit_TranslationUnit(unit);
    PassUtils::UpdateDependenciesVisitor u(al);
    u.visit_TranslationUnit(unit);
}

void replace_implied_do_loops(Allocator &al, SymbolTable *scope,
    Vec<ASR::stmt_t*> &stmts, const std::string &name_prefix, int &counter,
    const PassOptions &pass_options) {
    ArrayConstantVisitor v(al, pass_options);
    v.replacer.name_prefix = name_prefix;
    v.replacer.result_counter = counter;
    v.current_scope = scope;
    ASR::stmt_t **body = stmts.p;
    size_t n_body = stmts.size();
    v.transform_stmts(body, n_body);
    stmts.from_pointer_n(body, n_body);
    counter = v.replacer.result_counter;
}

} // namespace LCompilers
