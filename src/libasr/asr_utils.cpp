#include "libasr/asr.h"
#include <algorithm>
#include <limits>
#include <set>
#include <unordered_set>
#include <map>
#include <libasr/asr_utils.h>
#include <libasr/string_utils.h>
#include <libasr/serialization.h>
#include <libasr/assert.h>
#include <libasr/asr_verify.h>
#include <libasr/utils.h>
#include <libasr/modfile.h>
#include <libasr/runtime/lfortran_float128_quadmath.h>
#include <libasr/runtime/lfortran_complex128.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <libasr/pass/intrinsic_subroutine_registry.h>
#include <libasr/pass/intrinsic_array_function_registry.h>

#include <libasr/asr_builder.h>

namespace LCompilers {

    namespace ASRUtils  {

class EntryInitializerReference : public ASR::BaseWalkVisitor<EntryInitializerReference>
{
public:
    SymbolTable* scope;
    const ASR::Variable_t* undefined = nullptr;
    std::unordered_set<const ASR::Variable_t*> metadata_seen;
    std::vector<ASR::symbol_t*> ac_do_variables;

    EntryInitializerReference(SymbolTable* scope_) : scope(scope_) {}

    void visit_Var(const ASR::Var_t &x) {
        if (std::find(ac_do_variables.begin(), ac_do_variables.end(),
                x.m_v) != ac_do_variables.end()) {
            return;
        }
        ASR::symbol_t* sym = symbol_get_past_external(x.m_v);
        if (undefined != nullptr || !ASR::is_a<ASR::Variable_t>(*sym)) return;
        const ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
        // COMMON storage and host-associated views are established on entry.
        if (v->m_parent_symtab == scope &&
                v->m_intent == ASR::intentType::Local &&
                v->m_storage != ASR::storage_typeType::Parameter &&
                has_own_storage(*v) &&
                !is_entry_initialized_local(*v)) {
            undefined = v;
        }
    }

    void visit_ImpliedDoLoop(const ASR::ImpliedDoLoop_t &x) {
        visit_expr(*x.m_start);
        visit_expr(*x.m_end);
        if (x.m_increment) visit_expr(*x.m_increment);
        ASR::symbol_t* ac_do_var = ASR::is_a<ASR::Var_t>(*x.m_var)
            ? ASR::down_cast<ASR::Var_t>(x.m_var)->m_v : nullptr;
        ac_do_variables.push_back(ac_do_var);
        for (size_t i = 0; i < x.n_values; i++) {
            visit_expr(*x.m_values[i]);
        }
        visit_ttype(*x.m_type);
        ac_do_variables.pop_back();
    }

    // Inquiries need no element values, but a deferred descriptor and the
    // selectors of a designator must already be established on entry.
    void visit_metadata(ASR::expr_t* expr) {
        if (undefined || !expr) return;
        switch (expr->type) {
            case ASR::exprType::Var: {
                ASR::symbol_t* sym = symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(expr)->m_v);
                if (!ASR::is_a<ASR::Variable_t>(*sym)) return;
                const ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
                if (v->m_parent_symtab != scope ||
                        v->m_intent != ASR::intentType::Local ||
                        v->m_storage == ASR::storage_typeType::Parameter ||
                        !has_own_storage(*v) ||
                        !metadata_seen.insert(v).second) return;
                if (is_pointer(v->m_type) || is_allocatable(v->m_type)) {
                    if (is_pointer_association_initializer(v->m_symbolic_value)) {
                        visit_metadata(v->m_symbolic_value);
                    } else {
                        undefined = v;
                    }
                    return;
                }
                ASR::dimension_t* dims;
                size_t n_dims = extract_dimensions_from_ttype(v->m_type, dims);
                for (size_t i = 0; i < n_dims; i++) {
                    if (dims[i].m_start) visit_expr(*dims[i].m_start);
                    if (dims[i].m_length) visit_expr(*dims[i].m_length);
                }
                if (is_character(*type_get_past_array(v->m_type))) {
                    ASR::String_t* type = get_string_type(v->m_type);
                    if (type->m_len) visit_expr(*type->m_len);
                }
                return;
            }
            case ASR::exprType::ArrayPhysicalCast:
                visit_metadata(ASR::down_cast<ASR::ArrayPhysicalCast_t>(expr)->m_arg);
                return;
            case ASR::exprType::BufferCast:
                visit_metadata(ASR::down_cast<ASR::BufferCast_t>(expr)->m_arg);
                return;
            case ASR::exprType::StringPhysicalCast:
                visit_metadata(ASR::down_cast<ASR::StringPhysicalCast_t>(expr)->m_arg);
                return;
            case ASR::exprType::ArraySection: {
                const auto& x = *ASR::down_cast<ASR::ArraySection_t>(expr);
                visit_metadata(x.m_v);
                for (size_t i = 0; i < x.n_args; i++) visit_array_index(x.m_args[i]);
                return;
            }
            case ASR::exprType::ArrayItem: {
                const auto& x = *ASR::down_cast<ASR::ArrayItem_t>(expr);
                visit_metadata(x.m_v);
                for (size_t i = 0; i < x.n_args; i++) visit_array_index(x.m_args[i]);
                return;
            }
            case ASR::exprType::StringSection: {
                const auto& x = *ASR::down_cast<ASR::StringSection_t>(expr);
                visit_metadata(x.m_arg);
                if (x.m_start) visit_expr(*x.m_start);
                if (x.m_end) visit_expr(*x.m_end);
                if (x.m_step) visit_expr(*x.m_step);
                return;
            }
            case ASR::exprType::StructInstanceMember: {
                const auto& x = *ASR::down_cast<ASR::StructInstanceMember_t>(expr);
                if (is_pointer(x.m_type) || is_allocatable(x.m_type)) {
                    visit_expr(*x.m_v);
                } else {
                    visit_metadata(x.m_v);
                }
                return;
            }
            default:
                visit_expr(*expr);
        }
    }

    void visit_ArraySize(const ASR::ArraySize_t &x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
            return;
        }
        visit_metadata(x.m_v);
        if (x.m_dim) visit_expr(*x.m_dim);
    }

    void visit_ArrayBound(const ASR::ArrayBound_t &x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
            return;
        }
        visit_metadata(x.m_v);
        if (x.m_dim) visit_expr(*x.m_dim);
    }

    void visit_StringLen(const ASR::StringLen_t &x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
        } else {
            visit_metadata(x.m_arg);
        }
    }

    void visit_IntrinsicArrayFunction(const ASR::IntrinsicArrayFunction_t &x) {
        if (x.m_arr_intrinsic_id == static_cast<int64_t>(IntrinsicArrayFunctions::Shape)) {
            if (x.m_value) {
                visit_expr(*x.m_value);
            } else {
                visit_metadata(x.m_args[0]);
            }
        } else {
            ASR::BaseWalkVisitor<EntryInitializerReference>::visit_IntrinsicArrayFunction(x);
        }
    }

    void visit_TypeInquiry(const ASR::TypeInquiry_t & /*x*/) {}
};

const ASR::Variable_t* undefined_local_on_entry(ASR::expr_t* expr, SymbolTable* scope) {
    EntryInitializerReference reference(scope);
    if (expr) reference.visit_expr(*expr);
    return reference.undefined;
}


/**
 * @param string_expr string to be casted
 * @param array_type type of array to cast to
 * @return ASR Cast node with cast_kind = `StringToArray`
*/
inline ASR::Cast_t* cast_string_to_array(Allocator &al, ASR::expr_t* const string_expr, ASR::ttype_t* const array_type){
    LCOMPILERS_ASSERT(is_string_only(expr_type(string_expr)))
    LCOMPILERS_ASSERT(is_array_of_strings(array_type))

    // The dimensions and the length of the copy are set below.
    ASR::ttype_t* const array_type_dup = [&]() {
        ASR::TypeInterningPause pause(al);
        return ASRUtils::ExprStmtDuplicator(al).duplicate_ttype(array_type);
    }();
    ASR::Array_t*  const array_t = ASR::down_cast<ASR::Array_t>(type_get_past_allocatable_pointer(array_type_dup));
    ASR::String_t* const dest_string_t = get_string_type(array_type_dup);
    if (array_t->n_dims != 1) {
        ASRBuilder b(al, string_expr->base.loc);
        ASR::expr_t* known_size = b.i32(1);
        for (size_t i = 0; i < array_t->n_dims; i++) {
            if (array_t->m_dims[i].m_start == nullptr) {
                array_t->m_dims[i].m_start = b.i32(1);
            }
            if (array_t->m_dims[i].m_length != nullptr) {
                known_size = b.Mul(known_size, array_t->m_dims[i].m_length);
            }
        }
        ASR::expr_t* string_len = b.StringLen(string_expr);
        ASR::expr_t* elem_count = b.Div(string_len, dest_string_t->m_len);
        for (size_t i = 0; i < array_t->n_dims; i++) {
            if (array_t->m_dims[i].m_length == nullptr) {
                array_t->m_dims[i].m_length = b.Div(elem_count, known_size);
                known_size = b.Mul(known_size, array_t->m_dims[i].m_length);
            }
        }
       return ASR::down_cast2<ASR::Cast_t>(
                ASR::make_Cast_t(al, string_expr->base.loc, string_expr
                            , ASR::StringToArray, array_type_dup, nullptr, nullptr));
    }
    const bool is_length_present = dest_string_t->m_len_kind == ASR::ExpressionLength;
    const bool is_size_present = !is_dimension_empty(array_type_dup); 

    // Notice We're transforming a string into array;
    // Resulting array should have proper length + size. 
    if(is_length_present && is_size_present){ // character()
       return ASR::down_cast2<ASR::Cast_t>(
                ASR::make_Cast_t(al, string_expr->base.loc, string_expr
                            , ASR::StringToArray, array_type_dup, nullptr, nullptr));
    } else if(is_length_present && !is_size_present){
        ASRBuilder b(al, string_expr->base.loc);
        ASR::expr_t* const castedString_len = extract_kind_from_ttype_t(expr_type(dest_string_t->m_len)) != 4? 
                                                b.i2i_t(b.StringLen(string_expr), expr_type(dest_string_t->m_len)) 
                                              : b.StringLen(string_expr);
        ASR::expr_t* const arr_size = b.Div(castedString_len, dest_string_t->m_len);
        array_t->m_dims[0].m_start  = b.i32(1);
        array_t->m_dims[0].m_length = arr_size;
       return ASR::down_cast2<ASR::Cast_t>(
                ASR::make_Cast_t(al, string_expr->base.loc, string_expr
                , ASR::StringToArray, array_type_dup, nullptr, nullptr));
    } else if(!is_length_present && is_size_present){
        ASRBuilder b(al, string_expr->base.loc);
        dest_string_t->m_len = b.StringLen(string_expr);
        dest_string_t->m_len_kind = ASR::ExpressionLength;
       return ASR::down_cast2<ASR::Cast_t>(
                ASR::make_Cast_t(al, string_expr->base.loc, string_expr
                , ASR::StringToArray, array_type_dup, nullptr, nullptr));
    } else {
        ASRBuilder b(al, string_expr->base.loc);
        dest_string_t->m_len = b.StringLen(string_expr);
        dest_string_t->m_len_kind = ASR::ExpressionLength;
        array_t->m_dims[0].m_start  = b.i32(1);
        array_t->m_dims[0].m_length = b.i32(1);
       return ASR::down_cast2<ASR::Cast_t>(
                ASR::make_Cast_t(al, string_expr->base.loc, string_expr
                , ASR::StringToArray, array_type_dup, nullptr, nullptr));
    }

}

// depth-first graph traversal
void visit(
    std::string const& a,
    std::map<std::string, std::vector<std::string>> const& deps,
    std::unordered_set<std::string>& visited,
    std::vector<std::string>& result
) {
    visited.insert(a);
    auto it = deps.find(a);
    if (it != deps.end()) {
        for (auto n : it->second) {
            if (!visited.count(n)) visit(n, deps, visited, result);
        }
    }
    result.push_back(a);
}

std::vector<std::string> order_deps(std::map<std::string, std::vector<std::string>> const& deps) {
    // Compute ordering: depth-first graph traversal, inserting nodes on way back

    // set containing the visited nodes
    std::unordered_set<std::string> visited;

    // vector containing result
    std::vector<std::string> result;

    for (auto d : deps) {
        if (!visited.count(d.first)) {
            visit(d.first, deps, visited, result);
        }
    }
    return result;
}

std::vector<std::string> determine_module_dependencies(
        const ASR::TranslationUnit_t &unit)
{
    std::map<std::string, std::vector<std::string>> deps;
    for (auto &item : unit.m_symtab->get_scope()) {
        if (ASR::is_a<ASR::Module_t>(*item.second)) {
            std::string name = item.first;
            ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(item.second);
            deps[name] = std::vector<std::string>();
            for (size_t i=0; i < m->n_dependencies; i++) {
                std::string dep = m->m_dependencies[i];
                deps[name].push_back(dep);
            }
        }
    }
    return order_deps(deps);
}

std::vector<std::string> determine_function_definition_order(
        SymbolTable* symtab) {
    std::map<std::string, std::vector<std::string>> func_dep_graph;
    ASR::symbol_t *sym;
    for( auto itr: symtab->get_scope() ) {
        if( ASR::is_a<ASR::Function_t>(*itr.second) ) {
            std::vector<std::string> deps;
            ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(itr.second);
            for( size_t i = 0; i < func->n_dependencies; i++ ) {
                std::string dep = func->m_dependencies[i];
                // Check if the dependent variable is present in the symtab.
                // This will help us to include only local dependencies, and we
                // assume that dependencies in the parent symtab are already declared
                // earlier.
                sym = symtab->get_symbol(dep);
                if (sym != nullptr && ASR::is_a<ASR::Function_t>(*sym))
                    deps.push_back(dep);
            }
            func_dep_graph[itr.first] = deps;
        }
    }
    return ASRUtils::order_deps(func_dep_graph);
}

std::vector<std::string> determine_class_procedure_declaration_order(
        SymbolTable* symtab) {
    std::map<std::string, std::vector<std::string>> func_dep_graph;
    ASR::symbol_t *sym;
    for( auto itr: symtab->get_scope() ) {
        if( ASR::is_a<ASR::StructMethodDeclaration_t>(*itr.second) ) {
            std::vector<std::string> deps;
            ASR::symbol_t* cp = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::StructMethodDeclaration_t>(itr.second)->m_proc);
            if (ASR::is_a<ASR::Function_t>(*cp)) {
                ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(cp);
                for( size_t i = 0; i < func->n_dependencies; i++ ) {
                    std::string dep = func->m_dependencies[i];
                    // Check if the dependent variable is present in the symtab.
                    // This will help us to include only local dependencies, and we
                    // assume that dependencies in the parent symtab are already declared
                    // earlier.
                    sym = symtab->get_symbol(dep);
                    if (sym != nullptr && ASR::is_a<ASR::Function_t>(*sym))
                        deps.push_back(dep);
                }
                func_dep_graph[itr.first] = deps;
            }
        }
    }
    return ASRUtils::order_deps(func_dep_graph);
}

ASR::symbol_t* get_struct_sym_from_struct_expr(ASR::expr_t* expression)
{
    // Primitive intrinsic types (and arrays/pointers/allocatables/references
    // to them) never carry a derived-type declaration, even when produced from
    // a derived-type operand (e.g. `shape(u)`, `lbound(u)`, `allocated(u)`,
    // `present(u)`, `same_type_as(u, v)`, `sizeof(u)`).
    if (!ASR::is_a<ASR::Var_t>(*expression)) {
        ASR::ttype_t* expr_t = ASRUtils::expr_type(expression);
        if (expr_t != nullptr) {
            ASR::ttype_t* base_t = ASRUtils::extract_type(expr_t);
            if (ASR::is_a<ASR::Reference_t>(*base_t)) {
                base_t = ASRUtils::extract_type(
                    ASR::down_cast<ASR::Reference_t>(base_t)->m_type);
            }
            if (ASR::is_a<ASR::Integer_t>(*base_t) ||
                ASR::is_a<ASR::UnsignedInteger_t>(*base_t) ||
                ASR::is_a<ASR::Real_t>(*base_t) ||
                ASR::is_a<ASR::Complex_t>(*base_t) ||
                ASR::is_a<ASR::Logical_t>(*base_t) ||
                ASR::is_a<ASR::String_t>(*base_t) ||
                ASR::is_a<ASR::SymbolicExpression_t>(*base_t)) {
                return nullptr;
            }
        }
    }
    // The idea behind this utility function is that every struct expression
    // must eventually resolve to either `Var` or `StructInstanceMember`.
    switch (expression->type) {
        case ASR::exprType::Var: {
            // The symbol m_v has to be `Variable` or 'Function' for a Struct expression.
            if (ASR::is_a<ASR::Variable_t>(*ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(expression)->m_v))) {
                ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(expression)->m_v));
                if (var->m_type_declaration == nullptr) {
                    return nullptr;
                }
                return ASRUtils::symbol_get_past_external(var->m_type_declaration);
            } else if (ASR::is_a<ASR::Function_t>(*ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(expression)->m_v))) {
                ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(expression)->m_v));
                if (func->m_return_var != nullptr && ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(func->m_return_var))) {
                   return ASRUtils::get_struct_sym_from_struct_expr(func->m_return_var);
                } else {
                    for (size_t i = 0; i < func->n_args; i++) {
                        ASR::expr_t* arg = func->m_args[i];
                        if (arg != nullptr) {
                            ASR::symbol_t* struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(arg));
                            if (struct_sym != nullptr) {
                                return struct_sym;
                            }
                        }
                    }
                    return nullptr;
                }
            } else if (ASR::is_a<ASR::Struct_t>(*ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(expression)->m_v))) {
                // If the Var is a Struct, we return the symbol of the Struct.
                return ASR::down_cast<ASR::Var_t>(expression)->m_v;
            } else {
                throw LCompilersException("Expected Var to be either Variable or Function type, but found: " +
                                    std::to_string(ASR::down_cast<ASR::Var_t>(expression)->m_v->type));
            }
        }
        case ASR::exprType::StructInstanceMember: {
            ASR::StructInstanceMember_t* struct_instance_member = ASR::down_cast<ASR::StructInstanceMember_t>(expression);
            if (ASR::is_a<ASR::Struct_t>(*ASRUtils::symbol_get_past_external(struct_instance_member->m_m))) {
                // Special case: Can have `StructInstanceMember` like `var%member` where `member` is
                // parent struct of the struct used to declare `var`.
                // Please see assignment `c%parent_t = p` in
                // `integration_tests/derived_types_73.f90` for an example.
                return struct_instance_member->m_m;
            } else {
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Variable_t>(*ASRUtils::symbol_get_past_external(struct_instance_member->m_m)));
                ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(ASRUtils::symbol_get_past_external(struct_instance_member->m_m));
                return var->m_type_declaration;
            }
        }
        case ASR::exprType::ArrayConstructor: {
            ASR::ArrayConstructor_t* array_constructor = ASR::down_cast<ASR::ArrayConstructor_t>(expression);
            // First check if type_declaration is available
            if (array_constructor->m_struct_var != nullptr) {
                return get_struct_sym_from_struct_expr(array_constructor->m_struct_var);
            }
            for (size_t i = 0; i < array_constructor->n_args; i++) {
                ASR::expr_t* arg = array_constructor->m_args[i];
                if (arg != nullptr) {
                    ASR::symbol_t* struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(arg));
                    if (struct_sym != nullptr) {
                        return struct_sym;
                    }
                }
            }
            if (array_constructor->m_value != nullptr) {
                // If `m_value` is not null, it means that the array constructor
                // is returning a struct type.
                return ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(array_constructor->m_value));
            }
            return nullptr; // If no struct symbol found in arguments or value
        }
        case ASR::exprType::ArrayConstant: {
            ASR::ArrayConstant_t* array_constant =
                ASR::down_cast<ASR::ArrayConstant_t>(expression);
            if (!ASR::is_a<ASR::StructType_t>(
                    *ASRUtils::type_get_past_array(array_constant->m_type))) {
                return nullptr;
            }
            if (ASRUtils::get_fixed_size_of_array(array_constant->m_type) < 1) {
                return nullptr;
            }
            ASR::expr_t* first = ((ASR::expr_t**)array_constant->m_data)[0];
            if (first == nullptr) {
                return nullptr;
            }
            return ASRUtils::get_struct_sym_from_struct_expr(first);
        }
        case ASR::exprType::ArrayItem: {
            ASR::ArrayItem_t* array_item = ASR::down_cast<ASR::ArrayItem_t>(expression);
            return ASRUtils::get_struct_sym_from_struct_expr(array_item->m_v);
        }
        case ASR::exprType::ArraySection: {
            ASR::ArraySection_t* array_section = ASR::down_cast<ASR::ArraySection_t>(expression);
            return ASRUtils::get_struct_sym_from_struct_expr(array_section->m_v);
        }
        case ASR::exprType::CoarrayRef: {
            ASR::CoarrayRef_t* coarray_ref = ASR::down_cast<ASR::CoarrayRef_t>(expression);
            return ASRUtils::get_struct_sym_from_struct_expr(coarray_ref->m_var);
        }
        case ASR::exprType::FunctionCall: {
            ASR::FunctionCall_t* func_call = ASR::down_cast<ASR::FunctionCall_t>(expression);
            ASR::Function_t* func = get_function(func_call->m_name);
            if (func == nullptr || func->m_return_var == nullptr) {
                return nullptr;
            }
            return ASRUtils::get_struct_sym_from_struct_expr(func->m_return_var);
        }
        case ASR::exprType::StructConstant: {
            ASR::StructConstant_t* struct_constant = ASR::down_cast<ASR::StructConstant_t>(expression);
            return struct_constant->m_dt_sym;
        }
        case ASR::exprType::GetPointer: {
            ASR::GetPointer_t* get_pointer = ASR::down_cast<ASR::GetPointer_t>(expression);
            return ASRUtils::get_struct_sym_from_struct_expr(get_pointer->m_arg);
        }
        case ASR::exprType::ArrayPhysicalCast: {
            ASR::ArrayPhysicalCast_t* array_physical_cast = ASR::down_cast<ASR::ArrayPhysicalCast_t>(expression);
            // `array_physical_cast->m_arg` will be non-null for Struct expressions
            LCOMPILERS_ASSERT(array_physical_cast->m_arg != nullptr);
            return ASRUtils::get_struct_sym_from_struct_expr(array_physical_cast->m_arg);
        }
        case ASR::exprType::BufferCast: {
            // BufferCast reinterprets its operand as the callee's formal type
            // `bc->m_type` (which carries no derived-type symbol of its own).
            // Do not recurse into `bc->m_arg`: it may have a different derived
            // type (e.g. `type(t2)` passed to `type(t1)` under no_arg_check or
            // ignore_tkr(t)). Returning nullptr lets `types_equal` compare
            // `bc->m_type` structurally against the formal StructType.
            return nullptr;
        }
        case ASR::exprType::IntegerCompare: {
            ASR::IntegerCompare_t* int_compare = ASR::down_cast<ASR::IntegerCompare_t>(expression);
            ASR::symbol_t* left_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(int_compare->m_left));
            ASR::symbol_t* right_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(int_compare->m_right));
            if (left_struct_sym != nullptr) {
                return left_struct_sym;
            } else if (right_struct_sym != nullptr) {
                return right_struct_sym;
            } else {
                return nullptr; // If no struct symbol found in either side
            }
        }
        case ASR::exprType::RealCompare: {
            ASR::RealCompare_t* real_compare = ASR::down_cast<ASR::RealCompare_t>(expression);
            ASR::symbol_t* left_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(real_compare->m_left));
            ASR::symbol_t* right_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(real_compare->m_right));
            if (left_struct_sym != nullptr) {
                return left_struct_sym;
            } else if (right_struct_sym != nullptr) {
                return right_struct_sym;
            } else {
                return nullptr; // If no struct symbol found in either side
            }
        }
        case ASR::exprType::StringCompare: {
            ASR::StringCompare_t* string_compare = ASR::down_cast<ASR::StringCompare_t>(expression);
            ASR::symbol_t* left_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(string_compare->m_left));
            ASR::symbol_t* right_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(string_compare->m_right));
            if (left_struct_sym != nullptr) {
                return left_struct_sym;
            } else if (right_struct_sym != nullptr) {
                return right_struct_sym;
            } else {
                return nullptr; // If no struct symbol found in either side
            }
        }
        case ASR::exprType::ComplexCompare: {
            ASR::ComplexCompare_t* complex_compare = ASR::down_cast<ASR::ComplexCompare_t>(expression);
            ASR::symbol_t* left_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(complex_compare->m_left));
            ASR::symbol_t* right_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(complex_compare->m_right));
            if (left_struct_sym != nullptr) {
                return left_struct_sym;
            } else if (right_struct_sym != nullptr) {
                return right_struct_sym;
            } else {
                return nullptr; // If no struct symbol found in either side
            }
        }
        case ASR::exprType::IntrinsicArrayFunction: {
            // Only a struct result takes its struct from an argument: the
            // result of image_index(coarray, sub, team) is an integer.
            if (!ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(
                    ASRUtils::expr_type(expression)))) {
                return nullptr;
            }
            ASR::IntrinsicArrayFunction_t* intrinsic_array_function = ASR::down_cast<ASR::IntrinsicArrayFunction_t>(expression);
            for (size_t i = 0; i < intrinsic_array_function->n_args; i++) {
                ASR::expr_t* arg = intrinsic_array_function->m_args[i];
                if (arg != nullptr) {
                    ASR::symbol_t* struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(arg));
                    if (struct_sym != nullptr) {
                        return struct_sym;
                    }
                }
            }
            // If no struct symbol found in arguments, return nullptr
            return nullptr;
        }
        case ASR::exprType::StringPhysicalCast: {
            ASR::StringPhysicalCast_t* string_physical_cast = ASR::down_cast<ASR::StringPhysicalCast_t>(expression);
            return ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(string_physical_cast->m_arg));
        }
        case ASR::exprType::IntrinsicImpureFunction: {
            ASR::IntrinsicImpureFunction_t* intrinsic_impure_function = ASR::down_cast<ASR::IntrinsicImpureFunction_t>(expression);
            for (size_t i = 0; i < intrinsic_impure_function->n_args; i++) {
                ASR::expr_t* arg = intrinsic_impure_function->m_args[i];
                if (arg != nullptr) {
                    ASR::symbol_t* struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(arg));
                    if (struct_sym != nullptr) {
                        return struct_sym;
                    }
                }
            }
            // If no struct symbol found in arguments, return nullptr
            return nullptr;
        }
        case ASR::exprType::IntrinsicElementalFunction: {
            if (ASR::down_cast<ASR::IntrinsicElementalFunction_t>(expression)->m_intrinsic_id
                        == static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::GetTeam)
                    && ASR::down_cast<ASR::IntrinsicElementalFunction_t>(expression)->n_args >= 1) {
                // m_args[0] is a hidden Var naming iso_fortran_env's team_type
                return ASRUtils::get_struct_sym_from_struct_expr(
                    ASR::down_cast<ASR::IntrinsicElementalFunction_t>(expression)->m_args[0]);
            }
            ASR::IntrinsicElementalFunction_t* intrinsic_elemental_function = ASR::down_cast<ASR::IntrinsicElementalFunction_t>(expression);
            for (size_t i = 0; i < intrinsic_elemental_function->n_args; i++) {
                ASR::expr_t* arg = intrinsic_elemental_function->m_args[i];
                if (arg != nullptr) {
                    ASR::symbol_t* struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(arg));
                    if (struct_sym != nullptr) {
                        return struct_sym;
                    }
                }
            }
            // If no struct symbol found in arguments, return nullptr
            return nullptr;
        }
        case ASR::exprType::TypeInquiry: {
            ASR::TypeInquiry_t* type_inquiry = ASR::down_cast<ASR::TypeInquiry_t>(expression);
            return ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(type_inquiry->m_arg));
        }
        case ASR::exprType::RealUnaryMinus: {
            ASR::RealUnaryMinus_t* real_unary_minus = ASR::down_cast<ASR::RealUnaryMinus_t>(expression);
            return ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(real_unary_minus->m_arg));
        }
        case ASR::exprType::IntegerUnaryMinus: {
            ASR::IntegerUnaryMinus_t* int_unary_minus = ASR::down_cast<ASR::IntegerUnaryMinus_t>(expression);
            return ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(int_unary_minus->m_arg));
        }
        case ASR::exprType::RealBinOp: {
            ASR::RealBinOp_t* real_bin_op = ASR::down_cast<ASR::RealBinOp_t>(expression);
            ASR::symbol_t* left_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(real_bin_op->m_left));
            ASR::symbol_t* right_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(real_bin_op->m_right));
            if (left_struct_sym != nullptr) {
                return left_struct_sym;
            } else if (right_struct_sym != nullptr) {
                return right_struct_sym;
            } else {
                return nullptr; // If no struct symbol found in either side
            }
        }
        case ASR::exprType::IntegerBinOp: {
            ASR::IntegerBinOp_t* int_bin_op = ASR::down_cast<ASR::IntegerBinOp_t>(expression);
            ASR::symbol_t* left_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(int_bin_op->m_left));
            ASR::symbol_t* right_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(int_bin_op->m_right));
            if (left_struct_sym != nullptr) {
                return left_struct_sym;
            } else if (right_struct_sym != nullptr) {
                return right_struct_sym;
            } else {
                return nullptr; // If no struct symbol found in either side
            }
        }
        case ASR::exprType::LogicalBinOp: {
            ASR::LogicalBinOp_t* logical_bin_op = ASR::down_cast<ASR::LogicalBinOp_t>(expression);
            ASR::symbol_t* left_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(logical_bin_op->m_left));
            ASR::symbol_t* right_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(logical_bin_op->m_right));
            if (left_struct_sym != nullptr) {
                return left_struct_sym;
            } else if (right_struct_sym != nullptr) {
                return right_struct_sym;
            } else {
                return nullptr; // If no struct symbol found in either side
            }
        }
        case ASR::exprType::ComplexBinOp: {
            ASR::ComplexBinOp_t* complex_bin_op = ASR::down_cast<ASR::ComplexBinOp_t>(expression);
            ASR::symbol_t* left_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(complex_bin_op->m_left));
            ASR::symbol_t* right_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(complex_bin_op->m_right));
            if (left_struct_sym != nullptr) {
                return left_struct_sym;
            } else if (right_struct_sym != nullptr) {
                return right_struct_sym;
            } else {
                return nullptr; // If no struct symbol found in either side
            }
        }
        case ASR::exprType::StringConcat: {
            ASR::StringConcat_t* string_concat = ASR::down_cast<ASR::StringConcat_t>(expression);
            ASR::symbol_t* left_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(string_concat->m_left));
            ASR::symbol_t* right_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(string_concat->m_right));
            if (left_struct_sym != nullptr) {
                return left_struct_sym;
            } else if (right_struct_sym != nullptr) {
                return right_struct_sym;
            } else {
                return nullptr; // If no struct symbol found in either side
            }
        }
        case ASR::exprType::RealConstant:
        case ASR::exprType::StringConstant:
        case ASR::exprType::IntegerConstant:
        case ASR::exprType::LogicalConstant:
        case ASR::exprType::UnsignedIntegerConstant:
        case ASR::exprType::ComplexConstant:
        {
            // These do not have a struct symbol, return nullptr
            return nullptr;
        }
        case ASR::exprType::PointerNullConstant: {
            ASR::PointerNullConstant_t* pnc =
                ASR::down_cast<ASR::PointerNullConstant_t>(expression);
            return pnc->m_var_expr != nullptr
                ? ASRUtils::get_struct_sym_from_struct_expr(pnc->m_var_expr)
                : nullptr;
        }
        case ASR::exprType::BitCast: {
            ASR::BitCast_t* bit_cast = ASR::down_cast<ASR::BitCast_t>(expression);
            return ASRUtils::symbol_get_past_external(
                ASRUtils::get_struct_sym_from_struct_expr(bit_cast->m_mold));
        }
        case ASR::exprType::ComplexConstructor: {
            ASR::ComplexConstructor_t* complex_constructor = ASR::down_cast<ASR::ComplexConstructor_t>(expression);
            ASR::symbol_t* real_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(complex_constructor->m_re));
            ASR::symbol_t* imag_struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(complex_constructor->m_im));
            if (real_struct_sym != nullptr) {
                return real_struct_sym;
            } else if (imag_struct_sym != nullptr) {
                return imag_struct_sym;
            } else {
                return nullptr; // If no struct symbol found in either part
            }
        }
        case ASR::exprType::Cast: {
            ASR::Cast_t* cast = ASR::down_cast<ASR::Cast_t>(expression);
            if (cast->m_dest) {
                return ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(cast->m_dest));
            }
            return ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(cast->m_arg));
        }
        case ASR::exprType::ArrayReshape: {
            ASR::ArrayReshape_t* array_reshape = ASR::down_cast<ASR::ArrayReshape_t>(expression);
            return ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(array_reshape->m_array));
        }
        case ASR::exprType::ArraySize: {
            return nullptr;
        }
        case ASR::exprType::LogicalNot: {
            ASR::LogicalNot_t* logical_not = ASR::down_cast<ASR::LogicalNot_t>(expression);
            return ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(logical_not->m_arg));
        }
        case ASR::exprType::ImpliedDoLoop: {
            ASR::ImpliedDoLoop_t* imp_dl = ASR::down_cast<ASR::ImpliedDoLoop_t>(expression);
            for (size_t i = 0; i < imp_dl->n_values; i++) {
                ASR::expr_t* arg = imp_dl->m_values[i];
                if (arg != nullptr) {
                    ASR::symbol_t* struct_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(arg));
                    if (struct_sym != nullptr) {
                        return struct_sym;
                    }
                }
            }
            if (imp_dl->m_value != nullptr) {
                return ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(imp_dl->m_value));
            }
            return nullptr;
        }
        case ASR::exprType::StringSection: {
            ASR::StringSection_t* string_section = ASR::down_cast<ASR::StringSection_t>(expression);
            return ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(string_section->m_arg));
        }
        case ASR::exprType::ArrayBroadcast: {
            ASR::ArrayBroadcast_t* array_broadcast = ASR::down_cast<ASR::ArrayBroadcast_t>(expression);
            // `array_broadcast->m_v` will be non-null for Struct expressions
            return ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(array_broadcast->m_array));
        }
        case ASR::exprType::ArrayBound: {
            return nullptr;
        }
        case ASR::exprType::ArrayRank: {
            return nullptr;
        }
        case ASR::exprType::StructConstructor: {
            ASR::StructConstructor_t* struct_constructor = ASR::down_cast<ASR::StructConstructor_t>(expression);
            return struct_constructor->m_dt_sym;
        }
        case ASR::exprType::OverloadedBinOp: {
            ASR::OverloadedBinOp_t* overloaded_bin_op = ASR::down_cast<ASR::OverloadedBinOp_t>(expression);
            return ASRUtils::get_struct_sym_from_struct_expr(overloaded_bin_op->m_overloaded);
        }
        case ASR::exprType::OverloadedUnaryMinus: {
            ASR::OverloadedUnaryMinus_t* overloaded_unary_minus = ASR::down_cast<ASR::OverloadedUnaryMinus_t>(expression);
            return ASRUtils::get_struct_sym_from_struct_expr(overloaded_unary_minus->m_overloaded);
        }
        case ASR::exprType::OverloadedCompare: {
            ASR::OverloadedCompare_t* overloaded_compare = ASR::down_cast<ASR::OverloadedCompare_t>(expression);
            return ASRUtils::get_struct_sym_from_struct_expr(overloaded_compare->m_overloaded);
        }
        case ASR::exprType::OverloadedStringConcat: {
            ASR::OverloadedStringConcat_t* overloaded_string_concat = ASR::down_cast<ASR::OverloadedStringConcat_t>(expression);
            return ASRUtils::get_struct_sym_from_struct_expr(overloaded_string_concat->m_overloaded);
        }
        case ASR::exprType::OverloadedBoolOp: {
            ASR::OverloadedBoolOp_t* overloaded_bool_op = ASR::down_cast<ASR::OverloadedBoolOp_t>(expression);
            return ASRUtils::get_struct_sym_from_struct_expr(overloaded_bool_op->m_overloaded);
        }
        case ASR::exprType::StringItem: {
            ASR::StringItem_t* string_item = ASR::down_cast<ASR::StringItem_t>(expression);
            return ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(string_item->m_arg));
        }
        case ASR::exprType::ComplexRe: {
            ASR::ComplexRe_t* complex_re = ASR::down_cast<ASR::ComplexRe_t>(expression);
            return ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(complex_re->m_arg));
        }
        case ASR::exprType::ComplexIm: {
            ASR::ComplexIm_t* complex_im = ASR::down_cast<ASR::ComplexIm_t>(expression);
            return ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(complex_im->m_arg));
        }
        case ASR::exprType::StringLen: {
            ASR::StringLen_t* string_len = ASR::down_cast<ASR::StringLen_t>(expression);
            return ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(string_len->m_arg));
        }
        case ASR::exprType::ComplexUnaryMinus: {
            ASR::ComplexUnaryMinus_t* complex_unary_minus = ASR::down_cast<ASR::ComplexUnaryMinus_t>(expression);
            return ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(complex_unary_minus->m_arg));
        }
        case ASR::exprType::Iachar: {
            ASR::Iachar_t* iachar = ASR::down_cast<ASR::Iachar_t>(expression);
            return ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(iachar->m_arg));
        }
        case ASR::exprType::ListLen:
        case ASR::exprType::ListConstant:
        case ASR::exprType::ListConcat:
        case ASR::exprType::PointerAssociated:
        case ASR::exprType::PointerToCPtr:
        case ASR::exprType::CLoc:
        case ASR::exprType::FunctionParam: {
            return nullptr;
        }
        case ASR::exprType::UnionInstanceMember: {
            ASR::UnionInstanceMember_t* union_instance_member = ASR::down_cast<ASR::UnionInstanceMember_t>(expression);
            LCOMPILERS_ASSERT(ASR::is_a<ASR::Variable_t>(*ASRUtils::symbol_get_past_external(union_instance_member->m_m)));
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(ASRUtils::symbol_get_past_external(union_instance_member->m_m));
            return var->m_type_declaration;
        }
        case ASR::exprType::IfExp: {
            // Both arms of a conditional expression have the same declared
            // type, so either of them names the derived type. The first arm
            // that resolves to one wins, since an arm can be, say, a null
            // pointer that carries no declaration of its own.
            ASR::IfExp_t* if_exp = ASR::down_cast<ASR::IfExp_t>(expression);
            ASR::symbol_t* struct_sym = get_struct_sym_from_struct_expr(if_exp->m_body);
            if (struct_sym == nullptr) {
                struct_sym = get_struct_sym_from_struct_expr(if_exp->m_orelse);
            }
            return struct_sym;
        }
        default: {
            throw LCompilersException("get_struct_sym_from_struct_expr() not implemented for "
                                + std::to_string(expression->type));
            return nullptr;
        }
    }
}

void set_struct_sym_to_struct_expr(ASR::expr_t* expression, ASR::symbol_t* struct_sym) {
    // The idea behind this utility function is that every struct expression
    // must eventually resolve to either `Var` or `StructInstanceMember`.
    switch (expression->type) {
        case ASR::exprType::Var: {
            ASR::Var_t* var = ASR::down_cast<ASR::Var_t>(expression);
            LCOMPILERS_ASSERT(ASR::is_a<ASR::Variable_t>(*ASRUtils::symbol_get_past_external(var->m_v)));
            ASR::Variable_t* variable = ASR::down_cast<ASR::Variable_t>(ASRUtils::symbol_get_past_external(var->m_v));
            variable->m_type_declaration = struct_sym;
            return;
        } 
        case ASR::exprType::StructInstanceMember: {
            ASR::StructInstanceMember_t* struct_instance_member = ASR::down_cast<ASR::StructInstanceMember_t>(expression);
            // A component reached through an `ExternalSymbol` is declared in
            // another scope, typically a module, and that one declaration is
            // shared by every user of the module. Rewriting it to a symbol
            // that is only visible here would corrupt it for everyone else,
            // so leave it alone -- it already names its type in its own scope.
            if( ASR::is_a<ASR::ExternalSymbol_t>(*struct_instance_member->m_m) ) {
                return;
            }
            LCOMPILERS_ASSERT(ASR::is_a<ASR::Variable_t>(*struct_instance_member->m_m));
            ASR::Variable_t* variable = ASR::down_cast<ASR::Variable_t>(struct_instance_member->m_m);
            variable->m_type_declaration = struct_sym;
            return;
        } 
        case ASR::exprType::ArrayItem: {
            ASR::ArrayItem_t* array_item = ASR::down_cast<ASR::ArrayItem_t>(expression);
            return set_struct_sym_to_struct_expr(array_item->m_v, struct_sym);
        }
        case ASR::exprType::ArraySection: {
            ASR::ArraySection_t* array_section = ASR::down_cast<ASR::ArraySection_t>(expression);
            return set_struct_sym_to_struct_expr(array_section->m_v, struct_sym);
        }
        case ASR::exprType::FunctionCall: {
            ASR::FunctionCall_t* func_call = ASR::down_cast<ASR::FunctionCall_t>(expression);
            // `func_call->m_dt` will be non-null for Struct expressions
            LCOMPILERS_ASSERT(func_call->m_dt != nullptr);
            return set_struct_sym_to_struct_expr(func_call->m_dt, struct_sym);
        }
        case ASR::exprType::StructConstant: {
            ASR::StructConstant_t* struct_constant = ASR::down_cast<ASR::StructConstant_t>(expression);
            struct_constant->m_dt_sym = struct_sym;
            return;
        }
        default: {
            throw LCompilersException("set_struct_sym_to_struct_expr() not implemented for "
                                + std::to_string(expression->type));
        }
    }

}

ASR::cptr_kindType get_cptr_kind_from_type(ASR::ttype_t* type)
{
    if (type == nullptr) {
        return ASR::cptr_kindType::CPtrUnspecified;
    }
    ASR::ttype_t* scalar = ASRUtils::extract_type(type);
    if (!ASR::is_a<ASR::CPtr_t>(*scalar)) {
        return ASR::cptr_kindType::CPtrUnspecified;
    }
    return ASR::down_cast<ASR::CPtr_t>(scalar)->m_kind;
}

ASR::Module_t* get_loaded_iso_c_binding_module(SymbolTable* scope)
{
    SymbolTable *tu_scope = ASRUtils::get_tu_symtab(scope);
    if (tu_scope == nullptr) {
        return nullptr;
    }
    for (const char *name : {"iso_c_binding", "lfortran_intrinsic_iso_c_binding"}) {
        ASR::symbol_t *mod = tu_scope->resolve_symbol(name);
        if (mod != nullptr && ASR::is_a<ASR::Module_t>(*mod)) {
            ASR::Module_t *iso_c_binding = ASR::down_cast<ASR::Module_t>(mod);
            if (iso_c_binding->m_intrinsic) {
                return iso_c_binding;
            }
        }
    }
    return nullptr;
}

ASR::symbol_t* get_iso_c_binding_symbol(SymbolTable* scope,
        const std::string &original_name)
{
    ASR::Module_t *iso_c_binding = get_loaded_iso_c_binding_module(scope);
    if (iso_c_binding == nullptr) {
        return nullptr;
    }
    return iso_c_binding->m_symtab->resolve_symbol(original_name);
}

bool is_iso_c_binding_symbol(SymbolTable* scope, ASR::symbol_t *sym,
        const std::string &original_name)
{
    if (sym == nullptr) {
        return false;
    }
    ASR::symbol_t *expected = get_iso_c_binding_symbol(scope, original_name);
    if (expected == nullptr) {
        return false;
    }
    return ASRUtils::symbol_get_past_external(sym)
        == ASRUtils::symbol_get_past_external(expected);
}

bool is_iso_c_null_symbol(SymbolTable* scope, ASR::symbol_t *sym)
{
    return is_iso_c_binding_symbol(scope, sym, "c_null_ptr")
        || is_iso_c_binding_symbol(scope, sym, "c_null_funptr");
}

bool is_iso_c_binding_type_symbol(SymbolTable* scope, ASR::symbol_t *sym,
        const std::string &original_name)
{
    if (sym == nullptr) {
        return false;
    }
    ASR::symbol_t* sym_orig = ASRUtils::symbol_get_past_external(sym);
    if (!ASR::is_a<ASR::Struct_t>(*sym_orig)) {
        return false;
    }
    return is_iso_c_binding_symbol(scope, sym, original_name);
}

bool is_iso_c_ptr_type_symbol(SymbolTable* scope, ASR::symbol_t *sym)
{
    return is_iso_c_binding_type_symbol(scope, sym, "c_ptr");
}

bool is_iso_c_funptr_type_symbol(SymbolTable* scope, ASR::symbol_t *sym)
{
    return is_iso_c_binding_type_symbol(scope, sym, "c_funptr");
}

bool is_iso_fortran_env_team_type_symbol(SymbolTable* scope, ASR::symbol_t *sym)
{
    return is_iso_fortran_env_type_symbol(scope, sym, "team_type");
}

bool is_iso_fortran_env_event_type_symbol(SymbolTable* scope, ASR::symbol_t *sym)
{
    return is_iso_fortran_env_type_symbol(scope, sym, "event_type");
}

bool is_iso_fortran_env_type_symbol(SymbolTable* scope, ASR::symbol_t *sym,
        const std::string &type_name)
{
    if (sym == nullptr) {
        return false;
    }
    SymbolTable *tu_scope = ASRUtils::get_tu_symtab(scope);
    LCOMPILERS_ASSERT(tu_scope != nullptr);
    ASR::Module_t *iso_fortran_env = nullptr;
    for (const char *name : {"iso_fortran_env", "lfortran_intrinsic_iso_fortran_env"}) {
        ASR::symbol_t *mod = tu_scope->resolve_symbol(name);
        if (mod != nullptr && ASR::is_a<ASR::Module_t>(*mod)) {
            ASR::Module_t *cand = ASR::down_cast<ASR::Module_t>(mod);
            if (cand->m_intrinsic) {
                iso_fortran_env = cand;
                break;
            }
        }
    }
    if (iso_fortran_env == nullptr) {
        // iso_fortran_env is not loaded, so its types cannot be in use
        return false;
    }
    ASR::symbol_t *expected = iso_fortran_env->m_symtab->resolve_symbol(type_name);
    LCOMPILERS_ASSERT(expected != nullptr);
    return ASRUtils::symbol_get_past_external(sym)
        == ASRUtils::symbol_get_past_external(expected);
}

ASR::cptr_kindType cptr_kind_from_type_declaration(SymbolTable* scope,
        ASR::symbol_t* type_decl)
{
    if (is_iso_c_funptr_type_symbol(scope, type_decl)) {
        return ASR::cptr_kindType::CFunPointer;
    }
    if (is_iso_c_ptr_type_symbol(scope, type_decl)) {
        return ASR::cptr_kindType::CPointer;
    }
    return ASR::cptr_kindType::CPtrUnspecified;
}

ASR::ttype_t* make_cptr_type(Allocator& al, const Location& loc,
        SymbolTable* scope, ASR::symbol_t* type_decl)
{
    return ASRUtils::TYPE(ASR::make_CPtr_t(
        al, loc, cptr_kind_from_type_declaration(scope, type_decl)));
}

ASR::expr_t* make_iso_c_null_constant(Allocator& al, const Location& loc,
        SymbolTable* scope, ASR::symbol_t* null_sym)
{
    ASR::symbol_t* type_decl = ASRUtils::is_iso_c_binding_symbol(
        scope, null_sym, "c_null_funptr")
        ? ASRUtils::get_iso_c_binding_symbol(scope, "c_funptr")
        : ASRUtils::get_iso_c_binding_symbol(scope, "c_ptr");
    type_decl = ASRUtils::import_type_declaration(al, type_decl, scope);
    ASR::ttype_t *type_ = ASRUtils::make_cptr_type(
        al, loc, scope, type_decl);
    ASR::expr_t* null_sym_expr = nullptr;
    if (null_sym != nullptr) {
        null_sym_expr = ASRUtils::EXPR(ASR::make_Var_t(al, loc, null_sym));
    }
    return ASRUtils::EXPR(ASR::make_PointerNullConstant_t(
        al, loc, type_, null_sym_expr));
}

ASR::expr_t* anchor_cptr_null_constant_to_type_declaration(Allocator& al,
        ASR::expr_t* expr, ASR::Variable_t* var)
{
    if (expr == nullptr || var == nullptr ||
            !ASR::is_a<ASR::PointerNullConstant_t>(*expr)) {
        return expr;
    }
    ASR::PointerNullConstant_t* pnc =
        ASR::down_cast<ASR::PointerNullConstant_t>(expr);
    if (!ASR::is_a<ASR::CPtr_t>(
            *ASRUtils::extract_type(ASRUtils::expr_type(expr)))) {
        return expr;
    }
    if (var->m_type_declaration == nullptr) {
        return expr;
    }
    if (pnc->m_var_expr != nullptr &&
            ASR::is_a<ASR::Var_t>(*pnc->m_var_expr) &&
            ASR::down_cast<ASR::Var_t>(pnc->m_var_expr)->m_v ==
                var->m_type_declaration) {
        return expr;
    }
    ASR::expr_t* new_var_expr = ASRUtils::EXPR(ASR::make_Var_t(
        al, expr->base.loc, var->m_type_declaration));
    return ASRUtils::EXPR(ASR::make_PointerNullConstant_t(
        al, expr->base.loc, pnc->m_type, new_var_expr));
}

namespace {
class ExprSymbolsVisibleVisitor
    : public ASR::BaseWalkVisitor<ExprSymbolsVisibleVisitor> {
public:
    SymbolTable* scope;
    bool all_visible = true;

    explicit ExprSymbolsVisibleVisitor(SymbolTable* scope_) : scope(scope_) {}

    void visit_Var(const ASR::Var_t& x) {
        if (!is_visible_from(x.m_v, scope)) {
            all_visible = false;
        }
    }

    void visit_StructConstant(const ASR::StructConstant_t& x) {
        if (!is_visible_from(x.m_dt_sym, scope)) {
            all_visible = false;
        }
        ASR::BaseWalkVisitor<ExprSymbolsVisibleVisitor>::visit_StructConstant(x);
    }

    void visit_StructConstructor(const ASR::StructConstructor_t& x) {
        if (!is_visible_from(x.m_dt_sym, scope)) {
            all_visible = false;
        }
        ASR::BaseWalkVisitor<ExprSymbolsVisibleVisitor>::visit_StructConstructor(x);
    }

    void visit_FunctionCall(const ASR::FunctionCall_t& x) {
        if (!is_visible_from(x.m_name, scope)) {
            all_visible = false;
        }
        ASR::BaseWalkVisitor<ExprSymbolsVisibleVisitor>::visit_FunctionCall(x);
    }

    // Avoid recursing into self-referential derived/union types.
    void visit_StructType(const ASR::StructType_t& /*x*/) {}
    void visit_UnionType(const ASR::UnionType_t& /*x*/) {}
};
} // namespace

bool expr_symbols_visible_from(ASR::expr_t* expr, SymbolTable* scope) {
    if (expr == nullptr || scope == nullptr) {
        return true;
    }
    if (ASR::is_a<ASR::Var_t>(*expr)) {
        return is_visible_from(ASR::down_cast<ASR::Var_t>(expr)->m_v, scope);
    }
    ExprSymbolsVisibleVisitor v(scope);
    v.visit_expr(*expr);
    return v.all_visible;
}

static ASR::symbol_t* struct_symbol_reachable_from(Allocator& al,
        ASR::symbol_t* sym, SymbolTable* scope) {
    if (sym == nullptr || is_visible_from(sym, scope)) {
        return sym;
    }
    // A derived type's own scope holds its members. An import of a symbol
    // used by a member's initializer belongs next to the type.
    SymbolTable* import_scope = scope;
    while (import_scope != nullptr && import_scope->parent != nullptr &&
            import_scope->asr_owner != nullptr &&
            ASR::is_a<ASR::symbol_t>(*import_scope->asr_owner) &&
            ASR::is_a<ASR::Struct_t>(
                *ASR::down_cast<ASR::symbol_t>(import_scope->asr_owner))) {
        import_scope = import_scope->parent;
    }
    // Private, and under a name no user code can spell, when `scope` does not
    // already import the symbol. An existing import is reused.
    return import_symbol(al, sym, import_scope, ASR::accessType::Private, "1_");
}

static void anchor_call_args(Allocator& al, ASR::call_arg_t* src, size_t n,
        SymbolTable* scope, Vec<ASR::call_arg_t>& out, bool& changed) {
    out.reserve(al, n);
    for (size_t i = 0; i < n; i++) {
        ASR::call_arg_t arg = src[i];
        if (arg.m_value != nullptr) {
            ASR::expr_t* anchored = anchor_struct_constants(al, arg.m_value, scope);
            if (anchored != arg.m_value) {
                changed = true;
                arg.m_value = anchored;
            }
        }
        out.push_back(al, arg);
    }
}

ASR::expr_t* anchor_struct_constants(Allocator& al, ASR::expr_t* expr,
        SymbolTable* scope) {
    if (expr == nullptr || scope == nullptr) {
        return expr;
    }
    switch (expr->type) {
        case ASR::exprType::StructConstant: {
            ASR::StructConstant_t* x = ASR::down_cast<ASR::StructConstant_t>(expr);
            bool changed = false;
            Vec<ASR::call_arg_t> args;
            anchor_call_args(al, x->m_args, x->n_args, scope, args, changed);
            ASR::symbol_t* dt = struct_symbol_reachable_from(al, x->m_dt_sym, scope);
            if (dt != x->m_dt_sym) {
                changed = true;
            }
            if (!changed) {
                return expr;
            }
            return ASRUtils::EXPR(ASR::make_StructConstant_t(
                al, x->base.base.loc, dt, args.p, args.n, x->m_type));
        }
        case ASR::exprType::StructConstructor: {
            ASR::StructConstructor_t* x = ASR::down_cast<ASR::StructConstructor_t>(expr);
            bool changed = false;
            Vec<ASR::call_arg_t> args;
            anchor_call_args(al, x->m_args, x->n_args, scope, args, changed);
            ASR::expr_t* value = x->m_value;
            if (value != nullptr) {
                ASR::expr_t* anchored = anchor_struct_constants(al, value, scope);
                if (anchored != value) {
                    changed = true;
                    value = anchored;
                }
            }
            ASR::symbol_t* dt = struct_symbol_reachable_from(al, x->m_dt_sym, scope);
            if (dt != x->m_dt_sym) {
                changed = true;
            }
            if (!changed) {
                return expr;
            }
            return ASRUtils::EXPR(ASR::make_StructConstructor_t(
                al, x->base.base.loc, dt, args.p, args.n, x->m_type, value));
        }
        case ASR::exprType::ArrayConstant: {
            ASR::ArrayConstant_t* x = ASR::down_cast<ASR::ArrayConstant_t>(expr);
            if (!ASRUtils::array_constant_stores_expr_ptrs(x->m_type)
                    || x->m_data == nullptr || x->m_n_data == 0) {
                return expr;
            }
            int64_t n = x->m_n_data / static_cast<int64_t>(sizeof(ASR::expr_t*));
            ASR::expr_t** data = static_cast<ASR::expr_t**>(x->m_data);
            bool changed = false;
            Vec<ASR::expr_t*> copied;
            copied.reserve(al, n);
            for (int64_t i = 0; i < n; i++) {
                ASR::expr_t* element = data[i];
                if (element != nullptr) {
                    ASR::expr_t* anchored = anchor_struct_constants(al, element, scope);
                    if (anchored != element) {
                        changed = true;
                        element = anchored;
                    }
                }
                copied.push_back(al, element);
            }
            if (!changed) {
                return expr;
            }
            // The packed elements are shared with the module that defined the
            // constants. A new buffer leaves that module's value untouched.
            ASR::expr_t** fresh = new ASR::expr_t*[n];
            for (int64_t i = 0; i < n; i++) {
                fresh[i] = copied[i];
            }
            return ASRUtils::EXPR(ASR::make_ArrayConstant_t(
                al, x->base.base.loc, x->m_n_data, fresh, x->m_type,
                x->m_storage_format));
        }
        case ASR::exprType::PointerNullConstant: {
            ASR::PointerNullConstant_t* x =
                ASR::down_cast<ASR::PointerNullConstant_t>(expr);
            if (x->m_var_expr == nullptr ||
                    expr_symbols_visible_from(x->m_var_expr, scope)) {
                return expr;
            }
            ASR::symbol_t* anchored = nullptr;
            if (ASR::is_a<ASR::Var_t>(*x->m_var_expr)) {
                ASR::symbol_t* sym =
                    ASR::down_cast<ASR::Var_t>(x->m_var_expr)->m_v;
                anchored = struct_symbol_reachable_from(al, sym, scope);
            }
            if (anchored == nullptr || !is_visible_from(anchored, scope)) {
                ASR::symbol_t* dt =
                    ASRUtils::get_struct_sym_from_struct_expr(x->m_var_expr);
                if (dt == nullptr && ASR::is_a<ASR::CPtr_t>(
                        *ASRUtils::extract_type(x->m_type))) {
                    dt = get_cptr_type_declaration_from_expr(x->m_var_expr);
                }
                anchored = dt != nullptr
                    ? struct_symbol_reachable_from(al, dt, scope)
                    : nullptr;
            }
            ASR::expr_t* new_var_expr =
                (anchored != nullptr && is_visible_from(anchored, scope))
                    ? ASRUtils::EXPR(ASR::make_Var_t(
                        al, x->m_var_expr->base.loc, anchored))
                    : nullptr;
            return ASRUtils::EXPR(ASR::make_PointerNullConstant_t(
                al, x->base.base.loc, x->m_type, new_var_expr));
        }
        case ASR::exprType::ArrayConstructor: {
            ASR::ArrayConstructor_t* x = ASR::down_cast<ASR::ArrayConstructor_t>(expr);
            for (size_t i = 0; i < x->n_args; i++) {
                if (x->m_args[i] != nullptr) {
                    x->m_args[i] = anchor_struct_constants(al, x->m_args[i], scope);
                }
            }
            if (x->m_value != nullptr) {
                x->m_value = anchor_struct_constants(al, x->m_value, scope);
            }
            return expr;
        }
        case ASR::exprType::ArrayBroadcast: {
            ASR::ArrayBroadcast_t* x = ASR::down_cast<ASR::ArrayBroadcast_t>(expr);
            ASR::expr_t* arr = anchor_struct_constants(al, x->m_array, scope);
            ASR::expr_t* val = anchor_struct_constants(al, x->m_value, scope);
            if (arr == x->m_array && val == x->m_value) {
                return expr;
            }
            return ASRUtils::EXPR(ASR::make_ArrayBroadcast_t(
                al, x->base.base.loc, arr, x->m_shape, x->m_type, val));
        }
        case ASR::exprType::ArrayPhysicalCast: {
            ASR::ArrayPhysicalCast_t* x = ASR::down_cast<ASR::ArrayPhysicalCast_t>(expr);
            ASR::expr_t* arg = anchor_struct_constants(al, x->m_arg, scope);
            ASR::expr_t* val = anchor_struct_constants(al, x->m_value, scope);
            if (arg == x->m_arg && val == x->m_value) {
                return expr;
            }
            return ASRUtils::EXPR(ASR::make_ArrayPhysicalCast_t(
                al, x->base.base.loc, arg, x->m_old, x->m_new, x->m_type, val));
        }
        case ASR::exprType::BufferCast: {
            ASR::BufferCast_t* x = ASR::down_cast<ASR::BufferCast_t>(expr);
            ASR::expr_t* arg = anchor_struct_constants(al, x->m_arg, scope);
            ASR::expr_t* val = anchor_struct_constants(al, x->m_value, scope);
            if (arg == x->m_arg && val == x->m_value) {
                return expr;
            }
            return ASRUtils::EXPR(ASR::make_BufferCast_t(
                al, x->base.base.loc, arg, x->m_type, val));
        }
        case ASR::exprType::ArrayItem: {
            ASR::ArrayItem_t* x = ASR::down_cast<ASR::ArrayItem_t>(expr);
            ASR::expr_t* v = anchor_struct_constants(al, x->m_v, scope);
            ASR::expr_t* val = anchor_struct_constants(al, x->m_value, scope);
            if (v == x->m_v && val == x->m_value) {
                return expr;
            }
            return ASRUtils::EXPR(ASR::make_ArrayItem_t(
                al, x->base.base.loc, v, x->m_args, x->n_args, x->m_type,
                x->m_storage_format, val, x->m_in_bounds));
        }
        case ASR::exprType::ArraySection: {
            ASR::ArraySection_t* x = ASR::down_cast<ASR::ArraySection_t>(expr);
            ASR::expr_t* v = anchor_struct_constants(al, x->m_v, scope);
            ASR::expr_t* val = anchor_struct_constants(al, x->m_value, scope);
            if (v == x->m_v && val == x->m_value) {
                return expr;
            }
            return ASRUtils::EXPR(ASR::make_ArraySection_t(
                al, x->base.base.loc, v, x->m_args, x->n_args, x->m_type, val));
        }
        case ASR::exprType::StructInstanceMember: {
            ASR::StructInstanceMember_t* x =
                ASR::down_cast<ASR::StructInstanceMember_t>(expr);
            ASR::expr_t* v = anchor_struct_constants(al, x->m_v, scope);
            ASR::expr_t* val = anchor_struct_constants(al, x->m_value, scope);
            if (v == x->m_v && val == x->m_value) {
                return expr;
            }
            return ASRUtils::EXPR(ASR::make_StructInstanceMember_t(
                al, x->base.base.loc, v, x->m_m, x->m_type, val));
        }
        default:
            return expr;
    }
}

ASR::Variable_t* get_variable_from_symbol(ASR::symbol_t* sym)
{
    if (sym == nullptr) {
        return nullptr;
    }
    sym = ASRUtils::symbol_get_past_external(sym);
    if (ASR::is_a<ASR::Variable_t>(*sym)) {
        return ASR::down_cast<ASR::Variable_t>(sym);
    }
    return nullptr;
}

bool array_indices_have_vector_subscript(ASR::array_index_t* args,
        size_t n_args)
{
    for (size_t i = 0; i < n_args; i++) {
        if (args[i].m_left == nullptr && args[i].m_right != nullptr
                && args[i].m_step == nullptr
                && ASRUtils::is_array(ASRUtils::expr_type(args[i].m_right))) {
            return true;
        }
    }
    return false;
}

ASR::FunctionType_t* get_procedure_type_from_expr(ASR::expr_t* expr)
{
    if (expr == nullptr) {
        return nullptr;
    }
    if (ASR::is_a<ASR::Var_t>(*expr)) {
        ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::Var_t>(expr)->m_v);
        if (ASR::is_a<ASR::Function_t>(*sym)
                || ASRUtils::is_symbol_procedure_variable(sym)) {
            return ASRUtils::get_FunctionType(sym);
        }
        return nullptr;
    }
    if (ASR::is_a<ASR::StructInstanceMember_t>(*expr)) {
        ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::StructInstanceMember_t>(expr)->m_m);
        if (ASRUtils::is_symbol_procedure_variable(sym)) {
            return ASRUtils::get_FunctionType(sym);
        }
        return nullptr;
    }
    ASR::ttype_t* expr_type = ASRUtils::type_get_past_allocatable_pointer(
        ASRUtils::expr_type(expr));
    if (ASR::is_a<ASR::FunctionType_t>(*expr_type)) {
        return ASR::down_cast<ASR::FunctionType_t>(expr_type);
    }
    return nullptr;
}

ASR::FunctionType_t* get_procedure_pointer_component_type(
        ASR::Variable_t* member_var)
{
    if (member_var == nullptr) {
        return nullptr;
    }
    ASR::ttype_t* target_type = ASRUtils::type_get_past_pointer(
        member_var->m_type);
    if (ASR::is_a<ASR::FunctionType_t>(*target_type)) {
        return ASR::down_cast<ASR::FunctionType_t>(target_type);
    }
    return nullptr;
}

bool is_procedure_pointer_value(ASR::Variable_t* member_var,
        ASR::expr_t* value)
{
    return get_procedure_pointer_component_type(member_var) != nullptr
        && get_procedure_type_from_expr(value) != nullptr;
}

bool is_valid_pointer_assignment_target(ASR::expr_t* expr)
{
    if (expr == nullptr || ASR::is_a<ASR::IfExp_t>(*expr)) {
        return false;
    }
    if (ASR::is_a<ASR::Var_t>(*expr)) {
        // A procedure, including a dummy procedure, is a valid target of a
        // procedure pointer (F2018 C1030).
        if (get_procedure_type_from_expr(expr) != nullptr) {
            return true;
        }
        ASR::Variable_t* var = get_variable_from_symbol(
            ASR::down_cast<ASR::Var_t>(expr)->m_v);
        return var != nullptr && (ASRUtils::is_pointer(var->m_type)
            || var->m_target_attr);
    } else if (ASR::is_a<ASR::StructInstanceMember_t>(*expr)) {
        ASR::StructInstanceMember_t* member =
            ASR::down_cast<ASR::StructInstanceMember_t>(expr);
        ASR::Variable_t* member_var = get_variable_from_symbol(member->m_m);
        if (member_var != nullptr && (ASRUtils::is_pointer(member_var->m_type)
                || member_var->m_target_attr
                || get_procedure_pointer_component_type(member_var) != nullptr)) {
            return true;
        }
        return is_valid_pointer_assignment_target(member->m_v);
    } else if (ASR::is_a<ASR::ArrayItem_t>(*expr)) {
        ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(expr);
        if (array_indices_have_vector_subscript(item->m_args, item->n_args)) {
            return false;
        }
        return is_valid_pointer_assignment_target(item->m_v);
    } else if (ASR::is_a<ASR::ArraySection_t>(*expr)) {
        ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(expr);
        if (array_indices_have_vector_subscript(section->m_args,
                section->n_args)) {
            return false;
        }
        return is_valid_pointer_assignment_target(section->m_v);
    } else if (ASR::is_a<ASR::Cast_t>(*expr)) {
        return is_valid_pointer_assignment_target(
            ASR::down_cast<ASR::Cast_t>(expr)->m_arg);
    } else if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*expr)) {
        return is_valid_pointer_assignment_target(
            ASR::down_cast<ASR::ArrayPhysicalCast_t>(expr)->m_arg);
    }
    return ASRUtils::is_pointer(ASRUtils::expr_type(expr));
}

void set_null_context_from_variable(Allocator& al, const Location& loc,
        SymbolTable* scope, ASR::Variable_t* var,
        ASR::ttype_t*& current_variable_type,
        ASR::expr_t*& current_struct_type_var_expr)
{
    current_variable_type = nullptr;
    current_struct_type_var_expr = nullptr;
    if (var == nullptr) {
        return;
    }
    current_variable_type = var->m_type;
    ASR::ttype_t* var_type = ASRUtils::extract_type(var->m_type);
    if (ASR::is_a<ASR::StructType_t>(*var_type) ||
            ASR::is_a<ASR::FunctionType_t>(*var_type)) {
        ASR::symbol_t* type_decl = ASRUtils::import_type_declaration(
            al, var->m_type_declaration, scope);
        if (type_decl != nullptr) {
            current_struct_type_var_expr = ASRUtils::EXPR(
                ASR::make_Var_t(al, loc, type_decl));
        }
    }
}

ASR::symbol_t* get_cptr_type_declaration_from_expr(ASR::expr_t* expression)
{
    if (expression == nullptr) {
        return nullptr;
    }
    switch (expression->type) {
        case ASR::exprType::PointerNullConstant: {
            ASR::PointerNullConstant_t* pnc =
                ASR::down_cast<ASR::PointerNullConstant_t>(expression);
            return get_cptr_type_declaration_from_expr(pnc->m_var_expr);
        }
        case ASR::exprType::PointerToCPtr: {
            return nullptr;
        }
        case ASR::exprType::Var: {
            ASR::symbol_t* sym =
                ASR::down_cast<ASR::Var_t>(expression)->m_v;
            ASR::symbol_t* sym_orig = ASRUtils::symbol_get_past_external(sym);
            if (ASR::is_a<ASR::Struct_t>(*sym_orig)) {
                return sym_orig;
            }
            if (ASR::is_a<ASR::Variable_t>(*sym_orig)) {
                ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym_orig);
                return ASRUtils::symbol_get_past_external(var->m_type_declaration);
            }
            if (ASR::is_a<ASR::Function_t>(*sym_orig)) {
                ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(sym_orig);
                return func->m_return_var != nullptr
                    ? get_cptr_type_declaration_from_expr(func->m_return_var)
                    : nullptr;
            }
            return nullptr;
        }
        case ASR::exprType::StructInstanceMember: {
            ASR::StructInstanceMember_t* member =
                ASR::down_cast<ASR::StructInstanceMember_t>(expression);
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(member->m_m);
            if (!ASR::is_a<ASR::Variable_t>(*sym)) {
                return nullptr;
            }
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
            return ASRUtils::symbol_get_past_external(var->m_type_declaration);
        }
        case ASR::exprType::ArrayItem: {
            return get_cptr_type_declaration_from_expr(
                ASR::down_cast<ASR::ArrayItem_t>(expression)->m_v);
        }
        case ASR::exprType::ArraySection: {
            return get_cptr_type_declaration_from_expr(
                ASR::down_cast<ASR::ArraySection_t>(expression)->m_v);
        }
        case ASR::exprType::Cast: {
            ASR::Cast_t* cast = ASR::down_cast<ASR::Cast_t>(expression);
            return get_cptr_type_declaration_from_expr(cast->m_arg);
        }
        case ASR::exprType::ArrayPhysicalCast: {
            return get_cptr_type_declaration_from_expr(
                ASR::down_cast<ASR::ArrayPhysicalCast_t>(expression)->m_arg);
        }
        case ASR::exprType::BufferCast: {
            return get_cptr_type_declaration_from_expr(
                ASR::down_cast<ASR::BufferCast_t>(expression)->m_arg);
        }
        case ASR::exprType::FunctionCall: {
            ASR::FunctionCall_t* func_call =
                ASR::down_cast<ASR::FunctionCall_t>(expression);
            ASR::Function_t* func = get_function(func_call->m_name);
            return func != nullptr && func->m_return_var != nullptr
                ? get_cptr_type_declaration_from_expr(func->m_return_var)
                : nullptr;
        }
        default: {
            return nullptr;
        }
    }
}

ASR::symbol_t* get_union_sym_from_union_expr(ASR::expr_t* expression)
{
    switch (expression->type) {
        case ASR::exprType::Var: {
            // The symbol m_v has to be `Variable` or 'Function' for a Union expression.
            if (ASR::is_a<ASR::Variable_t>(*ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(expression)->m_v))) {
                ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(expression)->m_v));
                return var->m_type_declaration;
            } else if (ASR::is_a<ASR::Function_t>(*ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(expression)->m_v))) {
                ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(expression)->m_v));
                if (func->m_return_var != nullptr && ASRUtils::symbol_get_past_external(ASRUtils::get_union_sym_from_union_expr(func->m_return_var))) {
                   return ASRUtils::symbol_get_past_external(ASRUtils::get_union_sym_from_union_expr(func->m_return_var));
                } else {
                    for (size_t i = 0; i < func->n_args; i++) {
                        ASR::expr_t* arg = func->m_args[i];
                        if (arg != nullptr) {
                            ASR::symbol_t* union_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_union_sym_from_union_expr(arg));
                            if (union_sym != nullptr) {
                                return union_sym;
                            }
                        }
                    }
                    return nullptr;
                }
            } else if (ASR::is_a<ASR::Union_t>(*ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(expression)->m_v))) {
                // If the Var is a Union, we return the symbol of the Union.
                return ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(expression)->m_v);
            } else {
                throw LCompilersException("Expected Var to be either Variable or Function type, but found: " +
                                    std::to_string(ASR::down_cast<ASR::Var_t>(expression)->m_v->type));
            }
        }
        case ASR::exprType::UnionInstanceMember: {
            ASR::UnionInstanceMember_t* union_instance_member = ASR::down_cast<ASR::UnionInstanceMember_t>(expression);
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(ASRUtils::symbol_get_past_external(union_instance_member->m_m));
            return var->m_type_declaration;
        }
        case ASR::exprType::FunctionCall: {
            ASR::FunctionCall_t* func_call = ASR::down_cast<ASR::FunctionCall_t>(expression);
            // `func_call->m_dt` will be non-null for Union expressions
            if ( func_call->m_dt != nullptr ){
                // If `func_call->m_dt` is not null, it means that the function call
                // is returning a union type.
                return ASRUtils::symbol_get_past_external(ASRUtils::get_union_sym_from_union_expr(func_call->m_dt));
            } else {
                ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(ASRUtils::symbol_get_past_external(func_call->m_name));
                return ASRUtils::symbol_get_past_external(ASRUtils::get_union_sym_from_union_expr(func->m_return_var));
            }
        }
        case ASR::exprType::UnionConstructor: {
            ASR::UnionConstructor_t* union_constructor = ASR::down_cast<ASR::UnionConstructor_t>(expression);
            return union_constructor->m_dt_sym;
        }
        default: {
            throw LCompilersException("get_union_sym_from_union_expr() not implemented for "
                                + std::to_string(expression->type));
            return nullptr;
        }
    }
}


// Recursively fetch `ASR::Function_t` from an `ASR::expr_t` if it has `FunctionType`.
const ASR::Function_t* get_function_from_expr(ASR::expr_t* expr) {
    if (!expr) {
        throw LCompilersException("Passed `ASR::expr_t expr` is nullptr.");
    }
    if (!ASR::is_a<ASR::FunctionType_t>(*ASRUtils::extract_type(ASRUtils::expr_type(expr)))) {
        throw LCompilersException("`ttype_t` of passed `ASR::expr_t expr` is not `ASR::exprType::FunctionType`.");
    }

    switch (expr->type) {
        case ASR::exprType::Var: {
            ASR::Var_t* var = ASR::down_cast<ASR::Var_t>(expr);
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(var->m_v);
            if (ASR::is_a<ASR::Function_t>(*sym)) {
                return ASR::down_cast<ASR::Function_t>(sym);
            } else if ( ASR::is_a<ASR::Variable_t>(*sym) ) {
                // case: procedure variables
                ASR::Variable_t* var_sym = ASR::down_cast<ASR::Variable_t>(sym);
                ASR::symbol_t* type_decl = ASRUtils::symbol_get_past_external(var_sym->m_type_declaration);
                if (type_decl != nullptr && 
                    ASR::is_a<ASR::Function_t>(*type_decl)) {
                    return ASR::down_cast<ASR::Function_t>(type_decl);
                } else {
                    throw LCompilersException("`ASR::Var_t` symbol is a `ASR::Variable_t` without type declared");
                }
            } else {
                throw LCompilersException("`ASR::Var_t` symbol is not `ASR::Function_t`, rather: " + std::to_string(sym->type));
            }
        }
        case ASR::exprType::StructInstanceMember: {
            ASR::StructInstanceMember_t* sim = ASR::down_cast<ASR::StructInstanceMember_t>(expr);
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(sim->m_m);
            if (ASR::is_a<ASR::Function_t>(*sym)) {
                return ASR::down_cast<ASR::Function_t>(sym);
            } else if ( ASR::is_a<ASR::Variable_t>(*sym) ) {
                // case: procedure variables
                ASR::Variable_t* var_sym = ASR::down_cast<ASR::Variable_t>(sym);
                ASR::symbol_t* type_decl = ASRUtils::symbol_get_past_external(var_sym->m_type_declaration);
                if (type_decl != nullptr && 
                    ASR::is_a<ASR::Function_t>(*type_decl)) {
                    return ASR::down_cast<ASR::Function_t>(type_decl);
                } else {
                    throw LCompilersException("`ASR::Var_t` symbol is a `ASR::Variable_t` without type declared");
                }
            } else {
                throw LCompilersException("`ASR::Var_t` symbol is not `ASR::Function_t`, rather: " + std::to_string(sym->type));
            }
            return get_function_from_expr(sim->m_v);
        }
        case ASR::exprType::ArrayItem: {
            ASR::ArrayItem_t* ai = ASR::down_cast<ASR::ArrayItem_t>(expr);
            return get_function_from_expr(ai->m_v);
        }
        case ASR::exprType::ArraySection: {
            ASR::ArraySection_t* as = ASR::down_cast<ASR::ArraySection_t>(expr);
            return get_function_from_expr(as->m_v);
        }
        case ASR::exprType::FunctionCall: {
            ASR::FunctionCall_t* fc = ASR::down_cast<ASR::FunctionCall_t>(expr);
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(fc->m_name);
            if (ASR::is_a<ASR::Function_t>(*sym)) {
                ASR::Function_t* called_func = ASR::down_cast<ASR::Function_t>(sym);
                if (called_func->m_return_var != nullptr) {
                    ASR::ttype_t* ret_type = ASRUtils::extract_type(
                        ASRUtils::expr_type(called_func->m_return_var));
                    if (ASR::is_a<ASR::FunctionType_t>(*ret_type)
                            && ASR::is_a<ASR::Var_t>(*called_func->m_return_var)) {
                        // The call returns a procedure pointer. Resolve it
                        // directly (without recursing into get_function_from_expr)
                        // to avoid an infinite loop when the return variable's
                        // type_declaration points back at `called_func` itself.
                        ASR::Var_t* rv = ASR::down_cast<ASR::Var_t>(called_func->m_return_var);
                        ASR::symbol_t* rv_sym = ASRUtils::symbol_get_past_external(rv->m_v);
                        if (ASR::is_a<ASR::Variable_t>(*rv_sym)) {
                            ASR::Variable_t* rv_var = ASR::down_cast<ASR::Variable_t>(rv_sym);
                            ASR::symbol_t* td = rv_var->m_type_declaration;
                            if (td != nullptr) {
                                td = ASRUtils::symbol_get_past_external(td);
                                if (td != nullptr
                                        && ASR::is_a<ASR::Function_t>(*td)
                                        && td != (ASR::symbol_t*)called_func) {
                                    return ASR::down_cast<ASR::Function_t>(td);
                                }
                            }
                        }
                    }
                }
                return called_func;
            } else if (ASR::is_a<ASR::Variable_t>(*sym)) {
                ASR::Variable_t* var_sym = ASR::down_cast<ASR::Variable_t>(sym);
                ASR::symbol_t* type_decl = ASRUtils::symbol_get_past_external(var_sym->m_type_declaration);
                if (type_decl != nullptr &&
                    ASR::is_a<ASR::Function_t>(*type_decl)) {
                    return ASR::down_cast<ASR::Function_t>(type_decl);
                }
            }
            return nullptr;
        }
        case ASR::exprType::PointerNullConstant: {
            // PointerNullConstant is a special case where it does not have a function
            // associated with it, so we return nullptr.
            return nullptr;
        }
        case ASR::exprType::FunctionPointerCast: {
            // A cast without `to` targets the opaque procedure type, which
            // has no interface symbol.
            ASR::symbol_t* to = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::FunctionPointerCast_t>(expr)->m_to);
            if (to && ASR::is_a<ASR::Function_t>(*to)) {
                return ASR::down_cast<ASR::Function_t>(to);
            }
            return nullptr;
        }
        default:
            throw LCompilersException("get_function_from_expr() not implemented for "
                                + std::to_string(expr->type));
    }
}

std::vector<std::string> determine_variable_declaration_order(
         SymbolTable* symtab) {
    std::map<std::string, std::vector<std::string>> var_dep_graph;
    for( auto itr: symtab->get_scope() ) {
        if( ASR::is_a<ASR::Variable_t>(*itr.second) ) {
            std::vector<std::string> deps;
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(itr.second);
            for( size_t i = 0; i < var->n_dependencies; i++ ) {
                std::string dep = var->m_dependencies[i];
                // Check if the dependent variable is present in the symtab.
                // This will help us to include only local dependencies, and we
                // assume that dependencies in the parent symtab are already declared
                // earlier.
                if (symtab->get_symbol(dep) != nullptr)
                    deps.push_back(dep);
            }
            var_dep_graph[itr.first] = deps;
        }
    }
    return ASRUtils::order_deps(var_dep_graph);
}

void extract_module_python(const ASR::TranslationUnit_t &m,
                std::vector<std::pair<std::string, ASR::Module_t*>>& children_modules,
                std::string module_name) {
    bool module_found = false;
    for (auto &a : m.m_symtab->get_scope()) {
        if( ASR::is_a<ASR::Module_t>(*a.second) ) {
            if( a.first == "__main__" ) {
                module_found = true;
                children_modules.push_back(std::make_pair(module_name,
                    ASR::down_cast<ASR::Module_t>(a.second)));
            } else {
                children_modules.push_back(std::make_pair(a.first,
                    ASR::down_cast<ASR::Module_t>(a.second)));
            }
        }
    }
    if( !module_found ) {
        throw LCompilersException("ICE: Module not found");
    }
}

void update_call_args(Allocator &al, SymbolTable *current_scope, bool implicit_interface) {
    /*
        Iterate over body of program, check if there are any subroutine calls if yes, iterate over its args
        and update the args if they are equal to the old symbol
        For example:
            function func(f)
                double precision c
                call sub2(c)
                print *, c(d)
            end function
        This function updates `sub2` to use the new symbol `c` that is now a function, not a variable.
        Along with this, it also updates the args of `sub2` to use the new symbol `c` instead of the old one.
    */

    class ArgsReplacer : public ASR::BaseExprReplacer<ArgsReplacer> {
    public:
        Allocator &al;
        ASR::symbol_t* new_sym;

        ArgsReplacer(Allocator &al_) : al(al_) {}

        void replace_Var(ASR::Var_t* x) {
            *current_expr = ASRUtils::EXPR(ASR::make_Var_t(al, x->base.base.loc, new_sym));
        }
    };

    class ArgsVisitor : public ASR::CallReplacerOnExpressionsVisitor<ArgsVisitor>
    {
        public:
        Allocator &al;
        SymbolTable* scope = current_scope;
        ArgsReplacer replacer;
        ArgsVisitor(Allocator &al_) : al(al_), replacer(al_) {}

        void call_replacer_(ASR::symbol_t* new_sym) {
            replacer.current_expr = current_expr;
            replacer.new_sym = new_sym;
            replacer.replace_expr(*current_expr);
        }

        ASR::symbol_t* fetch_sym(ASR::symbol_t* arg_sym_underlying) {
            ASR::symbol_t* sym = nullptr;
            if (ASR::is_a<ASR::Variable_t>(*arg_sym_underlying)) {
                ASR::Variable_t* arg_variable = ASR::down_cast<ASR::Variable_t>(arg_sym_underlying);
                std::string arg_variable_name = std::string(arg_variable->m_name);
                sym = arg_variable->m_parent_symtab->get_symbol(arg_variable_name);
            } else if (ASR::is_a<ASR::Function_t>(*arg_sym_underlying)) {
                ASR::Function_t* arg_function = ASR::down_cast<ASR::Function_t>(arg_sym_underlying);
                std::string arg_function_name = std::string(arg_function->m_name);
                sym = arg_function->m_symtab->parent->get_symbol(arg_function_name);
            }
            return sym;
        }

        void handle_Var(ASR::expr_t* arg_expr, ASR::expr_t** expr_to_replace) {
            if (arg_expr && ASR::is_a<ASR::Var_t>(*arg_expr)) {
                ASR::Var_t* arg_var = ASR::down_cast<ASR::Var_t>(arg_expr);
                ASR::symbol_t* arg_sym = arg_var->m_v;
                ASR::symbol_t* arg_sym_underlying = ASRUtils::symbol_get_past_external(arg_sym);
                ASR::symbol_t* sym = fetch_sym(arg_sym_underlying);
                if (sym != arg_sym_underlying) {
                    ASR::expr_t** current_expr_copy = current_expr;
                    current_expr = const_cast<ASR::expr_t**>((expr_to_replace));
                    this->call_replacer_(sym);
                    current_expr = current_expr_copy;
                }
            }
        }


        void visit_SubroutineCall(const ASR::SubroutineCall_t& x) {
            ASR::SubroutineCall_t* subrout_call = (ASR::SubroutineCall_t*)(&x);
            for (size_t j = 0; j < subrout_call->n_args; j++) {
                ASR::call_arg_t arg = subrout_call->m_args[j];
                ASR::expr_t* arg_expr = arg.m_value;
                handle_Var(arg_expr, &(subrout_call->m_args[j].m_value));
            }
        }

        void visit_FunctionCall(const ASR::FunctionCall_t& x) {
            ASR::FunctionCall_t* func_call = (ASR::FunctionCall_t*)(&x);
            for (size_t j = 0; j < func_call->n_args; j++) {
                ASR::call_arg_t arg = func_call->m_args[j];
                ASR::expr_t* arg_expr = arg.m_value;
                handle_Var(arg_expr, &(func_call->m_args[j].m_value));
            }
        }

        void visit_Function(const ASR::Function_t& x) {
            ASR::Function_t* func = (ASR::Function_t*)(&x);
            scope = func->m_symtab;
            for (size_t i = 0; i < func->n_args; i++) {
                ASR::expr_t* arg_expr = func->m_args[i];
                if (ASR::is_a<ASR::Var_t>(*arg_expr)) {
                    ASR::Var_t* arg_var = ASR::down_cast<ASR::Var_t>(arg_expr);
                    ASR::symbol_t* arg_sym = arg_var->m_v;
                    ASR::symbol_t* arg_sym_underlying = ASRUtils::symbol_get_past_external(arg_sym);
                    ASR::symbol_t* sym = fetch_sym(arg_sym_underlying);
                    if (sym != arg_sym_underlying) {
                        ASR::expr_t** current_expr_copy = current_expr;
                        current_expr = const_cast<ASR::expr_t**>(&(func->m_args[i]));
                        this->call_replacer_(sym);
                        current_expr = current_expr_copy;
                    }
                }
            }
            scope = func->m_symtab;
            for (auto &it: scope->get_scope()) {
                visit_symbol(*it.second);
            }
            scope = func->m_symtab;
            for (size_t i = 0; i < func->n_body; i++) {
                visit_stmt(*func->m_body[i]);
            }
            scope = func->m_symtab;
        }
    };

    if (implicit_interface) {
        ArgsVisitor v(al);
        SymbolTable *tu_symtab = ASRUtils::get_tu_symtab(current_scope);
        ASR::asr_t* asr_ = tu_symtab->asr_owner;
        ASR::TranslationUnit_t* tu = ASR::down_cast2<ASR::TranslationUnit_t>(asr_);
        v.visit_TranslationUnit(*tu);
    }
}

ASR::Module_t* extract_module(const ASR::TranslationUnit_t &m) {
    LCOMPILERS_ASSERT(m.m_symtab->get_scope().size()== 1);
    for (auto &a : m.m_symtab->get_scope()) {
        LCOMPILERS_ASSERT(ASR::is_a<ASR::Module_t>(*a.second));
        return ASR::down_cast<ASR::Module_t>(a.second);
    }
    throw LCompilersException("ICE: Module not found");
}

void fix_translation_unit(Allocator &al, ASR::TranslationUnit_t *tu, SymbolTable *symtab, bool run_verify) {
    fix_external_symbols(*tu, *symtab);
    PassUtils::UpdateDependenciesVisitor v(al);
    v.visit_TranslationUnit(*tu);
    if (run_verify) {
#if defined(WITH_LFORTRAN_ASSERT)
        diag::Diagnostics diagnostics;
        if (!asr_verify(*tu, true, diagnostics)) {
            std::cerr << diagnostics.render2();
            throw LCompilersException("Verify failed");
        };
#endif
    }
}

ASR::Module_t* load_module(Allocator &al, SymbolTable *symtab,
                            const std::string &module_name,
                            const Location &loc, bool intrinsic,
                            std::set<std::string> &loaded_submodules,
                            LCompilers::PassOptions& pass_options,
                            bool run_verify,
                            const std::function<void (const std::string &, const Location &)> err,
                            LCompilers::LocationManager &lm,
                            bool generate_object_code,
                            bool load_submodules,
                            bool prefer_runtime_dir) {
    LCOMPILERS_ASSERT(symtab);
    // In interactive mode each cell is a TranslationUnit chained to the
    // previous one, so a module declared in an earlier cell lives in a parent
    // scope. Resolve through the chain: without this the module is not found
    // here and a modfile is looked for on disk, which there is none of.
    std::string alias_prefix(runtime_module_alias_prefix);
    bool is_aliased_runtime = startswith(module_name, alias_prefix);
    std::string unaliased_runtime_name = is_aliased_runtime
        ? module_name.substr(alias_prefix.size()) : module_name;
    bool is_unprefixed_runtime = is_aliased_runtime
        || ((intrinsic || prefer_runtime_dir) && module_name == "omp_lib");
    std::string target_name = module_name;
    if (ASR::symbol_t *m = symtab->resolve_symbol(module_name)) {
        bool is_matching_module = ASR::is_a<ASR::Module_t>(*m)
            && (!(intrinsic || prefer_runtime_dir || is_aliased_runtime)
                || ASR::down_cast<ASR::Module_t>(m)->m_intrinsic);
        if (is_matching_module) {
            return ASR::down_cast<ASR::Module_t>(m);
        }
        if (intrinsic || prefer_runtime_dir || is_aliased_runtime) {
            // A non-intrinsic user symbol already occupies `module_name`, but
            // the caller requested the compiler-provided runtime/intrinsic
            // module. Reuse or store the runtime module under a non-colliding
            // internal key so both can coexist in the same TU.
            target_name = (intrinsic && !is_unprefixed_runtime)
                ? (startswith(module_name, "lfortran_intrinsic_")
                    ? module_name
                    : "lfortran_intrinsic_" + module_name)
                : (alias_prefix + unaliased_runtime_name);
            if (ASR::symbol_t *rm = symtab->resolve_symbol(target_name)) {
                if (ASR::is_a<ASR::Module_t>(*rm)
                        && ASR::down_cast<ASR::Module_t>(rm)->m_intrinsic) {
                    return ASR::down_cast<ASR::Module_t>(rm);
                }
                target_name = symtab->get_unique_name(target_name, false);
            }
        } else {
            err("The symbol '" + module_name + "' is not a module", loc);
        }
    }
    LCOMPILERS_ASSERT(symtab->parent == nullptr ||
        ASRUtils::is_tu_scope(symtab->parent));
    ASR::TranslationUnit_t* mod1 = nullptr;
    std::string error_message = "Module '" + module_name + "' not declared in the current source and the modfile was not found";
    if (is_unprefixed_runtime) {
        Result<ASR::TranslationUnit_t*, ErrorMessage> res
            = find_and_load_module(al, unaliased_runtime_name, *symtab, false,
                pass_options, lm, true, intrinsic || is_aliased_runtime);
        if (res.ok) {
            mod1 = res.result;
        } else {
            error_message = res.error.message;
        }
    } else if (intrinsic) {
        std::string runtime_name = startswith(module_name, "lfortran_intrinsic_")
            ? module_name
            : "lfortran_intrinsic_" + module_name;
        Result<ASR::TranslationUnit_t*, ErrorMessage> res
            = find_and_load_module(al, runtime_name, *symtab, true, pass_options, lm, true);
        if (res.ok) {
            mod1 = res.result;
        } else {
            error_message = res.error.message;
        }
    } else {
        Result<ASR::TranslationUnit_t*, ErrorMessage> res
            = find_and_load_module(al, module_name, *symtab, false, pass_options, lm, prefer_runtime_dir);
        if (res.ok) {
            mod1 = res.result;
        } else {
            error_message = res.error.message;
        }
    }
    if (mod1 == nullptr) {
        err(error_message, loc);
        return nullptr;
    }
    std::unordered_set<ASR::symbol_t*> pre_existing;
    pre_existing.reserve(symtab->get_scope().size());
    for (const auto &kv : symtab->get_scope()) {
        pre_existing.insert(kv.second);
    }

    bool strip_bodies = !pass_options.gpu_offload_metal
        && !pass_options.gpu_offload_cuda
        && !pass_options.gpu_offload_hip;
    ASR::Module_t *mod2 = extract_module(*mod1);
    if (target_name != module_name
            || (is_unprefixed_runtime && target_name != std::string(mod2->m_name))) {
        std::string orig_mod_name = mod2->m_name;
        char *new_mod_name = s2c(al, target_name);
        mod2->m_name = new_mod_name;
        for (size_t i = 0; i < mod2->n_dependencies; i++) {
            if (std::string(mod2->m_dependencies[i]) == orig_mod_name) {
                mod2->m_dependencies[i] = new_mod_name;
            }
        }
    }
    symtab->add_symbol(target_name, (ASR::symbol_t*)mod2);
    mod2->m_symtab->parent = symtab;
    mod2->m_loaded_from_mod = true;
    if ( is_module_defined_separately(*mod2, generate_object_code)
            && !is_header_only_runtime_module(*mod2) ) {
        mod2->m_symtab->mark_all_variables_external(al, strip_bodies);
    }
    LCOMPILERS_ASSERT(symtab->resolve_symbol(target_name));

    // Save and restore symtab->asr_owner around loading dependent modules
    ASR::asr_t *orig_asr_owner = symtab->asr_owner;

    // Load any dependent modules recursively via BFS over newly loaded modules
    std::vector<ASR::Module_t*> worklist = {mod2};
    for (size_t idx = 0; idx < worklist.size(); idx++) {
        ASR::Module_t *cur = worklist[idx];
        for (size_t i = 0; i < cur->n_dependencies; i++) {
            std::string item = cur->m_dependencies[i];
            if (item == std::string(cur->m_name)) {
                continue;
            }
            ASR::symbol_t *existing_dep = symtab->get_symbol(item);
            bool need_load = (existing_dep == nullptr);
            if (!need_load && cur->m_intrinsic
                    && ASR::is_a<ASR::Module_t>(*existing_dep)
                    && !ASR::down_cast<ASR::Module_t>(existing_dep)->m_intrinsic) {
                std::string pref = startswith(item, "lfortran_intrinsic_")
                    ? item : "lfortran_intrinsic_" + item;
                if (symtab->get_symbol(pref) == nullptr) {
                    item = pref;
                    need_load = true;
                }
            }
            if (need_load) {
                // A module that was loaded requires to load another
                // module

                // This is not very robust, we should store that information
                // in the ASR itself, or encode in the name in a robust way,
                // such as using `module_name@intrinsic`:
                bool is_aliased_dep = startswith(item, alias_prefix);
                std::string dep_load_name = is_aliased_dep
                    ? item.substr(alias_prefix.size()) : item;
                bool is_intrinsic = !is_aliased_dep && startswith(item, "lfortran_intrinsic");
                ASR::TranslationUnit_t *dep_mod1 = nullptr;
                Result<ASR::TranslationUnit_t*, ErrorMessage> res
                    = find_and_load_module(al, dep_load_name, *symtab, is_intrinsic,
                        pass_options, lm, is_aliased_dep, is_aliased_dep);
                std::string error_message = "Module '" + item + "' modfile was not found";
                if (res.ok) {
                    dep_mod1 = res.result;
                } else {
                    error_message =  res.error.message;
                    if (!is_intrinsic && !is_aliased_dep) {
                        // Module not found as a regular module. Try intrinsic module
                        if (item == "iso_c_binding"
                            ||item == "iso_fortran_env") {
                            Result<ASR::TranslationUnit_t*, ErrorMessage> res
                                = find_and_load_module(al, "lfortran_intrinsic_" + item,
                                *symtab, true, pass_options, lm);
                            if (res.ok) {
                                dep_mod1 = res.result;
                            } else {
                                error_message =  res.error.message;
                            }
                        }
                    }
                }

                if (dep_mod1 == nullptr) {
                    err(error_message, loc);
                    continue;
                }
                ASR::Module_t *dep_mod2 = extract_module(*dep_mod1);
                if (is_aliased_dep && item != std::string(dep_mod2->m_name)) {
                    std::string orig_mod_name = dep_mod2->m_name;
                    char *new_mod_name = s2c(al, item);
                    dep_mod2->m_name = new_mod_name;
                    for (size_t j = 0; j < dep_mod2->n_dependencies; j++) {
                        if (std::string(dep_mod2->m_dependencies[j]) == orig_mod_name) {
                            dep_mod2->m_dependencies[j] = new_mod_name;
                        }
                    }
                }
                symtab->add_symbol(item, (ASR::symbol_t*)dep_mod2);
                dep_mod2->m_symtab->parent = symtab;
                dep_mod2->m_loaded_from_mod = true;
                if ( is_module_defined_separately(*dep_mod2, generate_object_code)
                        && !is_header_only_runtime_module(*dep_mod2) ) {
                    dep_mod2->m_symtab->mark_all_variables_external(al, strip_bodies);
                }
                worklist.push_back(dep_mod2);
            }
        }
    }

    if (load_submodules && !mod2->m_host_only_object) {
        load_dependent_submodules(al, symtab, mod2, loc,
                                  loaded_submodules, pass_options,
                                  run_verify, err, lm);
    }

    // Collect every module added during this load_module call (including submodules)
    std::vector<ASR::Module_t*> newly_loaded;
    for (const auto &kv : symtab->get_scope()) {
        if (pre_existing.find(kv.second) == pre_existing.end()
                && ASR::is_a<ASR::Module_t>(*kv.second)) {
            newly_loaded.push_back(ASR::down_cast<ASR::Module_t>(kv.second));
        }
    }

    // Fix external symbols and update dependencies only for newly loaded modules.
    // Note: we do not run full-TU asr_verify here because `symtab` may contain
    // partially-constructed symbols from the current translation unit (before
    // BodyVisitor runs); each modfile was verified during deserialization and
    // ast_to_asr verifies the complete translation unit once built.
    (void)run_verify;
    fix_external_symbols(newly_loaded, *symtab);
    {
        PassUtils::UpdateDependenciesVisitor v(al);
        for (ASR::Module_t *m : newly_loaded) {
            v.visit_Module(*m);
        }
    }
    symtab->asr_owner = orig_asr_owner;

    return mod2;
}

void load_dependent_submodules(Allocator &al, SymbolTable *symtab,
                               ASR::Module_t* mod, const Location &loc,
                               std::set<std::string> &loaded_submodules,
                               LCompilers::PassOptions& pass_options,
                               bool run_verify,
                               const std::function<void (const std::string &, const Location &)> err,
                               LCompilers::LocationManager &lm) {
    if (startswith(std::string(mod->m_name), "lfortran_intrinsic")) {
        return ;
    }

    if (loaded_submodules.count(std::string(mod->m_name))) {
        return ;
    }
    loaded_submodules.insert(std::string(mod->m_name));

    for (size_t i=0;i<mod->n_dependencies;i++) {
        std::string dep_name = std::string(mod->m_dependencies[i]);
        ASR::symbol_t *dep_sym = symtab->get_symbol(dep_name);
        if (dep_sym == nullptr) {
            bool is_intrinsic = startswith(dep_name, "lfortran_intrinsic");
            load_module(al, symtab, dep_name, loc, is_intrinsic, loaded_submodules,
                        pass_options, run_verify, err, lm, false, true);
            dep_sym = symtab->get_symbol(dep_name);
        }
        if (dep_sym == nullptr) {
            continue;
        }
        if (!ASR::is_a<ASR::Module_t>(*dep_sym)) {
            err("The symbol '" + dep_name + "' must be a module", loc);
            continue;
        }
        ASR::Module_t* dep_mod = ASR::down_cast<ASR::Module_t>(dep_sym);
        load_dependent_submodules(al, symtab, dep_mod, loc,
                                  loaded_submodules, pass_options,
                                  run_verify, err, lm);
    }

    if (mod->m_has_submodules) {
        std::vector<ASR::TranslationUnit_t*> submods;
        Result<std::vector<ASR::TranslationUnit_t*>, ErrorMessage> res
            = ASRUtils::find_and_load_submodules(al, std::string(mod->m_name), *symtab, pass_options, lm);
        if (res.ok) {
            submods = res.result;
        } else {
            std::string error_message = res.error.message;
            err(error_message, loc);
        }
        for (size_t i=0;i<submods.size();i++) {
            ASR::Module_t *submod = ASRUtils::extract_module(*submods[i]);
            if (symtab->get_symbol(std::string(submod->m_name)) == nullptr) {
                symtab->add_symbol(std::string(submod->m_name), (ASR::symbol_t*)submod);
                submod->m_symtab->parent = symtab;
                submod->m_loaded_from_mod = true;
            }
        }
    }

    // Create a temporary TranslationUnit just for fixing the symbols
    ASR::asr_t *orig_asr_owner = symtab->asr_owner;
    ASR::TranslationUnit_t *tu
        = ASR::down_cast2<ASR::TranslationUnit_t>(ASR::make_TranslationUnit_t(al, loc,
            symtab, nullptr, 0, nullptr));

    // Keeps track of loaded dependent modules whose submodules are not yet loaded
    std::vector<ASR::Module_t*> dependent_modules_with_not_yet_loaded_submodules;

    // Load any dependent modules recursively
    bool rerun = true;
    while (rerun) {
        rerun = false;
        std::vector<std::string> modules_list
            = determine_module_dependencies(*tu);
        for (auto &item : modules_list) {
            // In interactive mode a module a dependency names may have been
            // declared by an earlier cell, so it lives in a parent scope.
            // Resolve through the chain, or a modfile is looked for on disk,
            // of which a notebook has none.
            if (symtab->resolve_symbol(item)
                    == nullptr) {
                std::string alias_prefix(runtime_module_alias_prefix);
                bool is_aliased_dep = startswith(item, alias_prefix);
                std::string dep_load_name = is_aliased_dep
                    ? item.substr(alias_prefix.size()) : item;
                bool is_intrinsic = !is_aliased_dep && startswith(item, "lfortran_intrinsic");
                ASR::TranslationUnit_t *mod1 = nullptr;
                Result<ASR::TranslationUnit_t*, ErrorMessage> res
                    = find_and_load_module(al, dep_load_name, *symtab, is_intrinsic,
                        pass_options, lm, is_aliased_dep, is_aliased_dep);
                std::string error_message = "Module '" + item + "' modfile was not found";
                if (res.ok) {
                    mod1 = res.result;
                } else {
                    error_message =  res.error.message;
                    if (!is_intrinsic && !is_aliased_dep) {
                        // Module not found as a regular module. Try intrinsic module
                        if (item == "iso_c_binding"
                            ||item == "iso_fortran_env") {
                            Result<ASR::TranslationUnit_t*, ErrorMessage> res
                                = find_and_load_module(al, "lfortran_intrinsic_" + item,
                                *symtab, true, pass_options, lm);
                            if (res.ok) {
                                mod1 = res.result;
                            } else {
                                error_message =  res.error.message;
                            }
                        }
                    }
                }

                if (mod1 == nullptr) {
                    err(error_message, loc);
                }
                ASR::Module_t *mod2 = extract_module(*mod1);
                if (is_aliased_dep && item != std::string(mod2->m_name)) {
                    std::string orig_mod_name = mod2->m_name;
                    char *new_mod_name = s2c(al, item);
                    mod2->m_name = new_mod_name;
                    for (size_t j = 0; j < mod2->n_dependencies; j++) {
                        if (std::string(mod2->m_dependencies[j]) == orig_mod_name) {
                            mod2->m_dependencies[j] = new_mod_name;
                        }
                    }
                }
                symtab->add_symbol(item, (ASR::symbol_t*)mod2);
                mod2->m_symtab->parent = symtab;
                mod2->m_loaded_from_mod = true;
                dependent_modules_with_not_yet_loaded_submodules.push_back(mod2);
                rerun = true;
            }
        }
    }

    // Load all the submodules of dependent modules recursively
    for (size_t i=0;i<dependent_modules_with_not_yet_loaded_submodules.size();i++) {
        load_dependent_submodules(al, symtab, dependent_modules_with_not_yet_loaded_submodules[i],
                                  loc, loaded_submodules, pass_options, run_verify, err, lm);
    }

    symtab->asr_owner = orig_asr_owner;
}

ASR::asr_t* make_Assignment_t_util(Allocator &al, const Location &a_loc,
    ASR::expr_t* a_target, ASR::expr_t* a_value,
    ASR::stmt_t* a_overloaded, bool a_realloc_lhs, bool a_move,
    bool a_new_target, bool a_new_allocation) {
    bool is_allocatable = ASRUtils::is_allocatable(a_target);
    if ( !is_allocatable && ASR::is_a<ASR::ArrayPhysicalCast_t>(*a_target) ) {
        is_allocatable = ASRUtils::is_allocatable(
            ASRUtils::get_past_array_physical_cast(a_target));
    }
    if ( ASR::is_a<ASR::StructInstanceMember_t>(*a_target) ) {
        ASR::StructInstanceMember_t* a_target_struct = ASR::down_cast<ASR::StructInstanceMember_t>(a_target);
        is_allocatable |= ASRUtils::is_allocatable(a_target_struct->m_v);
    }
    a_realloc_lhs = a_realloc_lhs && is_allocatable;
    return ASR::make_Assignment_t(al, a_loc, a_target, a_value,
        a_overloaded, a_realloc_lhs, a_move, a_new_target, a_new_allocation);
}

static ASR::ttype_t* do_loop_control_type(ASR::expr_t* e) {
    return ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(e));
}

static bool same_do_loop_control_type(ASR::ttype_t* a, ASR::ttype_t* b) {
    return a->type == b->type
        && ASRUtils::extract_kind_from_ttype_t(a)
            == ASRUtils::extract_kind_from_ttype_t(b);
}

ASR::do_loop_head_t normalize_do_loop_head(Allocator &al,
        const Location &loc, const ASR::do_loop_head_t &head) {
    ASR::do_loop_head_t result = head;
    if (!result.m_v) {
        LCOMPILERS_ASSERT(!result.m_start && !result.m_end
            && !result.m_increment);
        return result;
    }
    ASR::ttype_t* v_type = do_loop_control_type(result.m_v);
    for (ASR::expr_t** e : {&result.m_start, &result.m_end,
            &result.m_increment}) {
        if (*e && !same_do_loop_control_type(do_loop_control_type(*e),
                v_type)) {
            *e = CastingUtil::perform_casting(*e, v_type, al, (*e)->base.loc);
        }
    }
    if (!result.m_increment) {
        if (ASRUtils::is_integer(*v_type)) {
            result.m_increment = ASRUtils::make_IntegerConstant_util(
                al, loc, 1, v_type);
        } else if (ASRUtils::is_unsigned_integer(*v_type)) {
            result.m_increment = ASRUtils::EXPR(
                ASR::make_UnsignedIntegerConstant_t(al, loc, 1, v_type));
        } else if (ASRUtils::is_real(*v_type)) {
            result.m_increment = ASRUtils::EXPR(ASR::make_RealConstant_t(
                al, loc, 1.0, v_type));
        }
    }
    return result;
}

bool is_normalized_do_loop_head(const ASR::do_loop_head_t &head,
        std::string &reason) {
    if (!head.m_v) {
        if (head.m_start || head.m_end || head.m_increment) {
            reason = "a counted DO loop head must have a DO variable";
            return false;
        }
        return true;
    }
    ASR::ttype_t* v_type = do_loop_control_type(head.m_v);
    if (ASRUtils::is_array(v_type)) {
        reason = "the DO variable must be a scalar";
        return false;
    }
    std::pair<ASR::expr_t*, const char*> controls[] = {
        {head.m_start, "start"}, {head.m_end, "end"},
        {head.m_increment, "increment"}};
    for (auto &control : controls) {
        if (!control.first) {
            reason = std::string("the ") + control.second
                + " expression of a counted DO loop head is missing";
            return false;
        }
        ASR::ttype_t* type = do_loop_control_type(control.first);
        if (ASRUtils::is_array(type)
                || !same_do_loop_control_type(type, v_type)) {
            reason = std::string("the ") + control.second
                + " expression of a DO loop head must have the type of the"
                " DO variable (" + ASRUtils::type_to_str_with_kind(v_type, head.m_v)
                + "), not " + ASRUtils::type_to_str_with_kind(type, control.first);
            return false;
        }
    }
    return true;
}

ASR::asr_t* make_DoLoop_t_util(Allocator &al, const Location &a_loc,
        char* a_name, const ASR::do_loop_head_t &a_head,
        ASR::stmt_t** a_body, size_t n_body,
        ASR::stmt_t** a_orelse, size_t n_orelse) {
    return ASR::make_DoLoop_t(al, a_loc, a_name,
        normalize_do_loop_head(al, a_loc, a_head), a_body, n_body, a_orelse, n_orelse);
}

ASR::asr_t* make_DoConcurrentLoop_t_util(Allocator &al, const Location &a_loc,
        ASR::do_loop_head_t* a_head, size_t n_head,
        ASR::expr_t** a_shared, size_t n_shared,
        ASR::expr_t** a_local, size_t n_local,
        ASR::reduction_expr_t* a_reduction, size_t n_reduction,
        ASR::stmt_t** a_body, size_t n_body) {
    for (size_t i = 0; i < n_head; i++) {
        a_head[i] = normalize_do_loop_head(al, a_loc, a_head[i]);
    }
    return ASR::make_DoConcurrentLoop_t(al, a_loc, a_head, n_head,
        a_shared, n_shared, a_local, n_local, a_reduction, n_reduction,
        a_body, n_body);
}

ASR::asr_t* make_ForAllSingle_t_util(Allocator &al, const Location &a_loc,
        const ASR::do_loop_head_t &a_head, ASR::stmt_t* a_assign_stmt) {
    return ASR::make_ForAllSingle_t(al, a_loc,
        normalize_do_loop_head(al, a_loc, a_head), a_assign_stmt);
}

void set_intrinsic(ASR::symbol_t* sym) {
    switch( sym->type ) {
        case ASR::symbolType::Module: {
            ASR::Module_t* module_sym = ASR::down_cast<ASR::Module_t>(sym);
            module_sym->m_intrinsic = true;
            for( auto& itr: module_sym->m_symtab->get_scope() ) {
                set_intrinsic(itr.second);
            }
            break;
        }
        case ASR::symbolType::Function: {
            ASR::Function_t* function_sym = ASR::down_cast<ASR::Function_t>(sym);
            ASR::FunctionType_t* func_sym_type = ASR::down_cast<ASR::FunctionType_t>(function_sym->m_function_signature);
            func_sym_type->m_abi = ASR::abiType::Intrinsic;
            break;
        }
        case ASR::symbolType::Struct: {
            ASR::Struct_t* derived_type_sym = ASR::down_cast<ASR::Struct_t>(sym);
            derived_type_sym->m_abi = ASR::abiType::Intrinsic;
            break;
        }
        case ASR::symbolType::Variable: {
            ASR::Variable_t* derived_type_sym = ASR::down_cast<ASR::Variable_t>(sym);
            derived_type_sym->m_abi = ASR::abiType::Intrinsic;
            break;
        }
        default: {
            break;
        }
    }
}

void set_intrinsic(ASR::TranslationUnit_t* trans_unit) {
    for( auto& itr: trans_unit->m_symtab->get_scope() ) {
        set_intrinsic(itr.second);
    }
}

ASR::Variable_t* get_storage_designator_offset(ASR::expr_t *designator,
        int64_t &element_index, int64_t &character_index) {
    auto constant = [](ASR::expr_t *e, int64_t &n) {
        ASR::expr_t *value = e ? ASRUtils::expr_value(e) : nullptr;
        return value != nullptr && ASRUtils::extract_value(value, n);
    };
    element_index = 0;
    character_index = 0;
    // A substring is given by its first character, the start, which defaults
    // to 1. Its end, which defaults to the length, and its stride, which is
    // 1, only have to describe a substring that is not empty.
    ASR::expr_t *substring = designator;
    if (ASR::is_a<ASR::StringSection_t>(*designator)) {
        designator = ASR::down_cast<ASR::StringSection_t>(designator)->m_arg;
    } else if (ASR::is_a<ASR::StringItem_t>(*designator)) {
        designator = ASR::down_cast<ASR::StringItem_t>(designator)->m_arg;
    } else {
        substring = nullptr;
    }
    ASR::ArrayItem_t *element = nullptr;
    if (ASR::is_a<ASR::ArrayItem_t>(*designator)) {
        element = ASR::down_cast<ASR::ArrayItem_t>(designator);
        designator = element->m_v;
    }
    if (!ASR::is_a<ASR::Var_t>(*designator)) return nullptr;
    ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(designator)->m_v;
    if (!ASR::is_a<ASR::Variable_t>(*sym)) return nullptr;
    ASR::Variable_t *base = ASR::down_cast<ASR::Variable_t>(sym);
    ASR::ttype_t *type = base->m_type;
    if (ASRUtils::is_pointer(type) || ASRUtils::is_allocatable(type)) {
        return nullptr;
    }
    ASR::dimension_t *dims = nullptr;
    size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, dims);
    if (element != nullptr) {
        if (element->n_args != n_dims || n_dims == 0) return nullptr;
        // The arithmetic is done on offsets already known to lie within the
        // array, so that no bound, however large, can overflow.
        int64_t stride = 1;
        for (size_t i = 0; i < n_dims; i++) {
            const ASR::array_index_t &index = element->m_args[i];
            int64_t subscript, lower = 1, extent;
            if (index.m_left != nullptr || index.m_step != nullptr
                    || !constant(index.m_right, subscript)
                    || (dims[i].m_start != nullptr
                        && !constant(dims[i].m_start, lower))
                    || !constant(dims[i].m_length, extent)
                    || extent <= 0 || subscript < lower) {
                return nullptr;
            }
            uint64_t offset = static_cast<uint64_t>(subscript)
                - static_cast<uint64_t>(lower);
            if (offset >= static_cast<uint64_t>(extent)
                    || offset > static_cast<uint64_t>(
                        (std::numeric_limits<int64_t>::max() - element_index)
                        / stride)) {
                return nullptr;
            }
            element_index += static_cast<int64_t>(offset) * stride;
            if (i + 1 < n_dims) {
                if (extent > std::numeric_limits<int64_t>::max() / stride) {
                    return nullptr;
                }
                stride *= extent;
            }
        }
    }
    if (substring != nullptr) {
        int64_t length;
        if (!ASRUtils::is_character(*type)
                || !constant(ASRUtils::get_string_type(type)->m_len, length)) {
            return nullptr;
        }
        int64_t first = 1, last = length, step = 1;
        if (ASR::is_a<ASR::StringItem_t>(*substring)) {
            if (!constant(ASR::down_cast<ASR::StringItem_t>(substring)->m_idx,
                    first)) {
                return nullptr;
            }
            last = first;
        } else {
            ASR::StringSection_t *s = ASR::down_cast<ASR::StringSection_t>(substring);
            if ((s->m_start != nullptr && !constant(s->m_start, first))
                    || (s->m_end != nullptr && !constant(s->m_end, last))
                    || (s->m_step != nullptr && !constant(s->m_step, step))) {
                return nullptr;
            }
        }
        if (step != 1 || first < 1 || last < first || last > length) {
            return nullptr;
        }
        character_index = first - 1;
    }
    return base;
}

// The kinds of C `long double` and of its complex counterpart, and of the
// pointer-sized integers, depend on the target, so the intrinsic iso_c_binding
// module gets them when it is loaded instead of keeping the values its modfile
// was compiled with
static void set_iso_c_binding_target_kinds(Allocator &al,
        ASR::TranslationUnit_t &tu, int c_long_double_kind, int c_pointer_kind)
{
    // Supported complex kinds are 4, 8, 10 and 16; the standard gives an
    // unsupported kind as a negative value
    int complex_kind = (c_long_double_kind == 4 || c_long_double_kind == 8
        || c_long_double_kind == 10 || c_long_double_kind == 16)
        ? c_long_double_kind : -1;
    // `long` is as wide as a pointer on the targets with 32-bit pointers
    // (ILP32); the 64-bit ones keep the modfile's 8
    std::vector<std::pair<std::string, int>> kinds = {
        {"c_long_double", c_long_double_kind},
        {"c_long_double_complex", complex_kind},
        {"c_size_t", c_pointer_kind},
        {"c_intptr_t", c_pointer_kind},
        {"c_ptrdiff_t", c_pointer_kind}};
    if (c_pointer_kind == 4) kinds.push_back({"c_long", 4});
    ASR::Module_t *m = extract_module(tu);
    for (const auto &[name, kind] : kinds) {
        ASR::symbol_t *sym = m->m_symtab->get_symbol(name);
        if (sym == nullptr || !ASR::is_a<ASR::Variable_t>(*sym)) {
            continue;
        }
        ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
        ASR::expr_t *value = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al,
            v->base.base.loc, kind, v->m_type));
        v->m_symbolic_value = value;
        v->m_value = value;
    }
}

// The real kinds depend on the target as well (kind 10 exists only where C
// `long double` is x87 extended precision), so the intrinsic iso_fortran_env
// module gets its `real_kinds` array, with the matching size, when it is
// loaded
static void set_iso_fortran_env_target_kinds(Allocator &al,
        ASR::TranslationUnit_t &tu, int c_long_double_kind)
{
    ASR::Module_t *m = extract_module(tu);
    ASR::symbol_t *sym = m->m_symtab->get_symbol("real_kinds");
    if (sym == nullptr || !ASR::is_a<ASR::Variable_t>(*sym)) {
        return;
    }
    ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
    if (!ASR::is_a<ASR::Array_t>(*v->m_type)) {
        return;
    }
    ASR::Array_t *old_type = ASR::down_cast<ASR::Array_t>(v->m_type);
    if (old_type->n_dims != 1 || old_type->m_dims[0].m_length == nullptr) {
        return;
    }
    const Location &loc = v->base.base.loc;
    std::vector<RealKindSpec> kinds = get_supported_real_kinds(
        c_long_double_kind);
    Vec<ASR::expr_t*> elements;
    elements.reserve(al, kinds.size());
    for (const RealKindSpec &k : kinds) {
        elements.push_back(al, EXPR(ASR::make_IntegerConstant_t(al, loc,
            k.kind, old_type->m_type)));
    }
    Vec<ASR::dimension_t> dims;
    dims.reserve(al, 1);
    ASR::dimension_t dim = old_type->m_dims[0];
    dim.m_length = EXPR(ASR::make_IntegerConstant_t(al, loc, kinds.size(),
        expr_type(dim.m_length)));
    dims.push_back(al, dim);
    ASR::ttype_t *type = TYPE(ASR::make_Array_t(al, loc, old_type->m_type,
        dims.p, dims.size(), old_type->m_physical_type,
        old_type->m_memory_space));
    ASR::expr_t *value = EXPR(make_ArrayConstant_t_util(al, loc,
        set_ArrayConstant_data(elements.p, elements.size(), old_type->m_type),
        type, ASR::arraystorageType::ColMajor));
    v->m_type = type;
    v->m_symbolic_value = value;
    v->m_value = value;
}

static std::vector<std::pair<std::filesystem::path, bool>> get_mod_files_dirs_with_provenance(
        const LCompilers::PassOptions &pass_options,
        bool prefer_runtime_dir) {
    std::vector<std::pair<std::filesystem::path, bool>> mod_files_dirs;
    auto push_unique = [&](const std::filesystem::path &dir, bool from_runtime_dir) {
        std::filesystem::path norm = dir.empty() ? std::filesystem::path(".") : dir;
        for (const auto &[existing, _] : mod_files_dirs) {
            if (existing == norm) {
                return;
            }
            std::error_code ec;
            if (std::filesystem::equivalent(existing, norm, ec) && !ec) {
                return;
            }
        }
        mod_files_dirs.push_back({norm, from_runtime_dir});
    };

    if (prefer_runtime_dir && !pass_options.runtime_library_dir.empty()) {
        push_unique(pass_options.runtime_library_dir, true);
    }
    if (pass_options.mod_files_dir.empty()) {
        push_unique(std::filesystem::path("."), false);
        for (const auto &inc : pass_options.include_dirs) {
            push_unique(inc, false);
        }
    } else {
        push_unique(pass_options.mod_files_dir, false);
        for (const auto &inc : pass_options.include_dirs) {
            push_unique(inc, false);
        }
        push_unique(std::filesystem::path("."), false);
    }
    if (!prefer_runtime_dir && !pass_options.runtime_library_dir.empty()) {
        push_unique(pass_options.runtime_library_dir, true);
    }
    return mod_files_dirs;
}

std::vector<std::filesystem::path> get_mod_files_dirs(
        const LCompilers::PassOptions &pass_options) {
    std::vector<std::filesystem::path> dirs;
    for (auto &[path, _] : get_mod_files_dirs_with_provenance(pass_options, true)) {
        dirs.push_back(std::move(path));
    }
    return dirs;
}

static bool modfile_exists_in_dirs(const std::string &msym,
        const std::vector<std::pair<std::filesystem::path, bool>> &dirs,
        bool include_non_runtime, bool include_runtime) {
    bool is_submodule = msym.find('@') != std::string::npos;
    std::filesystem::path filename {msym + (is_submodule ? ".smod" : ".mod")};
    for (const auto &[path, from_runtime_dir] : dirs) {
        if (from_runtime_dir ? !include_runtime : !include_non_runtime) {
            continue;
        }
        std::filesystem::path full_path = path / filename;
        std::error_code ec;
        if (std::filesystem::is_regular_file(full_path, ec) && !ec) {
            auto sz = std::filesystem::file_size(full_path, ec);
            if (!ec && sz > 0) {
                return true;
            }
        }
    }
    return false;
}

bool modfile_exists(const std::string &msym, const LCompilers::PassOptions &pass_options,
                    bool include_runtime_dir) {
    return modfile_exists_in_dirs(msym,
        get_mod_files_dirs_with_provenance(pass_options, true),
        true, include_runtime_dir);
}

bool runtime_modfile_exists(const std::string &msym, const LCompilers::PassOptions &pass_options) {
    return modfile_exists_in_dirs(msym,
        get_mod_files_dirs_with_provenance(pass_options, true),
        false, true);
}

Result<ASR::TranslationUnit_t*, ErrorMessage> find_and_load_module(Allocator &al, const std::string &msym,
                                                SymbolTable &symtab, bool intrinsic,
                                                LCompilers::PassOptions& pass_options,
                                                LCompilers::LocationManager &lm,
                                                bool prefer_runtime_dir,
                                                bool runtime_dir_only) {
    bool is_submodule = msym.find('@') != std::string::npos;
    std::filesystem::path filename {msym + (is_submodule ? ".smod" : ".mod")};
    auto mod_files_dirs = get_mod_files_dirs_with_provenance(
        pass_options, intrinsic || prefer_runtime_dir || runtime_dir_only);

    for (const auto &[path, from_runtime_dir] : mod_files_dirs) {
        if (runtime_dir_only && !from_runtime_dir) {
            continue;
        }
        std::string modfile;
        std::filesystem::path full_path = path / filename;
        if (read_file(full_path.string(), modfile)) {
            if (modfile.empty()) {
                continue;
            }
            Result<ASR::TranslationUnit_t*, ErrorMessage> res = load_modfile(al, modfile, false, symtab, lm);
            if (res.ok) {
                ASR::TranslationUnit_t* asr = res.result;
                if (intrinsic) {
                    set_intrinsic(asr);
                    if (msym == "lfortran_intrinsic_iso_c_binding") {
                        set_iso_c_binding_target_kinds(al, *asr,
                            pass_options.c_long_double_kind,
                            pass_options.c_pointer_kind);
                    } else if (msym == "lfortran_intrinsic_iso_fortran_env") {
                        set_iso_fortran_env_target_kinds(al, *asr,
                            pass_options.c_long_double_kind);
                    }
                } else if (from_runtime_dir) {
                    // Compiler-provided runtime module (e.g. omp_lib) loaded
                    // from the runtime library directory without a separate
                    // object file. Record provenance on the Module node without
                    // altering its procedures' ABIs (which may be BindC).
                    extract_module(*asr)->m_intrinsic = true;
                }
                return asr;
            } else {
                return res.error;
            }
        }
    }

    return ErrorMessage("Module '" + msym + "' modfile was not found");
}

Result<std::vector<ASR::TranslationUnit_t*>, ErrorMessage> find_and_load_submodules(Allocator &al, const std::string &parent_module_name,
                                                            SymbolTable &symtab,
                                                            LCompilers::PassOptions &pass_options,
                                                            LCompilers::LocationManager &lm) {
    std::vector<ASR::TranslationUnit_t*> submodules_collector;
    std::vector<std::filesystem::path> mod_files_dirs = get_mod_files_dirs(pass_options);

    std::string smod_prefix = parent_module_name + "@";
    for (auto &path : mod_files_dirs) {
        if (path.empty()) path = ".";
        if (!std::filesystem::is_directory(path)) continue;
        for (auto &file : std::filesystem::directory_iterator(path)) {
            std::string submod_filename = file.path().filename().string();
            if (startswith(submod_filename, smod_prefix) && endswith(submod_filename, ".smod")) {
                std::string submod_name = submod_filename.substr(
                    0, submod_filename.size() - 5);
                if (symtab.get_symbol(submod_name) != nullptr) {
                    continue;
                }
                std::string submodfile;
                if (read_file(file.path().string(), submodfile) && !submodfile.empty()) {
                    Result<ASR::TranslationUnit_t*, ErrorMessage> sub_res = load_modfile(al, submodfile, false, symtab, lm);
                    if (sub_res.ok) {
                        ASR::TranslationUnit_t* asr = sub_res.result;
                        submodules_collector.push_back(asr);
                    } else {
                        return sub_res.error;
                    }
                }
            }
        }
    }

    return submodules_collector;
}

bool struct_constant_names_procedure(ASR::expr_t* value) {
    if (value == nullptr || !ASR::is_a<ASR::StructConstant_t>(*value)) {
        return false;
    }
    ASR::StructConstant_t* sc = ASR::down_cast<ASR::StructConstant_t>(value);
    for (size_t i = 0; i < sc->n_args; i++) {
        ASR::expr_t* arg = sc->m_args[i].m_value;
        if (arg == nullptr) {
            continue;
        }
        if (ASR::is_a<ASR::Var_t>(*arg) && ASR::is_a<ASR::Function_t>(
                *ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(arg)->m_v))) {
            return true;
        }
        if (struct_constant_names_procedure(arg)) {
            return true;
        }
    }
    return false;
}

bool constant_names_procedure_outside(ASR::expr_t* value,
        SymbolTable* scope) {
    if (value == nullptr) {
        return false;
    }
    switch (value->type) {
        case ASR::exprType::Var: {
            ASR::symbol_t* v = ASR::down_cast<ASR::Var_t>(value)->m_v;
            return ASR::is_a<ASR::Function_t>(*ASRUtils::symbol_get_past_external(v))
                && !ASRUtils::is_visible_from(v, scope);
        }
        case ASR::exprType::StructConstant: {
            ASR::StructConstant_t* sc = ASR::down_cast<ASR::StructConstant_t>(value);
            for (size_t i = 0; i < sc->n_args; i++) {
                if (constant_names_procedure_outside(sc->m_args[i].m_value, scope)) {
                    return true;
                }
            }
            return false;
        }
        case ASR::exprType::ArrayConstructor: {
            ASR::ArrayConstructor_t* ac = ASR::down_cast<ASR::ArrayConstructor_t>(value);
            for (size_t i = 0; i < ac->n_args; i++) {
                if (constant_names_procedure_outside(ac->m_args[i], scope)) {
                    return true;
                }
            }
            return false;
        }
        case ASR::exprType::ArrayConstant: {
            ASR::ArrayConstant_t* ac = ASR::down_cast<ASR::ArrayConstant_t>(value);
            if (!ASR::is_a<ASR::StructType_t>(*ASRUtils::type_get_past_array(ac->m_type))) {
                return false;
            }
            ASR::expr_t** elements = static_cast<ASR::expr_t**>(ac->m_data);
            int64_t n = ASRUtils::get_fixed_size_of_array(ac->m_type);
            for (int64_t i = 0; i < n; i++) {
                if (constant_names_procedure_outside(elements[i], scope)) {
                    return true;
                }
            }
            return false;
        }
        case ASR::exprType::ArrayBroadcast:
            return constant_names_procedure_outside(
                ASR::down_cast<ASR::ArrayBroadcast_t>(value)->m_array, scope);
        default:
            return false;
    }
}

ASR::expr_t* import_folded_constant_value(Allocator& al,
        ASR::expr_t* value, SymbolTable* scope) {
    if (constant_names_procedure_outside(value, scope)) {
        return nullptr;
    }
    return externalize_struct_refs_in_init(al, value, scope);
}

ASR::expr_t* get_struct_member_value_from_constant(ASR::expr_t* value,
                            ASR::symbol_t* member) {
    if (value == nullptr) {
        return nullptr;
    }
    member = ASRUtils::symbol_get_past_external(member);
    if (ASR::is_a<ASR::ArrayBroadcast_t>(*value)) {
        ASR::ArrayBroadcast_t *array_broadcast = ASR::down_cast<ASR::ArrayBroadcast_t>(value);
        ASR::expr_t* scalar_value = ASRUtils::expr_value(array_broadcast->m_array);
        if (scalar_value == nullptr) {
            scalar_value = array_broadcast->m_array;
        }
        return get_struct_member_value_from_constant(scalar_value, member);
    }
    ASR::expr_t* expr_value = ASRUtils::expr_value(value);
    if (expr_value != nullptr && expr_value != value) {
        value = expr_value;
    }
    if (!ASR::is_a<ASR::StructConstant_t>(*value)) {
        return nullptr;
    }

    ASR::StructConstant_t *stc = ASR::down_cast<ASR::StructConstant_t>(value);
    ASR::Struct_t *struct_s = ASR::down_cast<ASR::Struct_t>(
        ASRUtils::symbol_get_past_external(stc->m_dt_sym));
    std::string mem_name = ASRUtils::symbol_name(member);
    // The arguments of a StructConstant hold the members of the parent types
    // first, so find the index i of the member in that order.
    std::vector<ASR::Struct_t*> struct_chain;
    for (ASR::Struct_t* s = struct_s; s != nullptr;
            s = s->m_parent ? ASR::down_cast<ASR::Struct_t>(
                ASRUtils::symbol_get_past_external(s->m_parent)) : nullptr) {
        struct_chain.push_back(s);
    }
    size_t i = 0;
    bool found = false;
    for (auto it = struct_chain.rbegin(); it != struct_chain.rend() && !found; ++it) {
        for (size_t j = 0; j < (*it)->n_members; j++, i++) {
            if ((*it)->m_members[j] == mem_name) {
                found = true;
                break;
            }
        }
    }

    LCOMPILERS_ASSERT(found && i < stc->n_args);
    return stc->m_args[i].m_value;
}

ASR::expr_t* get_struct_member_value_from_constant_array(Allocator &al,
        const Location& loc, ASR::expr_t* value, ASR::symbol_t* member,
        ASR::ttype_t* result_type) {
    if (value == nullptr) {
        return nullptr;
    }
    ASR::expr_t* scalar_value = get_struct_member_value_from_constant(value, member);
    if (scalar_value) {
        if (ASRUtils::is_array(result_type)
                && !ASRUtils::is_array(ASRUtils::expr_type(scalar_value))) {
            ASR::expr_t* broadcast = ASRUtils::broadcast_scalar_constant_to_array(
                al, scalar_value->base.loc, scalar_value, result_type);
            if (broadcast) {
                return broadcast;
            }
        }
        return scalar_value;
    }

    ASR::expr_t* expr_value = ASRUtils::expr_value(value);
    if (expr_value && expr_value != value) {
        value = expr_value;
    }

    Vec<ASR::expr_t*> elements;
    if (ASR::is_a<ASR::ArrayConstant_t>(*value)) {
        ASR::ArrayConstant_t* array_constant =
            ASR::down_cast<ASR::ArrayConstant_t>(value);
        if (!ASR::is_a<ASR::StructType_t>(
                *ASRUtils::type_get_past_array(array_constant->m_type))) {
            return nullptr;
        }
        int64_t size = ASRUtils::get_fixed_size_of_array(array_constant->m_type);
        if (size < 0) {
            return nullptr;
        }
        elements.reserve(al, size);
        for (int64_t i = 0; i < size; i++) {
            ASR::expr_t* element =
                ASRUtils::fetch_ArrayConstant_value(al, array_constant, i);
            ASR::expr_t* member_value =
                get_struct_member_value_from_constant(element, member);
            if (member_value == nullptr) {
                return nullptr;
            }
            elements.push_back(al, member_value);
        }
    } else if (ASR::is_a<ASR::ArrayConstructor_t>(*value)) {
        ASR::ArrayConstructor_t* array_constructor =
            ASR::down_cast<ASR::ArrayConstructor_t>(value);
        elements.reserve(al, array_constructor->n_args);
        for (size_t i = 0; i < array_constructor->n_args; i++) {
            ASR::expr_t* element =
                ASRUtils::expr_value(array_constructor->m_args[i]);
            if (element == nullptr) {
                element = array_constructor->m_args[i];
            }
            ASR::expr_t* member_value =
                get_struct_member_value_from_constant(element, member);
            if (member_value == nullptr) {
                return nullptr;
            }
            elements.push_back(al, member_value);
        }
    } else {
        return nullptr;
    }

    if (!ASRUtils::is_array(result_type)) {
        return nullptr;
    }
    return ASRUtils::EXPR(ASRUtils::make_ArrayConstructor_t_util(al, loc,
        elements.p, elements.size(), result_type,
        ASR::arraystorageType::ColMajor));
}

ASR::expr_t* designator_constant_value(Allocator& al, ASR::expr_t* expr) {
    ASR::expr_t* value = ASRUtils::expr_value(expr);
    if (value != nullptr) {
        return value;
    }
    if (ASR::is_a<ASR::ArrayItem_t>(*expr)) {
        ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(expr);
        return fold_ArrayItem_value(al, item->m_v, item->m_args, item->n_args);
    }
    if (ASR::is_a<ASR::StructInstanceMember_t>(*expr)) {
        ASR::StructInstanceMember_t* member =
            ASR::down_cast<ASR::StructInstanceMember_t>(expr);
        if (!ASR::is_a<ASR::Variable_t>(
                *ASRUtils::symbol_get_past_external(member->m_m))) {
            return nullptr;
        }
        return get_struct_member_value_from_constant_array(al, expr->base.loc,
            designator_constant_value(al, member->m_v), member->m_m,
            member->m_type);
    }
    return nullptr;
}

static ASR::symbol_t* find_or_name_external_symbol(
        SymbolTable* scope, ASR::symbol_t* target,
        const std::string& preferred_name, bool resolve_parents,
        std::string& unique_name) {
    auto lookup = [&](const std::string& name) -> ASR::symbol_t* {
        return resolve_parents ? scope->resolve_symbol(name)
                               : scope->get_symbol(name);
    };
    ASR::symbol_t* existing = lookup(preferred_name);
    if (existing != nullptr &&
            ASRUtils::symbol_get_past_external(existing) == target) {
        unique_name = preferred_name;
        return existing;
    }
    if (existing != nullptr) {
        for (auto& item : scope->get_scope()) {
            if (ASR::is_a<ASR::ExternalSymbol_t>(*item.second) &&
                    ASRUtils::symbol_get_past_external(item.second) == target) {
                unique_name = item.first;
                return item.second;
            }
        }
    }
    unique_name = preferred_name;
    for (int i = 1; lookup(unique_name) != nullptr; i++) {
        unique_name = preferred_name + std::to_string(i);
    }
    return nullptr;
}

ASR::asr_t* getStructInstanceMember_t(Allocator& al, const Location& loc,
                            ASR::asr_t* v_var, ASR::symbol_t *v,
                            ASR::symbol_t* member, SymbolTable* current_scope) {
    member = ASRUtils::symbol_get_past_external(member);
    if (ASR::is_a<ASR::Struct_t>(*member)) {
        ASR::Struct_t* member_variable = ASR::down_cast<ASR::Struct_t>(member);
        ASR::symbol_t *mem_es = nullptr;
        std::string mem_name = "1_" + std::string(member_variable->m_name) +
            "_" + std::string(ASRUtils::symbol_name(member));
        // The parent component of an extended type is the parent type
        // itself. A type declared in a program, a block or the global scope
        // (as in interactive mode) cannot be imported from, but it is
        // visible through host association wherever an object of an
        // extension of it is, so it is referenced directly.
        ASR::symbol_t* member_owner = ASRUtils::get_asr_owner(member);
        if (member_owner == nullptr ||
                ASR::is_a<ASR::Program_t>(*member_owner) ||
                ASR::is_a<ASR::Block_t>(*member_owner)) {
            mem_es = member;
        } else {
            std::string unique_mem_name;
            mem_es = find_or_name_external_symbol(
                current_scope, member, mem_name, true, unique_mem_name);
            if (mem_es == nullptr) {
                mem_es = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al,
                    member->base.loc, current_scope, s2c(al, unique_mem_name), member,
                    ASRUtils::symbol_name(ASRUtils::get_asr_owner(member)),
                    nullptr, 0, member_variable->m_name, ASR::accessType::Public));
                current_scope->add_symbol(unique_mem_name, mem_es);
            }
        }
        ASR::ttype_t* member_type = ASRUtils::make_StructType_t_util(al,
            member_variable->base.base.loc, mem_es, true);
        return ASR::make_StructInstanceMember_t(al, loc, ASRUtils::EXPR(v_var),
            mem_es, member_type, nullptr);
    } else {
        LCOMPILERS_ASSERT(ASR::is_a<ASR::Variable_t>(*member));
        ASR::Variable_t* member_variable = ASR::down_cast<ASR::Variable_t>(member);
        ASR::ttype_t* member_type = ASRUtils::type_get_past_pointer(
            ASRUtils::type_get_past_allocatable(member_variable->m_type));
        ASR::ttype_t* member_type_ = ASRUtils::type_get_past_array(member_type);
        ASR::dimension_t* m_dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(member_type, m_dims);

        if( ASR::is_a<ASR::Allocatable_t>(*member_variable->m_type) ) {
            member_type = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(al,
            member_variable->base.base.loc, member_type));
        } else if( ASR::is_a<ASR::Pointer_t>(*member_variable->m_type) ) {
            member_type = ASRUtils::TYPE(ASR::make_Pointer_t(al,
            member_variable->base.base.loc, member_type));
        }
        member_type = ASRUtils::import_procedure_type(al, member_type, current_scope);

        if (ASR::is_a<ASR::ArrayItem_t>(*ASRUtils::EXPR(v_var))) {
            ASR::ArrayItem_t *t = ASR::down_cast<ASR::ArrayItem_t>(ASRUtils::EXPR(v_var));
            if (ASRUtils::is_array_indexed_with_array_indices(t->m_args, t->n_args)) {
                n_dims = ASRUtils::extract_dimensions_from_ttype(
                    ASRUtils::type_get_past_allocatable_pointer(
                        ASRUtils::expr_type(ASRUtils::EXPR(v_var))), m_dims);
                member_type = ASRUtils::make_Array_t_util(al, loc, member_type_, m_dims, n_dims);
            }
        }
        ASR::symbol_t* base_symbol = v ? ASRUtils::symbol_get_past_external(v) : nullptr;
        bool base_is_parameter = base_symbol != nullptr &&
            ASR::is_a<ASR::Variable_t>(*base_symbol) &&
            ASR::down_cast<ASR::Variable_t>(base_symbol)->m_storage ==
                ASR::storage_typeType::Parameter;
        ASR::ttype_t* base_expr_type = ASRUtils::expr_type(ASRUtils::EXPR(v_var));
        if (base_is_parameter && ASRUtils::is_array(base_expr_type) &&
                !ASRUtils::is_array(member_type)) {
            n_dims = ASRUtils::extract_dimensions_from_ttype(base_expr_type, m_dims);
            // A component of an array is not a whole array, so its lower bounds are 1.
            Vec<ASR::dimension_t> m_dims_vec = make_dimensions_with_lower_bounds_one(
                al, loc, m_dims, n_dims);
            member_type = ASRUtils::duplicate_type(al, member_type, &m_dims_vec);
        }

        ASR::symbol_t* member_ext = ASRUtils::import_struct_instance_member(al, member, current_scope);
        ASR::expr_t* value = nullptr;
        ASR::expr_t* base_value = base_is_parameter ?
            designator_constant_value(al, ASRUtils::EXPR(v_var)) : nullptr;
        if (base_is_parameter && base_value != nullptr) {
            value = get_struct_member_value_from_constant_array(
                al, loc, base_value, member, member_type);
        }
        v = base_symbol;
        if (base_is_parameter) {
            ASR::Variable_t *v_variable_s = ASR::down_cast<ASR::Variable_t>(v);
            ASR::expr_t* parameter_value = v_variable_s->m_value ?
                v_variable_s->m_value : v_variable_s->m_symbolic_value;
            // The component of the named constant's initializer is the value
            // of the component of the whole constant, and of any element or
            // section of it of known size if the initializer broadcasts one
            // value to every element. Otherwise an element or section selected
            // by a variable subscript is not a constant: its component must be
            // read from the selected element(s), not taken from the whole
            // constant.
            bool value_is_initializer_component = ASR::is_a<ASR::Var_t>(*ASRUtils::EXPR(v_var))
                || (parameter_value != nullptr
                    && ASR::is_a<ASR::ArrayBroadcast_t>(*parameter_value)
                    && (!ASRUtils::is_array(member_type)
                        || ASRUtils::is_fixed_size_array(member_type)));
            if (value == nullptr && value_is_initializer_component) {
                ASR::expr_t* init_value = get_struct_member_value_from_constant_array(
                    al, loc, parameter_value, member, member_type);
                if (init_value != nullptr) {
                    value = init_value;
                }
            }
            if (value != nullptr && ASRUtils::is_array(ASRUtils::expr_type(value))
                    && ASRUtils::is_character(*ASRUtils::expr_type(value))) {
                value = nullptr;
            }
        }
        value = import_folded_constant_value(al, value, current_scope);
        return ASR::make_StructInstanceMember_t(al, loc, ASRUtils::EXPR(v_var),
            member_ext, member_type, value);
    }
}

ASR::symbol_t* type_bound_generic(ASR::expr_t* operand, const std::string &name) {
    if (!ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(
            ASRUtils::expr_type(operand)))) {
        return nullptr;
    }
    ASR::symbol_t* struct_sym = ASRUtils::symbol_get_past_external(
        ASRUtils::get_struct_sym_from_struct_expr(operand));
    while (struct_sym != nullptr && ASR::is_a<ASR::Struct_t>(*struct_sym)) {
        ASR::Struct_t* struct_t = ASR::down_cast<ASR::Struct_t>(struct_sym);
        ASR::symbol_t* generic = struct_t->m_symtab->get_symbol(name);
        if (generic != nullptr) {
            return generic;
        }
        struct_sym = ASRUtils::symbol_get_past_external(struct_t->m_parent);
    }
    return nullptr;
}

ASR::symbol_t* host_generic(ASR::symbol_t* generic, const std::string &name,
        bool is_function) {
    SymbolTable* scope = ASRUtils::symbol_parent_symtab(generic);
    if (scope->get_symbol(name) != generic) {
        return nullptr;
    }
    if (scope->asr_owner && ASR::is_a<ASR::symbol_t>(*scope->asr_owner)
            && ASR::is_a<ASR::Struct_t>(
                *ASR::down_cast<ASR::symbol_t>(scope->asr_owner))) {
        return nullptr;
    }
    SymbolTable* host = scope->parent;
    if (!host) {
        return nullptr;
    }
    ASR::symbol_t* host_sym = host->resolve_symbol(name);
    if (!host_sym) {
        return nullptr;
    }
    ASR::symbol_t* host_orig = ASRUtils::symbol_get_past_external(host_sym);
    if (host_orig->type != ASRUtils::symbol_get_past_external(generic)->type) {
        return nullptr;
    }
    ASR::symbol_t** procs = nullptr;
    size_t n_procs = 0;
    if (ASR::is_a<ASR::GenericProcedure_t>(*host_orig)) {
        ASR::GenericProcedure_t* gp = ASR::down_cast<ASR::GenericProcedure_t>(host_orig);
        procs = gp->m_procs;
        n_procs = gp->n_procs;
    } else if (ASR::is_a<ASR::CustomOperator_t>(*host_orig)) {
        ASR::CustomOperator_t* op = ASR::down_cast<ASR::CustomOperator_t>(host_orig);
        procs = op->m_procs;
        n_procs = op->n_procs;
    }
    if (n_procs == 0) {
        return nullptr;
    }
    for (size_t i = 0; i < n_procs; i++) {
        ASR::Function_t* specific = ASRUtils::get_function(procs[i]);
        if (specific == nullptr ||
                (specific->m_return_var != nullptr) != is_function) {
            return nullptr;
        }
    }
    return host_sym;
}

bool operand_rank_matches_dummy(ASR::ttype_t* operand_type,
        ASR::ttype_t* dummy_type, bool is_elemental) {
    return is_elemental || ASRUtils::is_assumed_rank_array(dummy_type) ||
        (!ASRUtils::is_assumed_rank_array(operand_type) &&
         ASRUtils::extract_n_dims_from_ttype(operand_type) ==
            ASRUtils::extract_n_dims_from_ttype(dummy_type));
}

// Whether an operand of a defined binary operator can be passed to the
// matching dummy argument of one specific function of that operator.
static bool operand_matches_dummy(ASR::expr_t* operand, ASR::expr_t* dummy,
        bool is_elemental) {
    ASR::ttype_t* operand_type = ASRUtils::expr_type(operand);
    ASR::ttype_t* dummy_type = ASRUtils::expr_type(dummy);
    // A class(*) dummy takes an operand of any type.
    bool any_type = ASRUtils::is_unlimited_polymorphic_type(dummy_type);

    // An allocatable or pointer dummy needs the same attribute on the operand.
    if ((ASRUtils::is_allocatable(dummy_type) && !ASRUtils::is_allocatable(operand_type)) ||
        (ASRUtils::is_pointer(dummy_type) && !ASRUtils::is_pointer(operand_type))) {
        return false;
    }
    operand_type = ASRUtils::type_get_past_allocatable_pointer(operand_type);
    dummy_type = ASRUtils::type_get_past_allocatable_pointer(dummy_type);

    if (!operand_rank_matches_dummy(operand_type, dummy_type, is_elemental)) {
        return false;
    }
    operand_type = ASRUtils::type_get_past_array(operand_type);
    dummy_type = ASRUtils::type_get_past_array(dummy_type);

    // The element types are of the same category (integer, real, ...).
    if (!any_type && operand_type->type != dummy_type->type) {
        return false;
    }

    // A derived type matches a dummy of the same type or of a type it extends.
    if (ASR::is_a<ASR::StructType_t>(*operand_type) &&
        ASR::is_a<ASR::StructType_t>(*dummy_type)) {
        ASR::Struct_t* operand_struct = ASR::down_cast<ASR::Struct_t>(
            ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(operand)));
        ASR::Struct_t* dummy_struct = ASR::down_cast<ASR::Struct_t>(
            ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(dummy)));
        return can_pass_derviedtype_arg_to_parameter(operand_struct, dummy_struct);
    }

    // Any other type is equal, including the kind and the deferred type of a template.
    return check_equal_type(operand_type, dummy_type, operand, dummy);
}

bool use_overloaded(ASR::expr_t* left, ASR::expr_t* right,
    ASR::binopType op, std::string& intrinsic_op_name,
    SymbolTable* curr_scope, ASR::asr_t*& asr,
    Allocator &al, const Location& loc,
    SetChar& current_function_dependencies,
    SetChar& current_module_dependencies,
    const std::function<void (const std::string &, const Location &)> err,
    ASR::symbol_t* generic) {
    ASR::ttype_t *left_type = ASRUtils::expr_type(left);
    ASR::ttype_t *right_type = ASRUtils::expr_type(right);
    ASR::Struct_t *left_struct = nullptr, *right_struct = nullptr;

    if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(left_type))) {
        left_struct = ASR::down_cast<ASR::Struct_t>(ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(left)));
    }
    if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(right_type))) {
        right_struct = ASR::down_cast<ASR::Struct_t>(ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(right)));
    }
    bool found = false;
    bool found_on_right = false;
    bool left_has_op = is_op_overloaded(op, intrinsic_op_name, curr_scope, left_struct);
    bool right_has_op = right_struct != nullptr &&
                        is_op_overloaded(op, intrinsic_op_name, curr_scope, right_struct);
    if (!left_has_op && right_has_op) {
        found_on_right = true;
    }
    ASR::Struct_t* op_struct = found_on_right ? right_struct : left_struct;
    (void)op_struct;
    if (left_has_op || right_has_op) {
        ASR::symbol_t* sym = generic != nullptr ? generic
            : curr_scope->resolve_symbol(intrinsic_op_name);
        ASR::symbol_t* orig_sym = ASRUtils::symbol_get_past_external(sym);
        auto find_struct_op_sym = [&](ASR::Struct_t* s) -> ASR::symbol_t* {
            ASR::symbol_t* result = nullptr;
            ASR::Struct_t* temp_struct = s;
            while (temp_struct) {
                if (temp_struct->m_symtab->get_symbol(intrinsic_op_name) != nullptr) {
                    result = temp_struct->m_symtab->get_symbol(intrinsic_op_name);
                    break;
                } else if (temp_struct->m_parent) {
                    temp_struct = ASR::down_cast<ASR::Struct_t>(ASRUtils::symbol_get_past_external(temp_struct->m_parent));
                } else {
                    temp_struct = nullptr;
                }
            }
            return result;
        };
        ASR::symbol_t* orig_sym2 = nullptr;
        ASR::symbol_t* orig_sym2_right = nullptr;
        if (left_has_op && left_struct != nullptr) {
            orig_sym2 = find_struct_op_sym(left_struct);
        }
        if (right_has_op && right_struct != nullptr) {
            orig_sym2_right = find_struct_op_sym(right_struct);
        }
        Vec<ASR::symbol_t*> op_overloading_procs; op_overloading_procs.reserve(al, 1);
        size_t n_interface_proc = 0;
        size_t n_left_struct_end = 0;
        // functions that are declared by interface operator(+)
        if (orig_sym) {
            ASR::CustomOperator_t* gen_proc = ASR::down_cast<ASR::CustomOperator_t>(orig_sym);
            for( size_t i = 0; i < gen_proc->n_procs; i++ ) {
                op_overloading_procs.push_back(al, gen_proc->m_procs[i]);
            }
            n_interface_proc = gen_proc->n_procs;
        }
        // functions that are type-bound on the left operand's type
        if (orig_sym2) {
            ASR::CustomOperator_t* gen_proc = ASR::down_cast<ASR::CustomOperator_t>(orig_sym2);
            for( size_t i = 0; i < gen_proc->n_procs; i++ ) {
                op_overloading_procs.push_back(al, gen_proc->m_procs[i]);
            }
        }
        n_left_struct_end = op_overloading_procs.size();
        // functions that are type-bound on the right operand's type
        if (orig_sym2_right) {
            ASR::CustomOperator_t* gen_proc = ASR::down_cast<ASR::CustomOperator_t>(orig_sym2_right);
            for( size_t i = 0; i < gen_proc->n_procs; i++ ) {
                op_overloading_procs.push_back(al, gen_proc->m_procs[i]);
            }
        }
        for( size_t i = 0; i < op_overloading_procs.size() && !found; i++ ) {
            bool proc_from_right_struct = (i >= n_left_struct_end);
            ASR::Struct_t* proc_op_struct = proc_from_right_struct ? right_struct : left_struct;
            // For the call-site bookkeeping below, treat as found_on_right
            // when the procedure is type-bound on the right operand or when
            // there is no left-side operator at all.
            bool iter_found_on_right = proc_from_right_struct || found_on_right;
            ASR::symbol_t* proc;
            ASR::symbol_t* orig_proc = ASRUtils::symbol_get_past_external(op_overloading_procs[i]);
            // It may be overridden in the operand's type
            ASR::StructMethodDeclaration_t* cp = type_bound_specific_binding(
                op_overloading_procs[i], proc_op_struct);
            if (cp != nullptr) {
                orig_proc = &cp->base;
                proc =  ASRUtils::symbol_get_past_external(cp->m_proc);
            } else {
                proc = ASRUtils::symbol_get_past_external(op_overloading_procs[i]);
            }
            if( (void*) proc == (void*) curr_scope->asr_owner ) {
                continue ;
            }
            switch(proc->type) {
                case ASR::symbolType::Function: {
                    ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(proc);
                    bool is_elemental = ASRUtils::is_elemental(proc);
                    std::string matched_func_name = "";
                    if( func->n_args == 2 ) {
                        if (operand_matches_dummy(left, func->m_args[0], is_elemental) &&
                            operand_matches_dummy(right, func->m_args[1], is_elemental)) {
                            found = true;
                            Vec<ASR::call_arg_t> a_args;
                            a_args.reserve(al, 1);
                            ASR::call_arg_t left_call_arg, right_call_arg;
                            ASR::expr_t* self_arg = nullptr;
                            if (i < n_interface_proc) {
                                left_call_arg.loc = left->base.loc, left_call_arg.m_value = left;
                                a_args.push_back(al, left_call_arg);
                                right_call_arg.loc = right->base.loc, right_call_arg.m_value = right;
                                a_args.push_back(al, right_call_arg);
                            } else if (iter_found_on_right) {
                                // Operator is a type-bound procedure on the right
                                // operand's type. Include both operands as regular
                                // call arguments (not as self_arg) so that argument
                                // order matches the function's formal parameters.
                                left_call_arg.loc = left->base.loc, left_call_arg.m_value = left;
                                a_args.push_back(al, left_call_arg);
                                right_call_arg.loc = right->base.loc, right_call_arg.m_value = right;
                                a_args.push_back(al, right_call_arg);
                            } else {
                                right_call_arg.loc = right->base.loc, right_call_arg.m_value = right;
                                a_args.push_back(al, right_call_arg);
                            }
                            ASR::symbol_t* a_name = nullptr;
                            if (i < n_interface_proc && !is_type_bound_generic(sym)) {
                                a_name = op_overloading_procs[i];
                            } else if (i >= n_interface_proc && !iter_found_on_right) {
                                a_name = import_class_procedure(al, loc, orig_proc, curr_scope);
                                self_arg = left;
                            } else {
                                a_name = import_type_bound_specific(al, curr_scope, proc,
                                    intrinsic_op_name);
                            }
                            matched_func_name = ASRUtils::symbol_name(a_name);
                            ASR::ttype_t *return_type =
                                ASRUtils::elemental_operation_type(al, func,
                                    ASRUtils::get_FunctionType(func)->m_return_var_type,
                                    left, right);
                            bool is_elemental_array = return_type != nullptr;
                            if( !is_elemental_array ) {
                                return_type = ASRUtils::expr_type(func->m_return_var);
                            }
                            if (ASRUtils::symbol_parent_symtab(a_name)->get_counter() != curr_scope->get_counter()) {
                                ADD_ASR_DEPENDENCIES_WITH_NAME(curr_scope, a_name, current_function_dependencies, s2c(al, matched_func_name));
                            }
                            ASRUtils::insert_module_dependency(a_name, al, current_module_dependencies);
                            ASRUtils::set_absent_optional_arguments_to_null(a_args, func, al, self_arg);
                            ASR::call_arg_t* call_args1 = a_args.p;
                            size_t n_call_args1 = a_args.n;
                            ASRUtils::insert_self_arg(al, a_name, call_args1, n_call_args1, self_arg);
                            {
                                ASR::FunctionType_t* ftype = ASRUtils::get_FunctionType(func);
                                // An elemental reference with an array argument
                                // has the shape of the argument, set above.
                                if (ftype->m_return_var_type && !is_elemental_array) {
                                    // The bounds of the copy are set below.
                                    return_type = ASRUtils::duplicate_type_mutable(al, ftype->m_return_var_type);
                                    ASR::dimension_t* ret_dims = nullptr;
                                    size_t n_ret_dims = ASRUtils::extract_dimensions_from_ttype(return_type, ret_dims);
                                    if (n_ret_dims > 0) {
                                       // Keep whichever 'r' initialization is currently there, for example:
                                       ReplaceFunctionParamWithArg r(al, a_args.p, a_args.n); // OR call_args1, n_call_args1

                                       // 1. Initialize the caller's duplicator OUTSIDE the loop
                                       ASRUtils::ExprStmtDuplicator caller_dup(al);
                                       caller_dup.allow_procedure_calls = true;
                                       caller_dup.success = true;

                                       for (size_t di = 0; di < n_ret_dims; di++) {
                                          if (ret_dims[di].m_length) {
                                          // 2. Extract and safely duplicate m_length
                                          ASR::expr_t* replaced_length = r.replace_FunctionParam_with_arg(ret_dims[di].m_length);
                                          ret_dims[di].m_length = (replaced_length == ret_dims[di].m_length) ? caller_dup.duplicate_expr(replaced_length) : replaced_length;
                                           }
        
                                          if (ret_dims[di].m_start) {
                                          // 3. Extract and safely duplicate m_start
                                          ASR::expr_t* replaced_start = r.replace_FunctionParam_with_arg(ret_dims[di].m_start);
                                          ret_dims[di].m_start = (replaced_start == ret_dims[di].m_start) ? caller_dup.duplicate_expr(replaced_start) : replaced_start;
                                           }
                                        }
                                       ASRUtils::set_function_result_lbounds_to_one(al, ret_dims, n_ret_dims);
                                    }
                                    return_type = ASR::intern_ttype_tree(al, return_type);
                                }
                            }
                            asr = ASRUtils::make_FunctionCall_t_util(al, loc, a_name, sym,
                                                            call_args1, n_call_args1,
                                                            return_type,
                                                            nullptr, self_arg
                                                            );
                        }
                    }
                    break;
                }
                default: {
                    err("While overloading binary operators only functions can be used",
                                        proc->base.loc);
                }
            }
        }
        // F2023 15.5.5.2p4: an operation that matches no specific of the
        // operator is resolved with the host's operator of the same name.
        ASR::symbol_t* host_sym = (!found && sym != nullptr)
            ? host_generic(sym, intrinsic_op_name, true) : nullptr;
        if (host_sym != nullptr) {
            return use_overloaded(left, right, op, intrinsic_op_name, curr_scope,
                asr, al, loc, current_function_dependencies,
                current_module_dependencies, err, host_sym);
        }
    }
    return found;
}

void process_overloaded_unary_function(ASR::symbol_t* proc, ASR::expr_t* operand,
    ASR::ttype_t* operand_type, const std::string& op_name, bool& found, Allocator& al, SymbolTable* curr_scope,
    const Location& loc, SetChar& current_function_dependencies,
    SetChar& current_module_dependencies, ASR::asr_t*& asr,
    bool elemental_pass,
    const std::function<void (const std::string &, const Location &)> /*err*/,
    ASR::symbol_t* specific=nullptr) {
    ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(proc);
    std::string matched_func_name = "";
    if( func->n_args == 1 ) {
        ASR::ttype_t* operand_arg_type = ASRUtils::expr_type(func->m_args[0]);
        // An elemental specific applies to each element of an array operand;
        // any other specific needs a dummy of the operand's rank.
        bool is_elemental_call = ASRUtils::get_FunctionType(func)->m_elemental &&
            ASRUtils::is_array(operand_type);
        if (is_elemental_call != elemental_pass) {
            return;
        }
        bool rank_matches = is_elemental_call ||
            ASRUtils::is_assumed_rank_array(operand_arg_type) ||
            ASRUtils::extract_n_dims_from_ttype(operand_arg_type) ==
                ASRUtils::extract_n_dims_from_ttype(operand_type);
        if (rank_matches && ASRUtils::check_equal_type(operand_arg_type,
                operand_type, func->m_args[0], operand)) {
            found = true;
            Vec<ASR::call_arg_t> a_args;
            a_args.reserve(al, 1);
            ASR::call_arg_t operand_call_arg;
            operand_call_arg.loc = operand->base.loc;
            operand_call_arg.m_value = operand;
            a_args.push_back(al, operand_call_arg);
            ASR::symbol_t* a_name = specific != nullptr
                ? specific : import_type_bound_specific(al, curr_scope, proc, op_name);
            matched_func_name = ASRUtils::symbol_name(a_name);
            ASR::ttype_t *return_type = nullptr;
            ASR::expr_t* first_array_arg =
                ASRUtils::find_first_array_arg_if_elemental(func, a_args);
            if( first_array_arg != nullptr ) {
                ASR::dimension_t* array_dims;
                size_t array_n_dims = ASRUtils::extract_dimensions_from_ttype(
                    ASRUtils::expr_type(first_array_arg), array_dims);
                Vec<ASR::dimension_t> new_dims;
                new_dims.from_pointer_n_copy(al, array_dims, array_n_dims);
                return_type = ASRUtils::duplicate_type(al,
                                ASRUtils::get_FunctionType(func)->m_return_var_type,
                                &new_dims);
            } else {
                return_type = ASRUtils::expr_type(func->m_return_var);
                bool is_array = ASRUtils::is_array(return_type);
                ASR::dimension_t* m_dims = nullptr;
                size_t n_dims = ASRUtils::extract_dimensions_from_ttype(return_type, m_dims);
                return_type = ASRUtils::type_get_past_array(return_type);
                if( ASR::is_a<ASR::StructType_t>(*return_type) ) {
                    return_type = ASRUtils::duplicate_type(al, return_type);
                    if( is_array ) {
                        return_type = ASRUtils::make_Array_t_util(
                            al, loc, return_type, m_dims, n_dims);
                    }
                }
            }
            if (ASRUtils::symbol_parent_symtab(a_name)->get_counter() != curr_scope->get_counter()) {
                ADD_ASR_DEPENDENCIES_WITH_NAME(curr_scope, a_name, current_function_dependencies, s2c(al, matched_func_name));
            }
            ASRUtils::insert_module_dependency(a_name, al, current_module_dependencies);
            ASRUtils::set_absent_optional_arguments_to_null(a_args, func, al);
            {
                ASR::FunctionType_t* ftype = ASRUtils::get_FunctionType(func);
                // An elemental reference with an array argument
                // has the shape of the argument, set above.
                if (ftype->m_return_var_type && first_array_arg == nullptr) {
                    // The bounds of the copy are set below.
                    return_type = ASRUtils::duplicate_type_mutable(al, ftype->m_return_var_type);
                    ASR::dimension_t* ret_dims = nullptr;
                    size_t n_ret_dims = ASRUtils::extract_dimensions_from_ttype(return_type, ret_dims);
                    if (n_ret_dims > 0) {
                       // Keep whichever 'r' initialization is currently there, for example:
                       ReplaceFunctionParamWithArg r(al, a_args.p, a_args.n); // OR call_args1, n_call_args1

                       // 1. Initialize the caller's duplicator OUTSIDE the loop
                       ASRUtils::ExprStmtDuplicator caller_dup(al);
                       caller_dup.allow_procedure_calls = true;
                       caller_dup.success = true;

                       for (size_t di = 0; di < n_ret_dims; di++) {
                           if (ret_dims[di].m_length) {
                              // 2. Extract and safely duplicate m_length
                              ASR::expr_t* replaced_length = r.replace_FunctionParam_with_arg(ret_dims[di].m_length);
                              ret_dims[di].m_length = (replaced_length == ret_dims[di].m_length) ? caller_dup.duplicate_expr(replaced_length) : replaced_length;
                            }
        
                            if (ret_dims[di].m_start) {
                               // 3. Extract and safely duplicate m_start
                               ASR::expr_t* replaced_start = r.replace_FunctionParam_with_arg(ret_dims[di].m_start);
                               ret_dims[di].m_start = (replaced_start == ret_dims[di].m_start) ? caller_dup.duplicate_expr(replaced_start) : replaced_start;
                            }
                        }
                       ASRUtils::set_function_result_lbounds_to_one(al, ret_dims, n_ret_dims);
                    }
                    return_type = ASR::intern_ttype_tree(al, return_type);
                }
            }
            ASR::symbol_t* original_name = a_name;
            asr = ASRUtils::make_FunctionCall_t_util(al, loc, a_name, original_name,
                                            a_args.p, 1,
                                            return_type,
                                            nullptr, nullptr
                                            );
        }
    }
}

bool use_overloaded_unary_op(ASR::expr_t* operand, const std::string& op_name,
    SymbolTable* curr_scope, ASR::asr_t*& asr,
    Allocator &al, const Location& loc, SetChar& current_function_dependencies,
    SetChar& current_module_dependencies,
    const std::function<void (const std::string &, const Location &)> err,
    ASR::symbol_t* generic) {
    ASR::ttype_t *operand_type = ASRUtils::type_get_past_allocatable_pointer(
        ASRUtils::expr_type(operand));
    ASR::ttype_t *element_type = ASRUtils::type_get_past_array(operand_type);
    ASR::symbol_t* sym = generic != nullptr ? generic
        : curr_scope->resolve_symbol(op_name);

    if (!sym) {
        if (ASR::is_a<ASR::StructType_t>(*element_type)) {
            ASR::symbol_t* struct_t_sym = ASRUtils::symbol_get_past_external(
                ASRUtils::get_struct_sym_from_struct_expr(operand));
            if (ASR::is_a<ASR::Struct_t>(*struct_t_sym)) {
                ASR::Struct_t* struct_type_t = ASR::down_cast<ASR::Struct_t>(struct_t_sym);
                sym = struct_type_t->m_symtab->resolve_symbol(op_name);
                while (sym == nullptr && struct_type_t->m_parent != nullptr) {
                    struct_type_t = ASR::down_cast<ASR::Struct_t>(
                        ASRUtils::symbol_get_past_external(struct_type_t->m_parent));
                    sym = struct_type_t->m_symtab->resolve_symbol(op_name);
                }
                if (sym == nullptr) {
                    return false;
                }
                sym = ASRUtils::make_struct_member_external_symbol(
                    al, loc, curr_scope, op_name, sym,
                    struct_type_t->m_name, ASR::accessType::Public);
                curr_scope->add_symbol(op_name, sym);
                ASRUtils::insert_module_dependency(sym, al, current_module_dependencies);
            } else {
                LCOMPILERS_ASSERT(false);
            }
        } else {
            return false;
        }
    }

    ASR::symbol_t* orig_sym = ASRUtils::symbol_get_past_external(sym);
    ASR::CustomOperator_t* gen_proc = ASR::down_cast<ASR::CustomOperator_t>(orig_sym);
    ASR::CustomOperator_t* struct_gen = nullptr;
    if (ASR::is_a<ASR::StructType_t>(*element_type) &&
            !ASRUtils::is_class_type(element_type)) {
        ASR::symbol_t* struct_t_sym = ASRUtils::symbol_get_past_external(
            ASRUtils::get_struct_sym_from_struct_expr(operand));
        if (ASR::is_a<ASR::Struct_t>(*struct_t_sym)) {
            ASR::Struct_t* struct_type_t = ASR::down_cast<ASR::Struct_t>(struct_t_sym);
            ASR::symbol_t* struct_sub = struct_type_t->m_symtab->resolve_symbol(op_name);
            while (struct_sub == nullptr && struct_type_t->m_parent != nullptr) {
                struct_type_t = ASR::down_cast<ASR::Struct_t>(
                    ASRUtils::symbol_get_past_external(struct_type_t->m_parent));
                struct_sub = struct_type_t->m_symtab->resolve_symbol(op_name);
            }
            if (struct_sub != nullptr) {
                ASR::symbol_t* struct_orig = ASRUtils::symbol_get_past_external(struct_sub);
                if (ASR::is_a<ASR::CustomOperator_t>(*struct_orig)) {
                    struct_gen = ASR::down_cast<ASR::CustomOperator_t>(struct_orig);
                }
            }
        }
    }

    bool found = false;
    // A matching nonelemental specific takes priority over an elemental one
    // (F2018 15.5.5.2), so the elemental specifics are only tried afterwards.
    for (bool elemental_pass : {false, true}) {
        for( size_t i = 0; i < gen_proc->n_procs && !found; i++ ) {
            ASR::symbol_t* proc = ASRUtils::symbol_get_past_external(gen_proc->m_procs[i]);
            switch(proc->type) {
                case ASR::symbolType::Function: {
                    process_overloaded_unary_function(proc, operand, operand_type, op_name,
                        found, al, curr_scope, loc, current_function_dependencies,
                        current_module_dependencies, asr, elemental_pass, err,
                        is_type_bound_generic(sym) ? nullptr : gen_proc->m_procs[i]);
                    break;
                }
                case ASR::symbolType::StructMethodDeclaration: {
                    ASR::StructMethodDeclaration_t* class_procedure_t = ASR::down_cast<ASR::StructMethodDeclaration_t>(proc);
                    process_overloaded_unary_function(
                        ASRUtils::symbol_get_past_external(class_procedure_t->m_proc),
                        operand, operand_type, op_name, found, al, curr_scope, loc,
                        current_function_dependencies, current_module_dependencies, asr,
                        elemental_pass, err);
                    break;
                }
                default: {
                    if (!elemental_pass) {
                        err("While overloading binary operators only functions can be used",
                                            proc->base.loc);
                    }
                }
            }
        }
        for (size_t i = 0; struct_gen && i < struct_gen->n_procs && !found; i++) {
            ASR::symbol_t* proc = struct_gen->m_procs[i];
            switch(proc->type) {
                case ASR::symbolType::Function: {
                    process_overloaded_unary_function(proc, operand, operand_type, op_name,
                        found, al, curr_scope, loc, current_function_dependencies,
                        current_module_dependencies, asr, elemental_pass, err);
                    break;
                }
                case ASR::symbolType::StructMethodDeclaration: {
                    ASR::StructMethodDeclaration_t* class_procedure_t =
                        ASR::down_cast<ASR::StructMethodDeclaration_t>(proc);
                    process_overloaded_unary_function(
                        ASRUtils::symbol_get_past_external(class_procedure_t->m_proc),
                        operand, operand_type, op_name, found, al, curr_scope, loc,
                        current_function_dependencies, current_module_dependencies, asr,
                        elemental_pass, err);
                    break;
                }
                default:
                    break;
            }
        }
        if (found) {
            break;
        }
    }
    // F2023 15.5.5.2p4: an operation that matches no specific of the
    // operator is resolved with the host's operator of the same name.
    ASR::symbol_t* host_sym = !found ? host_generic(sym, op_name, true) : nullptr;
    if (host_sym != nullptr) {
        return use_overloaded_unary_op(operand, op_name, curr_scope, asr, al,
            loc, current_function_dependencies, current_module_dependencies,
            err, host_sym);
    }
    return found;
}

bool is_op_overloaded(ASR::binopType op, std::string& intrinsic_op_name,
                      SymbolTable* curr_scope, ASR::Struct_t* left_struct) {
    bool result = true;
    switch(op) {
        case ASR::binopType::Add: {
            if(intrinsic_op_name != "~add") {
                result = false;
            }
            break;
        }
        case ASR::binopType::Sub: {
            if(intrinsic_op_name != "~sub") {
                result = false;
            }
            break;
        }
        case ASR::binopType::Mul: {
            if(intrinsic_op_name != "~mul") {
                result = false;
            }
            break;
        }
        case ASR::binopType::Div: {
            if(intrinsic_op_name != "~div") {
                result = false;
            }
            break;
        }
        case ASR::binopType::Pow: {
            if(intrinsic_op_name != "~pow") {
                result = false;
            }
            break;
        }
        default: {
            throw LCompilersException("Binary operator '" + ASRUtils::binop_to_str_python(op) + "' not supported yet");
        }
    }

    if( result && curr_scope->resolve_symbol(intrinsic_op_name) == nullptr ) {
        if ( left_struct != nullptr ) {
            ASR::Struct_t* temp_struct = left_struct;
            result = false;
            while (temp_struct) {
                if (temp_struct->m_symtab->resolve_symbol(intrinsic_op_name) != nullptr) {
                    result = true;
                    break;
                } else if (temp_struct->m_parent) {
                    temp_struct = ASR::down_cast<ASR::Struct_t>(ASRUtils::symbol_get_past_external(temp_struct->m_parent));
                } else {
                    temp_struct = nullptr;
                }
            }
        } else {
            result = false;
        }
    }
    return result;
}

// Whether an actual argument of derived type is type compatible with a dummy
// argument of derived type (F2018 7.3.2.3): a polymorphic dummy takes its
// declared type and the extensions of it, a non-polymorphic dummy only its
// own type. `types_equal` treats a type and its extensions alike in both
// directions, which does not tell the specifics of a generic apart.
// Arguments that are not both of a derived type are left to `types_equal`.
static bool derived_type_actual_matches_dummy(ASR::expr_t* actual, ASR::expr_t* dummy) {
    ASR::ttype_t* actual_type = ASRUtils::extract_type(ASRUtils::expr_type(actual));
    ASR::ttype_t* dummy_type = ASRUtils::extract_type(ASRUtils::expr_type(dummy));
    if (!ASR::is_a<ASR::StructType_t>(*actual_type) ||
            !ASR::is_a<ASR::StructType_t>(*dummy_type) ||
            ASRUtils::is_unlimited_polymorphic_type(actual_type) ||
            ASRUtils::is_unlimited_polymorphic_type(dummy_type)) {
        return true;
    }
    ASR::symbol_t* actual_sym = ASRUtils::get_struct_sym_from_struct_expr(actual);
    ASR::symbol_t* dummy_sym = ASRUtils::get_struct_sym_from_struct_expr(dummy);
    if (actual_sym == nullptr || dummy_sym == nullptr) {
        return true;
    }
    actual_sym = ASRUtils::symbol_get_past_external(actual_sym);
    dummy_sym = ASRUtils::symbol_get_past_external(dummy_sym);
    if (!ASR::is_a<ASR::Struct_t>(*actual_sym) || !ASR::is_a<ASR::Struct_t>(*dummy_sym)) {
        return true;
    }
    ASR::Struct_t* actual_struct = ASR::down_cast<ASR::Struct_t>(actual_sym);
    ASR::Struct_t* dummy_struct = ASR::down_cast<ASR::Struct_t>(dummy_sym);
    return is_same_derived_type(actual_struct, dummy_struct) ||
        (ASRUtils::is_class_type(dummy_type) && is_parent(dummy_struct, actual_struct));
}

void process_overloaded_assignment_function(ASR::symbol_t* proc, ASR::expr_t* target, ASR::expr_t* value,
    ASR::ttype_t* target_type, ASR::ttype_t* value_type, bool& found, Allocator& al, const Location& target_loc,
    const Location& value_loc, SymbolTable* curr_scope, SetChar& current_function_dependencies,
    SetChar& current_module_dependencies, ASR::asr_t*& asr, ASR::symbol_t* sym, const Location& loc, ASR::expr_t* expr_dt,
    const std::function<void (const std::string &, const Location &)> err, char* pass_arg=nullptr,
    ASR::symbol_t* specific=nullptr) {
    ASR::Function_t* subrout = ASR::down_cast<ASR::Function_t>(proc);
    std::string matched_subrout_name = "";
    if( subrout->n_args == 2 ) {
        ASR::ttype_t* target_arg_type = ASRUtils::expr_type(subrout->m_args[0]);
        ASR::ttype_t* value_arg_type = ASRUtils::expr_type(subrout->m_args[1]);
        // F2023 10.2.1.4 / 15.5.2.4: non-elemental defined assignment requires
        // matching ranks of actuals and dummies. types_equal peels arrays, so
        // enforce ranks explicitly unless the procedure is elemental.
        bool is_elemental = ASRUtils::is_elemental(proc);
        if (!is_elemental) {
            int target_rank = ASRUtils::extract_n_dims_from_ttype(target_type);
            int value_rank = ASRUtils::extract_n_dims_from_ttype(value_type);
            int arg0_rank = ASRUtils::extract_n_dims_from_ttype(target_arg_type);
            int arg1_rank = ASRUtils::extract_n_dims_from_ttype(value_arg_type);
            if (target_rank != arg0_rank || value_rank != arg1_rank) {
                return;
            }
        }
        if( ASRUtils::types_equal(target_arg_type, target_type, subrout->m_args[0], target) &&
            ASRUtils::types_equal(value_arg_type, value_type, subrout->m_args[1], value) &&
            derived_type_actual_matches_dummy(target, subrout->m_args[0]) &&
            derived_type_actual_matches_dummy(value, subrout->m_args[1]) ) {
            std::string arg0_name = ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(subrout->m_args[0])->m_v);
            std::string arg1_name = ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(subrout->m_args[1])->m_v);
            if( pass_arg != nullptr ) {
                std::string pass_arg_str = std::string(pass_arg);
                if( arg0_name != pass_arg_str && arg1_name != pass_arg_str ) {
                    err(pass_arg_str + " argument is not present in " + std::string(subrout->m_name),
                        proc->base.loc);
                }
                if( (arg0_name == pass_arg_str && target != expr_dt) ) {
                    err(std::string(subrout->m_name) + " is not a procedure of " +
                        ASRUtils::type_to_str_fortran_expr(target_type, target),
                        loc);
                }
                if( (arg1_name == pass_arg_str && value != expr_dt) ) {
                    err(std::string(subrout->m_name) + " is not a procedure of " +
                        ASRUtils::type_to_str_fortran_expr(value_type, value),
                        loc);
                }
            }
            found = true;
            Vec<ASR::call_arg_t> a_args;
            a_args.reserve(al, 2);
            ASR::call_arg_t target_arg, value_arg;
            target_arg.loc = target_loc, target_arg.m_value = target;
            a_args.push_back(al, target_arg);
            value_arg.loc = value_loc, value_arg.m_value = value;
            a_args.push_back(al, value_arg);
            std::string subrout_name = to_lower(subrout->m_name);
            ASR::symbol_t* resolved = curr_scope->resolve_symbol(subrout_name);
            ASR::symbol_t *a_name = nullptr;
            if (specific != nullptr && ASRUtils::is_named_from(specific, curr_scope)) {
                a_name = specific;
                matched_subrout_name = ASRUtils::symbol_name(a_name);
            } else if( resolved && ASRUtils::symbol_get_past_external(resolved) == proc ) {
                matched_subrout_name = subrout_name;
            } else {
                std::string mangled_name = subrout_name + "@~assign";
                matched_subrout_name = mangled_name;
            }
            if (a_name == nullptr) {
                a_name = curr_scope->get_symbol(matched_subrout_name);
                // When another procedure took the name, use a numbered name that is free or refers to `proc`.
                std::string taken_name = matched_subrout_name;
                for( int i = 1; a_name != nullptr &&
                        ASRUtils::symbol_get_past_external(a_name) != proc; i++ ) {
                    matched_subrout_name = taken_name + std::to_string(i);
                    a_name = curr_scope->get_symbol(matched_subrout_name);
                }
            }
            ASR::symbol_t *proc_owner = ASRUtils::get_asr_owner(proc);
            if( a_name == nullptr && matched_subrout_name == subrout_name &&
                    !(proc_owner && (ASR::is_a<ASR::Module_t>(*proc_owner) ||
                                     ASR::is_a<ASR::Struct_t>(*proc_owner))) ) {
                // An ExternalSymbol can only refer into a module or a struct,
                // so a procedure host associated from another scope (such as
                // a template) is referenced through its host symbol.
                a_name = resolved;
            }
            if( a_name == nullptr ) {
                a_name = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(
                            al, loc, curr_scope, s2c(al, matched_subrout_name), proc,
                            ASRUtils::symbol_name(ASRUtils::get_asr_owner(proc)),
                            nullptr, 0, subrout->m_name, ASR::accessType::Public));
                curr_scope->add_symbol(matched_subrout_name, a_name);
            }
            if (ASRUtils::symbol_parent_symtab(a_name)->get_counter() != curr_scope->get_counter()) {
                ADD_ASR_DEPENDENCIES_WITH_NAME(curr_scope, a_name, current_function_dependencies, s2c(al, matched_subrout_name));
            }
            ASRUtils::insert_module_dependency(a_name, al, current_module_dependencies);
            ASRUtils::set_absent_optional_arguments_to_null(a_args, subrout, al);
            ASR::symbol_t* a_original_name = ASR::is_a<ASR::ExternalSymbol_t>(*a_name) ? a_name : sym;
            asr = ASRUtils::make_SubroutineCall_t_util(al, loc, a_name, a_original_name,
                                            a_args.p, 2, nullptr, nullptr, false);
        }
    }
}

ASR::symbol_t* resolve_struct_assign_symbol(ASR::Struct_t* s) {
    while (s != nullptr) {
        // Look only in the type's own symbol table; `resolve_symbol` would walk
        // out into the enclosing module and pick up an interface-block
        // `assignment(=)` that is not bound to the type.
        ASR::symbol_t* result = s->m_symtab->get_symbol("~assign");
        if (result != nullptr) {
            return result;
        }
        if (s->m_parent == nullptr) {
            break;
        }
        s = ASR::down_cast<ASR::Struct_t>(
            ASRUtils::symbol_get_past_external(s->m_parent));
    }
    return nullptr;
}

static ASR::StructMethodDeclaration_t* resolve_struct_method_binding(
        ASR::Struct_t* type, ASR::StructMethodDeclaration_t* binding) {
    for (auto* level = type; level != nullptr; level = level->m_parent
            ? ASR::down_cast<ASR::Struct_t>(
                ASRUtils::symbol_get_past_external(level->m_parent)) : nullptr) {
        if (auto* override_sym = level->m_symtab->get_symbol(binding->m_name)) {
            return ASR::down_cast<ASR::StructMethodDeclaration_t>(
                ASRUtils::symbol_get_past_external(override_sym));
        }
    }
    return binding;
}

StructDefinedAssignment resolve_struct_defined_assignment(
        ASR::Struct_t* s, bool is_polymorphic) {
    ASR::symbol_t* da_sym = resolve_struct_assign_symbol(s);
    if (da_sym == nullptr) {
        return {};
    }
    da_sym = ASRUtils::symbol_get_past_external(da_sym);
    if (!ASR::is_a<ASR::CustomOperator_t>(*da_sym)) {
        return {};
    }
    ASR::CustomOperator_t* custom_op = ASR::down_cast<ASR::CustomOperator_t>(da_sym);
    for (size_t ip = 0; ip < custom_op->n_procs; ip++) {
        ASR::symbol_t* assign_proc =
            ASRUtils::symbol_get_past_external(custom_op->m_procs[ip]);
        ASR::symbol_t* candidate;
        ASR::StructMethodDeclaration_t* binding = nullptr;
        if (ASR::is_a<ASR::StructMethodDeclaration_t>(*assign_proc)) {
            binding = resolve_struct_method_binding(s,
                ASR::down_cast<ASR::StructMethodDeclaration_t>(assign_proc));
            if (binding->m_is_deferred && !is_polymorphic) continue;
            candidate = ASRUtils::symbol_get_past_external(
                binding->m_proc);
        } else {
            candidate = assign_proc;
        }
        if (!ASR::is_a<ASR::Function_t>(*candidate)) {
            continue;
        }
        ASR::Function_t* cand_func = ASR::down_cast<ASR::Function_t>(candidate);
        if (cand_func->n_args != 2) {
            continue;
        }
        // Nonpolymorphic formals require exact identity; CLASS formals can
        // accept an extension of their declared type.
        auto formal_matches = [&](ASR::expr_t* arg) {
            ASR::Variable_t* var = ASRUtils::EXPR2VAR(arg);
            ASR::ttype_t* t = ASRUtils::type_get_past_allocatable_pointer(var->m_type);
            if (!ASR::is_a<ASR::StructType_t>(*t) ||
                    var->m_type_declaration == nullptr) {
                return false;
            }
            auto* formal = ASR::down_cast<ASR::Struct_t>(
                ASRUtils::symbol_get_past_external(var->m_type_declaration));
            return ASRUtils::is_class_type(t)
                ? can_pass_derviedtype_arg_to_parameter(s, formal) : s == formal;
        };
        if (formal_matches(cand_func->m_args[0]) &&
                formal_matches(cand_func->m_args[1])) {
            return {cand_func, is_polymorphic ? binding : nullptr};
        }
    }
    return {};
}

bool struct_assignment_is_more_than_a_copy(ASR::symbol_t* struct_sym) {
    if (struct_sym == nullptr) {
        return false;
    }
    ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(struct_sym);
    if (!ASR::is_a<ASR::Struct_t>(*sym)) {
        return false;
    }
    ASR::Struct_t* struct_t = ASR::down_cast<ASR::Struct_t>(sym);
    // The variable is finalized if finalizing it does anything: a final
    // procedure of its own type, of a type it extends (the parent component
    // is finalized, F2018 7.5.6.2), or of one of its components.
    if (struct_needs_finalization(sym)) {
        return true;
    }
    for (size_t i = 0; i < struct_t->n_members; i++) {
        ASR::symbol_t* member = struct_t->m_symtab->get_symbol(
            struct_t->m_members[i]);
        if (member == nullptr || !ASR::is_a<ASR::Variable_t>(*member)) {
            continue;
        }
        ASR::Variable_t* member_var = ASR::down_cast<ASR::Variable_t>(member);
        if (ASRUtils::is_pointer(member_var->m_type) ||
                member_var->m_type_declaration == nullptr ||
                !ASR::is_a<ASR::StructType_t>(
                    *ASRUtils::extract_type(member_var->m_type))) {
            continue;
        }
        ASR::symbol_t* member_struct = ASRUtils::symbol_get_past_external(
            member_var->m_type_declaration);
        if (!ASR::is_a<ASR::Struct_t>(*member_struct)) {
            continue;
        }
        if (resolve_struct_defined_assignment(
                ASR::down_cast<ASR::Struct_t>(member_struct),
                ASRUtils::is_class_type(ASRUtils::extract_type(member_var->m_type)))
                .procedure != nullptr) {
            return true;
        }
    }
    // The parent component is a component of derived type as well (F2018
    // 7.5.7.2): it is assigned through the defined assignment of the parent
    // type, or else in the way this type is, component by component.
    if (struct_t->m_parent == nullptr) {
        return false;
    }
    ASR::symbol_t* parent = ASRUtils::symbol_get_past_external(
        struct_t->m_parent);
    return ASR::is_a<ASR::Struct_t>(*parent) &&
        (resolve_struct_defined_assignment(
            ASR::down_cast<ASR::Struct_t>(parent), false).procedure != nullptr ||
         struct_assignment_is_more_than_a_copy(parent));
}

// `visited` guards against a malformed cyclic type or parent chain.
static bool struct_needs_finalization_util(ASR::Struct_t* st,
        std::set<ASR::Struct_t*>& visited) {
    for (ASR::Struct_t* level = st; level != nullptr; ) {
        if (visited.find(level) != visited.end()) {
            return false;
        }
        visited.insert(level);
        if (level->n_member_functions > 0) {
            return true;
        }
        for (auto& m : level->m_symtab->get_scope()) {
            if (!ASR::is_a<ASR::Variable_t>(*m.second)) continue;
            ASR::Variable_t* m_var = ASR::down_cast<ASR::Variable_t>(m.second);
            if (ASRUtils::is_array(m_var->m_type) ||
                    ASRUtils::is_allocatable(m_var->m_type) ||
                    ASRUtils::is_pointer(m_var->m_type) ||
                    ASRUtils::is_class_type(m_var->m_type) ||
                    !ASR::is_a<ASR::StructType_t>(*m_var->m_type) ||
                    m_var->m_type_declaration == nullptr) {
                continue;
            }
            ASR::symbol_t* m_struct = ASRUtils::symbol_get_past_external(
                m_var->m_type_declaration);
            if (ASR::is_a<ASR::Struct_t>(*m_struct) &&
                    struct_needs_finalization_util(
                        ASR::down_cast<ASR::Struct_t>(m_struct), visited)) {
                return true;
            }
        }
        if (level->m_parent == nullptr) {
            break;
        }
        ASR::symbol_t* parent = ASRUtils::symbol_get_past_external(
            level->m_parent);
        level = ASR::is_a<ASR::Struct_t>(*parent)
            ? ASR::down_cast<ASR::Struct_t>(parent) : nullptr;
    }
    return false;
}

bool struct_needs_finalization(ASR::symbol_t* struct_sym) {
    if (struct_sym == nullptr) {
        return false;
    }
    ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(struct_sym);
    if (!ASR::is_a<ASR::Struct_t>(*sym)) {
        return false;
    }
    std::set<ASR::Struct_t*> visited;
    return struct_needs_finalization_util(ASR::down_cast<ASR::Struct_t>(sym),
        visited);
}

bool is_value_array_copied_by_procedure(const ASR::Variable_t& dummy,
        const ASR::Function_t& procedure) {
    if (!dummy.m_value_attr || !ASRUtils::is_array(dummy.m_type) ||
            ASRUtils::is_device_only_function(procedure)) {
        return false;
    }
    ASR::array_physical_typeType physical_type =
        ASRUtils::extract_physical_type(dummy.m_type);
    if (physical_type != ASR::array_physical_typeType::PointerArray &&
            physical_type != ASR::array_physical_typeType::StringArraySinglePointer) {
        return false;
    }
    const ASR::FunctionType_t* type = ASRUtils::get_FunctionType(procedure);
    if (type->m_abi == ASR::abiType::BindC &&
            type->m_deftype == ASR::deftypeType::Interface) {
        // It can be a C function
        return false;
    }
    ASR::ttype_t* element_type = ASRUtils::extract_type(dummy.m_type);
    if (!ASR::is_a<ASR::StructType_t>(*element_type)) {
        return true;
    }
    // A bytewise copy does not copy the storage that the elements own
    ASR::symbol_t* struct_type = ASRUtils::symbol_get_past_external(
        dummy.m_type_declaration);
    return !ASRUtils::is_class_type(element_type) && struct_type != nullptr &&
        ASR::is_a<ASR::Struct_t>(*struct_type) &&
        !struct_has_owning_component(ASR::down_cast<ASR::Struct_t>(struct_type));
}

bool struct_has_character_member(ASR::Struct_t* struct_type) {
    std::set<ASR::Struct_t*> seen;
    while (struct_type != nullptr) {
        if (!seen.insert(struct_type).second) {
            return false;
        }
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
                if (struct_has_character_member(nested)) {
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

// `seen` guards against a malformed cyclic type or parent chain, and skips
// a type already found not to own storage.
static bool struct_has_owning_component_util(ASR::Struct_t* struct_type,
        std::set<ASR::Struct_t*>& seen) {
    while (struct_type != nullptr) {
        if (!seen.insert(struct_type).second) {
            return false;
        }
        for (size_t i = 0; i < struct_type->n_members; i++) {
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
                struct_type->m_symtab->get_symbol(struct_type->m_members[i]));
            if (!ASR::is_a<ASR::Variable_t>(*sym)) {
                continue;
            }
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
            ASR::ttype_t* member_type = var->m_type;
            // An array pointer component points to an array descriptor that
            // the entity owns.
            if (ASRUtils::is_allocatable(member_type) ||
                    (ASRUtils::is_pointer(member_type) &&
                        ASRUtils::is_array(member_type)) ||
                    ASRUtils::is_class_type(
                        ASRUtils::extract_type(member_type))) {
                return true;
            }
            if (ASRUtils::is_character(*member_type)) {
                if (!is_inline_character_struct_member(
                        struct_type, member_type)) {
                    return true;
                }
                continue;
            }
            if (ASRUtils::is_pointer(member_type) ||
                    var->m_type_declaration == nullptr ||
                    !ASR::is_a<ASR::StructType_t>(
                        *ASRUtils::type_get_past_array(member_type))) {
                continue;
            }
            ASR::symbol_t* nested = ASRUtils::symbol_get_past_external(
                var->m_type_declaration);
            if (!ASR::is_a<ASR::Struct_t>(*nested) ||
                    struct_has_owning_component_util(
                        ASR::down_cast<ASR::Struct_t>(nested), seen)) {
                return true;
            }
        }
        if (struct_type->m_parent == nullptr) {
            break;
        }
        ASR::symbol_t* parent = ASRUtils::symbol_get_past_external(
            struct_type->m_parent);
        if (!ASR::is_a<ASR::Struct_t>(*parent)) {
            return true;
        }
        struct_type = ASR::down_cast<ASR::Struct_t>(parent);
    }
    return false;
}

bool struct_has_owning_component(ASR::Struct_t* struct_type) {
    std::set<ASR::Struct_t*> seen;
    return struct_has_owning_component_util(struct_type, seen);
}

bool is_finalizable_function_result(ASR::ttype_t* type,
        ASR::symbol_t* struct_sym) {
    if (type == nullptr || ASRUtils::is_array(type) ||
            ASRUtils::is_allocatable(type) || ASRUtils::is_pointer(type) ||
            !ASR::is_a<ASR::StructType_t>(*type) ||
            ASRUtils::is_class_type(type)) {
        return false;
    }
    return struct_needs_finalization(struct_sym);
}

bool is_finalizable_function_reference(ASR::expr_t* expr) {
    if (expr == nullptr) {
        return false;
    }
    expr = ASRUtils::get_past_array_physical_cast(expr);
    if (!ASR::is_a<ASR::FunctionCall_t>(*expr)) {
        return false;
    }
    return is_finalizable_function_result(ASRUtils::expr_type(expr),
        ASRUtils::get_struct_sym_from_struct_expr(expr));
}

class ContainsFinalizableFunctionReference:
    public ASR::BaseWalkVisitor<ContainsFinalizableFunctionReference> {
public:
    bool found = false;
    void visit_expr(const ASR::expr_t &x) {
        if (found) return;
        if (is_finalizable_function_reference(const_cast<ASR::expr_t*>(&x))) {
            found = true;
            return;
        }
        ASR::BaseWalkVisitor<ContainsFinalizableFunctionReference>::visit_expr(x);
    }
    void visit_ttype(const ASR::ttype_t & /*x*/) {}
};

bool contains_finalizable_function_reference(ASR::expr_t* expr) {
    if (expr == nullptr) {
        return false;
    }
    ContainsFinalizableFunctionReference check;
    check.visit_expr(*expr);
    return check.found;
}

class ContainsFunctionReference:
    public ASR::BaseWalkVisitor<ContainsFunctionReference> {
public:
    bool found = false;
    void visit_FunctionCall(const ASR::FunctionCall_t & /*x*/) {
        found = true;
    }
    void visit_ttype(const ASR::ttype_t & /*x*/) {}
};

bool contains_function_reference(ASR::expr_t* expr) {
    if (expr == nullptr) {
        return false;
    }
    ContainsFunctionReference check;
    check.visit_expr(*expr);
    return check.found;
}

ASR::symbol_t* resolve_struct_assign_symbol(ASR::expr_t* expression) {
    ASR::symbol_t* struct_sym = ASRUtils::get_struct_sym_from_struct_expr(expression);
    if (struct_sym == nullptr) {
        return nullptr;
    }
    return resolve_struct_assign_symbol(ASR::down_cast<ASR::Struct_t>(
        ASRUtils::symbol_get_past_external(struct_sym)));
}

// Whether intrinsic assignment applies to a variable of type `target_type`
// and an expression of type `value_type` that are both of intrinsic type:
// both numeric or of the same type (Table 10.8), and the expression is a
// scalar or has the rank of the variable.
static bool is_intrinsic_assignment(ASR::ttype_t* target_type,
        ASR::ttype_t* value_type) {
    ASR::ttype_t* target_elem = ASRUtils::extract_type(target_type);
    ASR::ttype_t* value_elem = ASRUtils::extract_type(value_type);
    auto is_numeric = [](ASR::ttype_t* t) {
        return ASR::is_a<ASR::Integer_t>(*t) ||
            ASR::is_a<ASR::UnsignedInteger_t>(*t) ||
            ASR::is_a<ASR::Real_t>(*t) || ASR::is_a<ASR::Complex_t>(*t);
    };
    auto is_intrinsic = [&](ASR::ttype_t* t) {
        return is_numeric(t) || ASR::is_a<ASR::Logical_t>(*t) ||
            ASR::is_a<ASR::String_t>(*t);
    };
    if (!is_intrinsic(target_elem) || !is_intrinsic(value_elem)) {
        return false;
    }
    if (!(is_numeric(target_elem) && is_numeric(value_elem)) &&
            target_elem->type != value_elem->type) {
        return false;
    }
    int value_rank = ASRUtils::extract_n_dims_from_ttype(value_type);
    return value_rank == 0 ||
        value_rank == ASRUtils::extract_n_dims_from_ttype(target_type);
}

static ASR::Variable_t* get_dummy_or_null(const ASR::Function_t* procedure, size_t i);

bool use_overloaded_assignment(ASR::expr_t* target, ASR::expr_t* value,
                               SymbolTable* curr_scope, ASR::asr_t*& asr,
                               Allocator &al, const Location& loc,
                               SetChar& current_function_dependencies,
                               SetChar& current_module_dependencies,
                               const std::function<void (const std::string &, const Location &)> err,
                               ASR::symbol_t* generic) {
    ASR::ttype_t *target_type = ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(target));
    ASR::ttype_t *value_type = ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(value));
    bool found = false;
    // A defined assignment cannot redefine an intrinsic assignment
    // (15.4.3.4.3), but a specific with a class(*) dummy accepts intrinsic
    // operands too. As GFortran and Flang do, keep the intrinsic assignment
    // when it applies, otherwise every such assignment, including those in
    // the specific itself, would call the specific.
    if (is_intrinsic_assignment(target_type, value_type)) {
        return false;
    }
    auto try_generic = [&](ASR::symbol_t* sym, ASR::expr_t* expr_dt) {
        if (!sym || found) {
            return;
        }
        ASR::symbol_t* orig_sym = ASRUtils::symbol_get_past_external(sym);
        ASR::CustomOperator_t* gen_proc = ASR::down_cast<ASR::CustomOperator_t>(orig_sym);
        // Non-elemental specifics take precedence over elemental ones.
        std::vector<ASR::symbol_t*> procs(gen_proc->m_procs, gen_proc->m_procs + gen_proc->n_procs);
        std::stable_partition(procs.begin(), procs.end(),
            [](ASR::symbol_t* p) { return !ASRUtils::is_elemental(p); });
        for( size_t i = 0; i < procs.size() && !found; i++ ) {
            ASR::symbol_t* proc = ASRUtils::symbol_get_past_external(procs[i]);
            switch( proc->type ) {
                case ASR::symbolType::Function: {
                    process_overloaded_assignment_function(proc, target, value, target_type,
                        value_type, found, al, target->base.loc, value->base.loc, curr_scope,
                        current_function_dependencies, current_module_dependencies, asr, sym,
                        loc, expr_dt, err, nullptr,
                        is_type_bound_generic(sym) ? nullptr : procs[i]);
                    break;
                }
                case ASR::symbolType::StructMethodDeclaration: {
                    ASR::StructMethodDeclaration_t* class_proc = ASR::down_cast<ASR::StructMethodDeclaration_t>(proc);
                    if (expr_dt) {
                        auto* actual_type = ASR::down_cast<ASR::Struct_t>(
                            ASRUtils::symbol_get_past_external(
                                ASRUtils::get_struct_sym_from_struct_expr(expr_dt)));
                        class_proc = resolve_struct_method_binding(actual_type, class_proc);
                        proc = &class_proc->base;
                    }
                    ASR::symbol_t* proc_func = ASRUtils::symbol_get_past_external(class_proc->m_proc);
                    process_overloaded_assignment_function(proc_func, target, value, target_type,
                        value_type, found, al, target->base.loc, value->base.loc, curr_scope,
                        current_function_dependencies, current_module_dependencies, asr, proc_func, loc,
                        expr_dt, err, class_proc->m_self_argument);
                    if (found && expr_dt && ASRUtils::is_class_type(
                            ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(expr_dt)))) {
                        // For polymorphic (class) types, create a type-bound call
                        // referencing the StructMethodDeclaration with m_dt set,
                        // so codegen can use vtable dispatch.
                        std::string method_name = std::string(class_proc->m_name) + "@~assign";
                        ASR::symbol_t* ext_sym = curr_scope->get_symbol(method_name);
                        if (ext_sym == nullptr) {
                            ext_sym = ASRUtils::make_struct_member_external_symbol(
                                al, loc, curr_scope, method_name, proc,
                                ASRUtils::symbol_name(ASRUtils::get_asr_owner(proc)),
                                ASR::accessType::Public);
                            curr_scope->add_symbol(method_name, ext_sym);
                        }
                        if (ASRUtils::symbol_parent_symtab(ext_sym)->get_counter() != curr_scope->get_counter()) {
                            ADD_ASR_DEPENDENCIES_WITH_NAME(curr_scope, ext_sym, current_function_dependencies, s2c(al, method_name));
                        }
                        ASRUtils::insert_module_dependency(ext_sym, al, current_module_dependencies);

                        ASR::expr_t* non_pass_arg = (expr_dt == target) ? value : target;
                        Vec<ASR::call_arg_t> a_args;
                        a_args.reserve(al, 1);
                        ASR::call_arg_t arg;
                        arg.loc = non_pass_arg->base.loc;
                        arg.m_value = non_pass_arg;
                        a_args.push_back(al, arg);

                        ASR::call_arg_t* call_args = a_args.p;
                        size_t n_call_args = 1;
                        ASRUtils::insert_self_arg(al, ext_sym, call_args, n_call_args, expr_dt);
                        asr = ASRUtils::make_SubroutineCall_t_util(al, loc, ext_sym, ext_sym,
                            call_args, n_call_args, expr_dt, nullptr, false);
                    }
                    break;
                }
                default: {
                    err("Only functions and class procedures can be used for generic assignment statement, found " + std::to_string(proc->type), loc);
                }
            }
        }
    };

    ASR::symbol_t* scope_sym = generic != nullptr ? generic
        : curr_scope->resolve_symbol("~assign");
    while (scope_sym != nullptr && !found) {
        try_generic(scope_sym, nullptr);
        if (!found) {
            // F2023 15.5.5.2p4: an assignment that matches no specific of the
            // defined assignment is resolved with the host's defined assignment.
            scope_sym = host_generic(scope_sym, "~assign", false);
        }
    }
    if (!found && generic == nullptr) {
        // extract_type peels array/pointer/allocatable so both scalar and
        // array-of-struct assignments share one lookup path.
        ASR::ttype_t* target_elem = ASRUtils::extract_type(target_type);
        ASR::ttype_t* value_elem = ASRUtils::extract_type(value_type);
        ASR::symbol_t* target_assign = nullptr;
        if (ASR::is_a<ASR::StructType_t>(*target_elem)) {
            target_assign = resolve_struct_assign_symbol(target);
            try_generic(target_assign, target);
        }
        if (!found && ASR::is_a<ASR::StructType_t>(*value_elem)) {
            ASR::symbol_t* value_assign = resolve_struct_assign_symbol(value);
            if (value_assign != target_assign) {
                try_generic(value_assign, value);
            }
        }
    }
    if (found) {
        // `x1 = x2` is the call `s(x1, (x2))` (F2023 15.4.3.4.3)
        ASR::SubroutineCall_t* call = ASR::down_cast2<ASR::SubroutineCall_t>(asr);
        LCOMPILERS_ASSERT(call->n_args == 2);
        set_by_value(call->m_args[1],
            get_dummy_or_null(ASRUtils::get_function(call->m_name), 1));
    }
    return found;
}

// If `proc`, a specific procedure of the defined input/output generic
// `read_write`, accepts `item` as its dtv dummy, imports it into `curr_scope`
// (recording the dependencies a call needs) and returns the symbol a call
// names. `a_original_name` receives the call's original name. For a
// type-bound procedure, `binding` is its binding in the generic, which the
// call names.
static ASR::symbol_t* import_defined_io_procedure(const std::string &read_write,
    ASR::symbol_t* proc, ASR::expr_t* item, ASR::ttype_t* arg_type, Allocator& al,
    SymbolTable* curr_scope, SetChar& current_function_dependencies,
    SetChar& current_module_dependencies, ASR::symbol_t* sym, const Location& loc,
    ASR::expr_t* expr_dt, const std::function<void (const std::string &, const Location &)> err,
    char* pass_arg, ASR::symbol_t* binding, ASR::symbol_t*& a_original_name,
    ASR::symbol_t* specific=nullptr) {
    ASR::Function_t* subrout = ASR::down_cast<ASR::Function_t>(proc);
    std::string matched_subrout_name = "";
    ASR::ttype_t* func_arg_type = ASRUtils::expr_type(subrout->m_args[0]);
    if( !ASRUtils::types_equal(func_arg_type, arg_type, subrout->m_args[0], item) ) {
        return nullptr;
    }
    std::string arg0_name = ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(subrout->m_args[0])->m_v);
    if( pass_arg != nullptr ) {
        std::string pass_arg_str = std::string(pass_arg);
        if( (arg0_name == pass_arg_str && item != expr_dt) ) {
            err(std::string(subrout->m_name) + " is not a procedure of " +
                ASRUtils::type_to_str_fortran_expr(arg_type, item),
                loc);
        }
    }
    ASR::symbol_t *a_name = nullptr;
    if (expr_dt != nullptr) {
        a_name = ASRUtils::import_class_procedure(al, loc, binding, curr_scope);
    } else if (specific != nullptr) {
        a_name = specific;
    } else {
        a_name = import_type_bound_specific(al, curr_scope, proc, read_write);
    }
    matched_subrout_name = ASRUtils::symbol_name(a_name);
    if (ASRUtils::symbol_parent_symtab(a_name)->get_counter() != curr_scope->get_counter()) {
        ADD_ASR_DEPENDENCIES_WITH_NAME(curr_scope, a_name, current_function_dependencies, s2c(al, matched_subrout_name));
    }
    ASRUtils::insert_module_dependency(a_name, al, current_module_dependencies);
    a_original_name = ASR::is_a<ASR::ExternalSymbol_t>(*a_name) ? a_name : sym;
    return a_name;
}

ASR::symbol_t* resolve_defined_io_procedure(std::string &read_write, ASR::expr_t* item,
                               SymbolTable* curr_scope, Allocator &al, const Location& loc,
                               SetChar& current_function_dependencies,
                               SetChar& current_module_dependencies,
                               const std::function<void (const std::string &, const Location &)> err,
                               ASR::symbol_t*& a_original_name, ASR::expr_t*& expr_dt,
                               bool elementwise) {
    ASR::ttype_t *arg_type = ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(item));
    if (elementwise) {
        arg_type = ASRUtils::type_get_past_array(arg_type);
    }
    ASR::symbol_t* a_name = nullptr;
    a_original_name = nullptr;
    expr_dt = nullptr;
    // The specific procedure of the generic `sym` that takes `item`.
    auto resolve_generic = [&](ASR::symbol_t* sym) {
        ASR::symbol_t* orig_sym = ASRUtils::symbol_get_past_external(sym);
        auto process_proc_list = [&](ASR::symbol_t** procs, size_t n_procs) {
            for( size_t i = 0; i < n_procs && a_name == nullptr; i++ ) {
                ASR::symbol_t* proc = ASRUtils::symbol_get_past_external(procs[i]);
                switch( proc->type ) {
                    case ASR::symbolType::Function: {
                        a_name = import_defined_io_procedure(read_write, proc, item, arg_type,
                            al, curr_scope, current_function_dependencies,
                            current_module_dependencies, sym, loc, expr_dt, err, nullptr,
                            nullptr, a_original_name,
                            is_type_bound_generic(sym) ? nullptr : procs[i]);
                        break;
                    }
                    case ASR::symbolType::StructMethodDeclaration: {
                        ASR::StructMethodDeclaration_t* class_proc = ASR::down_cast<ASR::StructMethodDeclaration_t>(proc);
                        ASR::symbol_t* proc_func = ASRUtils::symbol_get_past_external(class_proc->m_proc);
                        a_name = import_defined_io_procedure(read_write, proc_func, item, arg_type,
                            al, curr_scope, current_function_dependencies,
                            current_module_dependencies, proc_func, loc, expr_dt, err,
                            class_proc->m_self_argument, proc, a_original_name);
                        break;
                    }
                    default: {
                        err("Only functions and class procedures can be used for generic read/write statement, found " + std::to_string(proc->type), loc);
                    }
                }
            }
        };
        if (ASR::is_a<ASR::CustomOperator_t>(*orig_sym)) {
            ASR::CustomOperator_t* gen_proc = ASR::down_cast<ASR::CustomOperator_t>(orig_sym);
            process_proc_list(gen_proc->m_procs, gen_proc->n_procs);
        } else if (ASR::is_a<ASR::GenericProcedure_t>(*orig_sym)) {
            ASR::GenericProcedure_t* gen_proc = ASR::down_cast<ASR::GenericProcedure_t>(orig_sym);
            process_proc_list(gen_proc->m_procs, gen_proc->n_procs);
        } else {
            err("Only generic procedures can be used for overloaded read/write statement, found " + std::to_string(orig_sym->type), loc);
        }
    };
    // The generic interface visible in the scope, then the type-bound generic
    // of the item's type.
    ASR::symbol_t* sym = curr_scope->resolve_symbol(read_write);
    if (sym) {
        resolve_generic(sym);
    }
    if (a_name == nullptr && ASR::is_a<ASR::StructType_t>(*arg_type)) {
        ASR::Struct_t* arg_struct = ASR::down_cast<ASR::Struct_t>(ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(item)));
        // The type-bound generic of the item's type, or else the one it
        // inherits from an ancestor, then the scopes around the type.
        for (ASR::Struct_t* s = arg_struct; s != nullptr && a_name == nullptr;
                s = s->m_parent ? ASR::down_cast<ASR::Struct_t>(
                    ASRUtils::symbol_get_past_external(s->m_parent)) : nullptr) {
            sym = s->m_symtab->get_symbol(read_write);
            if (sym) {
                expr_dt = item;
                resolve_generic(sym);
            }
        }
        if (a_name == nullptr) {
            sym = arg_struct->m_symtab->parent->resolve_symbol(read_write);
            if (sym) {
                expr_dt = item;
                resolve_generic(sym);
            }
        }
        if (a_name == nullptr) {
            expr_dt = nullptr;
        }
    }
    return a_name;
}

bool use_overloaded_file_read_write(std::string &read_write, Vec<ASR::expr_t*> args,
                               SymbolTable* curr_scope, ASR::asr_t*& asr,
                               Allocator &al, const Location& loc,
                               SetChar& current_function_dependencies,
                               SetChar& current_module_dependencies,
                               const std::function<void (const std::string &, const Location &)> err) {
    ASR::symbol_t* a_original_name = nullptr;
    ASR::expr_t* expr_dt = nullptr;
    ASR::symbol_t* a_name = resolve_defined_io_procedure(read_write, args[0],
        curr_scope, al, loc, current_function_dependencies,
        current_module_dependencies, err, a_original_name, expr_dt);
    if (a_name == nullptr) {
        return false;
    }
    ASR::Function_t* subrout = ASRUtils::get_function(a_name);
    Vec<ASR::call_arg_t> a_args;
    a_args.reserve(al, 1);
    for (size_t i = 0; i < args.size(); i++) {
        if (i == 0 && (expr_dt != nullptr)) {
            continue;
        }
        ASR::call_arg_t arg;
        arg.loc = args[0]->base.loc;
        arg.m_value = args[i];
        a_args.push_back(al, arg);
    }
    ASRUtils::set_absent_optional_arguments_to_null(a_args, subrout, al, expr_dt);
    ASR::call_arg_t* call_args = a_args.p;
    size_t n_call_args = a_args.n;
    ASRUtils::insert_self_arg(al, a_name, call_args, n_call_args, expr_dt);
    asr = ASRUtils::make_SubroutineCall_t_util(al, loc, a_name, a_original_name,
                                    call_args, n_call_args, expr_dt, nullptr, false);
    return true;
}

bool use_overloaded(ASR::expr_t* left, ASR::expr_t* right,
                    ASR::cmpopType op, std::string& intrinsic_op_name,
                    SymbolTable* curr_scope, ASR::asr_t*& asr,
                    Allocator &al, const Location& loc,
                    SetChar& current_function_dependencies,
                    SetChar& current_module_dependencies,
                    const std::function<void (const std::string &, const Location &)> err,
                    ASR::symbol_t* generic) {
    ASR::ttype_t *left_type = ASRUtils::expr_type(left);
    ASR::ttype_t *right_type = ASRUtils::expr_type(right);
    ASR::Struct_t *left_struct = nullptr, *right_struct = nullptr;

    if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(left_type))) {
        left_struct = ASR::down_cast<ASR::Struct_t>(ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(left)));
    }
    if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(right_type))) {
        right_struct = ASR::down_cast<ASR::Struct_t>(ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(right)));
    }
    bool found = false;
    // Try left_struct first; if not found, try right_struct (for pass(rhs) operators)
    ASR::Struct_t* active_struct = left_struct;
    bool pass_right = false;
    bool op_overloaded_found = is_op_overloaded(op, intrinsic_op_name, curr_scope, left_struct);
    if (!op_overloaded_found && right_struct != nullptr) {
        op_overloaded_found = is_op_overloaded(op, intrinsic_op_name, curr_scope, right_struct);
        if (op_overloaded_found) {
            active_struct = right_struct;
            pass_right = true;
        }
    }
    if (op_overloaded_found) {
        ASR::symbol_t* sym = generic != nullptr ? generic
            : curr_scope->resolve_symbol(intrinsic_op_name);
        ASR::symbol_t* orig_sym = ASRUtils::symbol_get_past_external(sym);
        ASR::symbol_t* orig_sym2 = nullptr;
        if ( active_struct != nullptr) {
            ASR::Struct_t* temp_struct = active_struct;
            while (temp_struct) {
                if (temp_struct->m_symtab->get_symbol(intrinsic_op_name) != nullptr) {
                    orig_sym2 = temp_struct->m_symtab->get_symbol(intrinsic_op_name);
                    break;
                } else if (temp_struct->m_parent) {
                    temp_struct = ASR::down_cast<ASR::Struct_t>(ASRUtils::symbol_get_past_external(temp_struct->m_parent));
                } else {
                    temp_struct = nullptr;
                }
            }
        }
        // We need to compare all functions available (Class Procedures + interface declared)
        Vec<ASR::symbol_t*> op_overloading_procs; op_overloading_procs.reserve(al, 1);
        size_t n_interface_proc = 0;
        // functions that are declared by interface operator(==)
        if (orig_sym) {
            ASR::CustomOperator_t* gen_proc = ASR::down_cast<ASR::CustomOperator_t>(orig_sym);
            for( size_t i = 0; i < gen_proc->n_procs; i++ ) {
                op_overloading_procs.push_back(al, gen_proc->m_procs[i]);
            }
            n_interface_proc = gen_proc->n_procs;
        }
        // functions that are class procedure
        if (orig_sym2) {
            ASR::CustomOperator_t* gen_proc = ASR::down_cast<ASR::CustomOperator_t>(orig_sym2);
            for( size_t i = 0; i < gen_proc->n_procs; i++ ) {
                op_overloading_procs.push_back(al, gen_proc->m_procs[i]);
            }
        }
        for( size_t i = 0; i < op_overloading_procs.size() && !found; i++ ) {
            ASR::symbol_t* proc;
            ASR::symbol_t* orig_proc = ASRUtils::symbol_get_past_external(op_overloading_procs[i]);
            // It may be overridden in the derived class
            ASR::StructMethodDeclaration_t* cp = type_bound_specific_binding(
                op_overloading_procs[i], active_struct);
            if (cp != nullptr) {
                orig_proc = &cp->base;
                proc =  ASRUtils::symbol_get_past_external(cp->m_proc);
            } else {
                proc = ASRUtils::symbol_get_past_external(op_overloading_procs[i]);
            }
            switch(proc->type) {
                case ASR::symbolType::Function: {
                    ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(proc);
                    bool is_elemental = ASRUtils::is_elemental(proc);
                    std::string matched_func_name = "";
                    if( func->n_args == 2 ) {
                        if (operand_matches_dummy(left, func->m_args[0], is_elemental) &&
                            operand_matches_dummy(right, func->m_args[1], is_elemental)) {
                            found = true;
                            Vec<ASR::call_arg_t> a_args;
                            a_args.reserve(al, 1);
                            ASR::call_arg_t left_call_arg, right_call_arg;
                            ASR::expr_t* self_arg = nullptr;
                            if (i < n_interface_proc || pass_right) {
                                // For interface procs or pass(rhs) class procs,
                                // both args go in a_args in proper order
                                left_call_arg.loc = left->base.loc, left_call_arg.m_value = left;
                                a_args.push_back(al, left_call_arg);
                                right_call_arg.loc = right->base.loc, right_call_arg.m_value = right;
                                a_args.push_back(al, right_call_arg);
                            } else {
                                // pass(lhs) or default: self_arg is left, right is the regular argument
                                right_call_arg.loc = right->base.loc, right_call_arg.m_value = right;
                                a_args.push_back(al, right_call_arg);
                            }
                            ASR::symbol_t* a_name = nullptr;
                            if (i < n_interface_proc && !is_type_bound_generic(sym)) {
                                a_name = op_overloading_procs[i];
                            } else if (i >= n_interface_proc && !pass_right) {
                                a_name = import_class_procedure(al, loc, orig_proc, curr_scope);
                                self_arg = left;
                            } else {
                                a_name = import_type_bound_specific(al, curr_scope, proc,
                                    intrinsic_op_name);
                            }
                            matched_func_name = ASRUtils::symbol_name(a_name);
                            ASR::ttype_t *return_type =
                                ASRUtils::elemental_operation_type(al, func,
                                    ASRUtils::get_FunctionType(func)->m_return_var_type,
                                    left, right);
                            if (ASRUtils::symbol_parent_symtab(a_name)->get_counter() != curr_scope->get_counter()) {
                                ADD_ASR_DEPENDENCIES_WITH_NAME(curr_scope, a_name, current_function_dependencies, s2c(al, matched_func_name));
                            }
                            ASRUtils::insert_module_dependency(a_name, al, current_module_dependencies);
                            ASRUtils::set_absent_optional_arguments_to_null(a_args, func, al, self_arg);
                            ASR::call_arg_t* call_args2 = a_args.p;
                            size_t n_call_args2 = a_args.n;
                            ASRUtils::insert_self_arg(al, a_name, call_args2, n_call_args2, self_arg);
                            if (return_type == nullptr) {
                                return_type = ASRUtils::EXPR2VAR(func->m_return_var)->m_type;
                                if (ASR::is_a<ASR::Array_t>(*return_type)) {
                                    ASR::Array_t* arr_t = ASR::down_cast<ASR::Array_t>(return_type);
                                    ASRUtils::ExprStmtDuplicator expr_duplicator(al);
                                    expr_duplicator.allow_procedure_calls = true;
                                    Vec<ASR::call_arg_t> oa_vec;
                                    oa_vec.from_pointer_n_copy(al, call_args2, n_call_args2);
                                    ASRUtils::ReplaceArgVisitor arg_replacer(al, curr_scope, func,
                                        oa_vec, current_function_dependencies, current_module_dependencies);
                                    Vec<ASR::dimension_t> new_dims;
                                    new_dims.reserve(al, arr_t->n_dims);
                                    for (size_t di = 0; di < arr_t->n_dims; di++) {
                                        ASR::dimension_t new_dim;
                                        new_dim.loc = arr_t->m_dims[di].loc;
                                        new_dim.m_start = nullptr;
                                        new_dim.m_length = nullptr;
                                        if (arr_t->m_dims[di].m_start) {
                                            expr_duplicator.success = true;
                                            ASR::expr_t* sc = expr_duplicator.duplicate_expr(arr_t->m_dims[di].m_start);
                                            LCOMPILERS_ASSERT(expr_duplicator.success);
                                            arg_replacer.current_expr = &sc;
                                            arg_replacer.replace_expr(sc);
                                            new_dim.m_start = sc;
                                        }
                                        if (arr_t->m_dims[di].m_length) {
                                            expr_duplicator.success = true;
                                            ASR::expr_t* lc = expr_duplicator.duplicate_expr(arr_t->m_dims[di].m_length);
                                            LCOMPILERS_ASSERT(expr_duplicator.success);
                                            arg_replacer.current_expr = &lc;
                                            arg_replacer.replace_expr(lc);
                                            new_dim.m_length = lc;
                                        }
                                        new_dims.push_back(al, new_dim);
                                    }
                                    ASRUtils::set_function_result_lbounds_to_one(al, new_dims.p, new_dims.size());
                                    bool for_type = true;
                                    for (size_t k = 0; k < new_dims.size(); k++) {
                                        if (new_dims[k].m_length && ASR::is_a<ASR::ArraySize_t>(*new_dims[k].m_length)) {
                                            ASR::ArraySize_t* as_t = ASR::down_cast<ASR::ArraySize_t>(new_dims[k].m_length);
                                            if ((ASR::is_a<ASR::FunctionCall_t>(*as_t->m_v) && ASRUtils::is_allocatable(as_t->m_v)) ||
                                                ASR::is_a<ASR::IntrinsicArrayFunction_t>(*as_t->m_v)) {
                                                for_type = false;
                                                break;
                                            }
                                        }
                                    }
                                    return_type = ASRUtils::make_Array_t_util(
                                        al, loc, arr_t->m_type, new_dims.p, new_dims.size(),
                                        ASR::abiType::Source, false,
                                        ASR::array_physical_typeType::DescriptorArray,
                                        false, false, for_type);
                                }
                            }
                            asr = ASRUtils::make_FunctionCall_t_util(al, loc, a_name, sym,
                                                            call_args2, n_call_args2,
                                                            return_type,
                                                            nullptr, self_arg
                                                            );
                        }
                    }
                    break;
                }
                default: {
                    err("While overloading binary operators only functions can be used",
                                        proc->base.loc);
                }
            }
        }
        // F2023 15.5.5.2p4: an operation that matches no specific of the
        // operator is resolved with the host's operator of the same name.
        ASR::symbol_t* host_sym = (!found && sym != nullptr)
            ? host_generic(sym, intrinsic_op_name, true) : nullptr;
        if (host_sym != nullptr) {
            return use_overloaded(left, right, op, intrinsic_op_name, curr_scope,
                asr, al, loc, current_function_dependencies,
                current_module_dependencies, err, host_sym);
        }
    }
    return found;
}

bool use_overloaded(ASR::expr_t* left, ASR::expr_t* right,
                            ASR::logicalbinopType op, std::string& intrinsic_op_name,
                            SymbolTable* curr_scope, ASR::asr_t*& asr,
                            Allocator& al, const Location& loc,
                            SetChar& current_function_dependencies,
                            SetChar& current_module_dependencies,
                            const std::function<void(const std::string&, const Location&)> err,
                            ASR::symbol_t* generic) {
    bool found = false;
    ASR::symbol_t* left_sym = type_bound_generic(left, intrinsic_op_name);
    ASR::symbol_t* right_sym = type_bound_generic(right, intrinsic_op_name);
    if (left_sym != nullptr || right_sym != nullptr
            || is_op_overloaded(op, intrinsic_op_name, curr_scope, nullptr)) {
        ASR::symbol_t* sym = generic != nullptr ? generic
            : curr_scope->resolve_symbol(intrinsic_op_name);
        // F2023 10.1.6.1: the operation can be defined by the interface
        // operator and by the type-bound operators of both operands.
        // Each item is a specific procedure and whether its generic is type-bound.
        std::vector<std::pair<ASR::symbol_t*, bool>> specifics;
        ASR::symbol_t* interface_sym = ASRUtils::symbol_get_past_external(sym);
        for (ASR::symbol_t* operator_sym : {interface_sym, left_sym,
                right_sym == left_sym ? nullptr : right_sym}) {
            if (operator_sym == nullptr) continue;
            ASR::CustomOperator_t* gen_proc = ASR::down_cast<ASR::CustomOperator_t>(operator_sym);
            for (size_t i = 0; i < gen_proc->n_procs; i++) {
                specifics.push_back({gen_proc->m_procs[i],
                    is_type_bound_generic(operator_sym)});
            }
        }
        for (size_t i = 0; i < specifics.size() && !found; i++) {
            auto [specific, is_type_bound] = specifics[i];
            ASR::symbol_t* proc;
            ASR::StructMethodDeclaration_t* cp = type_bound_specific_binding(
                specific, nullptr);
            if (cp != nullptr) {
                proc = ASRUtils::symbol_get_past_external(cp->m_proc);
            } else {
                proc = ASRUtils::symbol_get_past_external(specific);
            }
            switch (proc->type) {
                case ASR::symbolType::Function: {
                    ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(proc);
                    bool is_elemental = ASRUtils::is_elemental(proc);
                    std::string matched_func_name = "";
                    if (func->n_args == 2) {
                        if (operand_matches_dummy(left, func->m_args[0], is_elemental) &&
                            operand_matches_dummy(right, func->m_args[1], is_elemental)) {
                            found = true;
                            Vec<ASR::call_arg_t> a_args;
                            a_args.reserve(al, 2);
                            a_args.push_back(al, ASR::call_arg_t{ left->base.loc, left });
                            a_args.push_back(al, ASR::call_arg_t{ right->base.loc, right });
                            ASR::symbol_t* a_name = nullptr;
                            if (!is_type_bound && cp == nullptr) {
                                a_name = specific;
                            } else {
                                a_name = import_type_bound_specific(al, curr_scope, proc,
                                    intrinsic_op_name);
                            }
                            matched_func_name = ASRUtils::symbol_name(a_name);
                            ASR::ttype_t* return_type = nullptr;
                            ASR::expr_t* first_array_arg =
                                ASRUtils::find_first_array_arg_if_elemental(func, a_args);
                            if (first_array_arg != nullptr) {
                                ASR::dimension_t* array_dims;
                                size_t array_n_dims = ASRUtils::extract_dimensions_from_ttype(
                                    ASRUtils::expr_type(first_array_arg), array_dims);
                                Vec<ASR::dimension_t> new_dims;
                                new_dims.from_pointer_n_copy(al, array_dims, array_n_dims);
                                return_type = ASRUtils::duplicate_type(
                                    al,
                                    ASRUtils::get_FunctionType(func)->m_return_var_type,
                                    &new_dims);
                            } else {
                                return_type = ASRUtils::expr_type(func->m_return_var);
                            }
                            if (ASRUtils::symbol_parent_symtab(a_name)->get_counter()
                                != curr_scope->get_counter()) {
                                ADD_ASR_DEPENDENCIES_WITH_NAME(curr_scope,
                                                               a_name,
                                                               current_function_dependencies,
                                                               s2c(al, matched_func_name));
                            }
                            ASRUtils::insert_module_dependency(
                                a_name, al, current_module_dependencies);
                            ASRUtils::set_absent_optional_arguments_to_null(a_args, func, al);
                            {
                                ASR::FunctionType_t* ftype = ASRUtils::get_FunctionType(func);
                                // An elemental reference with an array argument
                                // has the shape of the argument, set above.
                                if (ftype->m_return_var_type && first_array_arg == nullptr) {
                                    // The bounds of the copy are set below.
                                    return_type = ASRUtils::duplicate_type_mutable(al, ftype->m_return_var_type);
                                    ASR::dimension_t* ret_dims = nullptr;
                                    size_t n_ret_dims = ASRUtils::extract_dimensions_from_ttype(return_type, ret_dims);
                                     if (n_ret_dims > 0) {
                                        // Keep whichever 'r' initialization is currently there, for example:
                                        ReplaceFunctionParamWithArg r(al, a_args.p, a_args.n); // OR call_args1, n_call_args1

                                        // 1. Initialize the caller's duplicator OUTSIDE the loop
                                        ASRUtils::ExprStmtDuplicator caller_dup(al);
                                        caller_dup.allow_procedure_calls = true;
                                        caller_dup.success = true;

                                     for (size_t di = 0; di < n_ret_dims; di++) {
                                         if (ret_dims[di].m_length) {
                                            // 2. Extract and safely duplicate m_length
                                            ASR::expr_t* replaced_length = r.replace_FunctionParam_with_arg(ret_dims[di].m_length);
                                            ret_dims[di].m_length = (replaced_length == ret_dims[di].m_length) ? caller_dup.duplicate_expr(replaced_length) : replaced_length;
                                         }
        
                                         if (ret_dims[di].m_start) {
                                            // 3. Extract and safely duplicate m_start
                                            ASR::expr_t* replaced_start = r.replace_FunctionParam_with_arg(ret_dims[di].m_start);
                                            ret_dims[di].m_start = (replaced_start == ret_dims[di].m_start) ? caller_dup.duplicate_expr(replaced_start) : replaced_start;
                                         }
                                        }
                                        ASRUtils::set_function_result_lbounds_to_one(al, ret_dims, n_ret_dims);
                                     }
                                    return_type = ASR::intern_ttype_tree(al, return_type);
                                }
                            }
                            asr = ASRUtils::make_FunctionCall_t_util(
                                al, loc, a_name, is_type_bound ? nullptr : sym, a_args.p, 2, return_type, nullptr, nullptr);
                        }
                    }
                    break;
                }
                default: {
                    err("Only functions can be used to overload logical binary operators",
                        proc->base.loc);
                }
            }
        }
        // F2023 15.5.5.2p4: an operation that matches no specific of the
        // operator is resolved with the host's operator of the same name.
        ASR::symbol_t* host_sym = (!found && sym != nullptr)
            ? host_generic(sym, intrinsic_op_name, true) : nullptr;
        if (host_sym != nullptr) {
            return use_overloaded(left, right, op, intrinsic_op_name, curr_scope,
                asr, al, loc, current_function_dependencies,
                current_module_dependencies, err, host_sym);
        }
    }
    return found;
}

bool is_op_overloaded(ASR::cmpopType op, std::string& intrinsic_op_name,
                      SymbolTable* curr_scope, ASR::Struct_t *left_struct) {
    bool result = true;
    switch(op) {
        case ASR::cmpopType::Eq: {
            if(intrinsic_op_name != "~eq") {
                result = false;
            }
            break;
        }
        case ASR::cmpopType::NotEq: {
            if(intrinsic_op_name != "~noteq") {
                result = false;
            }
            break;
        }
        case ASR::cmpopType::Lt: {
            if(intrinsic_op_name != "~lt") {
                result = false;
            }
            break;
        }
        case ASR::cmpopType::LtE: {
            if(intrinsic_op_name != "~lte") {
                result = false;
            }
            break;
        }
        case ASR::cmpopType::Gt: {
            if(intrinsic_op_name != "~gt") {
                result = false;
            }
            break;
        }
        case ASR::cmpopType::GtE: {
            if(intrinsic_op_name != "~gte") {
                result = false;
            }
            break;
        }
    }
    if( result && curr_scope->resolve_symbol(intrinsic_op_name) == nullptr ) {
        bool is_op_in_scope = false;
        ASR::Struct_t* temp_struct = left_struct;
        while (temp_struct) {
            // Try to resolve intrinsic_op_name till its last ancestor
            if (temp_struct->m_symtab->get_symbol(
                intrinsic_op_name) != nullptr) {
                is_op_in_scope = true;
                break;
            } else if (temp_struct->m_parent) {
                temp_struct = ASR::down_cast<ASR::Struct_t>(ASRUtils::symbol_get_past_external(temp_struct->m_parent));
            } else {
                temp_struct = nullptr;
            }
        }
        if (is_op_in_scope) {
            result = true;
        } else {
            result = false;
        }
    }

    return result;
}

bool is_op_overloaded(ASR::logicalbinopType op, std::string& intrinsic_op_name,
                      SymbolTable* curr_scope, ASR::Struct_t* left_struct) {
    bool result = true;
    switch (op) {
        case ASR::logicalbinopType::And: {
            if (intrinsic_op_name != "~and") {
                result = false;
            }
            break;
        }
        case ASR::logicalbinopType::Or: {
            if (intrinsic_op_name != "~or") {
                result = false;
            }
            break;
        }
        case ASR::logicalbinopType::Xor: {
            if (intrinsic_op_name != "~xor") {
                result = false;
            }
            break;
        }
        case ASR::logicalbinopType::NEqv: {
            if (intrinsic_op_name != "~neqv") {
                result = false;
            }
            break;
        }
        case ASR::logicalbinopType::Eqv: {
            if (intrinsic_op_name != "~eqv") {
                result = false;
            }
            break;
        }
        default: {
            result = false;
            break;
        }
    }

    if (result && curr_scope->resolve_symbol(intrinsic_op_name) == nullptr) {
        if (left_struct != nullptr) {
            ASR::Struct_t* temp_struct = left_struct;
            result = false;
            while (temp_struct) {
                if (temp_struct->m_symtab->resolve_symbol(intrinsic_op_name) != nullptr) {
                    result = true;
                    break;
                } else if (temp_struct->m_parent) {
                    temp_struct = ASR::down_cast<ASR::Struct_t>(ASRUtils::symbol_get_past_external(temp_struct->m_parent));
                } else {
                    temp_struct = nullptr;
                }
            }
        } else {
            result = false;
        }
    }

    return result;
}

template <typename T>
bool argument_types_match(const Vec<ASR::call_arg_t>& args,
        const T &sub, const pending_implicit_dummy_fn* pending_dummy) {
    if (args.size() <= sub.n_args) {
        size_t i;
        for (i = 0; i < args.size(); i++) {
            ASR::symbol_t* sub_arg_sym = symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(sub.m_args[i])->m_v
            );
            if (ASR::is_a<ASR::Variable_t>(*sub_arg_sym)) {
                ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sub_arg_sym);
                if (args[i].m_value == nullptr &&
                    v->m_presence == ASR::presenceType::Optional) {
                    // If it's optional and argument is empty
                    // continue to next argument.
                    continue;
                }
                if (args[i].m_value == nullptr) {
                    // Required argument is not provided — overload doesn't match.
                    return false;
                }
                ASR::ttype_t *arg1 = ASRUtils::expr_type(args[i].m_value);
                ASR::ttype_t *arg2 = v->m_type;

                // The dummy is still declared with a data type. It is a
                // procedure because its body references it as a function,
                // which has not been visited yet. A procedure actual matches
                // when its result type is that data type.
                if (pending_dummy && *pending_dummy && (*pending_dummy)(v)) {
                    ASR::ttype_t* formal_type =
                        ASRUtils::type_get_past_allocatable_pointer(arg2);
                    if (!ASR::is_a<ASR::FunctionType_t>(*formal_type)) {
                        ASR::ttype_t* actual_type =
                            ASRUtils::type_get_past_allocatable_pointer(arg1);
                        if (!ASR::is_a<ASR::FunctionType_t>(*actual_type)) {
                            return false;
                        }
                        ASR::ttype_t* actual_result =
                            ASR::down_cast<ASR::FunctionType_t>(actual_type)
                                ->m_return_var_type;
                        if (actual_result == nullptr || !types_equal(
                                actual_result, formal_type, nullptr, nullptr, true)) {
                            return false;
                        }
                        continue;
                    }
                }

                // ALLOCATABLE versus POINTER is part of the specific match
                // (F2018 15.5.2.5 and 15.5.2.7). An allocatable dummy takes
                // only an allocatable actual. A pointer dummy takes only a
                // pointer actual, except INTENT(IN), which may also be
                // associated with a nonpointer that is a valid target
                // (the TARGET attribute, including on the base of an array
                // section). A bare allocatable is not a target.
                // types_equal strips both wrappers, so without this a pointer
                // actual matches an allocatable specific listed first. An
                // INTENT(IN) pointer and an allocatable dummy are not
                // distinguishable, so that generic is rejected at its
                // declaration rather than resolved here.
                if ((ASRUtils::is_allocatable(arg2) && !ASRUtils::is_allocatable(arg1)) ||
                        (ASRUtils::is_pointer(arg2) && !ASRUtils::is_pointer(arg1)
                            && (v->m_intent != ASR::intentType::In
                                || !ASRUtils::is_valid_pointer_assignment_target(
                                    args[i].m_value)))) {
                    return false;
                }

                // Check if formal argument is an implicit interface procedure (e.g. procedure() :: f)
                // If it is, it accepts any explicit interface procedure as actual argument.
                if (v->m_type_declaration && ASR::is_a<ASR::FunctionType_t>(*arg1)) {
                    ASR::symbol_t* type_decl = ASRUtils::symbol_get_past_external(v->m_type_declaration);
                    if (ASR::is_a<ASR::Function_t>(*type_decl)) {
                        std::string decl_name = ASR::down_cast<ASR::Function_t>(type_decl)->m_name;
                        if (decl_name.find("__") == 0 && decl_name.find("_iface_implicit") != std::string::npos) {
                            continue;
                        }
                    }
                }

                // A procedure declared `external` with no interface (e.g.
                // `external :: f`) has an unknown signature, so it matches any
                // explicit interface formal argument, and vice versa.
                if (ASR::is_a<ASR::FunctionType_t>(*arg1) && ASR::is_a<ASR::FunctionType_t>(*arg2)) {
                    ASR::FunctionType_t* arg1_func_type = ASR::down_cast<ASR::FunctionType_t>(arg1);
                    ASR::FunctionType_t* arg2_func_type = ASR::down_cast<ASR::FunctionType_t>(arg2);
                    if (ASRUtils::is_bare_implicit_interface(*arg1_func_type) ||
                        ASRUtils::is_bare_implicit_interface(*arg2_func_type)) {
                        continue;
                    }
                }

                ASR::symbol_t* s1 = nullptr;
                ASR::symbol_t* s2 = nullptr;
                ASR::ttype_t* arg2_ext = ASRUtils::extract_type(arg2);
                bool is_elemental = ASRUtils::get_FunctionType(sub)->m_elemental;
                if (v->m_ignore_tkr != nullptr) {
                    if (!ASRUtils::check_ignore_tkr_type_match(
                            arg1, arg2, *v->m_ignore_tkr,
                            args[i].m_value, sub.m_args[i])) {
                        return false;
                    }
                    if (!v->m_ignore_tkr->m_rank && !is_elemental &&
                            !ASRUtils::is_assumed_rank_array(arg2)) {
                        bool actual_is_arr = ASRUtils::is_array(arg1);
                        bool formal_is_arr = ASRUtils::is_array(arg2);
                        if (actual_is_arr && !formal_is_arr) {
                            return false;
                        }
                        if (!actual_is_arr && formal_is_arr) {
                            bool char_seq_assoc = ASRUtils::is_character(*arg1) &&
                                ASRUtils::is_character(*arg2) &&
                                !ASRUtils::is_descriptor_dummy_for_ignore_tkr(v);
                            if (!char_seq_assoc) {
                                return false;
                            }
                        } else if (actual_is_arr && formal_is_arr) {
                            if (ASRUtils::extract_n_dims_from_ttype(arg1) !=
                                    ASRUtils::extract_n_dims_from_ttype(arg2)) {
                                return false;
                            }
                        }
                    }
                    continue;
                }
                if (ASR::is_a<ASR::StructType_t>(*arg2_ext)) {
                    if ((ASRUtils::is_allocatable(arg2) && !ASRUtils::is_allocatable(arg1)) ||
                            (ASRUtils::is_array(arg2) && !ASRUtils::is_array(arg1) && !ASRUtils::is_assumed_rank_array(arg2)) ||
                            (!is_elemental && !ASRUtils::is_array(arg2) && ASRUtils::is_array(arg1))) {
                        return false;
                    }
                    if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(arg1)) || ASRUtils::is_class_type(ASRUtils::extract_type(arg1))) {
                        s1 = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(args[i].m_value));
                    }
                    s2 = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(sub.m_args[i]));
                }
                if (s1 && s2) {
                    bool is_arg_class = ASRUtils::is_class_type(arg2_ext);
                    if (!is_arg_class) {     // if argument is c_struct we need exact matching types
                        if (s1 != s2) {
                            return false;
                        }
                    } else if (!ASRUtils::check_class_assignment_compatibility(s2, s1)) {
                        return false;
                    }
                    if (!is_elemental) {
                        int rank1 = ASRUtils::extract_n_dims_from_ttype(arg1);
                        int rank2 = ASRUtils::extract_n_dims_from_ttype(arg2);
                        if (rank1 != rank2
                                && !ASRUtils::is_assumed_rank_array(arg2)) {
                            return false;
                        }
                    }
                } else {
                    if (!types_equal(arg1, arg2, args[i].m_value, sub.m_args[i], !ASRUtils::get_FunctionType(sub)->m_elemental)) {
                        return false;
                    }
                }
            } else if (ASR::is_a<ASR::Function_t>(*sub_arg_sym)) {
                if (args[i].m_value == nullptr) {
                    // Required procedure argument is not provided — overload doesn't match.
                    return false;
                }
                ASR::Function_t* f = ASR::down_cast<ASR::Function_t>(sub_arg_sym);

                ASR::ttype_t *arg1 = ASRUtils::expr_type(args[i].m_value);
                ASR::ttype_t *arg2 = f->m_function_signature;
                // A procedure pointer actual has the type
                // Pointer(FunctionType); compare its target's signature.
                ASR::ttype_t *arg1_proc = ASRUtils::type_get_past_pointer(arg1);

                // A procedure declared `external` with no interface (e.g.
                // `external :: f`) has an unknown signature, so it matches any
                // explicit interface formal argument.
                if (ASR::is_a<ASR::FunctionType_t>(*arg1_proc) && ASR::is_a<ASR::FunctionType_t>(*arg2)) {
                    ASR::FunctionType_t* arg1_func_type = ASR::down_cast<ASR::FunctionType_t>(arg1_proc);
                    if (ASRUtils::is_bare_implicit_interface(*arg1_func_type)) {
                        continue;
                    }
                    // A formal procedure with an implicit interface (e.g.
                    // `external :: f` or `real(8), external :: f`) has no
                    // argument list to compare. Only its result type may be
                    // known: a typed formal is a function, so the actual must
                    // be a function with the same result type.
                    ASR::FunctionType_t* arg2_func_type = ASR::down_cast<ASR::FunctionType_t>(arg2);
                    if (ASRUtils::is_bare_implicit_interface(*arg2_func_type)) {
                        ASR::ttype_t* actual_result = arg1_func_type->m_return_var_type;
                        ASR::ttype_t* formal_result = arg2_func_type->m_return_var_type;
                        if (formal_result && (actual_result == nullptr ||
                                !types_equal(actual_result, formal_result,
                                    nullptr, nullptr, true))) {
                            return false;
                        }
                        continue;
                    }
                }

                Allocator al(512);
                if (!types_equal(arg1, arg2, args[i].m_value,
                    ASRUtils::get_expr_from_sym(al, &f->base), false)) {
                    return false;
                }
            }
        }
        for( ; i < sub.n_args; i++ ) {
            ASR::symbol_t* sub_arg_sym = symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(sub.m_args[i])->m_v);
            if (ASR::is_a<ASR::Variable_t>(*sub_arg_sym)) {
                ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sub_arg_sym);
                if (v->m_presence != ASR::presenceType::Optional) {
                    return false;
                }
            } else if (ASR::is_a<ASR::Function_t>(*sub_arg_sym)) {
                return false;
            }
        }
        return true;
    } else {
        return false;
    }
}

bool select_func_subrout(const ASR::symbol_t* proc, const Vec<ASR::call_arg_t>& args,
                         Location& loc, const std::function<void (const std::string &, const Location &)> err,
                         const pending_implicit_dummy_fn* pending_dummy) {
    bool result = false;
    proc = ASRUtils::symbol_get_past_external(proc);
    if (ASR::is_a<ASR::StructMethodDeclaration_t>(*proc)) {
        proc = ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::StructMethodDeclaration_t>(proc)->m_proc);
    }
    if (ASR::is_a<ASR::Function_t>(*proc)) {
        ASR::Function_t *fn
            = ASR::down_cast<ASR::Function_t>(proc);
        if (argument_types_match(args, *fn, pending_dummy)) {
            result = true;
        }
    } else {
        err("Only Subroutine and Function supported in generic procedure", loc);
    }
    return result;
}

bool select_type_bound_proc(ASR::symbol_t* method, const Vec<ASR::call_arg_t>& args,
                            Location& loc, const std::function<void (const std::string &, const Location &)> err,
                            const pending_implicit_dummy_fn* pending_dummy) {
    ASR::StructMethodDeclaration_t* clss_fn = ASR::down_cast<ASR::StructMethodDeclaration_t>(
        ASRUtils::symbol_get_past_external(method));
    const ASR::symbol_t* proc = ASRUtils::symbol_get_past_external(clss_fn->m_proc);
    if (args.n == 0) {
        return select_func_subrout(proc, args, loc, err, pending_dummy);
    }
    if (clss_fn->m_is_nopass) {
        Vec<ASR::call_arg_t> args_no_dt;
        args_no_dt.from_pointer_n(args.p + 1, args.n - 1);
        return select_func_subrout(proc, args_no_dt, loc, err, pending_dummy);
    }
    size_t pass_idx = ASR::is_a<ASR::Function_t>(*proc) ? get_pass_arg_index(method) : 0;
    if (pass_idx == 0) {
        return select_func_subrout(proc, args, loc, err, pending_dummy);
    }
    // The dummies that precede the passed-object dummy and have no actual
    // are absent: they match only if they are optional.
    std::vector<ASR::call_arg_t> reordered(args.p + 1, args.p + args.n);
    ASR::call_arg_t absent = args[0];
    absent.m_value = nullptr;
    if (reordered.size() < pass_idx) reordered.resize(pass_idx, absent);
    reordered.insert(reordered.begin() + pass_idx, args[0]);
    Vec<ASR::call_arg_t> args_reordered;
    args_reordered.from_pointer_n(reordered.data(), reordered.size());
    return select_func_subrout(proc, args_reordered, loc, err, pending_dummy);
}

ASR::asr_t* symbol_resolve_external_generic_procedure_without_eval(
            const Location &loc,
            ASR::symbol_t *v, Vec<ASR::call_arg_t>& args,
            SymbolTable* current_scope, Allocator& al,
            const std::function<void (const std::string &, const Location &)> err) {
    ASR::ExternalSymbol_t *p = ASR::down_cast<ASR::ExternalSymbol_t>(v);
    ASR::symbol_t *f2 = ASR::down_cast<ASR::ExternalSymbol_t>(v)->m_external;
    ASR::GenericProcedure_t *g = ASR::down_cast<ASR::GenericProcedure_t>(f2);
    int idx = select_generic_procedure(args, *g, loc, err);
    if (idx < 0) {
        return nullptr;
    }
    ASR::symbol_t *final_sym = g->m_procs[idx];
    ASR::symbol_t *final_sym_unwrapped = ASRUtils::symbol_get_past_external(final_sym);
    if (ASR::is_a<ASR::StructMethodDeclaration_t>(*final_sym_unwrapped)) {
        // Import class procedures into the current scope so call symbols stay local.
        final_sym = ASRUtils::import_class_procedure(al, loc, final_sym_unwrapped, current_scope);
    }

    if (ASRUtils::symbol_parent_symtab(final_sym)->get_counter() != current_scope->get_counter()) {
        // Create a local ExternalSymbol for non-local specific procedures.
        ASR::symbol_t *final_sym_past_ext = ASRUtils::symbol_get_past_external(final_sym);
        std::string local_sym = std::string(p->m_name) + "@"
            + ASRUtils::symbol_name(final_sym_past_ext);
        if (current_scope->get_symbol(local_sym) == nullptr) {
            ASR::symbol_t *owner_sym = ASRUtils::get_asr_owner(final_sym_past_ext);
            Str name;
            name.from_str(al, local_sym);
            ASR::asr_t *sub = ASR::make_ExternalSymbol_t(
                al, g->base.base.loc,
                current_scope,
                name.c_str(al),
                final_sym_past_ext,
                s2c(al, ASRUtils::symbol_name(owner_sym)), nullptr, 0,
                s2c(al, ASRUtils::symbol_name(final_sym_past_ext)),
                ASR::accessType::Private
            );
            current_scope->add_symbol(local_sym, ASR::down_cast<ASR::symbol_t>(sub));
        }
        final_sym = current_scope->get_symbol(local_sym);
    }

    ASR::symbol_t *called_proc = ASRUtils::symbol_get_past_external(final_sym);
    if (ASR::is_a<ASR::StructMethodDeclaration_t>(*called_proc)) {
        called_proc = ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::StructMethodDeclaration_t>(called_proc)->m_proc);
    }
    if (!ASR::is_a<ASR::Function_t>(*called_proc)) {
        err("Only Subroutine and Function supported in generic procedure", loc);
        return nullptr;
    }

    ASR::Function_t *func = ASR::down_cast<ASR::Function_t>(called_proc);
    bool is_subroutine = func->m_return_var == nullptr;
    ASR::ttype_t *return_type = nullptr;
    if (func->m_return_var) {
        if( ASRUtils::get_FunctionType(func)->m_elemental &&
            func->n_args >= 1 &&
            ASRUtils::is_array(ASRUtils::expr_type(args[0].m_value)) ) {
            ASR::dimension_t* array_dims;
            size_t array_n_dims = ASRUtils::extract_dimensions_from_ttype(
            ASRUtils::expr_type(args[0].m_value), array_dims);
            Vec<ASR::dimension_t> new_dims;
            new_dims.from_pointer_n_copy(al, array_dims, array_n_dims);
            return_type = ASRUtils::duplicate_type(al,
                            ASRUtils::get_FunctionType(func)->m_return_var_type,
                            &new_dims);
        } else {
            return_type = ASRUtils::EXPR2VAR(func->m_return_var)->m_type;
        }
    }
    // ASRUtils::insert_module_dependency(v, al, current_module_dependencies);
    if( is_subroutine ) {
        ASRUtils::set_absent_optional_arguments_to_null(args, func, al);
        return ASRUtils::make_SubroutineCall_t_util(al, loc, final_sym,
                                        v, args.p, args.size(),
                                        nullptr, nullptr, false);
    } else {
        ASRUtils::set_absent_optional_arguments_to_null(args, func, al);
        return ASRUtils::make_FunctionCall_t_util(al, loc, final_sym,
                                        v, args.p, args.size(),
                                        return_type,
                                        nullptr, nullptr
                                        );
    }
}

ASR::asr_t* make_Cast_t_value(Allocator &al, const Location &a_loc,
            ASR::expr_t* a_arg, ASR::cast_kindType a_kind, ASR::ttype_t* a_type) {

    ASR::expr_t* value = nullptr;

    // Only a scalar constant is folded here; the cast of an array constant
    // is left without a value.
    if (ASRUtils::expr_value(a_arg) &&
            !ASR::is_a<ASR::ArrayConstant_t>(*ASRUtils::expr_value(a_arg))) {
        // calculate value
        if (a_kind == ASR::cast_kindType::RealToInteger) {
            ASR::RealConstant_t* rc = ASR::down_cast<ASR::RealConstant_t>(
                        ASRUtils::expr_value(a_arg));
            int src_kind = ASRUtils::extract_kind_from_ttype_t(rc->m_type);
            int dest_kind = ASRUtils::extract_kind_from_ttype_t(a_type);
            if (dest_kind == 16) {
                lf_int128 v128 = src_kind == 16
                    ? lf_i128_from_f128(ASRUtils::real_constant_get_r16(rc))
                    : src_kind == 10
                    ? lf_i128_from_ld(ASRUtils::real_constant_get_r10(rc))
                    : src_kind == 4
                    ? lf_i128_from_f32(static_cast<float>(rc->m_r))
                    : lf_i128_from_f64(rc->m_r);
                value = ASRUtils::make_IntegerConstant_i16(al, a_loc, v128, a_type);
            } else if (src_kind != 16) {
                int64_t v = src_kind == 10
                    ? static_cast<int64_t>(ASRUtils::real_constant_get_r10(rc))
                    : static_cast<int64_t>(rc->m_r);
                value = ASR::down_cast<ASR::expr_t>(
                        ASR::make_IntegerConstant_t(al, a_loc, v, a_type));
            }
        } else if (a_kind == ASR::cast_kindType::RealToReal) {
            ASR::RealConstant_t* rc = ASR::down_cast<ASR::RealConstant_t>(
                       ASRUtils::expr_value(a_arg));
            int src_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(a_arg));
            int dest_kind = ASRUtils::extract_kind_from_ttype_t(a_type);
            // kind=16 m_r is a pointer payload (see
            // real_constant_get_r16_bytes), never a double: read it with
            // real_constant_get_r16 and build kind=16 results with
            // make_RealConstant_r16. kind=10 m_r is a pointer to the long
            // double bytes, read with real_constant_get_r10.
            if (src_kind == 16 && dest_kind == 16) {
                value = ASRUtils::make_RealConstant_r16(al, a_loc,
                    ASRUtils::real_constant_get_r16(rc), a_type);
            } else if (src_kind == 16) {
                // real(4) is not folded: going through a double would round
                // twice.
                lf_float128 v = ASRUtils::real_constant_get_r16(rc);
                if (dest_kind == 10) {
                    value = ASRUtils::make_RealConstant_r10(al, a_loc,
                        _lfortran_f128_to_long_double(v), a_type);
                } else if (dest_kind == 8) {
                    value = ASRUtils::make_RealConstant_util(al, a_loc,
                        _lfortran_f128_to_double(v), a_type);
                }
            } else if (dest_kind == 16) {
                value = ASRUtils::make_RealConstant_r16(al, a_loc, src_kind == 10
                    ? _lfortran_f128_from_long_double(ASRUtils::real_constant_get_r10(rc))
                    : _lfortran_f128_from_double(rc->m_r), a_type);
            } else if (src_kind == 10) {
                // Rounded once, not through double for real(4)
                value = ASRUtils::make_RealConstant_from_r10(al, a_loc,
                    ASRUtils::real_constant_get_r10(rc), a_type);
            } else {
                value = ASRUtils::make_RealConstant_util(al, a_loc, rc->m_r, a_type);
            }
        } else if (a_kind == ASR::cast_kindType::RealToComplex) {
            ASR::RealConstant_t* rc = ASR::down_cast<ASR::RealConstant_t>(
                                  ASRUtils::expr_value(a_arg));
            int src_kind = ASRUtils::extract_kind_from_ttype_t(rc->m_type);
            int dest_kind = ASRUtils::extract_kind_from_ttype_t(a_type);
            if (dest_kind == 10) {
                // A complex(10) constant is a ComplexConstructor
                value = make_wide_complex_from_real(al, a_loc, &rc->base, a_type);
            } else if (src_kind == 10 && dest_kind == 16) {
                value = ASRUtils::make_ComplexConstant_r16(al, a_loc,
                    _lfortran_f128_from_long_double(ASRUtils::real_constant_get_r10(rc)),
                    _lfortran_f128_from_double(0.0), a_type);
            } else if (src_kind == 16 && dest_kind == 16) {
                value = ASRUtils::make_ComplexConstant_r16(al, a_loc,
                    ASRUtils::real_constant_get_r16(rc), _lfortran_f128_from_double(0.0), a_type);
            } else if (src_kind != 16) {
                double re = src_kind == 10
                    ? ASRUtils::real_constant_get_r10(rc) : rc->m_r;
                value = ASR::down_cast<ASR::expr_t>(ASRUtils::make_ComplexConstant_util(
                            al, a_loc, re, 0, a_type));
            }
        } else if (a_kind == ASR::cast_kindType::IntegerToReal) {
            // TODO: Clashes with the pow functions
            ASR::IntegerConstant_t* ic = ASR::down_cast<ASR::IntegerConstant_t>(ASRUtils::expr_value(a_arg));
            int src_kind = ASRUtils::extract_kind_from_ttype_t(ic->m_type);
            int dest_kind = ASRUtils::extract_kind_from_ttype_t(a_type);
            if (src_kind == 16) {
                lf_int128 v128 = ASRUtils::int128_constant_get(ic);
                if (dest_kind == 10) {
                    value = ASRUtils::make_RealConstant_r10(al, a_loc,
                        lf_i128_to_ld(v128), a_type);
                } else if (dest_kind == 16) {
                    value = ASRUtils::make_RealConstant_r16(al, a_loc,
                        lf_i128_to_f128(v128), a_type);
                } else if (dest_kind == 4) {
                    value = ASR::down_cast<ASR::expr_t>(ASR::make_RealConstant_t(al, a_loc,
                        static_cast<double>(lf_i128_to_f32(v128)), a_type));
                } else {
                    value = ASR::down_cast<ASR::expr_t>(ASR::make_RealConstant_t(al, a_loc,
                        lf_i128_to_f64(v128), a_type));
                }
            } else {
                int64_t int_value = ic->m_n;
                if (dest_kind == 10) {
                    value = ASRUtils::make_RealConstant_r10(al, a_loc,
                        (long double)int_value, a_type);
                } else if (dest_kind != 16) {
                    value = ASRUtils::make_RealConstant_util(al, a_loc,
                        ASRUtils::int64_to_kind_double(int_value, dest_kind), a_type);
                } else {
                    // int -> real(16) is always exact for int64; build the binary128
                    // bytes directly on the arena and pack them into m_r.
                    value = ASRUtils::make_RealConstant_r16(al, a_loc,
                        _lfortran_f128_from_int64(int_value), a_type);
                }
            }
        } else if (a_kind == ASR::cast_kindType::IntegerToComplex) {
            ASR::IntegerConstant_t* ic = ASR::down_cast<ASR::IntegerConstant_t>(
                                ASRUtils::expr_value(a_arg));
            int src_kind = ASRUtils::extract_kind_from_ttype_t(ic->m_type);
            int dest_kind = ASRUtils::extract_kind_from_ttype_t(a_type);
            if (src_kind == 16) {
                lf_int128 v128 = ASRUtils::int128_constant_get(ic);
                if (dest_kind == 10) {
                    value = ASRUtils::make_ComplexConstant_r10(al, a_loc,
                        std::complex<long double>(lf_i128_to_ld(v128), 0.0L), a_type);
                } else if (dest_kind == 16) {
                    value = ASRUtils::make_ComplexConstant_r16(al, a_loc,
                        lf_i128_to_f128(v128), _lfortran_f128_from_double(0.0), a_type);
                } else if (dest_kind == 4) {
                    value = ASR::down_cast<ASR::expr_t>(ASRUtils::make_ComplexConstant_util(al, a_loc,
                        static_cast<double>(lf_i128_to_f32(v128)), 0, a_type));
                } else {
                    value = ASR::down_cast<ASR::expr_t>(ASRUtils::make_ComplexConstant_util(al, a_loc,
                        lf_i128_to_f64(v128), 0, a_type));
                }
            } else if (dest_kind == 10) {
                value = make_wide_complex_from_integer(al, a_loc, ic->m_n, a_type);
            } else if (dest_kind == 16) {
                value = ASRUtils::make_ComplexConstant_r16(al, a_loc,
                    _lfortran_f128_from_int64(ic->m_n), _lfortran_f128_from_double(0.0), a_type);
            } else {
                value = ASR::down_cast<ASR::expr_t>(ASRUtils::make_ComplexConstant_util(al, a_loc,
                            ASRUtils::int64_to_kind_double(ic->m_n, dest_kind), 0, a_type));
            }
        } else if (a_kind == ASR::cast_kindType::IntegerToInteger) {
            ASR::expr_t* arg_val = ASRUtils::expr_value(a_arg);
            int dest_kind = ASRUtils::extract_kind_from_ttype_t(a_type);
            if (dest_kind == 16) {
                value = ASRUtils::make_IntegerConstant_i16(al, a_loc,
                    ASRUtils::extract_int128_value(arg_val), a_type);
            } else {
                int64_t int_value = lf_i128_to_i64(ASRUtils::extract_int128_value(arg_val));
                value = ASR::down_cast<ASR::expr_t>(ASR::make_IntegerConstant_t(al, a_loc, int_value, a_type));
            }
        } else if (a_kind == ASR::cast_kindType::IntegerToUnsignedInteger) {
            int64_t int_value = lf_i128_to_i64(ASRUtils::extract_int128_value(
                                ASRUtils::expr_value(a_arg)));
            value = ASR::down_cast<ASR::expr_t>(ASR::make_UnsignedIntegerConstant_t(al, a_loc, int_value, a_type));
        } else if (a_kind == ASR::cast_kindType::UnsignedIntegerToInteger) {
            uint64_t u_value = ASR::down_cast<ASR::UnsignedIntegerConstant_t>(
                                ASRUtils::expr_value(a_arg))->m_n;
            if (ASRUtils::extract_kind_from_ttype_t(a_type) == 16) {
                value = ASRUtils::make_IntegerConstant_i16(al, a_loc,
                    lf_i128_from_u64(u_value), a_type);
            } else {
                value = ASR::down_cast<ASR::expr_t>(ASR::make_IntegerConstant_t(al, a_loc, static_cast<int64_t>(u_value), a_type));
            }
        } else if (a_kind == ASR::cast_kindType::UnsignedIntegerToUnsignedInteger) {
            int64_t int_value = ASR::down_cast<ASR::UnsignedIntegerConstant_t>(
                                ASRUtils::expr_value(a_arg))->m_n;
            value = ASR::down_cast<ASR::expr_t>(ASR::make_UnsignedIntegerConstant_t(al, a_loc, int_value, a_type));
        } else if (a_kind == ASR::cast_kindType::IntegerToLogical) {
            bool b_val = !lf_i128_is_zero(ASRUtils::extract_int128_value(
                                ASRUtils::expr_value(a_arg)));
            value = ASR::down_cast<ASR::expr_t>(ASR::make_LogicalConstant_t(al, a_loc, b_val, a_type));
        } else if (a_kind == ASR::cast_kindType::LogicalToInteger &&
                ASR::is_a<ASR::LogicalConstant_t>(*ASRUtils::expr_value(a_arg))) {
            bool logical_value = ASR::down_cast<ASR::LogicalConstant_t>(
                                ASRUtils::expr_value(a_arg))->m_value;
            value = ASRUtils::make_IntegerConstant_util(al, a_loc, logical_value ? 1 : 0, a_type);
        } else if (a_kind == ASR::cast_kindType::LogicalToLogical &&
                ASR::is_a<ASR::LogicalConstant_t>(*ASRUtils::expr_value(a_arg))) {
            bool logical_value = ASR::down_cast<ASR::LogicalConstant_t>(
                                ASRUtils::expr_value(a_arg))->m_value;
            value = ASR::down_cast<ASR::expr_t>(ASR::make_LogicalConstant_t(al, a_loc, logical_value, a_type));
        } else if (a_kind == ASR::cast_kindType::ComplexToInteger &&
                ASR::is_a<ASR::ComplexConstant_t>(*ASRUtils::expr_value(a_arg))) {
            ASR::ComplexConstant_t* cc = ASR::down_cast<ASR::ComplexConstant_t>(ASRUtils::expr_value(a_arg));
            int dest_kind = ASRUtils::extract_kind_from_ttype_t(a_type);
            if (dest_kind == 16) {
                lf_int128 v128 = ASRUtils::complex_constant_is_r16(cc)
                    ? lf_i128_from_f128(ASRUtils::complex_constant_re_r16(cc))
                    : lf_i128_from_f64(ASRUtils::complex_constant_re(cc));
                value = ASRUtils::make_IntegerConstant_i16(al, a_loc, v128, a_type);
            } else {
                int64_t iv = static_cast<int64_t>(ASRUtils::complex_constant_re(cc));
                value = ASR::down_cast<ASR::expr_t>(ASR::make_IntegerConstant_t(al, a_loc, iv, a_type));
            }
        } else if (a_kind == ASR::cast_kindType::ComplexToComplex ||
                a_kind == ASR::cast_kindType::ComplexToReal) {
            ASR::expr_t* complex_value = ASRUtils::expr_value(a_arg);
            if (ASR::is_a<ASR::ComplexConstructor_t>(*complex_value) ||
                    ASRUtils::extract_kind_from_ttype_t(a_type) == 10) {
                // From or to complex(10), whose constant is a ComplexConstructor
                value = fold_wide_complex_cast(al, a_loc, complex_value, a_kind, a_type);
            } else {
                value = fold_complex_cast(al, a_loc, ASR::down_cast<ASR::ComplexConstant_t>(
                    complex_value), a_kind, a_type);
            }
        } else if (a_kind == ASR::cast_kindType::IntegerToSymbolicExpression) {
            Vec<ASR::expr_t*> args;
            args.reserve(al, 1);
            args.push_back(al, a_arg);
            LCompilers::ASRUtils::create_intrinsic_function create_function =
                LCompilers::ASRUtils::IntrinsicElementalFunctionRegistry::get_create_function("SymbolicInteger");
            diag::Diagnostics diag;
            value = ASR::down_cast<ASR::expr_t>(create_function(al, a_loc, args, diag));
        }
    }

    return ASR::make_Cast_t(al, a_loc, a_arg, a_kind, a_type, value, nullptr);
}

template<typename T>
static T perform_binop(T left_value, T right_value, ASR::binopType op) {
    T result;
    switch (op) {
        case ASR::Add:
            result = left_value + right_value;
            break;
        case ASR::Sub:
            result = left_value - right_value;
            break;
        case ASR::Mul:
            result = left_value * right_value;
            break;
        case ASR::Div:
            result = left_value / right_value;
            break;
        case ASR::Pow:
            result = static_cast<T>(std::pow(left_value, right_value));
            break;
        default:
            LCOMPILERS_ASSERT(false);
            result = 0;
    }
    return result;
}

// `(p, q)/(r, s)` by Smith's algorithm, as the backends lower complex division,
// so that a folded constant equals the value computed at run time.
template<typename T>
static std::complex<T> complex_smith_div(T p, T q, T r, T s) {
    if (std::fabs(r) >= std::fabs(s)) {
        T ratio = s / r;
        T denom = r + s * ratio;
        return std::complex<T>((p + q * ratio) / denom, (q - p * ratio) / denom);
    }
    T ratio = r / s;
    T denom = s + r * ratio;
    return std::complex<T>((p * ratio + q) / denom, (q * ratio - p) / denom);
}

// `x**n` by repeated multiplication (binary exponentiation), with a negative
// `n` giving `1/x**(-n)`: the algorithm of llvm.powi, so that a folded constant
// equals the value computed at run time.
template<typename T>
static T real_integer_pow(T x, int64_t n) {
    uint64_t u = n < 0 ? 0 - static_cast<uint64_t>(n) : static_cast<uint64_t>(n);
    T r = 1;
    while (true) {
        if (u & 1) {
            r *= x;
        }
        u >>= 1;
        if (u == 0) {
            break;
        }
        x *= x;
    }
    return n < 0 ? 1 / r : r;
}

// `(re, im)**n` by repeated multiplication (binary exponentiation), with a
// negative `n` giving `1/(re, im)**(-n)`. The backends compute complex**integer
// with the same algorithm, so that a folded constant equals the value computed
// at run time.
template<typename T>
static std::complex<T> complex_integer_pow(T re, T im, int64_t n) {
    if (n == 0) {
        return std::complex<T>(1, 0);
    }
    auto mul = [](T &p, T &q, T r, T s) {
        T re_ = p*r - q*s;
        T im_ = p*s + q*r;
        p = re_;
        q = im_;
    };
    uint64_t u = n < 0 ? 0 - static_cast<uint64_t>(n) : static_cast<uint64_t>(n);
    T base_re = re, base_im = im;
    while ((u & 1) == 0) {
        mul(base_re, base_im, base_re, base_im);
        u >>= 1;
    }
    T res_re = base_re, res_im = base_im;
    u >>= 1;
    while (u != 0) {
        mul(base_re, base_im, base_re, base_im);
        if (u & 1) {
            mul(res_re, res_im, base_re, base_im);
        }
        u >>= 1;
    }
    if (n < 0) {
        return complex_smith_div<T>(1, 0, res_re, res_im);
    }
    return std::complex<T>(res_re, res_im);
}

ASR::expr_t* fold_binop_constants(Allocator &al, ASR::expr_t* left,
        ASR::expr_t* right, ASR::binopType op, const Location& loc,
        ASR::ttype_t* dest_type, bool &division_by_zero) {
    LCOMPILERS_ASSERT((left != nullptr) && (right != nullptr));
    division_by_zero = false;
    if (ASR::is_a<ASR::RealConstant_t>(*left) && ASR::is_a<ASR::RealConstant_t>(*right)) {
        ASR::RealConstant_t* lc = ASR::down_cast<ASR::RealConstant_t>(left);
        ASR::RealConstant_t* rc = ASR::down_cast<ASR::RealConstant_t>(right);
        if (ASRUtils::extract_kind_from_ttype_t(dest_type) == 16) {
            lf_float128 lv = ASRUtils::real_constant_get_r16(lc);
            lf_float128 rv = ASRUtils::real_constant_get_r16(rc);
            lf_float128 res;
            switch (op) {
                case ASR::Add: res = _lfortran_f128_add(lv, rv); break;
                case ASR::Sub: res = _lfortran_f128_sub(lv, rv); break;
                case ASR::Mul: res = _lfortran_f128_mul(lv, rv); break;
                case ASR::Div: res = _lfortran_f128_div(lv, rv); break;
                case ASR::Pow: res = _lfortran_f128_pow(lv, rv); break;
                default: LCOMPILERS_ASSERT(false); res = lv;
            }
            return ASRUtils::make_RealConstant_r16(al, left->base.loc, res, dest_type);
        } else if (ASRUtils::extract_kind_from_ttype_t(dest_type) == 10) {
            const uint8_t* l_bytes = ASRUtils::real_constant_get_r10_bytes(lc);
            const uint8_t* r_bytes = ASRUtils::real_constant_get_r10_bytes(rc);
            long double lv{}, rv{};
            std::memcpy(&lv, l_bytes, sizeof(long double));
            std::memcpy(&rv, r_bytes, sizeof(long double));
            long double res;
            switch (op) {
                case ASR::Add: res = lv + rv; break;
                case ASR::Sub: res = lv - rv; break;
                case ASR::Mul: res = lv * rv; break;
                case ASR::Div: res = lv / rv; break;
                case ASR::Pow: res = std::pow(lv, rv); break;
                default: LCOMPILERS_ASSERT(false); res = lv;
            }
            return ASRUtils::make_RealConstant_r10(al, left->base.loc, res, dest_type);
        }
        if (ASRUtils::extract_kind_from_ttype_t(dest_type) == 4) {
            // Evaluate in single precision, as the program would.
            float left_value = static_cast<float>(lc->m_r);
            float right_value = static_cast<float>(rc->m_r);
            float result = perform_binop(left_value, right_value, op);
            return ASRUtils::EXPR(ASR::make_RealConstant_t(al, left->base.loc,
                result, dest_type));
        }
        double left_value = lc->m_r;
        double right_value = rc->m_r;
        return ASRUtils::EXPR(ASR::make_RealConstant_t(al, left->base.loc,
        perform_binop(left_value, right_value, op), dest_type));
    } else if (ASR::is_a<ASR::RealConstant_t>(*left) && ASR::is_a<ASR::IntegerConstant_t>(*right)){
        LCOMPILERS_ASSERT(op == ASR::binopType::Pow);
        ASR::RealConstant_t* lc = ASR::down_cast<ASR::RealConstant_t>(left);
        int64_t right_value = 0;
        if (!ASRUtils::extract_int64_from_constant(right, right_value)) {
            return nullptr;
        }
        if (ASRUtils::extract_kind_from_ttype_t(dest_type) == 16) {
            lf_float128 lv = ASRUtils::real_constant_get_r16(lc);
            lf_float128 res = _lfortran_f128_pow(lv, _lfortran_f128_from_double((double)right_value));
            return ASRUtils::make_RealConstant_r16(al, left->base.loc, res, dest_type);
        } else if (ASRUtils::extract_kind_from_ttype_t(dest_type) == 10) {
            const uint8_t* l_bytes = ASRUtils::real_constant_get_r10_bytes(lc);
            long double lv{};
            std::memcpy(&lv, l_bytes, sizeof(long double));
            // The backend computes real(10)**integer with llvm.powi, which
            // takes a 32-bit exponent
            long double res = right_value >= std::numeric_limits<int32_t>::min()
                    && right_value <= std::numeric_limits<int32_t>::max()
                ? real_integer_pow(lv, right_value)
                : std::pow(lv, (long double)right_value);
            return ASRUtils::make_RealConstant_r10(al, left->base.loc, res, dest_type);
        }
        double left_value = lc->m_r;
        double result = std::pow(left_value, right_value);
        return ASRUtils::make_RealConstant_util(al, left->base.loc,
                result, dest_type);
    } else if (ASR::is_a<ASR::IntegerConstant_t>(*left) && ASR::is_a<ASR::IntegerConstant_t>(*right)) {
        if (ASRUtils::extract_kind_from_ttype_t(dest_type) == 16) {
            lf_int128 lv = ASRUtils::extract_int128_value(left);
            lf_int128 rv = ASRUtils::extract_int128_value(right);
            if (op == ASR::Div && lf_i128_is_zero(rv)) {
                division_by_zero = true;
                return nullptr;
            }
            lf_int128 res = lf_i128_zero();
            switch (op) {
                case ASR::Add: res = lf_i128_add(lv, rv); break;
                case ASR::Sub: res = lf_i128_sub(lv, rv); break;
                case ASR::Mul: res = lf_i128_mul(lv, rv); break;
                case ASR::Div: res = lf_i128_sdiv(lv, rv); break;
                case ASR::Pow: res = lf_i128_pow(lv, rv); break;
                case ASR::BitAnd: res = lf_i128_and(lv, rv); break;
                case ASR::BitOr: res = lf_i128_or(lv, rv); break;
                case ASR::BitXor: res = lf_i128_xor(lv, rv); break;
                case ASR::BitLShift: res = lf_i128_shl(lv, static_cast<int>(lf_i128_to_i64(rv))); break;
                case ASR::BitRShift: res = lf_i128_ashr(lv, static_cast<int>(lf_i128_to_i64(rv))); break;
                case ASR::LBitRShift: res = lf_i128_lshr(lv, static_cast<int>(lf_i128_to_i64(rv))); break;
                default: return nullptr;
            }
            return ASRUtils::make_IntegerConstant_i16(al, left->base.loc, res, dest_type);
        }
        int64_t left_value = 0;
        int64_t right_value = 0;
        if (!ASRUtils::extract_int64_from_constant(left, left_value) ||
                !ASRUtils::extract_int64_from_constant(right, right_value)) {
            return nullptr;
        }

        if (op == ASR::Div && right_value == 0) {
            division_by_zero = true;
            return nullptr;
        }

        return ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, left->base.loc,
                perform_binop(left_value, right_value, op), dest_type));
    } else if (ASRUtils::is_complex(*dest_type) &&
            ASRUtils::extract_kind_from_ttype_t(dest_type) == 10) {
        // A complex(10) constant is a ComplexConstructor from two real(10)
        // constants. It is folded in x87 precision with the arithmetic of the
        // generated code (and of the runtime for `**`), so that a folded
        // constant equals the value computed at run time.
        std::complex<long double> a, b, res;
        if (!ASRUtils::extract_complex_r10(left, a)) {
            return nullptr;
        }
        if (ASR::is_a<ASR::IntegerConstant_t>(*right)) {
            LCOMPILERS_ASSERT(op == ASR::binopType::Pow);
            int64_t n = 0;
            if (!ASRUtils::extract_int64_from_constant(right, n)) {
                return nullptr;
            }
            res = complex_integer_pow<long double>(a.real(), a.imag(), n);
        } else {
            if (!ASRUtils::extract_complex_r10(right, b)) {
                return nullptr;
            }
            switch (op) {
                case ASR::Add: res = a + b; break;
                case ASR::Sub: res = a - b; break;
                case ASR::Mul:
                    res = std::complex<long double>(
                        a.real() * b.real() - a.imag() * b.imag(),
                        a.real() * b.imag() + a.imag() * b.real());
                    break;
                case ASR::Div:
                    res = complex_smith_div<long double>(a.real(), a.imag(),
                        b.real(), b.imag());
                    break;
                case ASR::Pow: res = std::pow(a, b); break;
                default: return nullptr;
            }
        }
        return ASRUtils::make_ComplexConstant_r10(al, loc, res, dest_type);
    } else if (ASRUtils::is_complex(*dest_type) &&
            ASRUtils::extract_kind_from_ttype_t(dest_type) == 16) {
        // Folded with the arithmetic of the runtime, so that a folded
        // constant equals the value computed at run time.
        if (!ASR::is_a<ASR::ComplexConstant_t>(*left) ||
                !ASRUtils::complex_constant_is_r16(
                    ASR::down_cast<ASR::ComplexConstant_t>(left))) {
            return nullptr;
        }
        ASR::ComplexConstant_t *lc = ASR::down_cast<ASR::ComplexConstant_t>(left);
        lf_complex128 a = lf_c128_make(ASRUtils::complex_constant_re_r16(lc),
            ASRUtils::complex_constant_im_r16(lc));
        lf_complex128 res;
        if (ASR::is_a<ASR::IntegerConstant_t>(*right)) {
            LCOMPILERS_ASSERT(op == ASR::binopType::Pow);
            int64_t n = 0;
            if (!ASRUtils::extract_int64_from_constant(right, n)) {
                return nullptr;
            }
            res = lf_c128_pow_int(a, n);
        } else {
            if (!ASR::is_a<ASR::ComplexConstant_t>(*right) ||
                    !ASRUtils::complex_constant_is_r16(
                        ASR::down_cast<ASR::ComplexConstant_t>(right))) {
                return nullptr;
            }
            ASR::ComplexConstant_t *rc = ASR::down_cast<ASR::ComplexConstant_t>(right);
            lf_complex128 b = lf_c128_make(ASRUtils::complex_constant_re_r16(rc),
                ASRUtils::complex_constant_im_r16(rc));
            switch (op) {
                case ASR::Add: res = lf_c128_add(a, b); break;
                case ASR::Sub: res = lf_c128_sub(a, b); break;
                case ASR::Mul: res = lf_c128_mul(a, b); break;
                case ASR::Div: res = lf_c128_div(a, b); break;
                case ASR::Pow: res = lf_c128_pow(a, b); break;
                default: return nullptr;
            }
        }
        return ASRUtils::make_ComplexConstant_r16(al, loc, res.re, res.im, dest_type);
    } else if (ASR::is_a<ASR::ComplexConstant_t>(*left) && ASR::is_a<ASR::ComplexConstant_t>(*right)) {
        ASR::ComplexConstant_t *left_value
            = ASR::down_cast<ASR::ComplexConstant_t>(
                    ASRUtils::expr_value(left));
        ASR::ComplexConstant_t *right_value
            = ASR::down_cast<ASR::ComplexConstant_t>(
                    ASRUtils::expr_value(right));
        std::complex<double> left_value_(left_value->m_re, left_value->m_im);
        std::complex<double> right_value_(right_value->m_re, right_value->m_im);
        std::complex<double> result = perform_binop(left_value_, right_value_, op);
        return ASRUtils::EXPR( ASRUtils::make_ComplexConstant_util(al, loc,
                std::real(result), std::imag(result), dest_type));
    } else if (ASR::is_a<ASR::ComplexConstant_t>(*left) && ASR::is_a<ASR::IntegerConstant_t>(*right)) {
        LCOMPILERS_ASSERT(op == ASR::binopType::Pow);
        ASR::ComplexConstant_t *lc = ASR::down_cast<ASR::ComplexConstant_t>(left);
        int64_t n = 0;
        if (!ASRUtils::extract_int64_from_constant(right, n)) {
            return nullptr;
        }
        std::complex<double> result;
        if (ASRUtils::extract_kind_from_ttype_t(dest_type) == 4) {
            // Evaluate in single precision, as the program would.
            result = complex_integer_pow<float>(static_cast<float>(lc->m_re),
                static_cast<float>(lc->m_im), n);
        } else {
            result = complex_integer_pow<double>(lc->m_re, lc->m_im, n);
        }
        return ASRUtils::EXPR( ASRUtils::make_ComplexConstant_util(al, loc,
                std::real(result), std::imag(result), dest_type));
    }
    return nullptr;
}

template<typename T>
static bool perform_compare(T left, T right, ASR::cmpopType op) {
    switch (op) {
        case ASR::cmpopType::Eq: return left == right;
        case ASR::cmpopType::NotEq: return left != right;
        case ASR::cmpopType::Gt: return left > right;
        case ASR::cmpopType::GtE: return left >= right;
        case ASR::cmpopType::Lt: return left < right;
        case ASR::cmpopType::LtE: return left <= right;
    }
    LCOMPILERS_ASSERT(false);
    return false;
}

ASR::expr_t* fold_compare_constants(Allocator &al, ASR::expr_t* left,
        ASR::expr_t* right, ASR::cmpopType op, const Location& loc,
        ASR::ttype_t* logical_type) {
    bool result;
    if (ASR::is_a<ASR::IntegerConstant_t>(*left)
            && ASR::is_a<ASR::IntegerConstant_t>(*right)) {
        ASR::IntegerConstant_t* lc = ASR::down_cast<ASR::IntegerConstant_t>(left);
        ASR::IntegerConstant_t* rc = ASR::down_cast<ASR::IntegerConstant_t>(right);
        if (ASRUtils::extract_kind_from_ttype_t(lc->m_type) == 16 ||
                ASRUtils::extract_kind_from_ttype_t(rc->m_type) == 16) {
            result = perform_compare(
                lf_i128_cmp(ASRUtils::extract_int128_value(left),
                            ASRUtils::extract_int128_value(right)), 0, op);
        } else {
            result = perform_compare(lc->m_n, rc->m_n, op);
        }
    } else if (ASR::is_a<ASR::RealConstant_t>(*left)
            && ASR::is_a<ASR::RealConstant_t>(*right)) {
        ASR::RealConstant_t* lc = ASR::down_cast<ASR::RealConstant_t>(left);
        ASR::RealConstant_t* rc = ASR::down_cast<ASR::RealConstant_t>(right);
        if (ASRUtils::extract_kind_from_ttype_t(lc->m_type) == 16) {
            lf_float128 lv = ASRUtils::real_constant_get_r16(lc);
            lf_float128 rv = ASRUtils::real_constant_get_r16(rc);
            if (op == ASR::cmpopType::Eq || op == ASR::cmpopType::NotEq) {
                result = (_lfortran_f128_eq(lv, rv) != 0) == (op == ASR::cmpopType::Eq);
            } else {
                result = perform_compare(_lfortran_f128_cmp(lv, rv), 0, op);
            }
        } else if (ASRUtils::extract_kind_from_ttype_t(lc->m_type) == 10) {
            result = perform_compare(ASRUtils::real_constant_get_r10(lc),
                ASRUtils::real_constant_get_r10(rc), op);
        } else {
            result = perform_compare(lc->m_r, rc->m_r, op);
        }
    } else if (ASR::is_a<ASR::LogicalConstant_t>(*left)
            && ASR::is_a<ASR::LogicalConstant_t>(*right)) {
        result = perform_compare(ASR::down_cast<ASR::LogicalConstant_t>(left)->m_value,
            ASR::down_cast<ASR::LogicalConstant_t>(right)->m_value, op);
    } else {
        return nullptr;
    }
    return ASRUtils::EXPR(ASR::make_LogicalConstant_t(al, loc, result,
        logical_type));
}

bool fold_logical_binop(ASR::logicalbinopType op, bool left, bool right,
        bool &result) {
    switch (op) {
        case ASR::And: result = left && right; return true;
        case ASR::Or: result = left || right; return true;
        case ASR::Xor: result = left != right; return true;
        case ASR::NEqv: result = left != right; return true;
        case ASR::Eqv: result = left == right; return true;
        default: return false;
    }
}

bool reads_valueless_parameter(ASR::expr_t* e) {
    class Finder : public ASR::BaseWalkVisitor<Finder> {
        public:
            bool found = false;
            void visit_Var(const ASR::Var_t &x) {
                ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(x.m_v);
                if (ASR::is_a<ASR::Variable_t>(*sym)) {
                    ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(sym);
                    if (var->m_storage == ASR::storage_typeType::Parameter
                            && var->m_value == nullptr) {
                        found = true;
                    }
                }
            }
    };
    if (e == nullptr) {
        return false;
    }
    Finder finder;
    finder.visit_expr(*e);
    return finder.found;
}

bool reads_variable_value(ASR::expr_t* e) {
    class Finder : public ASR::BaseWalkVisitor<Finder> {
        public:
            bool found = false;
            void visit_expr(const ASR::expr_t &x) {
                if (!ASRUtils::is_value_constant(
                        ASRUtils::expr_value(const_cast<ASR::expr_t*>(&x)))) {
                    ASR::BaseWalkVisitor<Finder>::visit_expr(x);
                }
            }
            // An inquiry about a variable, e.g. `size(a)`, `kind(x)` or
            // `len(s)`, does not read its value.
            void visit_inquired(ASR::expr_t *arg) {
                if (!ASR::is_a<ASR::Var_t>(*arg)) {
                    visit_expr(*arg);
                }
            }
            void visit_ArraySize(const ASR::ArraySize_t &x) {
                visit_inquired(x.m_v);
                if (x.m_dim) visit_expr(*x.m_dim);
            }
            void visit_ArrayBound(const ASR::ArrayBound_t &x) {
                visit_inquired(x.m_v);
                if (x.m_dim) visit_expr(*x.m_dim);
            }
            void visit_StringLen(const ASR::StringLen_t &x) {
                visit_inquired(x.m_arg);
            }
            void visit_ArrayRank(const ASR::ArrayRank_t &/*x*/) {
            }
            void visit_TypeInquiry(const ASR::TypeInquiry_t &/*x*/) {
            }
            void visit_Var(const ASR::Var_t &x) {
                ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(x.m_v);
                if (ASR::is_a<ASR::Variable_t>(*sym)
                        && ASR::down_cast<ASR::Variable_t>(sym)->m_storage
                            != ASR::storage_typeType::Parameter) {
                    found = true;
                }
            }
    };
    if (e == nullptr) {
        return false;
    }
    Finder finder;
    finder.visit_expr(*e);
    return finder.found;
}

bool depends_on_deferred_constant(const ASR::Variable_t* v) {
    if (v->m_storage != ASR::storage_typeType::Parameter
            || v->m_value != nullptr || v->m_symbolic_value == nullptr) {
        return false;
    }
    class Finder : public ASR::BaseWalkVisitor<Finder> {
        public:
            bool found = false;
            void visit_Var(const ASR::Var_t &x) {
                ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(x.m_v);
                if (ASR::is_a<ASR::Variable_t>(*sym)) {
                    ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(sym);
                    if (is_deferred_constant(var)
                            || depends_on_deferred_constant(var)) {
                        found = true;
                    }
                }
            }
    };
    Finder finder;
    finder.visit_expr(*v->m_symbolic_value);
    return finder.found;
}

ASR::symbol_t* import_class_procedure(Allocator &al, const Location& loc,
        ASR::symbol_t* original_sym, SymbolTable *current_scope) {
    if (original_sym && ASR::is_a<ASR::ExternalSymbol_t>(*original_sym)) {
        ASR::symbol_t* original_sym_past_ext = ASRUtils::symbol_get_past_external(original_sym);
        if (ASR::is_a<ASR::StructMethodDeclaration_t>(*original_sym_past_ext) ||
            (ASR::is_a<ASR::Variable_t>(*original_sym_past_ext) &&
             ASR::is_a<ASR::FunctionType_t>(*ASRUtils::type_get_past_pointer(ASRUtils::symbol_type(original_sym_past_ext))))) {
            original_sym = original_sym_past_ext;
        }
    }
    if( original_sym && (ASR::is_a<ASR::StructMethodDeclaration_t>(*original_sym) ||
        (ASR::is_a<ASR::Variable_t>(*original_sym) &&
         ASR::is_a<ASR::FunctionType_t>(*ASRUtils::type_get_past_pointer(ASRUtils::symbol_type(original_sym))))) ) {
        std::string class_proc_name;
        if (ASR::is_a<ASR::StructMethodDeclaration_t>(*original_sym)) {
            class_proc_name = std::string(ASR::down_cast<ASR::StructMethodDeclaration_t>(original_sym)->m_name);
        } else {
            class_proc_name = ASRUtils::symbol_name(original_sym);
        }
        if( original_sym != current_scope->resolve_symbol(class_proc_name) ) {
            std::string struct_name = ASRUtils::symbol_name(ASRUtils::get_asr_owner(original_sym));
            std::string base_proc_name = "1_" + struct_name + "_" + class_proc_name;
            std::string imported_proc_name;
            ASR::symbol_t* existing_proc = find_or_name_external_symbol(
                current_scope, original_sym, base_proc_name, true, imported_proc_name);
            if( existing_proc == nullptr ) {
                ASR::symbol_t* module_sym = ASRUtils::get_asr_owner(original_sym);
                std::string module_name = ASRUtils::symbol_name(module_sym);
                if( ASRUtils::symbol_get_past_external(current_scope->resolve_symbol(module_name)) != module_sym ) {
                    std::string imported_module_name;
                    if( find_or_name_external_symbol(current_scope, module_sym,
                            "1_" + module_name, true, imported_module_name) == nullptr ) {
                        ASR::symbol_t* module_owner = ASRUtils::get_asr_owner(module_sym);
                        if (module_owner != nullptr && ASR::is_a<ASR::Module_t>(*module_owner)) {
                            ASR::symbol_t* imported_module = ASR::down_cast<ASR::symbol_t>(
                                ASR::make_ExternalSymbol_t(
                                    al, loc, current_scope, s2c(al, imported_module_name),
                                    module_sym, ASRUtils::symbol_name(module_owner),
                                    nullptr, 0, s2c(al, module_name), ASR::accessType::Public
                                )
                            );
                            current_scope->add_symbol(imported_module_name, imported_module);
                            module_name = imported_module_name;
                        }
                    } else {
                        module_name = imported_module_name;
                    }
                }
                ASR::symbol_t* imported_sym = ASRUtils::make_struct_member_external_symbol(
                    al, loc, current_scope, imported_proc_name, original_sym,
                    module_name, ASR::accessType::Public);
                current_scope->add_symbol(imported_proc_name, imported_sym);
                original_sym = imported_sym;
            } else {
                original_sym = existing_proc;
            }
        }
    }
    return original_sym;
}

ASR::asr_t* make_Binop_util(Allocator &al, const Location& loc, ASR::binopType binop,
                            ASR::expr_t* lexpr, ASR::expr_t* rexpr, ASR::ttype_t* ttype) {
    ASRUtils::make_ArrayBroadcast_t_util(al, loc, lexpr, rexpr);

    ASR::ttype_t* underlying_type = ASRUtils::type_get_past_allocatable_pointer(ttype);
    ASR::ttype_t* element_type = ASRUtils::type_get_past_array(underlying_type);

    switch (element_type->type) {
        case ASR::ttypeType::Real: {
            return ASR::make_RealBinOp_t(al, loc, lexpr, binop, rexpr,
                ASRUtils::duplicate_type(al, ttype), nullptr);
        }
        case ASR::ttypeType::Integer: {
            return ASR::make_IntegerBinOp_t(al, loc, lexpr, binop, rexpr,
                ASRUtils::duplicate_type(al, ttype), nullptr);
        }
        case ASR::ttypeType::Complex: {
            return ASR::make_ComplexBinOp_t(al, loc, lexpr, binop, rexpr,
                ASRUtils::duplicate_type(al, ttype), nullptr);
        }
        default:
            throw LCompilersException("Not implemented " + ASRUtils::type_to_str_python_expr(ttype, lexpr));
    }
}

ASR::asr_t* make_Cmpop_util(Allocator &al, const Location& loc, ASR::cmpopType cmpop,
                        ASR::expr_t* lexpr, ASR::expr_t* rexpr, ASR::ttype_t* ttype) {
    ASR::ttype_t* expr_type = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4));
    switch (ttype->type) {
        case ASR::ttypeType::Real: {
            return ASR::make_RealCompare_t(al, loc, lexpr, cmpop, rexpr, expr_type, nullptr);
        }
        case ASR::ttypeType::Integer: {
            return ASR::make_IntegerCompare_t(al, loc, lexpr, cmpop, rexpr, expr_type, nullptr);
        }
        case ASR::ttypeType::Complex: {
            return ASR::make_ComplexCompare_t(al, loc, lexpr, cmpop, rexpr, expr_type, nullptr);
        }
        case ASR::ttypeType::String: {
            return ASR::make_StringCompare_t(al, loc, lexpr, cmpop, rexpr, expr_type, nullptr);
        }
        default:
            throw LCompilersException("Not implemented " + ASRUtils::type_to_str_python_expr(ttype, lexpr));
    }
}

void mark_modules_as_external(const LCompilers::ASR::TranslationUnit_t &u)
{
    Allocator al(4*1024);
    for (auto &item : u.m_symtab->get_scope()) {
        if (LCompilers::ASR::is_a<LCompilers::ASR::Module_t>(*item.second)) {
            LCompilers::ASR::Module_t *m = LCompilers::ASR::down_cast<LCompilers::ASR::Module_t>(item.second);
            if (!is_header_only_runtime_module(*m)) {
                m->m_symtab->mark_all_variables_external(al);
            }
        }
    }
}

void make_ArrayBroadcast_t_util(Allocator& al, const Location& loc,
    ASR::expr_t*& expr1, ASR::expr_t*& expr2, ASR::dimension_t* expr1_mdims,
    size_t expr1_ndims) {
    ASR::ttype_t* expr1_type = ASRUtils::expr_type(expr1);
    Vec<ASR::expr_t*> shape_args;
    shape_args.reserve(al, 1);
    shape_args.push_back(al, expr1);
    bool is_value_character_array = ASRUtils::is_character(*ASRUtils::expr_type(expr2));

    Vec<ASR::dimension_t> dims;
    dims.reserve(al, 1);
    ASR::dimension_t dim;
    dim.loc = loc;
    dim.m_length = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc,
        expr1_ndims, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4))));
    dim.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc,
        1, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4))));
    dims.push_back(al, dim);
    // The shape is a constant-size array of integers, whatever the type of
    // the broadcast value is.
    ASR::ttype_t* dest_shape_type = ASRUtils::make_Array_t_util(al, loc,
        ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)), dims.p, dims.size());

    ASR::expr_t* dest_shape = nullptr;
    ASR::expr_t* value = nullptr;
    ASR::ttype_t* ret_type = nullptr;
    if( ASRUtils::is_fixed_size_array(expr1_mdims, expr1_ndims) ) {
        Vec<ASR::expr_t*> lengths; lengths.reserve(al, expr1_ndims);
        for( size_t i = 0; i < expr1_ndims; i++ ) {
            lengths.push_back(al, ASRUtils::expr_value(expr1_mdims[i].m_length));
        }
        dest_shape = EXPR(ASRUtils::make_ArrayConstructor_t_util(al, loc, lengths.p,
            lengths.size(), dest_shape_type, ASR::arraystorageType::ColMajor));
        Vec<ASR::dimension_t> dims;
        dims.reserve(al, 1);
        ASR::dimension_t dim;
        dim.loc = loc;
        dim.m_length = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc,
            ASRUtils::get_fixed_size_of_array(expr1_mdims, expr1_ndims),
            ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4))));
        dim.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc,
            1, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4))));
        dims.push_back(al, dim);

        // The data of a constant complex array is stored as doubles, which
        // cannot hold complex(10) or complex(16) values.
        bool is_wide_complex = ASRUtils::is_complex(*ASRUtils::expr_type(expr2)) &&
            ASRUtils::is_wide_float_kind(ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(expr2)));
        if( ASRUtils::is_value_constant(expr2) && !is_wide_complex &&
            ASRUtils::get_fixed_size_of_array(expr1_mdims, expr1_ndims) <= 256 ) {
            ASR::ttype_t* value_type = ASRUtils::TYPE(ASR::make_Array_t(al, loc,
                ASRUtils::type_get_past_array(ASRUtils::expr_type(expr2)), dims.p, dims.size(),
                is_value_character_array ? ASR::array_physical_typeType::PointerArray: ASR::array_physical_typeType::FixedSizeArray, ASR::memory_spaceType::Global));
            Vec<ASR::expr_t*> values;
            values.reserve(al, ASRUtils::get_fixed_size_of_array(expr1_mdims, expr1_ndims));
            for( int64_t i = 0; i < ASRUtils::get_fixed_size_of_array(expr1_mdims, expr1_ndims); i++ ) {
                values.push_back(al, expr2);
            }
            value = EXPR(ASRUtils::make_ArrayConstructor_t_util(al, loc, values.p,
                values.size(), value_type, ASR::arraystorageType::ColMajor));
            if (ASR::is_a<ASR::ArrayConstructor_t>(*value) && ASRUtils::expr_value(value)) {
                value = ASRUtils::expr_value(value);
            }
            ret_type = value_type;
        }
    } else {
        dest_shape = ASRUtils::EXPR(ASR::make_IntrinsicArrayFunction_t(al, loc,
            static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Shape), shape_args.p,
            shape_args.size(), 0, dest_shape_type, nullptr));
    }

    if (ret_type == nullptr) {
        // TODO: Construct appropriate return type here
        // For now simply coping the type from expr1
        if (ASRUtils::is_simd_array(expr1)) {
            // The broadcast is an ordinary array of the target's constant
            // shape, which is cast to the SIMD target below.
            // TODO: Make this more general; do not check for SIMDArray
            ret_type = ASRUtils::duplicate_type(al, expr1_type, nullptr,
                ASR::array_physical_typeType::FixedSizeArray, true);
        } else {
            ret_type = expr1_type;
        }
    }
    expr2 = ASRUtils::EXPR(ASR::make_ArrayBroadcast_t(al, loc, expr2, dest_shape, ret_type, value));

    if (ASRUtils::extract_physical_type(expr1_type) != ASRUtils::extract_physical_type(ret_type)) {
        expr2 = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(al, loc, expr2,
            ASRUtils::extract_physical_type(ret_type),
            ASRUtils::extract_physical_type(expr1_type), expr1_type, nullptr));
    }
}

void make_ArrayBroadcast_t_util(Allocator& al, const Location& loc,
    ASR::expr_t*& expr1, ASR::expr_t*& expr2) {
    ASR::ttype_t* expr1_type = ASRUtils::expr_type(expr1);
    ASR::ttype_t* expr2_type = ASRUtils::expr_type(expr2);
    ASR::dimension_t *expr1_mdims = nullptr, *expr2_mdims = nullptr;
    size_t expr1_ndims = ASRUtils::extract_dimensions_from_ttype(expr1_type, expr1_mdims);
    size_t expr2_ndims = ASRUtils::extract_dimensions_from_ttype(expr2_type, expr2_mdims);
    if( expr1_ndims == expr2_ndims ) {
        // TODO: Always broadcast both the expressions
        return ;
    }

    if( expr1_ndims > expr2_ndims ) {
        if( ASR::is_a<ASR::ArrayReshape_t>(*expr2) ) {
            return ;
        }
        make_ArrayBroadcast_t_util(al, loc, expr1, expr2, expr1_mdims, expr1_ndims);
    } else {
        if( ASR::is_a<ASR::ArrayReshape_t>(*expr1) ) {
            return ;
        }
        make_ArrayBroadcast_t_util(al, loc, expr2, expr1, expr2_mdims, expr2_ndims);
    }
}

int64_t compute_trailing_zeros(int64_t number, int64_t kind) {
    int64_t trailing_zeros = 0;
    if (number == 0 && kind == 4) {
        return 32;
    } else if (number == 0 && kind == 8) {
        return 64;
    }
    while (number % 2 == 0) {
        number = number / 2;
        trailing_zeros++;
    }
    return trailing_zeros;
}

int64_t compute_leading_zeros(int64_t number, int64_t kind) {
    int64_t leading_zeros = 0;
    int64_t total_bits = 32;
    if (kind == 8) total_bits = 64;
    if (number < 0) return 0;
    while (total_bits > 0) {
        if (number%2 == 0) {
            leading_zeros++;
        } else {
            leading_zeros = 0;
        }
        number = number/2;
        total_bits--;
    }
    return leading_zeros;
}

void append_error(diag::Diagnostics& diag, const std::string& msg,
                const Location& loc) {
    diag.add(diag::Diagnostic(msg, diag::Level::Error,
        diag::Stage::Semantic, {diag::Label("", { loc })}));
}

size_t get_constant_ArrayConstant_size(ASR::ArrayConstant_t* x) {
    return ASRUtils::get_fixed_size_of_array(x->m_type);
}

ASR::expr_t* get_ArrayConstant_size(Allocator& al, ASR::ArrayConstant_t* x) {
    ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, x->base.base.loc, 4));
    return make_ConstantWithType(make_IntegerConstant_t,
            ASRUtils::get_fixed_size_of_array(x->m_type), int_type, x->base.base.loc);
}

// The sum n * (f(first) + f(last)) / 2 of `term`, f(var), over the
// `trip_count` values of the variable of `idl`, in the type of `trip_count`.
// It is exact if f(var) is linear in the variable.
static ASR::expr_t* get_ImpliedDoLoop_sum(Allocator& al, ASR::ImpliedDoLoop_t* idl,
    ASR::expr_t* term, ASR::expr_t* trip_count);

ASR::expr_t* get_ImpliedDoLoop_size(Allocator& al, ASR::ImpliedDoLoop_t* implied_doloop,
        ArraySizeStatements* stmts, bool clamp) {
    const Location& loc = implied_doloop->base.base.loc;
    ASRUtils::ASRBuilder builder(al, loc);
    ASR::expr_t* start = implied_doloop->m_start;
    ASR::expr_t* end = implied_doloop->m_end;
    ASR::expr_t* d = implied_doloop->m_increment;
    ASR::expr_t* implied_doloop_size = nullptr;
    // A bound of the loop may be integer(8): the trip count is computed in
    // the widest kind of the bounds, as in get_triplet_extent, and only then
    // converted to a default integer, the kind of every size that
    // get_ArrayConstructor_size adds to it.
    int kind = 4;
    for( ASR::expr_t* e: {start, end, d} ) {
        if( e ) {
            kind = std::max(kind, ASRUtils::extract_kind_from_ttype_t(
                ASRUtils::expr_type(e)));
        }
    }
    ASR::ttype_t* bound_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, kind));
    ASR::ttype_t* size_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
    auto to_size_type = [&](ASR::expr_t* e) {
        return kind == 4 ? e : builder.i2i_t(e, size_type);
    };
    start = builder.i2i_t(start, bound_type);
    if( ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(end)) != kind ) {
        end = builder.i2i_t(end, bound_type);
    }
    if( d == nullptr ) {
        implied_doloop_size = ASRUtils::compute_length_from_start_end(al, start, end);
    } else if( clamp ) {
        // max(0, (end - start + step) / step) (F2018 11.1.7.4.1): with
        // truncating division, `(end - start) / step + 1` is one, not zero,
        // for an empty loop such as `j = 4, 3, 2`.
        d = builder.i2i_t(d, bound_type);
        implied_doloop_size = ASRUtils::compute_length_from_start_end_step(
            al, start, end, d);
    } else {
        d = builder.i2i_t(d, bound_type);
        implied_doloop_size = builder.Add(builder.Div(
            builder.Sub(end, start), d),
            ASRUtils::make_IntegerConstant_util(al, loc, 1, bound_type));
    }
    if( clamp ) {
        implied_doloop_size = Max::create_extent(al, implied_doloop_size);
    }
    // The number of elements of one iteration: `const_elements` scalars and
    // elements of arrays of constant size, and the elements of the other
    // arrays and of the nested loops and constructors,
    // `implied_doloop_size_` (nullptr if there are none). False if the size
    // of one of these can only be computed with statements and
    // `iteration_stmts` is nullptr.
    auto iteration_size = [&](ArraySizeStatements* iteration_stmts,
            bool clamp_sizes, int& const_elements,
            ASR::expr_t*& implied_doloop_size_) -> bool {
        const_elements = 0;
        implied_doloop_size_ = nullptr;
        for( size_t i = 0; i < implied_doloop->n_values; i++ ) {
            ASR::expr_t* value_size = nullptr;
            if( ASR::is_a<ASR::ImpliedDoLoop_t>(*implied_doloop->m_values[i]) ) {
                value_size = get_ImpliedDoLoop_size(al,
                    ASR::down_cast<ASR::ImpliedDoLoop_t>(implied_doloop->m_values[i]),
                    iteration_stmts, clamp_sizes);
            } else if( ASR::is_a<ASR::ArrayConstructor_t>(*implied_doloop->m_values[i]) ) {
                value_size = get_ArrayConstructor_size(al,
                    ASR::down_cast<ASR::ArrayConstructor_t>(implied_doloop->m_values[i]),
                    iteration_stmts, clamp_sizes);
            } else {
                ASR::ttype_t* value_type = type_get_past_allocatable(
                    type_get_past_pointer(expr_type(implied_doloop->m_values[i])));
                if( !is_array(value_type) ) {
                    const_elements += 1;
                    continue;
                }
                if( is_fixed_size_array(value_type) ) {
                    const_elements += get_fixed_size_of_array(value_type);
                    continue;
                }
                // Passes replace expressions in place, so the size does not
                // share any with the value.
                ExprStmtDuplicator duplicator(al);
                value_size = duplicator.duplicate_expr(
                    get_size(implied_doloop->m_values[i], al));
            }
            if( value_size == nullptr ) {
                return false;
            }
            if( implied_doloop_size_ == nullptr ) {
                implied_doloop_size_ = value_size;
            } else {
                implied_doloop_size_ = builder.Add(value_size, implied_doloop_size_);
            }
        }
        return true;
    };
    // Without statements, a nested size that needs them is estimated.
    bool estimate = stmts != nullptr && stmts->body == nullptr;
    int const_elements = 0;
    ASR::expr_t* implied_doloop_size_ = nullptr;
    bool sized = iteration_size(estimate ? stmts : nullptr, clamp,
        const_elements, implied_doloop_size_);

    ASR::symbol_t* loop_var_sym = nullptr;
    if (ASR::is_a<ASR::Var_t>(*implied_doloop->m_var)) {
        loop_var_sym = ASR::down_cast<ASR::Var_t>(implied_doloop->m_var)->m_v;
    }
    // A nested size that needs statements is taken to depend on the
    // variable: its statements are put in the loop that counts the elements.
    bool inner_depends_on_var = (loop_var_sym != nullptr && (!sized ||
        (implied_doloop_size_ != nullptr &&
         expr_references_symbol(implied_doloop_size_, loop_var_sym))));

    if (inner_depends_on_var) {
        if (stmts == nullptr) {
            return nullptr;
        }
        if (estimate) {
            ASR::expr_t* values_size = make_ConstantWithKind(
                make_IntegerConstant_t, make_Integer_t, const_elements, 4, loc);
            if( implied_doloop_size_ != nullptr ) {
                values_size = const_elements > 0
                    ? builder.Add(values_size, implied_doloop_size_)
                    : implied_doloop_size_;
            }
            return to_size_type(get_ImpliedDoLoop_sum(al, implied_doloop,
                values_size, implied_doloop_size));
        }
        return count_ImpliedDoLoop_elements(al, implied_doloop, size_type,
            *stmts, [&](ArraySizeStatements& body) {
                int n_scalars = 0;
                ASR::expr_t* values_size = nullptr;
                [[maybe_unused]] bool iteration_sized = iteration_size(&body,
                    true, n_scalars, values_size);
                LCOMPILERS_ASSERT(iteration_sized);
                ASR::expr_t* scalars = make_ConstantWithKind(
                    make_IntegerConstant_t, make_Integer_t, n_scalars, 4, loc);
                if( values_size == nullptr ) {
                    return scalars;
                }
                return n_scalars > 0 ? builder.Add(scalars, values_size)
                    : values_size;
            });
    } else {
        if( !sized ) {
            if( stmts == nullptr ) {
                return nullptr;
            }
            iteration_size(stmts, clamp, const_elements, implied_doloop_size_);
        }
        implied_doloop_size = to_size_type(implied_doloop_size);
        if( const_elements > 0 ) {
            if( implied_doloop_size_ == nullptr ) {
                implied_doloop_size_ = make_ConstantWithKind(make_IntegerConstant_t,
                    make_Integer_t, const_elements, 4, loc);
            } else {
                implied_doloop_size_ = builder.Add(
                    make_ConstantWithKind(make_IntegerConstant_t,
                        make_Integer_t, const_elements, 4, loc),
                    implied_doloop_size_);
            }
        }
        if( implied_doloop_size_ ) {
            implied_doloop_size = builder.Mul(implied_doloop_size_, implied_doloop_size);
        }
    }
    return implied_doloop_size;
}

ASR::expr_t* get_triplet_extent(Allocator& al, const Location& loc,
        ASR::expr_t* start, ASR::expr_t* end, ASR::expr_t* step,
        ASR::ttype_t* size_type, bool clamp) {
    // A bound of the triplet may be integer(8): the extent is computed in
    // the widest kind of the triplet and only then converted.
    ASRUtils::ASRBuilder builder(al, loc);
    int kind = 4;
    for( ASR::expr_t* e: {start, end, step} ) {
        kind = std::max(kind, ASRUtils::extract_kind_from_ttype_t(
            ASRUtils::expr_type(e)));
    }
    ASR::ttype_t* triplet_type = ASRUtils::TYPE(
        ASR::make_Integer_t(al, loc, kind));
    auto in_kind = [&](ASR::expr_t* e) {
        return ASRUtils::extract_kind_from_ttype_t(
            ASRUtils::expr_type(e)) == kind ? e
            : builder.i2i_t(e, triplet_type);
    };
    ASR::expr_t* extent = nullptr;
    if( clamp ) {
        extent = Max::create_extent(al, compute_length_from_start_end_step(
            al, in_kind(start), in_kind(end), in_kind(step)));
    } else {
        extent = builder.Add(builder.Div(
            builder.Sub(in_kind(end), in_kind(start)), in_kind(step)),
            ASRUtils::make_IntegerConstant_util(al, loc, 1, triplet_type));
    }
    if( kind != ASRUtils::extract_kind_from_ttype_t(size_type) ) {
        extent = builder.i2i_t(extent, size_type);
    }
    return extent;
}

ASR::expr_t* get_ArrayConstructor_size(Allocator& al, ASR::ArrayConstructor_t* x,
        ArraySizeStatements* stmts, bool clamp) {
    ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, x->base.base.loc, 4));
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
                ASR::expr_t* element_array_size = get_ArrayConstant_size(al,
                    ASR::down_cast<ASR::ArrayConstant_t>(element));
                if( array_size == nullptr ) {
                    array_size = element_array_size;
                } else {
                    array_size = builder.Add(array_size,
                                    element_array_size);
                }
            }
        } else if( ASR::is_a<ASR::ArrayConstructor_t>(*element) ) {
            ASR::expr_t* element_array_size = get_ArrayConstructor_size(al,
                ASR::down_cast<ASR::ArrayConstructor_t>(element), stmts, clamp);
            if( element_array_size == nullptr ) {
                return nullptr;
            }
            if( array_size == nullptr ) {
                array_size = element_array_size;
            } else {
                array_size = builder.Add(array_size,
                                element_array_size);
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
                    ASR::expr_t* element_array_size = ASRUtils::get_size(element, al);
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
            ASR::expr_t* implied_doloop_size = get_ImpliedDoLoop_size(al,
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
                ASR::expr_t* dim_size = get_triplet_extent(al, loc, start,
                    end, d, int_type, clamp);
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
        } else {
            ASR::ttype_t* element_type = ASRUtils::type_get_past_allocatable(
                ASRUtils::type_get_past_pointer(ASRUtils::expr_type(element)));
            if( ASRUtils::is_array(element_type) ) {
                if( ASRUtils::is_fixed_size_array(element_type) ) {
                    ASR::dimension_t* m_dims = nullptr;
                    size_t n_dims = ASRUtils::extract_dimensions_from_ttype(element_type, m_dims);
                    constant_size += ASRUtils::get_fixed_size_of_array(m_dims, n_dims);
                } else {
                    ASR::expr_t* element_array_size = ASRUtils::get_size(element, al);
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

    if( array_size == nullptr ) {
        array_size = make_ConstantWithKind(make_IntegerConstant_t,
            make_Integer_t, 0, 4, x->base.base.loc);
    }
    return array_size;
}

// The shape of `matmul` and of `transpose` follows entirely from the
// shapes of their operands, and neither carries dimensions of its own in
// its result type, so a `size(...)` query on one has to be answered from
// the operands: matmul is (n,k)x(k,m) -> (n,m), (n,k)x(k) -> (n) and
// (k)x(k,m) -> (m), and transpose swaps the two extents of its argument.
// `spread(source, dim, ncopies)` inserts the extent `ncopies` into the
// shape of `source` at position `dim`; its extents are built by the same
// `Spread::result_extent` as its result type, but with the extents of
// `source` answered by `make_ArraySize_t_util` and a negative `ncopies`
// taken as 0.
// The general rule in `make_ArraySize_t_util` -- the size of the first
// array argument, which holds for the intrinsics whose result has the
// shape of their argument -- would answer `size(matmul(a, b))` with the
// size of `a`.  Returns nullptr for every other intrinsic, and for an
// operand rank combination that is not one of matmul's three.
static ASR::asr_t* array_intrinsic_shape_size(Allocator &al,
    const Location &a_loc, ASR::IntrinsicArrayFunction_t* af,
    ASR::expr_t* a_dim, ASR::ttype_t* a_type, bool for_type) {
    // Each dimension of the result, as the operand and the 1-based
    // dimension of that operand whose extent it is; for `spread` the
    // operand is null and the extent is built by `Spread::result_extent`.
    std::vector<std::pair<ASR::expr_t*, int64_t>> shape;
    ASRUtils::IntrinsicArrayFunctions id =
        static_cast<ASRUtils::IntrinsicArrayFunctions>(af->m_arr_intrinsic_id);
    if( id == ASRUtils::IntrinsicArrayFunctions::MatMul ) {
        if( af->n_args != 2 ) return nullptr;
        ASR::expr_t* a = ASRUtils::get_past_array_physical_cast(af->m_args[0]);
        ASR::expr_t* b = ASRUtils::get_past_array_physical_cast(af->m_args[1]);
        size_t ra = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(a));
        size_t rb = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(b));
        if( ra == 2 && rb == 2 ) {
            // overload_id: 3 = A*B, 4 = A*B^T, 5 = A^T*B, 6 = A^T*B^T.
            int64_t oid = af->m_overload_id;
            int64_t dim_a = (oid == 5 || oid == 6) ? 2 : 1;
            int64_t dim_b = (oid == 4 || oid == 6) ? 1 : 2;
            shape.push_back({a, dim_a});
            shape.push_back({b, dim_b});
        } else if( ra == 2 && rb == 1 ) {
            shape.push_back({a, 1});
        } else if( ra == 1 && rb == 2 ) {
            shape.push_back({b, 2});
        } else {
            return nullptr;
        }
    } else if( id == ASRUtils::IntrinsicArrayFunctions::Transpose ) {
        if( af->n_args != 1 ) return nullptr;
        ASR::expr_t* a = ASRUtils::get_past_array_physical_cast(af->m_args[0]);
        if( ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(a)) != 2 ) {
            return nullptr;
        }
        shape.push_back({a, 2});
        shape.push_back({a, 1});
    } else if( id == ASRUtils::IntrinsicArrayFunctions::Spread ) {
        if( af->n_args != 3 ) return nullptr;
        ASR::expr_t* source = ASRUtils::get_past_array_physical_cast(af->m_args[0]);
        size_t rs = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(source));
        size_t rr = ASRUtils::extract_n_dims_from_ttype(af->m_type);
        // A scalar `source` is stored as a one-element array, so the
        // result has the rank of the stored `source`.
        if( rr != rs && rr != rs + 1 ) return nullptr;
        for( size_t i = 1; i <= rr; i++ ) {
            shape.push_back({nullptr, i});
        }
    } else {
        return nullptr;
    }
    ASRBuilder builder(al, a_loc);
    ASR::ttype_t* int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, a_loc, 4));
    // `make_ArraySize_t_util` can answer with the declared length of an
    // explicit-shape dimension, which keeps its own kind, so the extents
    // are cast to the kind `a_type` that is asked for.
    auto size_of_type = [&](ASR::expr_t* size) {
        return CastingUtil::perform_casting(size, a_type, al, a_loc);
    };
    auto extent = [&](size_t i) {
        if( shape[i].first == nullptr ) {
            // The extent `ncopies` of `spread`, which is zero when negative.
            ASR::expr_t* ncopies = builder.Max(
                ASRUtils::make_IntegerConstant_util(al, a_loc, 0, a_type),
                CastingUtil::perform_casting(af->m_args[2], a_type, al, a_loc));
            ASR::expr_t* source = ASRUtils::get_past_array_physical_cast(
                af->m_args[0]);
            if( static_cast<size_t>(ASRUtils::extract_n_dims_from_ttype(
                    ASRUtils::expr_type(source))) == shape.size() ) {
                return ncopies;
            }
            ASR::expr_t* dim = af->m_args[1];
            diag::Diagnostics diag;
            ASR::expr_t* e = ASRUtils::Spread::result_extent(al, a_loc, source,
                ncopies, i, dim, ASRUtils::is_value_constant(dim),
                [&](ASR::expr_t* j) {
                    return size_of_type(ASRUtils::EXPR(make_ArraySize_t_util(
                        al, a_loc, source, j, a_type, nullptr, for_type)));
                }, diag);
            LCOMPILERS_ASSERT(!diag.has_error());
            return e;
        }
        ASR::expr_t* d = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
            al, a_loc, shape[i].second, int32_type));
        return size_of_type(ASRUtils::EXPR(make_ArraySize_t_util(al, a_loc,
            shape[i].first, d, a_type, nullptr, for_type)));
    };
    if( a_dim == nullptr ) {
        ASR::expr_t* size = extent(0);
        for( size_t i = 1; i < shape.size(); i++ ) {
            size = builder.Mul(size, extent(i));
        }
        return &(size->base);
    }
    if( shape.size() == 1 ) {
        // A rank-one result has one dimension whatever `dim` evaluates to.
        return &(extent(0)->base);
    }
    int dim = -1;
    if( ASRUtils::extract_value(ASRUtils::expr_value(a_dim), dim) ) {
        if( dim < 1 || (size_t) dim > shape.size() ) return nullptr;
        return &(extent((size_t) dim - 1)->base);
    }
    // merge(extent 1, merge(extent 2, ..., dim == 2), dim == 1)
    ASR::asr_t *merged = &(extent(shape.size() - 1)->base);
    for( size_t i = shape.size() - 1; i-- > 0; ) {
        Vec<ASR::expr_t*> merge_args; merge_args.reserve(al, 3);
        merge_args.push_back(al, extent(i));
        merge_args.push_back(al, ASRUtils::EXPR(merged));
        merge_args.push_back(al, builder.Eq(a_dim,
            builder.i_t(i + 1, ASRUtils::expr_type(a_dim))));
        diag::Diagnostics diag;
        merged = ASRUtils::Merge::create_Merge(al, a_loc, merge_args, diag);
        // The three arguments are two integer extents and a logical test
        // constructed here, so Merge cannot reject them. A failure is an
        // invariant break, not a user diagnostic to drop.
        LCOMPILERS_ASSERT(merged != nullptr);
        LCOMPILERS_ASSERT(!diag.has_error());
        if (merged == nullptr || diag.has_error()) return nullptr;
    }
    return merged;
}

// The number of elements of the subscript triplet `start:end:step`,
// max(0, (end - start + step) / step) (F2018 9.5.3.3.2). Each extent is
// clamped on its own: `(end - start) / step + 1` is one for the empty
// triplet `1:0:2`, and the product of two negative extents is positive.
static ASR::expr_t* triplet_extent(Allocator &al, const Location &a_loc,
    ASR::expr_t* start, ASR::expr_t* end, ASR::expr_t* step,
    ASR::ttype_t* a_type) {
    ASRBuilder builder(al, a_loc);
    start = CastingUtil::perform_casting(start, a_type, al, a_loc);
    end = CastingUtil::perform_casting(end, a_type, al, a_loc);
    step = CastingUtil::perform_casting(step, a_type, al, a_loc);
    ASR::expr_t* count = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, a_loc,
        ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, a_loc,
            ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, a_loc, end,
                ASR::binopType::Sub, start, a_type, nullptr)),
            ASR::binopType::Add, step, a_type, nullptr)),
        ASR::binopType::Div, step, a_type, nullptr));
    return builder.Max(ASRUtils::make_IntegerConstant_util(al, a_loc,
        0, a_type), count);
}

// The value of the integer expression `e`, with the variables of the
// enclosing implied-do loops taking their `values`, if it is known at
// compile time. Besides constants and these variables, `e` may use
// `+ - * / **`, unary minus, integer conversions, elemental intrinsics of
// integers with a compile-time value (such as `min`, `max`, `mod` or
// `abs`) and elements of named constant arrays.
static bool implied_do_loop_bound_value(Allocator& al, ASR::expr_t* e,
        const std::map<ASR::symbol_t*, int64_t>& values, int64_t& value) {
    if( is_value_constant(e, value) ||
            is_value_constant(expr_value(e), value) ) {
        return true;
    }
    switch( e->type ) {
        case ASR::exprType::Var: {
            auto it = values.find(ASR::down_cast<ASR::Var_t>(e)->m_v);
            if( it == values.end() ) {
                return false;
            }
            value = it->second;
            return true;
        }
        case ASR::exprType::Cast: {
            ASR::Cast_t* cast = ASR::down_cast<ASR::Cast_t>(e);
            return cast->m_kind == ASR::cast_kindType::IntegerToInteger &&
                implied_do_loop_bound_value(al, cast->m_arg, values, value);
        }
        case ASR::exprType::IntegerUnaryMinus: {
            if( !implied_do_loop_bound_value(al,
                    ASR::down_cast<ASR::IntegerUnaryMinus_t>(e)->m_arg,
                    values, value) ) {
                return false;
            }
            value = -value;
            return true;
        }
        case ASR::exprType::IntegerBinOp: {
            ASR::IntegerBinOp_t* binop = ASR::down_cast<ASR::IntegerBinOp_t>(e);
            int64_t left = 0, right = 0;
            if( !implied_do_loop_bound_value(al, binop->m_left, values, left) ||
                    !implied_do_loop_bound_value(al, binop->m_right, values, right) ) {
                return false;
            }
            switch( binop->m_op ) {
                case ASR::binopType::Add: value = left + right; return true;
                case ASR::binopType::Sub: value = left - right; return true;
                case ASR::binopType::Mul: value = left * right; return true;
                case ASR::binopType::Div: {
                    if( right == 0 ) {
                        return false;
                    }
                    value = left / right;
                    return true;
                }
                case ASR::binopType::Pow: {
                    if( right < 0 || right > 64 ) {
                        return false;
                    }
                    value = 1;
                    for( int64_t k = 0; k < right; k++ ) {
                        value = int64_t(uint64_t(value) * uint64_t(left));
                    }
                    return true;
                }
                default: return false;
            }
        }
        case ASR::exprType::IntrinsicElementalFunction: {
            ASR::IntrinsicElementalFunction_t* f =
                ASR::down_cast<ASR::IntrinsicElementalFunction_t>(e);
            eval_intrinsic_function eval =
                IntrinsicElementalFunctionRegistry::get_eval_function(
                    f->m_intrinsic_id);
            if( eval == nullptr || !is_integer(*f->m_type) ) {
                return false;
            }
            Vec<ASR::expr_t*> args;
            args.reserve(al, f->n_args);
            for( size_t i = 0; i < f->n_args; i++ ) {
                int64_t arg = 0;
                if( f->m_args[i] == nullptr ||
                        !is_integer(*expr_type(f->m_args[i])) ||
                        !implied_do_loop_bound_value(al, f->m_args[i],
                            values, arg) ) {
                    return false;
                }
                args.push_back(al, ASRUtils::make_IntegerConstant_util(al,
                    e->base.loc, arg, expr_type(f->m_args[i])));
            }
            // `eval_Mod` divides by its second argument unchecked.
            if( (f->m_intrinsic_id == static_cast<int64_t>(
                        IntrinsicElementalFunctions::Mod) ||
                    f->m_intrinsic_id == static_cast<int64_t>(
                        IntrinsicElementalFunctions::Modulo)) ) {
                int64_t mod_rhs = 0;
                if( args.size() != 2 ||
                        !ASRUtils::extract_int64_from_constant(args[1], mod_rhs) ||
                        mod_rhs == 0 ) {
                    return false;
                }
            }
            diag::Diagnostics diag;
            ASR::expr_t* result = eval(al, e->base.loc, f->m_type, args, diag);
            return result != nullptr && !diag.has_error() &&
                is_value_constant(result, value);
        }
        case ASR::exprType::ArrayItem: {
            ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(e);
            Vec<ASR::array_index_t> indices;
            indices.reserve(al, item->n_args);
            for( size_t i = 0; i < item->n_args; i++ ) {
                ASR::array_index_t index = item->m_args[i];
                int64_t index_value = 0;
                if( index.m_left != nullptr || index.m_step != nullptr ||
                        index.m_right == nullptr ||
                        !implied_do_loop_bound_value(al, index.m_right,
                            values, index_value) ) {
                    return false;
                }
                index.m_right = ASRUtils::make_IntegerConstant_util(al,
                    e->base.loc, index_value, expr_type(index.m_right));
                indices.push_back(al, index);
            }
            ASR::expr_t* element = fold_ArrayItem_value(al, item->m_v,
                indices.p, indices.size());
            return element != nullptr && is_value_constant(element, value);
        }
        default:
            return false;
    }
}

// The most iterations, nested loops included, of the implied-do loops whose
// elements are counted at compile time for the size of an array type.
static constexpr uint64_t implied_do_loop_size_count_limit = 1u << 16;

// Adds to `count` the number of elements of the array constructor value
// `value`, with the variables of the enclosing implied-do loops taking
// their `values`, if it is known at compile time and the loops have at
// most `iterations` iterations.
static bool count_constructor_elements(Allocator& al, ASR::expr_t* value,
        std::map<ASR::symbol_t*, int64_t>& values, uint64_t& iterations,
        int64_t& count) {
    if( ASR::is_a<ASR::ArrayConstructor_t>(*value) ) {
        ASR::ArrayConstructor_t* ac = ASR::down_cast<ASR::ArrayConstructor_t>(value);
        for( size_t i = 0; i < ac->n_args; i++ ) {
            if( !count_constructor_elements(al, ac->m_args[i], values,
                    iterations, count) ) {
                return false;
            }
        }
        return true;
    }
    if( !ASR::is_a<ASR::ImpliedDoLoop_t>(*value) ) {
        if( !is_array(expr_type(value)) ) {
            count += 1;
            return true;
        }
        int64_t size = get_fixed_size_of_array(expr_type(value));
        if( size < 0 ) {
            return false;
        }
        count += size;
        return true;
    }
    ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(value);
    int64_t start = 0, end = 0, step = 1;
    if( !ASR::is_a<ASR::Var_t>(*idl->m_var) ||
            !implied_do_loop_bound_value(al, idl->m_start, values, start) ||
            !implied_do_loop_bound_value(al, idl->m_end, values, end) ||
            (idl->m_increment && !implied_do_loop_bound_value(al,
                idl->m_increment, values, step)) || step == 0 ) {
        return false;
    }
    uint64_t trips = 0;
    if( step > 0 && end >= start ) {
        trips = (uint64_t(end) - uint64_t(start)) / uint64_t(step) + 1;
    } else if( step < 0 && start >= end ) {
        trips = (uint64_t(start) - uint64_t(end)) /
            (uint64_t(0) - uint64_t(step)) + 1;
    }
    if( trips > iterations ) {
        return false;
    }
    iterations -= trips;
    ASR::symbol_t* var = ASR::down_cast<ASR::Var_t>(idl->m_var)->m_v;
    auto enclosing = values.find(var);
    bool has_enclosing = enclosing != values.end();
    int64_t enclosing_value = has_enclosing ? enclosing->second : 0;
    for( uint64_t trip = 0; trip < trips; trip++ ) {
        values[var] = int64_t(uint64_t(start) + trip * uint64_t(step));
        for( size_t i = 0; i < idl->n_values; i++ ) {
            if( !count_constructor_elements(al, idl->m_values[i], values,
                    iterations, count) ) {
                return false;
            }
        }
    }
    if( has_enclosing ) {
        values[var] = enclosing_value;
    } else {
        values.erase(var);
    }
    return true;
}

ASR::asr_t* make_ArraySize_t_util(
    Allocator &al, const Location &a_loc, ASR::expr_t* a_v,
    ASR::expr_t* a_dim, ASR::ttype_t* a_type, ASR::expr_t* a_value,
    bool for_type) {
    int dim = -1;
    bool is_dimension_constant = (a_dim != nullptr) && ASRUtils::extract_value(
        ASRUtils::expr_value(a_dim), dim);
    ASR::ttype_t* array_func_type = nullptr;
    while (true) {
        if( ASR::is_a<ASR::ArrayPhysicalCast_t>(*a_v) ) {
            ASR::expr_t* inner = ASR::down_cast<ASR::ArrayPhysicalCast_t>(a_v)->m_arg;
            if (ASRUtils::is_array(ASRUtils::expr_type(inner))) {
                a_v = inner;
                continue;
            }
        } else if( ASR::is_a<ASR::ComplexRe_t>(*a_v) ) {
            ASR::expr_t* inner = ASR::down_cast<ASR::ComplexRe_t>(a_v)->m_arg;
            if (ASRUtils::is_array(ASRUtils::expr_type(inner))) {
                a_v = inner;
                continue;
            }
        } else if( ASR::is_a<ASR::ComplexIm_t>(*a_v) ) {
            ASR::expr_t* inner = ASR::down_cast<ASR::ComplexIm_t>(a_v)->m_arg;
            if (ASRUtils::is_array(ASRUtils::expr_type(inner))) {
                a_v = inner;
                continue;
            }
        } else if( ASR::is_a<ASR::StringSection_t>(*a_v) ) {
            ASR::expr_t* inner = ASR::down_cast<ASR::StringSection_t>(a_v)->m_arg;
            if (ASRUtils::is_array(ASRUtils::expr_type(inner))) {
                a_v = inner;
                continue;
            }
        }
        break;
    }
    if ( ASR::is_a<ASR::IntrinsicArrayFunction_t>(*a_v) && for_type ) {
        ASR::IntrinsicArrayFunction_t* af = ASR::down_cast<ASR::IntrinsicArrayFunction_t>(a_v);
        ASR::asr_t* shape_size = array_intrinsic_shape_size(al, a_loc, af,
            a_dim, a_type, for_type);
        if( shape_size != nullptr ) return shape_size;
        int64_t dim_arg_index = ASRUtils::IntrinsicArrayFunctionRegistry::get_dim_arg_index(
            static_cast<ASRUtils::IntrinsicArrayFunctions>(af->m_arr_intrinsic_id));
        ASR::expr_t* af_dim = nullptr;
        if( dim_arg_index >= 1 && (size_t) dim_arg_index < af->n_args && af->m_args[dim_arg_index] != nullptr ) {
            af_dim = af->m_args[dim_arg_index];
        }
        if ( ASRUtils::is_array(af->m_type) ) {
            array_func_type = af->m_type;
        }
        for ( size_t i = 0; i < af->n_args; i++ ) {
            if ( ASRUtils::is_array(ASRUtils::expr_type(af->m_args[i])) ) {
                a_v = af->m_args[i];
                if ( ASR::is_a<ASR::ArrayPhysicalCast_t>(*a_v)) {
                    a_v = ASR::down_cast<ASR::ArrayPhysicalCast_t>(a_v)->m_arg;
                }
                break;
            }
        }

        if( af_dim != nullptr ) {
            ASRBuilder builder(al, a_loc);
            ASR::ttype_t* int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, a_loc, 4));
            if( a_dim == nullptr ) {
                size_t rank = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(a_v));
                Vec<ASR::expr_t*> array_sizes; array_sizes.reserve(al, rank);
                for( size_t i = 1; i <= rank; i++ ) {
                    ASR::expr_t* i_a_dim = ASRUtils::EXPR(
                        ASR::make_IntegerConstant_t(al, a_loc, i, int32_type));
                    ASR::expr_t* i_dim_size = ASRUtils::EXPR(make_ArraySize_t_util(
                        al, a_loc, a_v, i_a_dim, a_type, nullptr, for_type));
                    array_sizes.push_back(al, i_dim_size);
                }

                rank--;
                Vec<ASR::expr_t*> merged_sizes; merged_sizes.reserve(al, rank);
                for( size_t i = 0; i < rank; i++ ) {
                    Vec<ASR::expr_t*> merge_args; merge_args.reserve(al, 3);
                    merge_args.push_back(al, array_sizes[i]);
                    merge_args.push_back(al, array_sizes[i + 1]);
                    merge_args.push_back(al, builder.Lt(
                        builder.i_t(i + 1, ASRUtils::expr_type(af_dim)), af_dim));
                    diag::Diagnostics diag;
                    merged_sizes.push_back(al, ASRUtils::EXPR(
                        ASRUtils::Merge::create_Merge(al, a_loc, merge_args, diag)));
                }

                ASR::expr_t* size = merged_sizes[0];
                for( size_t i = 1; i < rank; i++ ) {
                    size = builder.Mul(merged_sizes[i], size);
                }

                return &(size->base);
            } else {
                ASR::expr_t *dim_size_lt = ASRUtils::EXPR(make_ArraySize_t_util(
                    al, a_loc, a_v, a_dim, a_type, nullptr, for_type));
                ASR::expr_t *dim_plus_one = is_dimension_constant
                    ? builder.i_t(dim + 1, ASRUtils::expr_type(a_dim))
                    : builder.Add(a_dim, builder.i_t(1, ASRUtils::expr_type(a_dim)));
                ASR::expr_t *dim_size_gte = ASRUtils::EXPR(make_ArraySize_t_util(
                    al, a_loc, a_v, dim_plus_one,
                    a_type, nullptr, for_type));
                Vec<ASR::expr_t*> merge_args; merge_args.reserve(al, 3);
                merge_args.push_back(al, dim_size_lt); merge_args.push_back(al, dim_size_gte);
                int cmp_kind = std::max(
                    ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(a_dim)),
                    ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(af_dim)));
                ASR::ttype_t* cmp_type = ASRUtils::TYPE(ASR::make_Integer_t(al, a_loc, cmp_kind));
                merge_args.push_back(al, builder.Lt(
                    CastingUtil::perform_casting(a_dim, cmp_type, al, a_loc),
                    CastingUtil::perform_casting(af_dim, cmp_type, al, a_loc)));
                diag::Diagnostics diag;
                return ASRUtils::Merge::create_Merge(al, a_loc, merge_args, diag);
            }
        } else if( array_func_type != nullptr && is_dimension_constant ) {
            ASR::dimension_t* af_dims = nullptr;
            size_t af_n_dims = ASRUtils::extract_dimensions_from_ttype(
                array_func_type, af_dims);
            if( (size_t) dim >= 1 && (size_t) dim <= af_n_dims &&
                af_dims[dim - 1].m_length != nullptr ) {
                return (ASR::asr_t*) af_dims[dim - 1].m_length;
            } else if ((size_t) dim >= 1 && (size_t) dim <= af_n_dims) {
                return ASR::make_ArraySize_t(al, a_loc, a_v, a_dim, a_type, a_value);
            }
        }
    } else if( ASR::is_a<ASR::FunctionCall_t>(*a_v) && for_type ) {
        ASR::FunctionCall_t* function_call = ASR::down_cast<ASR::FunctionCall_t>(a_v);
        ASR::dimension_t* m_dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(function_call->m_type, m_dims);
        if( ASRUtils::is_fixed_size_array(function_call->m_type) ) {
            if( a_dim == nullptr ) {
                return &(ASRUtils::make_IntegerConstant_util(al, a_loc,
                    ASRUtils::get_fixed_size_of_array(function_call->m_type), a_type)->base);
            } else if( is_dimension_constant ) {
                return &(m_dims[dim - 1].m_length->base);
            }
        } else {
            if( a_dim == nullptr ) {
                if( n_dims == 0 || m_dims[0].m_length == nullptr ) {
                    return ASR::make_ArraySize_t(al, a_loc, a_v, a_dim, a_type, a_value);
                }
                ASR::expr_t* result = m_dims[0].m_length;
                for( size_t i = 1; i < n_dims; i++ ) {
                    if( m_dims[i].m_length == nullptr ) {
                        return ASR::make_ArraySize_t(al, a_loc, a_v, a_dim, a_type, a_value);
                    }
                    result = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, a_loc,
                        result, ASR::binopType::Mul, m_dims[i].m_length, a_type, nullptr));
                }
                return &(result->base);
            } else if( is_dimension_constant ) {
                if( m_dims[dim - 1].m_length == nullptr ) {
                    // For Deferred-shape allocatable return, calculate size at runtime
                    return ASR::make_ArraySize_t(al, a_loc, a_v, a_dim, a_type, a_value);
                }
                LCOMPILERS_ASSERT(m_dims[dim - 1].m_length);
                return &(m_dims[dim - 1].m_length->base);
            }
        }
    } else if( ASR::is_a<ASR::ArrayReshape_t>(*a_v) && for_type ) {
        ASR::ArrayReshape_t* array_reshape = ASR::down_cast<ASR::ArrayReshape_t>(a_v);
        ASR::dimension_t* m_dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(array_reshape->m_type, m_dims);
        if( ASRUtils::is_fixed_size_array(array_reshape->m_type) ) {
            if( a_dim == nullptr ) {
                return &(ASRUtils::make_IntegerConstant_util(al, a_loc,
                    ASRUtils::get_fixed_size_of_array(array_reshape->m_type), a_type)->base);
            } else if( is_dimension_constant ) {
                return &(m_dims[dim - 1].m_length->base);
            }
        } else {
            if( a_dim == nullptr ) {
                if( n_dims == 0 || m_dims[0].m_length == nullptr ) {
                    return ASR::make_ArraySize_t(al, a_loc, a_v, a_dim, a_type, a_value);
                }
                ASR::expr_t* result = m_dims[0].m_length;
                for( size_t i = 1; i < n_dims; i++ ) {
                    if( m_dims[i].m_length == nullptr ) {
                        return ASR::make_ArraySize_t(al, a_loc, a_v, a_dim, a_type, a_value);
                    }
                    result = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, a_loc,
                        result, ASR::binopType::Mul, m_dims[i].m_length, a_type, nullptr));
                }
                return &(result->base);
            } else if( is_dimension_constant ) {
                if( m_dims[dim - 1].m_length == nullptr ) {
                    return ASR::make_ArraySize_t(al, a_loc, a_v, a_dim, a_type, a_value);
                }
                LCOMPILERS_ASSERT(m_dims[dim - 1].m_length);
                return &(m_dims[dim - 1].m_length->base);
            }
        }
    } else if( ASR::is_a<ASR::IntrinsicElementalFunction_t>(*a_v) && for_type ) {
        ASR::IntrinsicElementalFunction_t* elemental = ASR::down_cast<ASR::IntrinsicElementalFunction_t>(a_v);
        for( size_t i = 0; i < elemental->n_args; i++ ) {
            if( ASRUtils::is_array(ASRUtils::expr_type(elemental->m_args[i])) ) {
                return make_ArraySize_t_util(al, a_loc, elemental->m_args[i], a_dim, a_type, a_value, for_type);
            }
        }
    }
    if( ASR::is_a<ASR::ArraySection_t>(*a_v) ) {
        ASR::ArraySection_t* array_section_t = ASR::down_cast<ASR::ArraySection_t>(a_v);
        if( a_dim == nullptr ) {
            ASR::asr_t* const1 = &(ASRUtils::make_IntegerConstant_util(al, a_loc, 1, a_type)->base);
            ASR::asr_t* size = const1;
            for( size_t i = 0; i < array_section_t->n_args; i++ ) {
                ASR::expr_t* start = array_section_t->m_args[i].m_left;
                ASR::expr_t* end = array_section_t->m_args[i].m_right;
                ASR::expr_t* d = array_section_t->m_args[i].m_step;
                if( (start == nullptr || end == nullptr || d == nullptr) &&
                    !ASRUtils::is_array(ASRUtils::expr_type(end))){
                    continue;
                }
                ASR::expr_t* plus1 = nullptr;
                // Case: A(:, iact) where iact is an array
                if( ASRUtils::is_array(ASRUtils::expr_type(end)) ) {
                    ASR::ttype_t* arr_type = ASRUtils::expr_type(end);
                    bool is_func_with_unknown_return = (ASR::is_a<ASR::FunctionCall_t>(*end) &&
                        ASRUtils::is_allocatable(ASRUtils::expr_type(end))) || ASR::is_a<ASR::IntrinsicArrayFunction_t>(*end);
                    if( ASRUtils::is_fixed_size_array(arr_type) ) {
                        int64_t arr_size = ASRUtils::get_fixed_size_of_array(arr_type);
                        plus1 = ASRUtils::make_IntegerConstant_util(al, a_loc, arr_size, a_type);
                    } else {
                        plus1 = ASRUtils::EXPR(ASRUtils::make_ArraySize_t_util(al, end->base.loc, end,
                            nullptr, a_type, ASRUtils::expr_value(end), !is_func_with_unknown_return));
                    }
                } else {
                    plus1 = triplet_extent(al, a_loc, start, end, d, a_type);
                }
                size = ASR::make_IntegerBinOp_t(al, a_loc, ASRUtils::EXPR(size),
                    ASR::binopType::Mul, plus1, a_type, nullptr);
            }
            return size;
        } else if( is_dimension_constant ) {
            ASR::asr_t* const1 = &(ASRUtils::make_IntegerConstant_util(al, a_loc, 1, a_type)->base);

            // ArraySection arguments include scalar indices as well. For
            // ArraySize(section, dim=k), `k` is over the resulting section
            // rank, so we must skip scalar-indexed dimensions when mapping
            // to section args.
            ASR::array_index_t* section_arg = nullptr;
            int64_t logical_dim = 0;
            for (size_t i = 0; i < array_section_t->n_args; i++) {
                ASR::expr_t* i_start = array_section_t->m_args[i].m_left;
                ASR::expr_t* i_end = array_section_t->m_args[i].m_right;
                ASR::expr_t* i_step = array_section_t->m_args[i].m_step;
                bool is_scalar_index = (i_start == nullptr) && (i_step == nullptr)
                    && !ASRUtils::is_array(ASRUtils::expr_type(i_end));
                if (is_scalar_index) {
                    continue;
                }
                logical_dim += 1;
                if (logical_dim == dim) {
                    section_arg = &array_section_t->m_args[i];
                    break;
                }
            }

            if (section_arg == nullptr) {
                return const1;
            }

            ASR::expr_t* start = section_arg->m_left;
            ASR::expr_t* end = section_arg->m_right;
            ASR::expr_t* d = section_arg->m_step;

            // Case: A(:, iact) where iact is an array and dim = 2
            if( ASRUtils::is_array(ASRUtils::expr_type(end)) ) {
                bool is_func_with_unknown_return = (ASR::is_a<ASR::FunctionCall_t>(*end) &&
                        ASRUtils::is_allocatable(ASRUtils::expr_type(end))) || ASR::is_a<ASR::IntrinsicArrayFunction_t>(*end);
                ASR::ttype_t* arr_type = ASRUtils::expr_type(end);
                if( ASRUtils::is_fixed_size_array(arr_type) ) {
                    int64_t arr_size = ASRUtils::get_fixed_size_of_array(arr_type);
                    return &(ASRUtils::make_IntegerConstant_util(al, a_loc, arr_size, a_type)->base);
                } else {
                    return ASRUtils::make_ArraySize_t_util(al, end->base.loc, end,
                        nullptr, a_type, ASRUtils::expr_value(end), !is_func_with_unknown_return);
                }
            }

            if( start == nullptr && d == nullptr ) {
                return const1;
            }
            return &(triplet_extent(al, a_loc, start, end, d, a_type)->base);
        }
    }
    if( ASR::is_a<ASR::StructInstanceMember_t>(*a_v) ) {
        ASR::StructInstanceMember_t* sim = ASR::down_cast<ASR::StructInstanceMember_t>(a_v);
        if( sim->m_v != nullptr &&
            ASRUtils::is_array(ASRUtils::expr_type(sim->m_v)) &&
            !ASRUtils::is_array(ASRUtils::symbol_type(sim->m_m)) ) {
            bool can_unwrap = !for_type;
            if( for_type ) {
                ASR::expr_t* inner = ASRUtils::get_past_array_physical_cast(sim->m_v);
                if( ASR::is_a<ASR::Var_t>(*inner) ||
                    ASR::is_a<ASR::StructInstanceMember_t>(*inner) ||
                    ASR::is_a<ASR::FunctionParam_t>(*inner) ||
                    ((ASR::is_a<ASR::ArraySection_t>(*inner) ||
                      ASR::is_a<ASR::ArrayItem_t>(*inner)) &&
                     (a_dim == nullptr || is_dimension_constant)) ) {
                    can_unwrap = true;
                }
            }
            if( can_unwrap ) {
                return make_ArraySize_t_util(al, a_loc, sim->m_v, a_dim, a_type,
                    a_value, for_type);
            }
        }
    }
    if( ASR::is_a<ASR::ArrayItem_t>(*a_v) ) {
        ASR::ArrayItem_t* array_item_t = ASR::down_cast<ASR::ArrayItem_t>(a_v);
        LCOMPILERS_ASSERT(ASRUtils::is_array(array_item_t->m_type));
        // `w%u(2)` with `w` an array is an array although its subscripts are
        // scalar: it takes one element of the component from every element of
        // the base, so it has as many elements as the base. The subscripts
        // below are the sizes of vector subscripts, which these are not.
        ASR::expr_t* shape_base = ASRUtils::struct_base_lending_shape(array_item_t);
        if( shape_base != nullptr ) {
            return make_ArraySize_t_util(al, a_loc, shape_base, a_dim, a_type,
                a_value, for_type);
        }
        if( for_type ) {
            LCOMPILERS_ASSERT(!ASRUtils::is_allocatable(array_item_t->m_type) &&
                              !ASRUtils::is_pointer(array_item_t->m_type));
        }
        // Only the vector subscripts are dimensions of the result; a
        // scalar subscript selects a single position.
        std::vector<ASR::expr_t*> vector_subscripts;
        for( size_t i = 0; i < array_item_t->n_args; i++ ) {
            ASR::expr_t* subscript = array_item_t->m_args[i].m_right;
            if( subscript && ASRUtils::is_array(ASRUtils::expr_type(subscript)) ) {
                vector_subscripts.push_back(subscript);
            }
        }
        if( a_dim == nullptr ) {
            ASR::asr_t* const1 = &(ASRUtils::make_IntegerConstant_util(al, a_loc, 1, a_type)->base);
            ASR::asr_t* size = const1;
            for( ASR::expr_t* subscript: vector_subscripts ) {
                ASR::expr_t* end = ASRUtils::EXPR(make_ArraySize_t_util(al, a_loc,
                    subscript, a_dim, a_type, nullptr, for_type));
                size = ASR::make_IntegerBinOp_t(al, a_loc, ASRUtils::EXPR(size),
                    ASR::binopType::Mul, end, a_type, nullptr);
            }
            return size;
        } else if( is_dimension_constant && dim >= 1
                && (size_t) dim <= vector_subscripts.size() ) {
            return make_ArraySize_t_util(al, a_loc, vector_subscripts[dim - 1],
                nullptr, a_type, nullptr, for_type);
        }
    }
    if( is_binop_expr(a_v) && for_type ) {
        ASR::expr_t* lhs = extract_member_from_binop(a_v, 0);
        ASR::expr_t* rhs = extract_member_from_binop(a_v, 1);
        // A scalar operand, either bare (e.g. `x > t`) or wrapped in an
        // ArrayBroadcast, has no shape; take the size from the other side.
        if( ASR::is_a<ASR::ArrayBroadcast_t>(*rhs) ||
                !ASRUtils::is_array(ASRUtils::expr_type(rhs)) ) {
            return make_ArraySize_t_util(al, a_loc, lhs, a_dim, a_type, a_value, for_type);
        } else if( ASR::is_a<ASR::ArrayBroadcast_t>(*lhs) ||
                !ASRUtils::is_array(ASRUtils::expr_type(lhs)) ) {
            return make_ArraySize_t_util(al, a_loc, rhs, a_dim, a_type, a_value, for_type);
        } else if( ASR::is_a<ASR::Var_t>(*rhs) ||
                   ASR::is_a<ASR::ArraySection_t>(*rhs) ) {
            return make_ArraySize_t_util(al, a_loc, rhs, a_dim, a_type, a_value, for_type);
        } else {
            return make_ArraySize_t_util(al, a_loc, lhs, a_dim, a_type, a_value, for_type);
        }
    } else if( is_unaryop_expr(a_v) && for_type ) {
        return make_ArraySize_t_util(al, a_loc, extract_member_from_unaryop(a_v), a_dim, a_type, a_value, for_type);
    } else if( ASR::is_a<ASR::Cast_t>(*a_v) && for_type ) {
        // Cast preserves array shape; recurse into its argument.
        return make_ArraySize_t_util(al, a_loc,
            ASR::down_cast<ASR::Cast_t>(a_v)->m_arg, a_dim, a_type, a_value, for_type);
    } else if( ASR::is_a<ASR::ArrayConstructor_t>(*a_v) && for_type ) {
        ASR::ArrayConstructor_t* array_constructor = ASR::down_cast<ASR::ArrayConstructor_t>(a_v);
        ASR::expr_t* constructor_size = get_ArrayConstructor_size(al, array_constructor);
        if( constructor_size == nullptr ) {
            // The elements of an implied-do loop whose values have sizes
            // that depend on its variable are counted here if its bounds
            // are known at compile time; a type cannot hold the statements
            // that count them at run time, so their number is estimated
            // otherwise. The estimate clamps every trip count at zero: the
            // inner sizes are then convex in the outer variable if they
            // are linear in it before clamping, and the closed form is
            // their exact sum or more. It can be less for other inner
            // sizes, such as `i / 2`, `i * (n - i)` or a stepped loop.
            std::map<ASR::symbol_t*, int64_t> values;
            uint64_t iterations = implied_do_loop_size_count_limit;
            int64_t count = 0;
            if( count_constructor_elements(al, a_v, values, iterations, count) ) {
                return &(ASRUtils::make_IntegerConstant_util(al, a_loc, count, a_type)->base);
            }
            ArraySizeStatements no_statements{nullptr, nullptr};
            constructor_size = get_ArrayConstructor_size(al,
                array_constructor, &no_statements, true);
        }
        return &(constructor_size->base);
    } else {
        ASR::dimension_t* m_dims = nullptr;
        size_t n_dims = 0;
        if (array_func_type != nullptr) n_dims = ASRUtils::extract_dimensions_from_ttype(array_func_type, m_dims);
        else n_dims = ASRUtils::extract_dimensions_from_ttype(ASRUtils::expr_type(a_v), m_dims);
        bool is_dimension_dependent_only_on_arguments_ = is_dimension_dependent_only_on_arguments(m_dims, n_dims);

        // An assumed-rank array carries no dimensions: its rank and extents
        // are those of the actual argument, known only at run time.
        bool compute_size = (is_dimension_dependent_only_on_arguments_ &&
            (is_dimension_constant || a_dim == nullptr) &&
            !ASRUtils::is_assumed_rank_array(array_func_type != nullptr
                ? array_func_type : ASRUtils::expr_type(a_v)));
        if( compute_size && for_type ) {
            ASR::dimension_t* m_dims = nullptr;
            if (array_func_type != nullptr) n_dims = ASRUtils::extract_dimensions_from_ttype(array_func_type, m_dims);
            else n_dims = ASRUtils::extract_dimensions_from_ttype(ASRUtils::expr_type(a_v), m_dims);
            if( a_dim == nullptr ) {
                ASR::asr_t* size = &(ASRUtils::make_IntegerConstant_util(al, a_loc, 1, a_type)->base);
                for( size_t i = 0; i < n_dims; i++ ) {
                    // The declared extents keep their own kind, which need
                    // not be the kind `a_type` of the size asked for.
                    size = ASR::make_IntegerBinOp_t(al, a_loc, ASRUtils::EXPR(size),
                        ASR::binopType::Mul, CastingUtil::perform_casting(
                            m_dims[i].m_length, a_type, al, a_loc),
                        a_type, nullptr);
                }
                return size;
            } else if( is_dimension_constant ) {
                return (ASR::asr_t*) m_dims[dim - 1].m_length;
            }
        }
    }


    if( for_type ) {
        LCOMPILERS_ASSERT_MSG(
            ASR::is_a<ASR::Var_t>(*a_v) ||
            ASR::is_a<ASR::StructInstanceMember_t>(*a_v) ||
            ASR::is_a<ASR::FunctionParam_t>(*a_v),
            "Found ASR::exprType::" + std::to_string(a_v->type));
    }

    return ASR::make_ArraySize_t(al, a_loc, a_v, a_dim, a_type, a_value);
}

ASR::ttype_t* substitute_class_type_parameter(Allocator& al,
                                              ASR::TypeParameter_t* param,
                                              ASR::ttype_t* subs,
                                              ASR::symbol_t* subs_sym)
{
    if (!param->m_is_class || subs_sym == nullptr) return subs;
    if (!ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(subs))) return subs;
    ASR::dimension_t* m_dims = nullptr;
    size_t n_dims = ASRUtils::extract_dimensions_from_ttype(subs, m_dims);
    ASR::ttype_t* t = ASRUtils::make_StructType_t_util(al, subs->base.loc,
        subs_sym, false);
    if (n_dims > 0) {
        t = ASRUtils::make_Array_t_util(al, subs->base.loc, t, m_dims, n_dims);
    }
    return t;
}

ASR::ttype_t* make_StructType_t_util(Allocator& al,
                                     Location loc,
                                     ASR::symbol_t* derived_type_sym,
                                     bool is_cstruct)
{
    ASR::Struct_t* derived_type = ASR::down_cast<ASR::Struct_t>(
        ASRUtils::symbol_get_past_external(derived_type_sym));

    if ( derived_type->m_struct_signature != nullptr ) {
        ASR::StructType_t* struct_type = ASR::down_cast<ASR::StructType_t>(derived_type->m_struct_signature);
        // if ( struct_type->m_is_cstruct == is_cstruct ) {
        //     // return already constructed struct type
        //     return derived_type->m_struct_signature;
        // }

        if ( struct_type->m_is_cstruct != is_cstruct ) {
            /*
                This if for the cases where a struct type is declared as class(XX) in Fortran
                For the example given below, in subroutine method, `list` is used as a class type

                module list_module

                type :: list
                    type(list), pointer :: child => null()
                ! contains
                !    procedure :: method
                end type list

                contains

                subroutine method(self)
                    class(list), intent(inout) :: self
                    print *, 'associated: ', associated(self%child)
                end subroutine method

                end module list_module
            */
            return ASRUtils::TYPE(ASR::make_StructType_t(al,
                struct_type->base.base.loc, struct_type->m_data_member_types,
                struct_type->n_data_member_types, nullptr, 0, is_cstruct,
                struct_type->m_is_unlimited_polymorphic));
        }
        return derived_type->m_struct_signature;
    }

    std::string derived_type_name = derived_type->m_name;

    Vec<ASR::ttype_t*> member_types;
    member_types.reserve(al, derived_type->n_members);

    for (size_t i = 0; i < derived_type->n_members; i++) {
        std::string member_name = derived_type->m_members[i];
        ASR::symbol_t* sym = derived_type->m_symtab->get_symbol(member_name);
        if (sym && ASR::is_a<ASR::Variable_t>(*sym)) {
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(
                ASRUtils::symbol_get_past_external(sym));
            if (ASRUtils::symbol_get_past_external(derived_type_sym) == ASRUtils::symbol_get_past_external(var->m_type_declaration)) {
                // this is self referential, so we can directly take it
                ASR::StructType_t* stype = ASR::down_cast<ASR::StructType_t>(ASRUtils::extract_type(var->m_type));
                return ASRUtils::TYPE(
                    ASR::make_StructType_t(al, loc, stype->m_data_member_types,
                                           stype->n_data_member_types,
                                           nullptr,
                                           0,
                                           is_cstruct,
                                           stype->m_is_unlimited_polymorphic
                                           )
                );
            }
            ASR::ttype_t* member_type = var->m_type;
            // The signature is shared by every scope that uses the type, so
            // a procedure component is recorded with the opaque procedure
            // type: its interface can reference symbols of its own scope.
            if (ASR::is_a<ASR::FunctionType_t>(*ASRUtils::type_get_past_pointer(member_type))) {
                member_type = ASRUtils::make_opaque_procedure_type(al,
                    member_type->base.loc, nullptr);
                if (ASR::is_a<ASR::Pointer_t>(*var->m_type)) {
                    member_type = ASRUtils::TYPE(ASR::make_Pointer_t(al,
                        member_type->base.loc, member_type));
                }
            }
            member_types.push_back(al, member_type);
        }
    }
    return ASRUtils::TYPE(
        ASR::make_StructType_t(al,
                               loc,
                               member_types.p,
                               member_types.n,
                               nullptr,
                               0,
                               is_cstruct,
                               (derived_type_name == "~unlimited_polymorphic_type" || derived_type_name == "~assumed_type") ? true : false));
}

ASR::expr_t* get_compile_time_array_size(Allocator& al, ASR::ttype_t* array_type){
    LCOMPILERS_ASSERT(ASR::is_a<ASR::Array_t>(*
        ASRUtils::type_get_past_allocatable_pointer(array_type)));
    ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(
        ASRUtils::type_get_past_allocatable_pointer(array_type));
    if (array_t->m_physical_type == ASR::array_physical_typeType::AssumedRankArray) {
        return nullptr;
    }
    int64_t array_size = ASRUtils::get_fixed_size_of_array(array_type);
    if(array_size != -1){
            return ASRUtils::EXPR(
                ASR::make_IntegerConstant_t(al, array_type->base.loc, array_size,
                ASRUtils::TYPE(ASR::make_Integer_t(al, array_type->base.loc, 8))));
    }
    return nullptr;
}

template<typename T>
ASR::expr_t* get_binop_size_var(ASR::expr_t* x) {
    ASR::expr_t* left = get_expr_size_expr(ASR::down_cast<T>(x)->m_left, true);
    ASR::expr_t* right = get_expr_size_expr(ASR::down_cast<T>(x)->m_right, true);
    if (left && ASRUtils::is_array(ASRUtils::expr_type(left))) {
        return get_expr_size_expr(left, true);
    } else if (right && ASRUtils::is_array(ASRUtils::expr_type(right))) {
        return get_expr_size_expr(right, true);
    }
    return nullptr;
}

// Get past expressions to get the expr which will be used to calculate ArraySize.
// This should only return one of Var, ArrayPhysicalCast, StructInstanceMember, BitCast, or ArrayConstant.
// This should never return nullptr for regular calls, nullptr is only used for traversing binop to find an array.
ASR::expr_t* get_expr_size_expr(ASR::expr_t* x, bool inside_binop /* = false*/) {
    if (ASR::is_a<ASR::Var_t>(*x) ||
        ASR::is_a<ASR::ArrayPhysicalCast_t>(*x) ||
        ASR::is_a<ASR::BitCast_t>(*x) ||
        ASR::is_a<ASR::ArrayConstant_t>(*x) ||
        ASR::is_a<ASR::ArrayConstructor_t>(*x) ||
        ASR::is_a<ASR::ArraySection_t>(*x)) {
        return x;
    }

    if (ASR::is_a<ASR::IntegerBinOp_t>(*x)) {
        return get_binop_size_var<ASR::IntegerBinOp_t>(x);
    } else if (ASR::is_a<ASR::RealBinOp_t>(*x)) {
        return get_binop_size_var<ASR::RealBinOp_t>(x);
    } else if (ASR::is_a<ASR::ComplexBinOp_t>(*x)) {
        return get_binop_size_var<ASR::ComplexBinOp_t>(x);
    } else if (ASR::is_a<ASR::LogicalBinOp_t>(*x)) {
        return get_binop_size_var<ASR::LogicalBinOp_t>(x);
    } else if (ASR::is_a<ASR::UnsignedIntegerBinOp_t>(*x)) {
        return get_binop_size_var<ASR::UnsignedIntegerBinOp_t>(x);
    } else if (ASR::is_a<ASR::IntegerCompare_t>(*x)) {
        return get_binop_size_var<ASR::IntegerCompare_t>(x);
    } else if (ASR::is_a<ASR::RealCompare_t>(*x)) {
        return get_binop_size_var<ASR::RealCompare_t>(x);
    } else if (ASR::is_a<ASR::ComplexCompare_t>(*x)) {
        return get_binop_size_var<ASR::ComplexCompare_t>(x);
    } else if (ASR::is_a<ASR::LogicalCompare_t>(*x)) {
        return get_binop_size_var<ASR::LogicalCompare_t>(x);
    } else if (ASR::is_a<ASR::UnsignedIntegerCompare_t>(*x)) {
        return get_binop_size_var<ASR::UnsignedIntegerCompare_t>(x);
    } else if (ASR::is_a<ASR::StringCompare_t>(*x)) {
        return get_binop_size_var<ASR::StringCompare_t>(x);
    } else if (ASR::is_a<ASR::OverloadedCompare_t>(*x)) {
        return get_binop_size_var<ASR::OverloadedCompare_t>(x);
    } else if (ASR::is_a<ASR::StringConcat_t>(*x)) {
        return get_binop_size_var<ASR::StringConcat_t>(x);
    } else if (ASR::is_a<ASR::IntegerUnaryMinus_t>(*x)) {
        ASR::expr_t* arg = ASR::down_cast<ASR::IntegerUnaryMinus_t>(x)->m_arg;
        if (ASRUtils::is_array(ASRUtils::expr_type(arg))) {
            return get_expr_size_expr(arg);
        }
    } else if (ASR::is_a<ASR::RealUnaryMinus_t>(*x)) {
        ASR::expr_t* arg = ASR::down_cast<ASR::RealUnaryMinus_t>(x)->m_arg;
        if (ASRUtils::is_array(ASRUtils::expr_type(arg))) {
            return get_expr_size_expr(arg);
        }
    } else if (ASR::is_a<ASR::ComplexUnaryMinus_t>(*x)) {
        ASR::expr_t* arg = ASR::down_cast<ASR::ComplexUnaryMinus_t>(x)->m_arg;
        if (ASRUtils::is_array(ASRUtils::expr_type(arg))) {
            return get_expr_size_expr(arg);
        }
    } else if (ASR::is_a<ASR::Cast_t>(*x)) {
        ASR::expr_t* arg = ASR::down_cast<ASR::Cast_t>(x)->m_arg;
        if (ASRUtils::is_array(ASRUtils::expr_type(arg))) {
            return get_expr_size_expr(arg);
        }
    } else if (ASR::is_a<ASR::StringSection_t>(*x)) {
        ASR::expr_t* arg = ASR::down_cast<ASR::StringSection_t>(x)->m_arg;
        if (ASRUtils::is_array(ASRUtils::expr_type(arg))) {
            return get_expr_size_expr(arg);
        }
    } else if (ASR::is_a<ASR::LogicalNot_t>(*x)) {
        ASR::expr_t* arg = ASR::down_cast<ASR::LogicalNot_t>(x)->m_arg;
        if (ASRUtils::is_array(ASRUtils::expr_type(arg))) {
            return get_expr_size_expr(arg);
        }
    } else if (ASR::is_a<ASR::IntrinsicElementalFunction_t>(*x)) {
        ASR::IntrinsicElementalFunction_t* elemental_f = ASR::down_cast<ASR::IntrinsicElementalFunction_t>(x);

        // If any argument is an array other arguments must be the same shape
        for (size_t i = 0; i < elemental_f->n_args; i++) {
            if (ASRUtils::is_array(ASRUtils::expr_type(elemental_f->m_args[i]))) {
                return get_expr_size_expr(elemental_f->m_args[i]);
            }
        }
    } else if (ASR::is_a<ASR::FunctionCall_t>(*x)) {
        ASR::FunctionCall_t* func_call = ASR::down_cast<ASR::FunctionCall_t>(x);
        if (ASRUtils::is_elemental(func_call->m_name)) {
            // If any argument is an array other arguments must be the same shape
            if (ASR::expr_t* shape_arg = elemental_call_shape_arg(*func_call)) {
                return get_expr_size_expr(shape_arg);
            }
            // m_dt is also an argument
            if (func_call->m_dt && ASRUtils::is_array(ASRUtils::expr_type(func_call->m_dt))) {
                return get_expr_size_expr(func_call->m_dt);
            }
        }
    } else if (ASR::is_a<ASR::ComplexRe_t>(*x)) {
        ASR::expr_t* arg = ASR::down_cast<ASR::ComplexRe_t>(x)->m_arg;
        if (ASRUtils::is_array(ASRUtils::expr_type(arg))) {
            return get_expr_size_expr(arg);
        }
    } else if (ASR::is_a<ASR::ComplexIm_t>(*x)) {
        ASR::expr_t* arg = ASR::down_cast<ASR::ComplexIm_t>(x)->m_arg;
        if (ASRUtils::is_array(ASRUtils::expr_type(arg))) {
            return get_expr_size_expr(arg);
        }
    } else if (ASR::is_a<ASR::StructInstanceMember_t>(*x)) {
        ASR::StructInstanceMember_t* sim = ASR::down_cast<ASR::StructInstanceMember_t>(x);
        if (ASRUtils::is_array(ASRUtils::expr_type(sim->m_v))) {
            return get_expr_size_expr(sim->m_v);
        }
    }

    if (ASR::is_a<ASR::StructInstanceMember_t>(*x)) {
        return x;
    } else if (inside_binop) {
        return nullptr;
    } else {
        return nullptr;
    }
}


ASR::ttype_t* typed_expr_type(const ASR::expr_t *e)
{
    if (e == nullptr) return nullptr;
    if (!ASR::is_a<ASR::Var_t>(*e)) return ASRUtils::expr_type(e);
    ASR::symbol_t *s = ASR::down_cast<ASR::Var_t>(e)->m_v;
    if (s == nullptr) return nullptr;
    if (ASR::is_a<ASR::ExternalSymbol_t>(*s)) {
        s = ASR::down_cast<ASR::ExternalSymbol_t>(s)->m_external;
        if (s == nullptr || ASR::is_a<ASR::ExternalSymbol_t>(*s)) return nullptr;
    }
    if (!ASR::is_a<ASR::Function_t>(*s) && !ASR::is_a<ASR::Variable_t>(*s)
            && !ASR::is_a<ASR::Struct_t>(*s)) {
        return nullptr;
    }
    return ASRUtils::expr_type(e);
}

bool is_procedure_type(ASR::ttype_t *t)
{
    return t != nullptr
        && ASR::is_a<ASR::FunctionType_t>(*ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable_pointer(t)));
}

bool is_struct_like_type(ASR::ttype_t *t)
{
    if (t == nullptr) return false;
    ASR::ttype_t *t2 = ASRUtils::type_get_past_array(
        ASRUtils::type_get_past_allocatable_pointer(t));
    return ASR::is_a<ASR::StructType_t>(*t2) || ASRUtils::is_class_type(t2);
}

// `check_equal_type` does not look at a character length, but a caller
// compiled against `character(len=5)` reserves five bytes for a result the
// implementation writes ten into.
static InterfaceMismatch string_length_mismatch(const std::string &what,
    ASR::ttype_t *impl, ASR::ttype_t *decl, const std::string &code)
{
    if (impl == nullptr || decl == nullptr) return {};
    if (!ASRUtils::is_character(*impl) || !ASRUtils::is_character(*decl)) {
        return {};
    }
    ASR::String_t *a = ASRUtils::get_string_type(impl);
    ASR::String_t *b = ASRUtils::get_string_type(decl);
    if (a == nullptr || b == nullptr) return {};
    int64_t a_len = -1, b_len = -1;
    if (a->m_len == nullptr || b->m_len == nullptr) return {};
    if (!ASRUtils::extract_value(ASRUtils::expr_value(a->m_len), a_len) ||
            !ASRUtils::extract_value(ASRUtils::expr_value(b->m_len), b_len)) {
        return {};
    }
    if (a_len == b_len) return {};
    return {true, code, what + " must have character length " +
        std::to_string(b_len) + ", not " + std::to_string(a_len)};
}

// The dummy argument `impl` declares at position `i`, compared against the one
// `decl` declares in the same position.
static InterfaceMismatch argument_mismatch(const std::string &what, size_t i,
    ASR::Function_t *impl, ASR::Function_t *decl, bool use_expr_context)
{
    if (!ASR::is_a<ASR::Var_t>(*impl->m_args[i]) ||
            !ASR::is_a<ASR::Var_t>(*decl->m_args[i])) {
        return {};
    }
    ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(impl->m_args[i])->m_v;
    ASR::symbol_t *decl_sym = ASR::down_cast<ASR::Var_t>(decl->m_args[i])->m_v;
    if (!ASR::is_a<ASR::Variable_t>(*sym) ||
            !ASR::is_a<ASR::Variable_t>(*decl_sym)) {
        return {};
    }
    ASR::Variable_t *arg = ASR::down_cast<ASR::Variable_t>(sym);
    ASR::Variable_t *decl_arg = ASR::down_cast<ASR::Variable_t>(decl_sym);
    std::string which = what + ", argument " + std::to_string(i + 1) +
        " '" + std::string(arg->m_name) + "',";
    if (arg->m_intent != decl_arg->m_intent) {
        return {true, "argument_intent_matches",
            which + " must have the same intent as '" +
            std::string(decl_arg->m_name) + "'"};
    }
    if (arg->m_presence != decl_arg->m_presence) {
        return {true, "argument_presence_matches",
            which + " must agree with '" + std::string(decl_arg->m_name) +
            "' on the OPTIONAL attribute"};
    }
    if (arg->m_value_attr != decl_arg->m_value_attr) {
        return {true, "argument_value_matches",
            which + " must agree with '" + std::string(decl_arg->m_name) +
            "' on the VALUE attribute"};
    }
    ASR::ttype_t *type = arg->m_type;
    ASR::ttype_t *decl_type = decl_arg->m_type;
    if (type == nullptr || decl_type == nullptr) return {};
    if (ASRUtils::is_allocatable(type) != ASRUtils::is_allocatable(decl_type)) {
        return {true, "argument_allocatable_matches",
            which + " must agree with '" + std::string(decl_arg->m_name) +
            "' on the ALLOCATABLE attribute"};
    }
    if (ASRUtils::is_pointer(type) != ASRUtils::is_pointer(decl_type)) {
        return {true, "argument_pointer_matches",
            which + " must agree with '" + std::string(decl_arg->m_name) +
            "' on the POINTER attribute"};
    }
    if (ASRUtils::extract_n_dims_from_ttype(type) !=
            ASRUtils::extract_n_dims_from_ttype(decl_type)) {
        return {true, "argument_rank_matches",
            which + " must have rank " + std::to_string(
                ASRUtils::extract_n_dims_from_ttype(decl_type))};
    }
    // A derived type argument spells its members out inline, so two
    // structurally different types can name the same type; those are compared
    // by the dedicated struct checks instead.
    if (is_struct_like_type(type) || is_struct_like_type(decl_type) ||
            is_procedure_type(type) || is_procedure_type(decl_type)) {
        return {};
    }
    if (!ASRUtils::check_equal_type(type, decl_type,
            use_expr_context ? impl->m_args[i] : nullptr,
            use_expr_context ? decl->m_args[i] : nullptr)) {
        return {true, "argument_type_matches",
            which + " must have type " +
            ASRUtils::get_type_code(decl_type) + ", not " +
            ASRUtils::get_type_code(type)};
    }
    return {};
}

InterfaceMismatch interface_mismatch(const std::string &what,
    ASR::Function_t *impl, ASR::Function_t *decl, size_t skip,
    bool use_expr_context)
{
    bool decl_is_function = decl->m_return_var != nullptr;
    bool is_function = impl->m_return_var != nullptr;
    if (decl_is_function != is_function) {
        return {true, "result_kind_matches", what + " must be a " +
            std::string(decl_is_function ? "function" : "subroutine")};
    }
    if (decl_is_function && is_function) {
        ASR::ttype_t *decl_type = typed_expr_type(decl->m_return_var);
        ASR::ttype_t *type = typed_expr_type(impl->m_return_var);
        if (decl_type != nullptr && type != nullptr &&
                !is_struct_like_type(decl_type) && !is_struct_like_type(type)) {
            if (!ASRUtils::check_equal_type(type, decl_type,
                    use_expr_context ? impl->m_return_var : nullptr,
                    use_expr_context ? decl->m_return_var : nullptr)) {
                return {true, "result_type_matches", what + " must return " +
                    ASRUtils::get_type_code(decl_type) + ", not " +
                    ASRUtils::get_type_code(type)};
            }
            InterfaceMismatch m = string_length_mismatch(what + " result",
                type, decl_type, "result_type_matches");
            if (m.mismatch) return m;
        }
    }
    if (impl->n_args != decl->n_args) {
        return {true, "argument_count_matches", what + " must take " +
            std::to_string(decl->n_args) + " arguments, not " +
            std::to_string(impl->n_args)};
    }
    for (size_t i = 0; i < impl->n_args; i++) {
        if (i == skip) continue;
        InterfaceMismatch m = argument_mismatch(what, i, impl, decl,
            use_expr_context);
        if (m.mismatch) return m;
    }
    return {};
}

size_t passed_object_index(const ASR::StructMethodDeclaration_t &x,
    ASR::Function_t *proc)
{
    if (x.m_is_nopass) return proc->n_args;
    if (x.m_self_argument == nullptr) return 0;
    std::string self_name = x.m_self_argument;
    for (size_t i = 0; i < proc->n_args; i++) {
        if (!ASR::is_a<ASR::Var_t>(*proc->m_args[i])) continue;
        if (self_name == std::string(ASRUtils::symbol_name(
                ASR::down_cast<ASR::Var_t>(proc->m_args[i])->m_v))) {
            return i;
        }
    }
    return proc->n_args;
}

// Whether code in module `m` can access the private entities of module
// `owner`: `m` is `owner` itself or one of its submodules.
static bool has_private_access(const ASR::Module_t *m,
    const ASR::Module_t *owner)
{
    std::set<const ASR::Module_t*> seen;
    while (m != nullptr && seen.insert(m).second) {
        if (m == owner || std::string(m->m_name) == owner->m_name) {
            return true;
        }
        if (m->m_parent_module == nullptr || m->m_symtab->parent == nullptr) {
            return false;
        }
        ASR::symbol_t *parent = m->m_symtab->parent->resolve_symbol(
            std::string(m->m_parent_module));
        parent = parent ? ASRUtils::symbol_get_past_external(parent) : nullptr;
        if (parent == nullptr || !ASR::is_a<ASR::Module_t>(*parent)) {
            return false;
        }
        m = ASR::down_cast<ASR::Module_t>(parent);
    }
    return false;
}

bool is_binding_accessible_in_extension(
    const ASR::StructMethodDeclaration_t &binding,
    const ASR::symbol_t *extension)
{
    if (binding.m_access != ASR::accessType::Private) return true;
    if (binding.m_parent_symtab == nullptr ||
            binding.m_parent_symtab->asr_owner == nullptr ||
            !ASR::is_a<ASR::symbol_t>(*binding.m_parent_symtab->asr_owner)) {
        return true;
    }
    ASR::Module_t *owner = get_sym_module0(
        ASR::down_cast<ASR::symbol_t>(binding.m_parent_symtab->asr_owner));
    if (owner == nullptr) return true;
    return has_private_access(get_sym_module0(extension), owner);
}

bool is_binding_overridable_in_extension(
    const ASR::StructMethodDeclaration_t &binding,
    const ASR::symbol_t *extension)
{
    // A deferred binding is overridden even where it is private and not
    // accessible: otherwise an abstract type with a private deferred binding
    // could never be completed outside its module. GFortran accepts this too.
    if (binding.m_is_deferred) return true;
    return is_binding_accessible_in_extension(binding, extension);
}

ASR::StructMethodDeclaration_t* overridden_binding(
    const ASR::StructMethodDeclaration_t &x)
{
    SymbolTable *symtab = x.m_parent_symtab;
    if (symtab == nullptr || symtab->asr_owner == nullptr ||
            !ASR::is_a<ASR::symbol_t>(*symtab->asr_owner)) {
        return nullptr;
    }
    ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(symtab->asr_owner);
    if (!ASR::is_a<ASR::Struct_t>(*owner)) return nullptr;
    ASR::symbol_t *parent = ASR::down_cast<ASR::Struct_t>(owner)->m_parent;
    // A parent cycle is diagnosed on its own; here it must only not loop.
    std::set<const ASR::Struct_t*> seen;
    // Only the nearest binding of the name is the one in effect in the parent
    // type; a deferred binding further up is already implemented by it.
    bool nearest = true;
    while (parent != nullptr) {
        parent = ASRUtils::symbol_get_past_external(parent);
        if (parent == nullptr || !ASR::is_a<ASR::Struct_t>(*parent)) {
            return nullptr;
        }
        ASR::Struct_t *s = ASR::down_cast<ASR::Struct_t>(parent);
        if (!seen.insert(s).second) return nullptr;
        ASR::symbol_t *sym = s->m_symtab->get_symbol(std::string(x.m_name));
        if (sym != nullptr &&
                ASR::is_a<ASR::StructMethodDeclaration_t>(*sym)) {
            ASR::StructMethodDeclaration_t *b =
                ASR::down_cast<ASR::StructMethodDeclaration_t>(sym);
            if (nearest ? is_binding_overridable_in_extension(*b, owner)
                    : is_binding_accessible_in_extension(*b, owner)) {
                return b;
            }
            nearest = false;
        }
        parent = s->m_parent;
    }
    return nullptr;
}

bool binding_overrides(const ASR::StructMethodDeclaration_t *x,
    const ASR::StructMethodDeclaration_t *target)
{
    std::set<const ASR::StructMethodDeclaration_t*> seen;
    while (x != nullptr && seen.insert(x).second) {
        if (x == target) return true;
        x = overridden_binding(*x);
    }
    return false;
}

ASR::StructMethodDeclaration_t* type_bound_specific_binding(
    ASR::symbol_t *specific, ASR::Struct_t *type)
{
    ASR::symbol_t *s = symbol_get_past_external(specific);
    if (s == nullptr || !ASR::is_a<ASR::StructMethodDeclaration_t>(*s)) {
        return nullptr;
    }
    ASR::StructMethodDeclaration_t *binding =
        ASR::down_cast<ASR::StructMethodDeclaration_t>(s);
    std::set<ASR::Struct_t*> seen;
    while (type != nullptr && seen.insert(type).second) {
        ASR::symbol_t *sym = type->m_symtab->get_symbol(
            std::string(binding->m_name));
        if (sym != nullptr && ASR::is_a<ASR::StructMethodDeclaration_t>(*sym)) {
            ASR::StructMethodDeclaration_t *b =
                ASR::down_cast<ASR::StructMethodDeclaration_t>(sym);
            if (binding_overrides(b, binding)) {
                return b;
            }
        }
        type = type->m_parent ? ASR::down_cast<ASR::Struct_t>(
            symbol_get_past_external(type->m_parent)) : nullptr;
    }
    return binding;
}

ASR::symbol_t* resolve_overridden_struct_method(ASR::FunctionCall_t *x)
{
    ASR::symbol_t *fn = symbol_get_past_external(x->m_name);
    if (!fn || !ASR::is_a<ASR::StructMethodDeclaration_t>(*fn) || x->m_dt == nullptr) {
        return nullptr;
    }
    ASR::ttype_t *dt_type = type_get_past_array(
        type_get_past_allocatable_pointer(expr_type(x->m_dt)));
    if (!dt_type || !ASR::is_a<ASR::StructType_t>(*dt_type)) {
        return nullptr;
    }
    ASR::symbol_t *dt_sym = symbol_get_past_external(
        get_struct_sym_from_struct_expr(x->m_dt));
    if (!dt_sym || !ASR::is_a<ASR::Struct_t>(*dt_sym)) {
        return nullptr;
    }
    ASR::StructMethodDeclaration_t *resolved = type_bound_specific_binding(
        fn, ASR::down_cast<ASR::Struct_t>(dt_sym));
    return (resolved && &resolved->base != fn) ? &resolved->base : nullptr;
}

InterfaceMismatch binding_override_mismatch(
    const ASR::StructMethodDeclaration_t &x, ASR::Function_t *proc,
    const std::string &what, bool use_expr_context)
{
    ASR::StructMethodDeclaration_t *base_decl = overridden_binding(x);
    if (base_decl == nullptr) return {};
    ASR::symbol_t *base_sym =
        ASRUtils::symbol_get_past_external(base_decl->m_proc);
    if (base_sym == nullptr || !ASR::is_a<ASR::Function_t>(*base_sym)) {
        return {};
    }
    ASR::Function_t *base = ASR::down_cast<ASR::Function_t>(base_sym);
    // An inherited binding names the very same procedure; only a binding that
    // names a different one overrides anything.
    if (base == proc) return {};

    if (x.m_is_nopass != base_decl->m_is_nopass) {
        return {true, "nopass_matches",
            what + " must agree on the NOPASS attribute"};
    }
    size_t self_index = passed_object_index(x, proc);
    size_t base_self_index = passed_object_index(*base_decl, base);
    if (self_index != base_self_index) {
        return {true, "passed_object_matches",
            what + " must take its passed-object dummy argument in the same "
            "position"};
    }
    // The passed-object dummy argument is declared with the type it is bound
    // to, so the two deliberately differ there.
    return interface_mismatch(what, proc, base, self_index, use_expr_context);
}

std::string get_format_type_code(ASR::ttype_t* type) {
    type = type_get_past_allocatable(type_get_past_pointer(type));
    switch (type->type) {
        case ASR::ttypeType::Integer: {
            return "I" + std::to_string(extract_kind_from_ttype_t(type));
        }
        case ASR::ttypeType::UnsignedInteger: {
            return "U" + std::to_string(extract_kind_from_ttype_t(type));
        }
        case ASR::ttypeType::Real: {
            return "R" + std::to_string(extract_kind_from_ttype_t(type));
        }
        case ASR::ttypeType::Complex: {
            std::string real = "R" + std::to_string(extract_kind_from_ttype_t(type));
            return "{" + real + "," + real + "}";
        }
        case ASR::ttypeType::Logical: {
            return "L" + std::to_string(
                ASR::down_cast<ASR::Logical_t>(type)->m_kind * 8);
        }
        case ASR::ttypeType::String: {
            ASR::String_t* str_type = ASR::down_cast<ASR::String_t>(type);
            std::string res = "S-";
            if (str_type->m_physical_type == ASR::DescriptorString) {
                res += "DESC";
            } else if (str_type->m_physical_type == ASR::CChar) {
                res += "CCHAR";
            } else {
                throw LCompilersException("Unhandled string physical type");
            }
            // The character kind tells the runtime how many bytes one
            // character occupies, so that it can transcode a kind 4 value to
            // UTF-8 and count field widths in characters rather than bytes.
            return res + "-K" + std::to_string(str_type->m_kind);
        }
        case ASR::ttypeType::CPtr: {
            return "CPtr";
        }
        default: {
            return "";
        }
    }
}

namespace {

// Replaces the variable `var` by the expression `value`.
class ImpliedDoLoopVarSubstituter :
        public ASR::BaseExprReplacer<ImpliedDoLoopVarSubstituter> {
public:
    ASR::symbol_t* var;
    ASR::expr_t* value;

    ImpliedDoLoopVarSubstituter(ASR::symbol_t* var, ASR::expr_t* value)
        : var(var), value(value) {}

    void replace_Var(ASR::Var_t* x) {
        if (x->m_v == var) {
            *current_expr = value;
        }
    }
};

}

ASR::expr_t* substitute_implied_do_loop_var(Allocator &al, ASR::expr_t* expr,
        ASR::symbol_t* var, ASR::expr_t* value) {
    ExprStmtDuplicator duplicator(al);
    ASR::expr_t* substituted = duplicator.duplicate_expr(expr);
    ImpliedDoLoopVarSubstituter substituter(var, value);
    substituter.current_expr = &substituted;
    substituter.replace_expr(substituted);
    return substituted;
}

static ASR::expr_t* get_ImpliedDoLoop_sum(Allocator& al, ASR::ImpliedDoLoop_t* idl,
        ASR::expr_t* term, ASR::expr_t* trip_count) {
    const Location& loc = idl->base.base.loc;
    ASRUtils::ASRBuilder builder(al, loc);
    ASR::ttype_t* sum_type = expr_type(trip_count);
    ASR::ttype_t* var_type = expr_type(idl->m_var);
    auto convert = [&](ASR::expr_t* e, ASR::ttype_t* type) {
        return extract_kind_from_ttype_t(expr_type(e)) ==
            extract_kind_from_ttype_t(type) ? e : builder.i2i_t(e, type);
    };
    ASR::expr_t* first = convert(idl->m_start, var_type);
    ASR::expr_t* last = nullptr;
    if (idl->m_increment == nullptr) {
        last = convert(idl->m_end, var_type);
    } else {
        // start + (trip_count - 1) * increment
        ASR::expr_t* one = ASRUtils::make_IntegerConstant_util(al, loc,
            1, sum_type);
        last = convert(builder.Add(convert(idl->m_start, sum_type),
            builder.Mul(builder.Sub(trip_count, one),
                convert(idl->m_increment, sum_type))), var_type);
    }
    ASR::symbol_t* var = ASR::down_cast<ASR::Var_t>(idl->m_var)->m_v;
    auto term_at = [&](ASR::expr_t* value) {
        ExprStmtDuplicator duplicator(al);
        ASR::expr_t* term_value = duplicator.duplicate_expr(term);
        ImpliedDoLoopVarSubstituter substituter(var, value);
        substituter.current_expr = &term_value;
        substituter.replace_expr(term_value);
        return convert(term_value, sum_type);
    };
    ASR::expr_t* two = ASRUtils::make_IntegerConstant_util(al, loc,
        2, sum_type);
    return builder.Div(builder.Mul(trip_count,
        builder.Add(term_at(first), term_at(last))), two);
}

ASR::expr_t* count_ImpliedDoLoop_elements(Allocator& al,
        ASR::ImpliedDoLoop_t* idl, ASR::ttype_t* count_type,
        ArraySizeStatements& stmts,
        const std::function<ASR::expr_t*(ArraySizeStatements&)>& iteration_size) {
    const Location& loc = idl->base.base.loc;
    ASRUtils::ASRBuilder builder(al, loc);
    std::string name = stmts.scope->get_unique_name(
        "__libasr_implied_do_loop_size");
    ASR::symbol_t* count_sym = ASR::down_cast<ASR::symbol_t>(
        make_Variable_t_util(al, loc, stmts.scope, s2c(al, name), nullptr, 0,
            ASR::intentType::Local, nullptr, nullptr,
            ASR::storage_typeType::Default, count_type, nullptr,
            ASR::abiType::Source, ASR::accessType::Public,
            ASR::presenceType::Required, false));
    stmts.scope->add_symbol(name, count_sym);
    ASR::expr_t* count = ASRUtils::EXPR(ASR::make_Var_t(al, loc, count_sym));
    stmts.body->push_back(al, builder.Assignment(count,
        ASRUtils::make_IntegerConstant_util(al, loc, 0, count_type)));
    Vec<ASR::stmt_t*> loop_body;
    loop_body.reserve(al, 1);
    ArraySizeStatements iteration_stmts{&loop_body, stmts.scope};
    ASR::expr_t* size = iteration_size(iteration_stmts);
    loop_body.push_back(al, builder.Assignment(count,
        builder.Add(count, size)));
    ExprStmtDuplicator duplicator(al);
    ASR::do_loop_head_t head;
    head.loc = loc;
    head.m_v = idl->m_var;
    head.m_start = duplicator.duplicate_expr(idl->m_start);
    head.m_end = duplicator.duplicate_expr(idl->m_end);
    head.m_increment = idl->m_increment
        ? duplicator.duplicate_expr(idl->m_increment) : nullptr;
    stmts.body->push_back(al, ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al,
        loc, nullptr, head, loop_body.p, loop_body.size(), nullptr, 0)));
    return count;
}

// Whether the bounds and steps of `idl` and of the loops nested in it are
// all integer literals.
static bool implied_do_loop_has_literal_bounds(ASR::ImpliedDoLoop_t* idl) {
    if (!ASR::is_a<ASR::IntegerConstant_t>(*idl->m_start) ||
        !ASR::is_a<ASR::IntegerConstant_t>(*idl->m_end) ||
        (idl->m_increment &&
         !ASR::is_a<ASR::IntegerConstant_t>(*idl->m_increment))) {
        return false;
    }
    for (size_t i = 0; i < idl->n_values; i++) {
        if (ASR::is_a<ASR::ImpliedDoLoop_t>(*idl->m_values[i]) &&
            !implied_do_loop_has_literal_bounds(
                ASR::down_cast<ASR::ImpliedDoLoop_t>(idl->m_values[i]))) {
            return false;
        }
    }
    return true;
}

// Collects in `types` the derived types of the values of `idl` and of the
// loops nested in it.
static void implied_do_loop_derived_types(ASR::ImpliedDoLoop_t* idl,
        std::set<ASR::symbol_t*> &types) {
    for (size_t i = 0; i < idl->n_values; i++) {
        ASR::expr_t* value = idl->m_values[i];
        if (ASR::is_a<ASR::ImpliedDoLoop_t>(*value)) {
            implied_do_loop_derived_types(
                ASR::down_cast<ASR::ImpliedDoLoop_t>(value), types);
        } else if (ASR::is_a<ASR::StructType_t>(*extract_type(expr_type(value)))) {
            if (ASR::symbol_t* type = get_struct_sym_from_struct_expr(value)) {
                types.insert(symbol_get_past_external(type));
            }
        }
    }
}

// Appends the values of `idl` to `result`; `iterations` and `values` are the
// numbers of iterations and of values that may still be expanded.
static ImpliedDoExpansion append_implied_do_loop_values(Allocator &al,
        ASR::ImpliedDoLoop_t* idl, Vec<ASR::expr_t*> &result,
        uint64_t &iterations, uint64_t &values) {
    // A nested loop that reuses an enclosing loop's variable had its own
    // variable substituted by the enclosing loop's value.
    if (!ASR::is_a<ASR::Var_t>(*idl->m_var)) {
        return {ImpliedDoExpansionBlocker::ReusedVariable, &idl->base};
    }
    // The bounds only have to be integer compile-time constants,
    // e.g. `size(a)` of a fixed size array or a named constant.
    int64_t start_val = 0, end_val = 0, step_val = 1;
    if (!is_value_constant(expr_value(idl->m_start), start_val)) {
        return {ImpliedDoExpansionBlocker::RunTimeBounds, idl->m_start};
    }
    if (!is_value_constant(expr_value(idl->m_end), end_val)) {
        return {ImpliedDoExpansionBlocker::RunTimeBounds, idl->m_end};
    }
    if (idl->m_increment &&
        !is_value_constant(expr_value(idl->m_increment), step_val)) {
        return {ImpliedDoExpansionBlocker::RunTimeBounds, idl->m_increment};
    }

    if (step_val == 0 || (step_val > 0 && start_val > end_val) ||
        (step_val < 0 && start_val < end_val)) {
        return {ImpliedDoExpansionBlocker::None, nullptr};
    }

    // The trip count is (end - start) / step + 1. It is computed in
    // unsigned arithmetic, which cannot overflow here, and the loop
    // runs on a counter, so bounds near huge() are safe.
    uint64_t distance = step_val > 0
        ? uint64_t(end_val) - uint64_t(start_val)
        : uint64_t(start_val) - uint64_t(end_val);
    uint64_t abs_step = step_val > 0
        ? uint64_t(step_val) : uint64_t(0) - uint64_t(step_val);
    uint64_t last_trip = distance / abs_step;
    if (last_trip >= iterations) {
        return {ImpliedDoExpansionBlocker::TooManyIterations, nullptr};
    }
    iterations -= last_trip + 1;

    ASR::symbol_t* loop_var_symbol = ASR::down_cast<ASR::Var_t>(idl->m_var)->m_v;

    for (uint64_t trip = 0; trip <= last_trip; trip++) {
        // start + trip * step, which lies between start and end.
        int64_t i = int64_t(uint64_t(start_val) + trip * uint64_t(step_val));
        ASR::expr_t* loop_var_val = ASRUtils::make_IntegerConstant_util(
            al, idl->base.base.loc, i, expr_type(idl->m_var));

        for (size_t j = 0; j < idl->n_values; j++) {
            // A nested loop is expanded with this loop's variable
            // substituted, both in its values and in its bounds.
            ExprStmtDuplicator duplicator(al);
            ASR::expr_t* substituted = duplicator.duplicate_expr(idl->m_values[j]);
            ImpliedDoLoopVarSubstituter substituter(loop_var_symbol, loop_var_val);
            substituter.current_expr = &substituted;
            substituter.replace_expr(substituted);

            if (ASR::is_a<ASR::ImpliedDoLoop_t>(*substituted)) {
                ImpliedDoExpansion nested = append_implied_do_loop_values(al,
                    ASR::down_cast<ASR::ImpliedDoLoop_t>(substituted),
                    result, iterations, values);
                if (nested.blocker != ImpliedDoExpansionBlocker::None) {
                    return nested;
                }
            } else {
                if (values == 0) {
                    return {ImpliedDoExpansionBlocker::TooManyValues, nullptr};
                }
                values--;
                result.push_back(al, substituted);
            }
        }
    }
    return {ImpliedDoExpansionBlocker::None, nullptr};
}

ImpliedDoExpansion expand_implied_do_loop(Allocator &al,
        ASR::ImpliedDoLoop_t* idl, Vec<ASR::expr_t*> &result,
        uint64_t max_values) {
    // Loops whose bounds are all integer literals are expanded in full.
    uint64_t iterations = implied_do_loop_has_literal_bounds(idl)
        ? std::numeric_limits<uint64_t>::max()
        : implied_do_loop_folded_bounds_expansion_limit;
    // Only a loop with values of two or more different derived types is
    // limited. A loop with values of one derived type and of intrinsic types
    // keeps the expansion that it had before loops over different derived
    // types were expanded.
    std::set<ASR::symbol_t*> derived_types;
    implied_do_loop_derived_types(idl, derived_types);
    uint64_t values = derived_types.size() > 1
        ? implied_do_loop_expansion_limit : std::numeric_limits<uint64_t>::max();
    values = std::min(values, max_values);
    return append_implied_do_loop_values(al, idl, result, iterations, values);
}

bool can_store_io_items(ASR::ImpliedDoLoop_t* idl) {
    for (size_t i = 0; i < idl->n_values; i++) {
        ASR::expr_t* value = idl->m_values[i];
        if (ASR::is_a<ASR::ImpliedDoLoop_t>(*value)) {
            if (!can_store_io_items(ASR::down_cast<ASR::ImpliedDoLoop_t>(value))) {
                return false;
            }
        } else if (is_class_type(extract_type(expr_type(value)))) {
            return false;
        }
    }
    return true;
}

//Initialize pointer to zero so that it can be initialized in first call to get_instance
ASRUtils::LabelGenerator* ASRUtils::LabelGenerator::label_generator = nullptr;

bool is_single_statement(const ASR::stmt_t &x) {
    switch (x.type) {
        case ASR::stmtType::DoConcurrentLoop:
        case ASR::stmtType::OMPRegion:
        case ASR::stmtType::DoLoop:
        case ASR::stmtType::ForAllSingle:
        case ASR::stmtType::ForEach:
        case ASR::stmtType::If:
        case ASR::stmtType::IfArithmetic:
        case ASR::stmtType::Select:
        case ASR::stmtType::SelectType:
        case ASR::stmtType::SelectRank:
        case ASR::stmtType::Where:
        case ASR::stmtType::WhileLoop:
        case ASR::stmtType::ChangeTeam:
        case ASR::stmtType::AssociateBlockCall:
        case ASR::stmtType::BlockCall:
        case ASR::stmtType::GoTo:
        case ASR::stmtType::GoToTarget:
        case ASR::stmtType::Cycle:
        case ASR::stmtType::Exit:
        case ASR::stmtType::Return:
            return false;
        default:
            return true;
    }
}

bool runs_on_device(const ASR::Function_t& x) {
    switch (ASRUtils::get_exec_space(x)) {
        case ASR::exec_spaceType::Device:
        case ASR::exec_spaceType::HostDevice:
        case ASR::exec_spaceType::Kernel:
            return true;
        case ASR::exec_spaceType::Host:
            return false;
    }
    return false;
}

ASR::FunctionType_t* get_FunctionType(ASR::symbol_t* x) {
    ASR::symbol_t* a_name_ = ASRUtils::symbol_get_past_external(x);
    ASR::FunctionType_t* func_type = nullptr;
    if( ASR::is_a<ASR::Function_t>(*a_name_) ) {
        func_type = ASR::down_cast<ASR::FunctionType_t>(
            ASR::down_cast<ASR::Function_t>(a_name_)->m_function_signature);
    } else if( ASR::is_a<ASR::Variable_t>(*a_name_) ) {
        ASR::ttype_t* var_type = ASR::down_cast<ASR::Variable_t>(a_name_)->m_type;
        if (ASR::is_a<ASR::Pointer_t>(*var_type)) {
            var_type = ASR::down_cast<ASR::Pointer_t>(var_type)->m_type;
        }
        func_type = ASR::down_cast<ASR::FunctionType_t>(var_type);
    } else if( ASR::is_a<ASR::StructMethodDeclaration_t>(*a_name_) ) {
        ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(
            ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::StructMethodDeclaration_t>(a_name_)->m_proc));
        func_type = ASR::down_cast<ASR::FunctionType_t>(func->m_function_signature);
    } else {
        LCOMPILERS_ASSERT(false);
    }
    return func_type;
}

ASR::Function_t* get_function(ASR::symbol_t* x)
{
    ASR::symbol_t* a_name = ASRUtils::symbol_get_past_external(x);

    if (ASR::is_a<ASR::Function_t>(*a_name)) {
        return ASR::down_cast<ASR::Function_t>(a_name);
    } else if (ASR::is_a<ASR::Variable_t>(*a_name)) {
        ASR::symbol_t* type_decl = ASR::down_cast<ASR::Variable_t>(a_name)->m_type_declaration;
        if (type_decl == nullptr) {
            return nullptr;
        }
        return ASR::down_cast<ASR::Function_t>(ASRUtils::symbol_get_past_external(type_decl));
    } else if (ASR::is_a<ASR::StructMethodDeclaration_t>(*a_name)) {
        return ASR::down_cast<ASR::Function_t>(ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::StructMethodDeclaration_t>(a_name)->m_proc));
    } else {
        LCOMPILERS_ASSERT(false);
    }
    
    return nullptr;
}

int extract_kind_from_ttype_t(const ASR::ttype_t* type) {
    if (type == nullptr) {
        return -1;
    }
    switch (type->type) {
        case ASR::ttypeType::Array: {
            return extract_kind_from_ttype_t(ASR::down_cast<ASR::Array_t>(type)->m_type);
        }
        case ASR::ttypeType::Integer : {
            return checked_integer_cast<int>(ASR::down_cast<ASR::Integer_t>(type)->m_kind);
        }
        case ASR::ttypeType::UnsignedInteger : {
            return checked_integer_cast<int>(ASR::down_cast<ASR::UnsignedInteger_t>(type)->m_kind);
        }
        case ASR::ttypeType::Real : {
            return checked_integer_cast<int>(ASR::down_cast<ASR::Real_t>(type)->m_kind);
        }
        case ASR::ttypeType::Complex: {
            return checked_integer_cast<int>(ASR::down_cast<ASR::Complex_t>(type)->m_kind);
        }
        case ASR::ttypeType::String: {
            return checked_integer_cast<int>(ASR::down_cast<ASR::String_t>(type)->m_kind);
        }
        case ASR::ttypeType::Logical: {
            return checked_integer_cast<int>(ASR::down_cast<ASR::Logical_t>(type)->m_kind);
        }
        case ASR::ttypeType::Pointer: {
            return extract_kind_from_ttype_t(ASR::down_cast<ASR::Pointer_t>(type)->m_type);
        }
        case ASR::ttypeType::Allocatable: {
            return extract_kind_from_ttype_t(ASR::down_cast<ASR::Allocatable_t>(type)->m_type);
        }
        case ASR::ttypeType::StructType: {
            return 4;
        }
        default : {
            return -1;
        }
    }
}

ASR::ttype_t* type_with_kind(Allocator &al, ASR::ttype_t* type, int kind) {
    if (type == nullptr) {
        return nullptr;
    }
    const Location &loc = type->base.loc;
    switch (type->type) {
        case ASR::ttypeType::Array: {
            ASR::Array_t* a = ASR::down_cast<ASR::Array_t>(type);
            return ASRUtils::TYPE(ASR::make_Array_t(al, loc,
                type_with_kind(al, a->m_type, kind),
                dimensions_copy(al, a->m_dims, a->n_dims), a->n_dims,
                a->m_physical_type, a->m_memory_space));
        }
        case ASR::ttypeType::Integer : {
            return ASRUtils::TYPE(ASR::make_Integer_t(al, loc, kind));
        }
        case ASR::ttypeType::UnsignedInteger : {
            return ASRUtils::TYPE(ASR::make_UnsignedInteger_t(al, loc, kind));
        }
        case ASR::ttypeType::Real : {
            return ASRUtils::TYPE(ASR::make_Real_t(al, loc, kind));
        }
        case ASR::ttypeType::Complex: {
            return ASRUtils::TYPE(ASR::make_Complex_t(al, loc, kind));
        }
        case ASR::ttypeType::String: {
            ASR::String_t* s = ASR::down_cast<ASR::String_t>(type);
            return ASRUtils::TYPE(ASR::make_String_t(al, loc, kind, s->m_len,
                s->m_len_kind, s->m_physical_type));
        }
        case ASR::ttypeType::Logical: {
            return ASRUtils::TYPE(ASR::make_Logical_t(al, loc, kind));
        }
        case ASR::ttypeType::Pointer: {
            return ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, type_with_kind(al,
                ASR::down_cast<ASR::Pointer_t>(type)->m_type, kind)));
        }
        case ASR::ttypeType::Allocatable: {
            return ASRUtils::TYPE(ASR::make_Allocatable_t(al, loc, type_with_kind(al,
                ASR::down_cast<ASR::Allocatable_t>(type)->m_type, kind)));
        }
        default : {
            return type;
        }
    }
}

ASR::Variable_t* expr_to_variable_or_null(ASR::expr_t* expr) {
    if (!expr || !(ASR::is_a<ASR::Var_t>(*expr) || ASR::is_a<ASR::Cast_t>(*expr))) {
        return nullptr;
    }

    if (ASR::is_a<ASR::Cast_t>(*expr)) {
        return expr_to_variable_or_null(ASR::down_cast<ASR::Cast_t>(expr)->m_arg);
    }

    ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
        ASR::down_cast<ASR::Var_t>(expr)->m_v);

    if (!ASR::is_a<ASR::Variable_t>(*sym)) {
        return nullptr;
    }

    return ASR::down_cast<ASR::Variable_t>(sym);
}

ASR::ttype_t* symbol_type(const ASR::symbol_t *f)
{
    switch( f->type ) {
        case ASR::symbolType::Variable: {
            return ASR::down_cast<ASR::Variable_t>(f)->m_type;
        }
        case ASR::symbolType::Enum: {
            return ASR::down_cast<ASR::Enum_t>(f)->m_type;
        }
        case ASR::symbolType::ExternalSymbol: {
            return symbol_type(ASRUtils::symbol_get_past_external(f));
        }
        case ASR::symbolType::Function: {
            return ASRUtils::expr_type(
                ASR::down_cast<ASR::Function_t>(f)->m_return_var);
        }
        case ASR::symbolType::Struct: {
            return ASR::down_cast<ASR::Struct_t>(f)->m_struct_signature;
        }
        case ASR::symbolType::StructMethodDeclaration :{
            return symbol_type(ASR::down_cast<ASR::StructMethodDeclaration_t>(f)->m_proc);
        }
        default: {
            throw LCompilersException("Cannot return type of, " +
                                    std::to_string(f->type) + " symbol.");
        }
    }
    return nullptr;
}

ASR::expr_t* get_expr_from_sym(Allocator& al, ASR::symbol_t* sym) {
    sym = ASRUtils::symbol_get_past_external(sym);
    switch (sym->type) {
        case ASR::symbolType::Variable: {
            return ASRUtils::EXPR(ASR::make_Var_t(al, sym->base.loc, sym));
        }
        case ASR::symbolType::Function: {
            return ASRUtils::EXPR(ASR::make_Var_t(al, sym->base.loc, sym));
        }
        default: {
            throw LCompilersException("get_expr_from_sym: Only Variable and Function symbols are supported.");
        }
    }
}

std::string symbol_type_name(const ASR::symbol_t &s)
{
    switch( s.type ) {
        case ASR::symbolType::Program: return "Program";
        case ASR::symbolType::Module: return "Module";
        case ASR::symbolType::Function: return "Function";
        case ASR::symbolType::GenericProcedure: return "GenericProcedure";
        case ASR::symbolType::CustomOperator: return "CustomOperator";
        case ASR::symbolType::ExternalSymbol: return "ExternalSymbol";
        case ASR::symbolType::Struct: return "Struct";
        case ASR::symbolType::Enum: return "Enum";
        case ASR::symbolType::Union: return "Union";
        case ASR::symbolType::Variable: return "Variable";
        case ASR::symbolType::ScopedVariableAttribute: return "ScopedVariableAttribute";
        case ASR::symbolType::StructMethodDeclaration: return "StructMethodDeclaration";
        case ASR::symbolType::AssociateBlock: return "AssociateBlock";
        case ASR::symbolType::Block: return "Block";
        case ASR::symbolType::Requirement: return "Requirement";
        case ASR::symbolType::Template: return "Template";
        case ASR::symbolType::Namelist: return "Namelist";
        case ASR::symbolType::BlockData: return "BlockData";
        case ASR::symbolType::CommonBlock: return "CommonBlock";
        default: {
            LCOMPILERS_ASSERT(false);
        }
    }
    return "";
}

ASR::abiType symbol_abi(const ASR::symbol_t *f)
{
    switch( f->type ) {
        case ASR::symbolType::Variable: {
            return ASR::down_cast<ASR::Variable_t>(f)->m_abi;
        }
        case ASR::symbolType::Enum: {
            return ASR::down_cast<ASR::Enum_t>(f)->m_abi;
        }
        case ASR::symbolType::ExternalSymbol: {
            return symbol_abi(ASR::down_cast<ASR::ExternalSymbol_t>(f)->m_external);
        }
        case ASR::symbolType::Function: {
            return ASRUtils::get_FunctionType(*ASR::down_cast<ASR::Function_t>(f))->m_abi;
        }
        case ASR::symbolType::CommonBlock: {
            return ASR::down_cast<ASR::CommonBlock_t>(f)->m_abi;
        }
        default: {
            throw LCompilersException("Cannot return ABI of, " +
                                    std::to_string(f->type) + " symbol.");
        }
    }
    return ASR::abiType::Source;
}

// Helper function to convert intentType to Fortran intent string
static std::string intent_to_str(ASR::intentType intent) {
    switch (intent) {
        case ASR::intentType::In: return "in";
        case ASR::intentType::Out: return "out";
        case ASR::intentType::InOut: return "inout";
        case ASR::intentType::ReturnVar: return "return";
        default: return "";
    }
}

std::string symbol_to_str_fortran(const ASR::symbol_t &s, bool add_symbol_access_specifiers) {
    switch (s.type) {
        case ASR::symbolType::Variable: {
            const ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(&s);
            ASR::ttype_t *base_type = ASRUtils::extract_type(v->m_type);
            std::string res = type_to_str_fortran_symbol(base_type, v->m_type_declaration, true);
            if (ASR::is_a<ASR::StructType_t>(*base_type) &&
                    !ASR::down_cast<ASR::StructType_t>(base_type)->m_is_unlimited_polymorphic) {
                const ASR::StructType_t *stype = ASR::down_cast<ASR::StructType_t>(base_type);
                if (stype->m_is_cstruct) {
                    res = "type(" + res + ")";
                } else {
                    res = "class(" + res + ")";
                }
            }
            // Add dimension attribute for array types
            ASR::ttype_t *type_past_alloc = ASRUtils::type_get_past_allocatable_pointer(v->m_type);
            if (ASR::is_a<ASR::Array_t>(*type_past_alloc)) {
                ASR::Array_t *array_t = ASR::down_cast<ASR::Array_t>(type_past_alloc);
                res += ", dimension(";
                for (size_t i = 0; i < array_t->n_dims; i++) {
                    if (i > 0) res += ", ";
                    res += ":";
                }
                res += ")";
            }
            // Add allocatable/pointer attributes
            if (ASR::is_a<ASR::Allocatable_t>(*v->m_type)) {
                res += ", allocatable";
            } else if (ASR::is_a<ASR::Pointer_t>(*v->m_type)) {
                res += ", pointer";
            }
            // Collect attributes
            if (v->m_storage == ASR::storage_typeType::Parameter) {
                res += ", parameter";
            }
            if (add_symbol_access_specifiers) {
                if (v->m_access == ASR::accessType::Private) {
                    res += ", private";
                } else if (v->m_access == ASR::accessType::Public) {
                    res += ", public";
                }
            }
            if (v->m_presence == ASR::presenceType::Optional) {
                res += ", optional";
            }
            if (v->m_intent != ASR::intentType::Unspecified
                && v->m_intent != ASR::intentType::ReturnVar) {
                res += ", intent(" + intent_to_str(v->m_intent) + ")";
            }
            res += " :: " + std::string(v->m_name);
            if (v->m_value) {
                // TODO:
                //res += " = " + expr_to_str_fortran(v->m_value);
            }
            return res;
        }
        case ASR::symbolType::Function: {
            const ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(&s);
            std::string res = "function " + std::string(f->m_name) + "(";
            std::vector<std::string> arg_names;
            // Extract argument names
            for (size_t i = 0; i < f->n_args; i++) {
                const ASR::expr_t *arg = f->m_args[i];
                if (ASR::is_a<ASR::Var_t>(*arg)) {
                    const ASR::Var_t *var = ASR::down_cast<ASR::Var_t>(arg);
                    const ASR::symbol_t *v_sym = var->m_v;
                    if (ASR::is_a<ASR::Variable_t>(*v_sym)) {
                        const ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(v_sym);
                        arg_names.push_back(std::string(v->m_name));
                    }
                }
            }
            res += join(", ", arg_names) + ")";
            // Handle return variable
            if (f->m_return_var) {
                const ASR::expr_t *ret = f->m_return_var;
                if (ASR::is_a<ASR::Var_t>(*ret)) {
                    const ASR::Var_t *var = ASR::down_cast<ASR::Var_t>(ret);
                    const ASR::symbol_t *v_sym = var->m_v;
                    if (ASR::is_a<ASR::Variable_t>(*v_sym)) {
                        const ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(v_sym);
                        res += " result(" + std::string(v->m_name) + ")";
                    }
                }
            }
            res += "\n";
            // Add argument declarations
            for (const std::string &arg_name : arg_names) {
                ASR::symbol_t *arg_sym = f->m_symtab->get_symbol(arg_name);
                if (arg_sym && ASR::is_a<ASR::Variable_t>(*arg_sym)) {
                    const ASR::Variable_t *arg_var = ASR::down_cast<ASR::Variable_t>(arg_sym);
                    res += "    " + symbol_to_str_fortran(arg_var->base, false) + "\n";
                }
            }
            // Add return variable declaration
            if (f->m_return_var) {
                const ASR::expr_t *ret = f->m_return_var;
                if (ASR::is_a<ASR::Var_t>(*ret)) {
                    const ASR::Var_t *var = ASR::down_cast<ASR::Var_t>(ret);
                    const ASR::symbol_t *v_sym = var->m_v;
                    if (ASR::is_a<ASR::Variable_t>(*v_sym)) {
                        const ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(v_sym);
                        res += "    " + symbol_to_str_fortran(v->base, false) + "\n";
                    }
                }
            }
            res += "end function";
            return res;
        }
        case ASR::symbolType::Module: {
            const ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(&s);
            std::string res = "module " + std::string(m->m_name);
            // Optionally add more details, e.g., intrinsic status
            if (m->m_intrinsic) {
                res += "\n    ! intrinsic module";
            }
            return res;
        }
        case ASR::symbolType::Program: {
            const ASR::Program_t *p = ASR::down_cast<ASR::Program_t>(&s);
            return "program " + std::string(p->m_name);
        }
        case ASR::symbolType::ExternalSymbol: {
            const ASR::ExternalSymbol_t *ext = ASR::down_cast<ASR::ExternalSymbol_t>(&s);
            ASR::symbol_t *orig_sym = ASRUtils::symbol_get_past_external(ext->m_external);
            if (orig_sym) {
                std::string orig_str = symbol_to_str_fortran(*orig_sym, true);
                return orig_str + "  ! from module " + std::string(ext->m_module_name);
            } else {
                return "external symbol " + std::string(ext->m_name);
            }
        }
        case ASR::symbolType::Struct: {
            const ASR::Struct_t *st = ASR::down_cast<ASR::Struct_t>(&s);
            return "type " + std::string(st->m_name);
        }
        case ASR::symbolType::Enum: {
            const ASR::Enum_t *en = ASR::down_cast<ASR::Enum_t>(&s);
            return "enum " + std::string(en->m_name);
        }
        case ASR::symbolType::Union: {
            const ASR::Union_t *un = ASR::down_cast<ASR::Union_t>(&s);
            return "type " + std::string(un->m_name) + "  ! union";
        }
        case ASR::symbolType::GenericProcedure: {
            const ASR::GenericProcedure_t *gp = ASR::down_cast<ASR::GenericProcedure_t>(&s);
            std::string res = "interface " + std::string(gp->m_name) + "\n";
            for (size_t i = 0; i < gp->n_procs; i++) {
                ASR::symbol_t *proc = gp->m_procs[i];
                res += "    procedure " + std::string(ASRUtils::symbol_name(proc)) + "\n";
            }
            res += "end interface";
            return res;
        }
        case ASR::symbolType::CustomOperator: {
            const ASR::CustomOperator_t *co = ASR::down_cast<ASR::CustomOperator_t>(&s);
            std::string res = "interface operator(" + std::string(co->m_name) + ")\n";
            for (size_t i = 0; i < co->n_procs; i++) {
                ASR::symbol_t *proc = co->m_procs[i];
                res += "    procedure " + std::string(ASRUtils::symbol_name(proc)) + "\n";
            }
            res += "end interface";
            return res;
        }
        case ASR::symbolType::StructMethodDeclaration: {
            const ASR::StructMethodDeclaration_t *cp = ASR::down_cast<ASR::StructMethodDeclaration_t>(&s);
            return "procedure " + std::string(cp->m_name) + "  ! class-bound";
        }
        case ASR::symbolType::AssociateBlock: {
            const ASR::AssociateBlock_t *ab = ASR::down_cast<ASR::AssociateBlock_t>(&s);
            return "associate (" + std::string(ab->m_name) + ")";
        }
        case ASR::symbolType::Block: {
            const ASR::Block_t *b = ASR::down_cast<ASR::Block_t>(&s);
            return "block " + std::string(b->m_name);
        }
        case ASR::symbolType::Requirement: {
            const ASR::Requirement_t *req = ASR::down_cast<ASR::Requirement_t>(&s);
            return "requirement " + std::string(req->m_name);
        }
        case ASR::symbolType::Template: {
            const ASR::Template_t *tpl = ASR::down_cast<ASR::Template_t>(&s);
            return "template " + std::string(tpl->m_name);
        }
        default: {
            return "symbol " + std::string(ASRUtils::symbol_name(&s));
        }
    }
}

ASR::ttype_t* get_contained_type(ASR::ttype_t* asr_type, int overload) {
    switch( asr_type->type ) {
        case ASR::ttypeType::List: {
            return ASR::down_cast<ASR::List_t>(asr_type)->m_type;
        }
        case ASR::ttypeType::Set: {
            return ASR::down_cast<ASR::Set_t>(asr_type)->m_type;
        }
        case ASR::ttypeType::Dict: {
            switch( overload ) {
                case 0:
                    return ASR::down_cast<ASR::Dict_t>(asr_type)->m_key_type;
                case 1:
                    return ASR::down_cast<ASR::Dict_t>(asr_type)->m_value_type;
                default:
                    return asr_type;
            }
        }
        case ASR::ttypeType::EnumType: {
            ASR::EnumType_t* enum_asr = ASR::down_cast<ASR::EnumType_t>(asr_type);
            ASR::Enum_t* enum_type = ASR::down_cast<ASR::Enum_t>(
                ASRUtils::symbol_get_past_external(enum_asr->m_enum_type));
            return enum_type->m_type;
        }
        case ASR::ttypeType::Pointer: {
            ASR::Pointer_t* pointer_asr = ASR::down_cast<ASR::Pointer_t>(asr_type);
            return pointer_asr->m_type;
        }
        case ASR::ttypeType::Allocatable: {
            ASR::Allocatable_t* pointer_asr = ASR::down_cast<ASR::Allocatable_t>(asr_type);
            return pointer_asr->m_type;
        }
        default: {
            return asr_type;
        }
    }
}

ASR::array_physical_typeType extract_physical_type(ASR::ttype_t* e) {
    switch( e->type ) {
        case ASR::ttypeType::Array: {
            return ASR::down_cast<ASR::Array_t>(e)->m_physical_type;
        }
        case ASR::ttypeType::Pointer: {
            return extract_physical_type(ASRUtils::type_get_past_pointer(e));
        }
        case ASR::ttypeType::Allocatable: {
            return extract_physical_type(ASRUtils::type_get_past_allocatable(e));
        }
        default:
            throw LCompilersException("Cannot extract the physical type of " +
                    std::to_string(e->type) + " type.");
    }
}

ASR::abiType expr_abi(ASR::expr_t* e) {
    switch( e->type ) {
        case ASR::exprType::Var: {
            return ASRUtils::symbol_abi(ASR::down_cast<ASR::Var_t>(e)->m_v);
        }
        case ASR::exprType::StructInstanceMember: {
            return ASRUtils::symbol_abi(ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_m);
        }
        case ASR::exprType::ArrayReshape: {
            return ASRUtils::expr_abi(ASR::down_cast<ASR::ArrayReshape_t>(e)->m_array);
        }
        case ASR::exprType::GetPointer: {
            return ASRUtils::expr_abi(ASR::down_cast<ASR::GetPointer_t>(e)->m_arg);
        }
        case ASR::exprType::ComplexIm: {
            return ASRUtils::expr_abi(ASR::down_cast<ASR::ComplexIm_t>(e)->m_arg);
        }
        case ASR::exprType::ComplexRe: {
            return ASRUtils::expr_abi(ASR::down_cast<ASR::ComplexRe_t>(e)->m_arg);
        }
        case ASR::exprType::ArrayPhysicalCast: {
            return ASRUtils::expr_abi(ASR::down_cast<ASR::ArrayPhysicalCast_t>(e)->m_arg);
        }
        case ASR::exprType::BufferCast: {
            return ASRUtils::expr_abi(ASR::down_cast<ASR::BufferCast_t>(e)->m_arg);
        }
        case ASR::exprType::ArrayConstant: {
            return ASR::abiType::Source;
        }
        case ASR::exprType::ArrayItem: {
            return ASRUtils::expr_abi(ASR::down_cast<ASR::ArrayItem_t>(e)->m_v);
        }
        case ASR::exprType::ArraySection: {
            return ASRUtils::expr_abi(ASR::down_cast<ASR::ArraySection_t>(e)->m_v);
        }
        default:
            throw LCompilersException(std::string("Cannot extract the ABI of ") +
                "ASR::exprType::" + std::to_string(e->type) + " expression.");
    }
}

char *symbol_name(const ASR::symbol_t *f)
{
    switch (f->type) {
        case ASR::symbolType::Program: {
            return ASR::down_cast<ASR::Program_t>(f)->m_name;
        }
        case ASR::symbolType::Module: {
            return ASR::down_cast<ASR::Module_t>(f)->m_name;
        }
        case ASR::symbolType::Function: {
            return ASR::down_cast<ASR::Function_t>(f)->m_name;
        }
        case ASR::symbolType::GenericProcedure: {
            return ASR::down_cast<ASR::GenericProcedure_t>(f)->m_name;
        }
        case ASR::symbolType::Struct: {
            return ASR::down_cast<ASR::Struct_t>(f)->m_name;
        }
        case ASR::symbolType::Enum: {
            return ASR::down_cast<ASR::Enum_t>(f)->m_name;
        }
        case ASR::symbolType::Union: {
            return ASR::down_cast<ASR::Union_t>(f)->m_name;
        }
        case ASR::symbolType::Variable: {
            return ASR::down_cast<ASR::Variable_t>(f)->m_name;
        }
        case ASR::symbolType::ScopedVariableAttribute: {
            return ASR::down_cast<ASR::ScopedVariableAttribute_t>(f)->m_name;
        }
        case ASR::symbolType::ExternalSymbol: {
            return ASR::down_cast<ASR::ExternalSymbol_t>(f)->m_name;
        }
        case ASR::symbolType::StructMethodDeclaration: {
            return ASR::down_cast<ASR::StructMethodDeclaration_t>(f)->m_name;
        }
        case ASR::symbolType::CustomOperator: {
            return ASR::down_cast<ASR::CustomOperator_t>(f)->m_name;
        }
        case ASR::symbolType::AssociateBlock: {
            return ASR::down_cast<ASR::AssociateBlock_t>(f)->m_name;
        }
        case ASR::symbolType::Block: {
            return ASR::down_cast<ASR::Block_t>(f)->m_name;
        }
        case ASR::symbolType::Requirement: {
            return ASR::down_cast<ASR::Requirement_t>(f)->m_name;
        }
        case ASR::symbolType::Template: {
            return ASR::down_cast<ASR::Template_t>(f)->m_name;
        }
        case ASR::symbolType::Namelist: {
            return ASR::down_cast<ASR::Namelist_t>(f)->m_group_name;
        }
        case ASR::symbolType::BlockData: {
            return ASR::down_cast<ASR::BlockData_t>(f)->m_name;
        }
        case ASR::symbolType::CommonBlock: {
            return ASR::down_cast<ASR::CommonBlock_t>(f)->m_name;
        }
        default : throw LCompilersException("Not implemented");
    }
}

bool get_class_proc_nopass_val(ASR::symbol_t* func_sym) {
    func_sym = ASRUtils::symbol_get_past_external(func_sym);
    bool nopass = false;
    if (ASR::is_a<ASR::StructMethodDeclaration_t>(*func_sym)) {
        nopass = ASR::down_cast<ASR::StructMethodDeclaration_t>(func_sym)->m_is_nopass;
    } else if (ASR::is_a<ASR::Variable_t>(*func_sym)) {
        ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(func_sym);
        nopass = (v->m_pass_attr == ASR::pass_attrType::NoPass ||
                  v->m_pass_attr == ASR::pass_attrType::NotMethod);
    }
    return nopass;
}

size_t get_pass_arg_index(ASR::symbol_t* a_name) {
    ASR::symbol_t* sym = symbol_get_past_external(a_name);
    if (ASR::is_a<ASR::StructMethodDeclaration_t>(*sym)) {
        ASR::StructMethodDeclaration_t* clss_proc =
            ASR::down_cast<ASR::StructMethodDeclaration_t>(sym);
        if (clss_proc->m_self_argument == nullptr) {
            return 0;
        }
        ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(
            symbol_get_past_external(clss_proc->m_proc));
        for (size_t i = 0; i < func->n_args; i++) {
            ASR::Variable_t* v = EXPR2VAR(func->m_args[i]);
            if (strcmp(v->m_name, clss_proc->m_self_argument) == 0) {
                return i;
            }
        }
        return 0;
    } else if (ASR::is_a<ASR::Variable_t>(*sym)) {
        ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
        if (var->m_self_argument == nullptr) {
            return 0;
        }
        if (var->m_type_declaration != nullptr) {
            ASR::symbol_t* decl = symbol_get_past_external(var->m_type_declaration);
            if (ASR::is_a<ASR::Function_t>(*decl)) {
                ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(decl);
                for (size_t i = 0; i < func->n_args; i++) {
                    ASR::Variable_t* v = EXPR2VAR(func->m_args[i]);
                    if (strcmp(v->m_name, var->m_self_argument) == 0) {
                        return i;
                    }
                }
            }
        }
        return 0;
    }
    return 0;
}

void encode_dimensions(size_t n_dims, std::string& res,
    bool use_underscore_sep) {
    if( n_dims == 0 ) {
        return ;
    }

    if( use_underscore_sep ) {
        res += "_";
    } else {
        res += "[";
    }

    for( size_t i = 0; i < n_dims; i++ ) {
        if( use_underscore_sep ) {
            res += "_";
        } else {
            res += ":";
        }
        if( i == n_dims - 1 ) {
            if( use_underscore_sep ) {
                res += "_";
            } else {
                res += "]";
            }
        } else {
            if( use_underscore_sep ) {
                res += "_";
            } else {
                res += ", ";
            }
        }
    }
}

std::string type_to_str_fortran_symbol(const ASR::ttype_t* t,
                                                     ASR::symbol_t* struct_sym,
                                                     bool show_kind)
{
    switch (t->type) {
        case ASR::ttypeType::Integer: {
            if (show_kind) {
                ASR::Integer_t* int_t = ASR::down_cast<ASR::Integer_t>(t);
                return "integer(" + std::to_string(int_t->m_kind) + ")";
            }
            return "integer";
        }
        case ASR::ttypeType::UnsignedInteger: {
            if (show_kind) {
                ASR::UnsignedInteger_t* uint_t = ASR::down_cast<ASR::UnsignedInteger_t>(t);
                return "type(unsigned(" + std::to_string(uint_t->m_kind) + "))";
            }
            return "type(unsigned)";
        }
        case ASR::ttypeType::Real: {
            if (show_kind) {
                ASR::Real_t* real_t = ASR::down_cast<ASR::Real_t>(t);
                return "real(" + std::to_string(real_t->m_kind) + ")";
            }
            return "real";
        }
        case ASR::ttypeType::Complex: {
            if (show_kind) {
                ASR::Complex_t* complex_t = ASR::down_cast<ASR::Complex_t>(t);
                return "complex(" + std::to_string(complex_t->m_kind) + ")";
            }
            return "complex";
        }
        case ASR::ttypeType::String: {
            if (show_kind) {
                ASR::String_t* str_t = ASR::down_cast<ASR::String_t>(t);
                std::string parameters;
                if (str_t->m_len_kind == ASR::string_length_kindType::AssumedLength) {
                    parameters = "len=*";
                } else if (str_t->m_len_kind == ASR::string_length_kindType::DeferredLength) {
                    parameters = "len=:";
                } else if (str_t->m_len) {
                    if (ASR::is_a<ASR::IntegerConstant_t>(*str_t->m_len)) {
                        ASR::IntegerConstant_t* ic = ASR::down_cast<ASR::IntegerConstant_t>(str_t->m_len);
                        if (ASRUtils::extract_kind_from_ttype_t(ic->m_type) == 16) {
                            char buf[64];
                            lf_i128_to_decimal(buf, sizeof(buf), ASRUtils::int128_constant_get(ic));
                            parameters = "len=" + std::string(buf);
                        } else {
                            parameters = "len=" + std::to_string(ic->m_n);
                        }
                    }
                }
                if (str_t->m_kind != 1) {
                    parameters += (parameters.empty() ? "kind=" : ", kind=") +
                        std::to_string(str_t->m_kind);
                }
                return parameters.empty() ? "character" : "character(" + parameters + ")";
            }
            return "string";
        }
        case ASR::ttypeType::Logical: {
            if (show_kind) {
                ASR::Logical_t* log_t = ASR::down_cast<ASR::Logical_t>(t);
                return "logical(" + std::to_string(log_t->m_kind) + ")";
            }
            return "logical";
        }
        case ASR::ttypeType::Set: {
            return "set";
        }
        case ASR::ttypeType::List: {
            return "list";
        }
        case ASR::ttypeType::Tuple: {
            return "tuple";
        }
        case ASR::ttypeType::StructType: {
            if (ASR::down_cast<ASR::StructType_t>(t)->m_is_unlimited_polymorphic) {
                if (struct_sym != nullptr && std::string(ASRUtils::symbol_name(
                        ASRUtils::symbol_get_past_external(struct_sym))) == "~assumed_type") {
                    return "type(*)";
                }
                return "class(*)";
            }
            if (struct_sym == nullptr) {
                return "derived_type";
            }
            return ASRUtils::symbol_name(struct_sym);
        }
        case ASR::ttypeType::EnumType: {
            ASR::EnumType_t* enum_type = ASR::down_cast<ASR::EnumType_t>(t);
            return ASRUtils::symbol_name(enum_type->m_enum_type);
        }
        case ASR::ttypeType::UnionType: {
            return "union";
        }
        case ASR::ttypeType::Dict: {
            return "dict";
        }
        case ASR::ttypeType::Pointer: {
            return type_to_str_fortran_symbol(ASRUtils::type_get_past_pointer(
                        const_cast<ASR::ttype_t*>(t)), struct_sym, show_kind) + " pointer";
        }
        case ASR::ttypeType::Reference: {
            return type_to_str_fortran_symbol(
                ASR::down_cast<ASR::Reference_t>(t)->m_type, struct_sym,
                show_kind) + " reference";
        }
        case ASR::ttypeType::Allocatable: {
            return type_to_str_fortran_symbol(ASRUtils::type_get_past_allocatable(
                        const_cast<ASR::ttype_t*>(t)), struct_sym, show_kind) + " allocatable";
        }
        case ASR::ttypeType::CPtr: {
            ASR::cptr_kindType kind = ASRUtils::get_cptr_kind_from_type(
                const_cast<ASR::ttype_t*>(t));
            if (kind == ASR::cptr_kindType::CFunPointer) {
                return "type(c_funptr)";
            }
            if (kind == ASR::cptr_kindType::CPointer) {
                return "type(c_ptr)";
            }
            if (struct_sym != nullptr) {
                return "type(" + std::string(ASRUtils::symbol_name(
                    ASRUtils::symbol_get_past_external(struct_sym))) + ")";
            }
            return "type(c_ptr)";
        }
        case ASR::ttypeType::SymbolicExpression: {
            return "type(symbolic)";
        }
        case ASR::ttypeType::TypeParameter: {
            ASR::TypeParameter_t* tp = ASR::down_cast<ASR::TypeParameter_t>(t);
            return tp->m_param;
        }
        case ASR::ttypeType::Array: {
            ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(t);
            std::string res = type_to_str_fortran_symbol(array_t->m_type, struct_sym, show_kind);
            encode_dimensions(array_t->n_dims, res, false);
            return res;
        }
        case ASR::ttypeType::FunctionType: {
            ASR::FunctionType_t* ftp = ASR::down_cast<ASR::FunctionType_t>(t);
            std::string result = "FunctionType(";
            for( size_t i = 0; i < ftp->n_arg_types; i++ ) {
                result += type_to_str_fortran_symbol(ftp->m_arg_types[i], nullptr, show_kind) + ", ";
            }
            if( ftp->m_return_var_type ) {
                result += "return_type: ";
                result += type_to_str_fortran_symbol(ftp->m_return_var_type, nullptr, show_kind);
            }
            result += ")";
            return result;
        }
        default : throw LCompilersException("Type number " +
              std::to_string(t->type) + " not implemented.");
    }
}

std::string type_to_str_fortran_expr(const ASR::ttype_t* t, ASR::expr_t* expr)
{
    ASR::symbol_t* struct_sym = nullptr;

    if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(const_cast<ASR::ttype_t*>(t)))) {
        LCOMPILERS_ASSERT_MSG(expr != nullptr, "`expr` should be non-null for `StructType`");
        struct_sym = ASRUtils::get_struct_sym_from_struct_expr(expr);
    } else if (ASR::is_a<ASR::CPtr_t>(*ASRUtils::extract_type(
                   const_cast<ASR::ttype_t*>(t)))) {
        if (ASRUtils::get_cptr_kind_from_type(const_cast<ASR::ttype_t*>(t))
                == ASR::cptr_kindType::CPtrUnspecified && expr != nullptr) {
            struct_sym = ASRUtils::get_cptr_type_declaration_from_expr(expr);
        }
    }

    return type_to_str_fortran_symbol(t, struct_sym);
}

std::string type_to_str_with_kind(const ASR::ttype_t* t, ASR::expr_t* expr)
{
    ASR::symbol_t* struct_sym = nullptr;

    if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(const_cast<ASR::ttype_t*>(t)))) {
        if (expr != nullptr) {
            struct_sym = ASRUtils::get_struct_sym_from_struct_expr(expr);
        }
    } else if (ASR::is_a<ASR::CPtr_t>(*ASRUtils::extract_type(
                   const_cast<ASR::ttype_t*>(t)))) {
        if (ASRUtils::get_cptr_kind_from_type(const_cast<ASR::ttype_t*>(t))
                == ASR::cptr_kindType::CPtrUnspecified && expr != nullptr) {
            struct_sym = ASRUtils::get_cptr_type_declaration_from_expr(expr);
        }
    }

    switch (t->type) {
        case ASR::ttypeType::Integer: {
            ASR::Integer_t* int_t = ASR::down_cast<ASR::Integer_t>(t);
            return "integer(" + std::to_string(int_t->m_kind) + ")";
        }
        case ASR::ttypeType::Real: {
            ASR::Real_t* real_t = ASR::down_cast<ASR::Real_t>(t);
            return "real(" + std::to_string(real_t->m_kind) + ")";
        }
        case ASR::ttypeType::Complex: {
            ASR::Complex_t* complex_t = ASR::down_cast<ASR::Complex_t>(t);
            return "complex(" + std::to_string(complex_t->m_kind) + ")";
        }
        case ASR::ttypeType::Logical: {
            ASR::Logical_t* logical_t = ASR::down_cast<ASR::Logical_t>(t);
            return "logical(" + std::to_string(logical_t->m_kind) + ")";
        }
        case ASR::ttypeType::Pointer: {
            return type_to_str_with_kind(ASRUtils::type_get_past_pointer(
                        const_cast<ASR::ttype_t*>(t)), expr) + " pointer";
        }
        case ASR::ttypeType::Allocatable: {
            return type_to_str_with_kind(ASRUtils::type_get_past_allocatable(
                        const_cast<ASR::ttype_t*>(t)), expr) + " allocatable";
        }
        case ASR::ttypeType::Array: {
            ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(t);
            std::string res = type_to_str_with_kind(array_t->m_type, expr);
            encode_dimensions(array_t->n_dims, res, false);
            return res;
        }
        default:
            // For other types, fall back to the standard function
            return type_to_str_fortran_symbol(t, struct_sym);
    }
}

std::string type_to_str_with_substitution(ASR::expr_t* expr, const ASR::ttype_t *t,
    std::map<std::string, std::pair<ASR::ttype_t*, ASR::symbol_t*>> subs)
{
    if (ASR::is_a<ASR::TypeParameter_t>(*t)) {
        ASR::TypeParameter_t* t_tp = ASR::down_cast<ASR::TypeParameter_t>(t);
        t = subs[t_tp->m_param].first;
    }
    switch (t->type) {
        case ASR::ttypeType::Pointer: {
            return type_to_str_with_substitution(expr, ASRUtils::type_get_past_pointer(
                        const_cast<ASR::ttype_t*>(t)), subs) + " pointer";
        }
        case ASR::ttypeType::Allocatable: {
            return type_to_str_with_substitution(expr, ASRUtils::type_get_past_allocatable(
                        const_cast<ASR::ttype_t*>(t)), subs) + " allocatable";
        }
        case ASR::ttypeType::Array: {
            ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(t);
            std::string res = type_to_str_with_substitution(expr, array_t->m_type, subs);
            encode_dimensions(array_t->n_dims, res, false);
            return res;
        }
        case ASR::ttypeType::FunctionType: {
            ASR::FunctionType_t* ftp = ASR::down_cast<ASR::FunctionType_t>(t);
            std::string result = "(";
            for( size_t i = 0; i < ftp->n_arg_types; i++ ) {
                result += type_to_str_with_substitution(nullptr, ftp->m_arg_types[i], subs) + ", ";
            }
            result += "return_type: ";
            if( ftp->m_return_var_type ) {
                result += type_to_str_with_substitution(nullptr, ftp->m_return_var_type, subs);
            } else {
                result += "void";
            }
            result += ")";
            return result;
        }
        default : return type_to_str_fortran_expr(t, expr);
    }
}

std::string cmpop_to_str(const ASR::cmpopType t) {
    switch (t) {
        case (ASR::cmpopType::Eq): { return " == "; }
        case (ASR::cmpopType::NotEq): { return " != "; }
        case (ASR::cmpopType::Lt): { return " < "; }
        case (ASR::cmpopType::LtE): { return " <= "; }
        case (ASR::cmpopType::Gt): { return " > "; }
        case (ASR::cmpopType::GtE): { return " >= "; }
        default : throw LCompilersException("Cannot represent the comparison as a string");
    }
}

std::pair<char**, size_t> symbol_dependencies(const ASR::symbol_t *f)
{
    switch (f->type) {
        case ASR::symbolType::Program: {
            ASR::Program_t* sym = ASR::down_cast<ASR::Program_t>(f);
            return std::make_pair(sym->m_dependencies, sym->n_dependencies);
        }
        case ASR::symbolType::Module: {
            ASR::Module_t* sym = ASR::down_cast<ASR::Module_t>(f);
            return std::make_pair(sym->m_dependencies, sym->n_dependencies);
        }
        case ASR::symbolType::Function: {
            ASR::Function_t* sym = ASR::down_cast<ASR::Function_t>(f);
            return std::make_pair(sym->m_dependencies, sym->n_dependencies);
        }
        case ASR::symbolType::Struct: {
            ASR::Struct_t* sym = ASR::down_cast<ASR::Struct_t>(f);
            char** deps = sym->m_dependencies;
            size_t n_deps = sym->n_dependencies;

            // we store dependencies in this
            std::set<std::string> unique_deps;
            // first we add the dependencies of sym itself
            for (size_t i = 0; i < n_deps; ++i) {
                if (deps[i]) unique_deps.insert(deps[i]);
            }

            // if there exists a parent, add parent and its dependencies
            if (sym->m_parent) {
                unique_deps.insert(std::string(symbol_name(sym->m_parent)));
                ASR::symbol_t *parent_sym = symbol_get_past_external(sym->m_parent);
                if (ASR::is_a<ASR::Struct_t>(*parent_sym)) {
                    auto parent_deps = symbol_dependencies(parent_sym);
                    char** parent_dep_array = parent_deps.first;
                    size_t parent_dep_count = parent_deps.second;

                    for (size_t i = 0; i < parent_dep_count; ++i) {
                        unique_deps.insert(parent_dep_array[i]);
                    }
                }
            }

            size_t total_deps = unique_deps.size();
            char** merged_deps = new char*[total_deps];
            size_t idx = 0;
            for (const auto& dep : unique_deps) {
                merged_deps[idx] = static_cast<char*>(std::malloc(dep.size() + 1));
                if (merged_deps[idx] == nullptr) {
                    throw std::bad_alloc();
                }
                std::memcpy(merged_deps[idx], dep.c_str(), dep.size() + 1);
                ++idx;
            }
            return std::make_pair(merged_deps, total_deps);
        }
        case ASR::symbolType::Enum: {
            ASR::Enum_t* sym = ASR::down_cast<ASR::Enum_t>(f);
            return std::make_pair(sym->m_dependencies, sym->n_dependencies);
        }
        case ASR::symbolType::Union: {
            ASR::Union_t* sym = ASR::down_cast<ASR::Union_t>(f);
            return std::make_pair(sym->m_dependencies, sym->n_dependencies);
        }
        case ASR::symbolType::BlockData: {
            ASR::BlockData_t* sym = ASR::down_cast<ASR::BlockData_t>(f);
            return std::make_pair(sym->m_dependencies, sym->n_dependencies);
        }
        default : throw LCompilersException("Not implemented");
    }
}

SymbolTable *symbol_parent_symtab(const ASR::symbol_t *f)
{
    switch (f->type) {
        case ASR::symbolType::Program: {
            return ASR::down_cast<ASR::Program_t>(f)->m_symtab->parent;
        }
        case ASR::symbolType::Module: {
            return ASR::down_cast<ASR::Module_t>(f)->m_symtab->parent;
        }
        case ASR::symbolType::Function: {
            return ASR::down_cast<ASR::Function_t>(f)->m_symtab->parent;
        }
        case ASR::symbolType::GenericProcedure: {
            return ASR::down_cast<ASR::GenericProcedure_t>(f)->m_parent_symtab;
        }
        case ASR::symbolType::Struct: {
            return ASR::down_cast<ASR::Struct_t>(f)->m_symtab->parent;
        }
        case ASR::symbolType::Enum: {
            return ASR::down_cast<ASR::Enum_t>(f)->m_symtab->parent;
        }
        case ASR::symbolType::Union: {
            return ASR::down_cast<ASR::Union_t>(f)->m_symtab->parent;
        }
        case ASR::symbolType::Variable: {
            return ASR::down_cast<ASR::Variable_t>(f)->m_parent_symtab;
        }
        case ASR::symbolType::ScopedVariableAttribute: {
            return ASR::down_cast<ASR::ScopedVariableAttribute_t>(f)->m_parent_symtab;
        }
        case ASR::symbolType::ExternalSymbol: {
            return ASR::down_cast<ASR::ExternalSymbol_t>(f)->m_parent_symtab;
        }
        case ASR::symbolType::StructMethodDeclaration: {
            return ASR::down_cast<ASR::StructMethodDeclaration_t>(f)->m_parent_symtab;
        }
        case ASR::symbolType::CustomOperator: {
            return ASR::down_cast<ASR::CustomOperator_t>(f)->m_parent_symtab;
        }
        case ASR::symbolType::AssociateBlock: {
            return ASR::down_cast<ASR::AssociateBlock_t>(f)->m_symtab->parent;
        }
        case ASR::symbolType::Block: {
            return ASR::down_cast<ASR::Block_t>(f)->m_symtab->parent;
        }
        case ASR::symbolType::Requirement: {
            return ASR::down_cast<ASR::Requirement_t>(f)->m_symtab->parent;
        }
        case ASR::symbolType::Template: {
            return ASR::down_cast<ASR::Template_t>(f)->m_symtab->parent;
        }
        case ASR::symbolType::Namelist: {
            return ASR::down_cast<ASR::Namelist_t>(f)->m_parent_symtab;
        }
        case ASR::symbolType::BlockData: {
            return ASR::down_cast<ASR::BlockData_t>(f)->m_symtab->parent;
        }
        case ASR::symbolType::CommonBlock: {
            return ASR::down_cast<ASR::CommonBlock_t>(f)->m_parent_symtab;
        }
        default : throw LCompilersException("Not implemented for type " +
              std::to_string(f->type));
    }
}

SymbolTable *scope_past_constructs(SymbolTable *scope)
{
    while (scope->parent && scope->asr_owner &&
            ASR::is_a<ASR::symbol_t>(*scope->asr_owner)) {
        ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(scope->asr_owner);
        if (!ASR::is_a<ASR::AssociateBlock_t>(*owner) &&
                !ASR::is_a<ASR::Block_t>(*owner)) {
            break;
        }
        scope = scope->parent;
    }
    return scope;
}

void update_paths_to_moved_scopes(SymbolTable *symtab,
    const std::map<const SymbolTable*, std::string> &moved_scopes)
{
    if (moved_scopes.empty()) return;
    for (auto &item : symtab->get_scope()) {
        if (!ASR::is_a<ASR::ExternalSymbol_t>(*item.second)) {
            if (SymbolTable *scope = symbol_symtab(item.second)) {
                update_paths_to_moved_scopes(scope, moved_scopes);
            }
            continue;
        }
        ASR::ExternalSymbol_t *x = ASR::down_cast<ASR::ExternalSymbol_t>(item.second);
        if (x->m_external == nullptr) continue;
        // The last name in the path is that of the innermost scope
        size_t n_names = x->n_scope_names;
        for (const SymbolTable *scope = symbol_parent_symtab(x->m_external);
                scope != nullptr && scope->asr_owner != nullptr &&
                ASR::is_a<ASR::symbol_t>(*scope->asr_owner); scope = scope->parent) {
            char *new_name = symbol_name(ASR::down_cast<ASR::symbol_t>(scope->asr_owner));
            auto moved = moved_scopes.find(scope);
            std::string name = moved == moved_scopes.end() ? new_name : moved->second;
            if (n_names > 0 && (x->m_scope_names[n_names - 1] == name ||
                    std::string(x->m_scope_names[n_names - 1]) == new_name)) {
                x->m_scope_names[--n_names] = new_name;
            } else if (x->n_scope_names == 0 && x->m_module_name == name) {
                x->m_module_name = new_name;
            }
        }
    }
}

SymbolTable *symbol_symtab(const ASR::symbol_t *f)
{
    switch (f->type) {
        case ASR::symbolType::Program: {
            return ASR::down_cast<ASR::Program_t>(f)->m_symtab;
        }
        case ASR::symbolType::Module: {
            return ASR::down_cast<ASR::Module_t>(f)->m_symtab;
        }
        case ASR::symbolType::Function: {
            return ASR::down_cast<ASR::Function_t>(f)->m_symtab;
        }
        case ASR::symbolType::GenericProcedure: {
            return nullptr;
            //throw LCompilersException("GenericProcedure does not have a symtab");
        }
        case ASR::symbolType::CustomOperator: {
            return nullptr;
        }
        case ASR::symbolType::Namelist: {
            return nullptr;
        }
        case ASR::symbolType::Struct: {
            return ASR::down_cast<ASR::Struct_t>(f)->m_symtab;
        }
        case ASR::symbolType::Enum: {
            return ASR::down_cast<ASR::Enum_t>(f)->m_symtab;
        }
        case ASR::symbolType::Union: {
            return ASR::down_cast<ASR::Union_t>(f)->m_symtab;
        }
        case ASR::symbolType::Variable: {
            return nullptr;
            //throw LCompilersException("Variable does not have a symtab");
        }
        case ASR::symbolType::ScopedVariableAttribute: {
            return nullptr;
        }
        case ASR::symbolType::ExternalSymbol: {
            return nullptr;
            //throw LCompilersException("ExternalSymbol does not have a symtab");
        }
        case ASR::symbolType::StructMethodDeclaration: {
            return nullptr;
            //throw LCompilersException("StructMethodDeclaration does not have a symtab");
        }
        case ASR::symbolType::AssociateBlock: {
            return ASR::down_cast<ASR::AssociateBlock_t>(f)->m_symtab;
        }
        case ASR::symbolType::Block: {
            return ASR::down_cast<ASR::Block_t>(f)->m_symtab;
        }
        case ASR::symbolType::Requirement: {
            return ASR::down_cast<ASR::Requirement_t>(f)->m_symtab;
        }
        case ASR::symbolType::Template: {
            return ASR::down_cast<ASR::Template_t>(f)->m_symtab;
        }
        case ASR::symbolType::BlockData: {
            return ASR::down_cast<ASR::BlockData_t>(f)->m_symtab;
        }
        case ASR::symbolType::CommonBlock: {
            return nullptr;
        }
        default : throw LCompilersException("Not implemented");
    }
}

std::string cell_prefix(const SymbolTable *s) {
    const SymbolTable *tu = s;
    while (tu != nullptr && !is_tu_scope(tu)) tu = tu->parent;
    if (tu == nullptr) return "";
    int depth = 1;
    for (const SymbolTable *p = tu->parent; p != nullptr; p = p->parent) {
        if (is_tu_scope(p)) depth++;
    }
    if (depth == 1) return "";
    return "__cell" + std::to_string(depth) + "_";
}

bool has_scoped_variable_attribute(const ASR::Variable_t &variable,
        const SymbolTable *scope, bool include_nested) {
    for (const auto &item: scope->get_scope()) {
        ASR::symbol_t *s = item.second;
        if (ASR::is_a<ASR::ScopedVariableAttribute_t>(*s)) {
            auto *attribute = ASR::down_cast<ASR::ScopedVariableAttribute_t>(s);
            if (ASRUtils::symbol_get_past_external(
                    attribute->m_variable)
                    == &variable.base &&
                    (attribute->m_is_volatile || attribute->m_is_asynchronous)) {
                return true;
            }
        } else if (SymbolTable *nested = include_nested ? symbol_symtab(s) : nullptr) {
            if (has_scoped_variable_attribute(variable, nested)) return true;
        }
    }
    return false;
}

ASR::symbol_t *import_type_bound_specific(Allocator &al, SymbolTable *scope,
        ASR::symbol_t *proc, const std::string &generic) {
    ASR::symbol_t *target = symbol_get_past_external(proc);
    std::string name = std::string(symbol_name(target)) + "@" + generic;
    for (const std::string &n : {name, std::string(symbol_name(target))}) {
        ASR::symbol_t *s = scope->resolve_symbol(n);
        if (s != nullptr && symbol_get_past_external(s) == target) {
            return s;
        }
    }
    // Two types can bind procedures of the same name to the same operator.
    std::string local_name = name;
    for (int i = 1; scope->get_symbol(local_name) != nullptr; i++) {
        if (symbol_get_past_external(scope->get_symbol(local_name)) == target) {
            return scope->get_symbol(local_name);
        }
        local_name = name + std::to_string(i);
    }
    ASR::Module_t *owner = get_sym_module(target);
    LCOMPILERS_ASSERT(owner != nullptr);
    ASR::symbol_t *s = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(
        al, target->base.loc, scope, s2c(al, local_name), target, owner->m_name,
        nullptr, 0, symbol_name(target), ASR::accessType::Private));
    scope->add_symbol(local_name, s);
    return s;
}

ASR::symbol_t *get_asr_owner(const ASR::expr_t *expr) {
    switch( expr->type ) {
        case ASR::exprType::Var: {
            return ASRUtils::get_asr_owner(ASR::down_cast<ASR::Var_t>(expr)->m_v);
        }
        case ASR::exprType::StructInstanceMember: {
            return ASRUtils::get_asr_owner(ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::StructInstanceMember_t>(expr)->m_m));
        }
        case ASR::exprType::GetPointer: {
            return ASRUtils::get_asr_owner(ASR::down_cast<ASR::GetPointer_t>(expr)->m_arg);
        }
        case ASR::exprType::FunctionCall: {
            return ASRUtils::get_asr_owner(ASR::down_cast<ASR::FunctionCall_t>(expr)->m_name);
        }
        default: {
            return nullptr;
        }
    }
    return nullptr;
}

ASR::Module_t *get_sym_module0(const ASR::symbol_t *sym) {
    const SymbolTable *s = symbol_parent_symtab(sym);
    while (s->parent != nullptr && !is_tu_scope(s)) {
        if (s->asr_owner != nullptr) {
            ASR::symbol_t *asr_owner = ASR::down_cast<ASR::symbol_t>(s->asr_owner);
            if (ASR::is_a<ASR::Module_t>(*asr_owner)) {
                return ASR::down_cast<ASR::Module_t>(asr_owner);
            }
        }
        s = s->parent;
    }
    return nullptr;
}

bool is_intrinsic_symbol(const ASR::symbol_t *fn) {
    if(!fn) return false;
    const ASR::symbol_t *sym = fn;
    ASR::Module_t *m = get_sym_module0(sym);
    if (m != nullptr) {
        if (m->m_intrinsic) {
            return true;
        }
        if (startswith(m->m_name, "lfortran_intrinsic")) return true;
    }
    return false;
}

bool is_intrinsic_function2(const ASR::Function_t *fn) {
    ASR::symbol_t *sym = (ASR::symbol_t*)fn;
    ASR::Module_t *m = get_sym_module0(sym);
    if (m != nullptr) {
        if (m->m_intrinsic ||
            ASRUtils::get_FunctionType(fn)->m_abi ==
            ASR::abiType::Intrinsic) {
                return true;
        }
    }
    return false;
}

bool is_variable(ASR::expr_t* a_value) {
    if (a_value == nullptr) {
        return false;
    }
    switch (a_value->type) {
        case ASR::exprType::ArrayItem: {
            // The array may be a component, as in `x%a(2)`; an element of a
            // named constant isn't a "variable"
            return !is_named_constant_designator(a_value);
        }
        case ASR::exprType::Var: {
            ASR::Variable_t* variable_t = ASRUtils::EXPR2VAR(a_value);
            return variable_t->m_storage != ASR::storage_typeType::Parameter;
        }
        case ASR::exprType::StringItem:
        case ASR::exprType::StringSection:
        case ASR::exprType::ArraySection:
        case ASR::exprType::StructInstanceMember: {
            return !is_named_constant_designator(a_value);
        }
        default: {
            return false;
        }
    }
}

bool is_pointer_association_initializer(ASR::expr_t* init) {
    if (init == nullptr) {
        return false;
    }
    switch (init->type) {
        case ASR::exprType::Var: {
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(init)->m_v);
            return ASR::is_a<ASR::Variable_t>(*sym) &&
                ASR::down_cast<ASR::Variable_t>(sym)->m_storage
                    != ASR::storage_typeType::Parameter;
        }
        case ASR::exprType::ArrayItem: {
            return is_pointer_association_initializer(
                ASR::down_cast<ASR::ArrayItem_t>(init)->m_v);
        }
        case ASR::exprType::ArraySection: {
            return is_pointer_association_initializer(
                ASR::down_cast<ASR::ArraySection_t>(init)->m_v);
        }
        case ASR::exprType::StructInstanceMember: {
            return is_pointer_association_initializer(
                ASR::down_cast<ASR::StructInstanceMember_t>(init)->m_v);
        }
        default: {
            return false;
        }
    }
}

bool is_named_constant_designator(ASR::expr_t* expr) {
    switch (expr->type) {
        case ASR::exprType::Var: {
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(expr)->m_v);
            return ASR::is_a<ASR::Variable_t>(*sym) &&
                ASR::down_cast<ASR::Variable_t>(sym)->m_storage ==
                    ASR::storage_typeType::Parameter;
        }
        case ASR::exprType::ArrayItem: {
            return is_named_constant_designator(
                ASR::down_cast<ASR::ArrayItem_t>(expr)->m_v);
        }
        case ASR::exprType::ArraySection: {
            return is_named_constant_designator(
                ASR::down_cast<ASR::ArraySection_t>(expr)->m_v);
        }
        case ASR::exprType::StructInstanceMember: {
            return is_named_constant_designator(
                ASR::down_cast<ASR::StructInstanceMember_t>(expr)->m_v);
        }
        case ASR::exprType::StringItem: {
            return is_named_constant_designator(
                ASR::down_cast<ASR::StringItem_t>(expr)->m_arg);
        }
        case ASR::exprType::StringSection: {
            return is_named_constant_designator(
                ASR::down_cast<ASR::StringSection_t>(expr)->m_arg);
        }
        default: {
            return false;
        }
    }
}

bool is_modifiable_actual_argument_expr(ASR::expr_t* a_value) {
    if (a_value == nullptr) {
        return false;
    }
    switch (a_value->type) {
        case ASR::exprType::Var: {
            ASR::symbol_t* v_sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(a_value)->m_v);
            if (!ASR::is_a<ASR::Variable_t>(*v_sym)) {
                return false;
            }
            ASR::Variable_t* variable_t = ASR::down_cast<ASR::Variable_t>(v_sym);
            return variable_t->m_storage != ASR::storage_typeType::Parameter;
        }
        case ASR::exprType::ArrayItem: {
            ASR::ArrayItem_t* a_item = ASR::down_cast<ASR::ArrayItem_t>(a_value);
            return is_modifiable_actual_argument_expr(a_item->m_v);
        }
        case ASR::exprType::StringSection: {
            // The substrings of the elements of an array section are passed
            // as a copy, which is not copied back.
            ASR::StringSection_t* substring = ASR::down_cast<ASR::StringSection_t>(a_value);
            bool is_array_section = ASRUtils::is_array(substring->m_type) &&
                (ASR::is_a<ASR::ArraySection_t>(*substring->m_arg) ||
                 ASR::is_a<ASR::ArrayItem_t>(*substring->m_arg));
            return !is_array_section && !is_named_constant_designator(a_value);
        }
        case ASR::exprType::StringItem:
        case ASR::exprType::ArraySection:
        case ASR::exprType::StructInstanceMember: {
            return !is_named_constant_designator(a_value);
        }
        case ASR::exprType::IntrinsicArrayFunction:
        case ASR::exprType::ListItem: {
            return true;
        }
        case ASR::exprType::Cast: {
            ASR::Cast_t* cast = ASR::down_cast<ASR::Cast_t>(a_value);
            return is_modifiable_actual_argument_expr(cast->m_arg);
        }
        case ASR::exprType::ArrayPhysicalCast: {
            ASR::ArrayPhysicalCast_t* cast = ASR::down_cast<ASR::ArrayPhysicalCast_t>(a_value);
            return is_modifiable_actual_argument_expr(cast->m_arg);
        }
        case ASR::exprType::BufferCast: {
            ASR::BufferCast_t* cast = ASR::down_cast<ASR::BufferCast_t>(a_value);
            return is_modifiable_actual_argument_expr(cast->m_arg);
        }
        case ASR::exprType::CoarrayRef: {
            return is_modifiable_actual_argument_expr(
                ASR::down_cast<ASR::CoarrayRef_t>(a_value)->m_var);
        }
        case ASR::exprType::GetPointer: {
            ASR::GetPointer_t* get_ptr = ASR::down_cast<ASR::GetPointer_t>(a_value);
            return is_modifiable_actual_argument_expr(get_ptr->m_arg);
        }
        case ASR::exprType::StringPhysicalCast: {
            ASR::StringPhysicalCast_t* cast = ASR::down_cast<ASR::StringPhysicalCast_t>(a_value);
            return is_modifiable_actual_argument_expr(cast->m_arg);
        }
        case ASR::exprType::ComplexRe: {
            ASR::ComplexRe_t* re = ASR::down_cast<ASR::ComplexRe_t>(a_value);
            return is_modifiable_actual_argument_expr(re->m_arg);
        }
        case ASR::exprType::ComplexIm: {
            ASR::ComplexIm_t* im = ASR::down_cast<ASR::ComplexIm_t>(a_value);
            return is_modifiable_actual_argument_expr(im->m_arg);
        }
        case ASR::exprType::DictItem: {
            return true;
        }
        case ASR::exprType::FunctionCall: {
            ASR::FunctionCall_t* func_call = ASR::down_cast<ASR::FunctionCall_t>(a_value);
            return ASR::is_a<ASR::Pointer_t>(*func_call->m_type);
        }
        default:
            return false;
    }
}

ASR::expr_t* get_designator_base(ASR::expr_t* expr) {
    if (expr == nullptr) {
        return nullptr;
    }
    switch (expr->type) {
        case ASR::exprType::ArrayItem:
            return get_designator_base(ASR::down_cast<ASR::ArrayItem_t>(expr)->m_v);
        case ASR::exprType::ArraySection:
            return get_designator_base(ASR::down_cast<ASR::ArraySection_t>(expr)->m_v);
        case ASR::exprType::StringItem:
            return get_designator_base(ASR::down_cast<ASR::StringItem_t>(expr)->m_arg);
        case ASR::exprType::StringSection:
            return get_designator_base(ASR::down_cast<ASR::StringSection_t>(expr)->m_arg);
        case ASR::exprType::StructInstanceMember:
            return get_designator_base(ASR::down_cast<ASR::StructInstanceMember_t>(expr)->m_v);
        case ASR::exprType::UnionInstanceMember:
            return get_designator_base(ASR::down_cast<ASR::UnionInstanceMember_t>(expr)->m_v);
        case ASR::exprType::CoarrayRef:
            return get_designator_base(ASR::down_cast<ASR::CoarrayRef_t>(expr)->m_var);
        case ASR::exprType::ComplexRe:
            return get_designator_base(ASR::down_cast<ASR::ComplexRe_t>(expr)->m_arg);
        case ASR::exprType::ComplexIm:
            return get_designator_base(ASR::down_cast<ASR::ComplexIm_t>(expr)->m_arg);
        case ASR::exprType::ArrayPhysicalCast:
            return get_designator_base(ASR::down_cast<ASR::ArrayPhysicalCast_t>(expr)->m_arg);
        case ASR::exprType::StringPhysicalCast:
            return get_designator_base(ASR::down_cast<ASR::StringPhysicalCast_t>(expr)->m_arg);
        case ASR::exprType::BufferCast:
            return get_designator_base(ASR::down_cast<ASR::BufferCast_t>(expr)->m_arg);
        case ASR::exprType::GetPointer:
            return get_designator_base(ASR::down_cast<ASR::GetPointer_t>(expr)->m_arg);
        case ASR::exprType::Cast: {
            // A view of the variable, unlike a conversion of its value
            ASR::Cast_t* cast = ASR::down_cast<ASR::Cast_t>(expr);
            switch (cast->m_kind) {
                case ASR::cast_kindType::ClassToStruct:
                case ASR::cast_kindType::ClassToClass:
                case ASR::cast_kindType::ClassToIntrinsic:
                case ASR::cast_kindType::StringToArray:
                case ASR::cast_kindType::ListToArray:
                    return get_designator_base(cast->m_arg);
                default:
                    return expr;
            }
        }
        default:
            return expr;
    }
}

bool is_variable_designator(ASR::expr_t* expr) {
    ASR::expr_t* base = get_designator_base(expr);
    if (base == nullptr) {
        return false;
    }
    switch (base->type) {
        case ASR::exprType::Var: {
            ASR::symbol_t* symbol = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(base)->m_v);
            return ASR::is_a<ASR::Variable_t>(*symbol) &&
                ASR::down_cast<ASR::Variable_t>(symbol)->m_storage !=
                    ASR::storage_typeType::Parameter;
        }
        case ASR::exprType::FunctionCall:
            // The target of the pointer is a variable (F2023 R902)
            return ASRUtils::is_pointer(ASR::down_cast<ASR::FunctionCall_t>(base)->m_type);
        case ASR::exprType::ListItem:
        case ASR::exprType::DictItem:
        // The dummy argument, in a type of the signature it belongs to
        case ASR::exprType::FunctionParam:
            return true;
        default:
            return false;
    }
}

// Whether the elements that `expr` designates are gathered with a vector
// subscript, as in `a([1, 3])` or `s(index)%n`.
static bool has_vector_subscript(ASR::expr_t* expr) {
    expr = ASRUtils::get_past_array_physical_cast(expr);
    return is_vector_subscripted_selection(expr) ||
        get_vector_subscripted_struct_base(expr) != nullptr;
}

bool can_pass_by_reference(ASR::expr_t* value, const ASR::Variable_t* dummy,
        bool is_elemental) {
    if (!is_variable_designator(value)) {
        return false;
    }
    if (dummy != nullptr && dummy->m_value_attr && !(is_elemental &&
            is_array(expr_type(value)) && !is_array(dummy->m_type))) {
        // An elemental procedure gets a copy of each element, but the elements are
        // those of the variable when the procedure is called for them
        return false;
    }
    if (ASR::is_a<ASR::FunctionType_t>(*type_get_past_allocatable_pointer(
            expr_type(value)))) {
        // Only a procedure pointer can be changed through its dummy argument
        return dummy != nullptr && ASRUtils::is_pointer(dummy->m_type);
    }
    return is_elemental || !has_vector_subscript(value);
}

static ASR::Variable_t* get_dummy_or_null(const ASR::Function_t* procedure, size_t i) {
    return procedure != nullptr && i < procedure->n_args ?
        expr_to_variable_or_null(procedure->m_args[i]) : nullptr;
}

static bool can_pass_by_reference(ASR::expr_t* value, size_t i,
        ASR::symbol_t* procedure) {
    const ASR::Function_t* function = get_function(procedure);
    return can_pass_by_reference(value, get_dummy_or_null(function, i),
        function != nullptr && ASRUtils::get_FunctionType(function)->m_elemental);
}

bool is_variable_passed_by_value(const ASR::call_arg_t* args, size_t i,
        ASR::symbol_t* procedure) {
    return !args[i].m_by_reference &&
        can_pass_by_reference(args[i].m_value, i, procedure);
}

void set_by_reference(ASR::call_arg_t* args, size_t n_args, ASR::symbol_t* procedure) {
    for (size_t i = 0; i < n_args; i++) {
        args[i].m_by_reference = args[i].m_by_reference &&
            can_pass_by_reference(args[i].m_value, i, procedure);
    }
}

void update_by_reference(ASR::call_arg_t& arg, ASR::expr_t* old_base) {
    ASR::expr_t* base = get_designator_base(arg.m_value);
    if (!is_variable_designator(base)) {
        arg.m_by_reference = false;
    } else if (!arg.m_by_reference && base != old_base && old_base != nullptr &&
            !is_variable_designator(old_base)) {
        // The variable that now holds the value is a temporary, unless it is
        // a part of what it replaced, such as `x` for `x + 0`
        arg.m_by_reference = ASR::is_a<ASR::Var_t>(*base) &&
            !expr_references_symbol(old_base, ASR::down_cast<ASR::Var_t>(base)->m_v);
    }
}

std::vector<bool> get_by_reference(const ASR::call_arg_t* args, size_t n_args) {
    std::vector<bool> by_reference(n_args);
    for (size_t i = 0; i < n_args; i++) {
        by_reference[i] = args[i].m_by_reference;
    }
    return by_reference;
}

void limit_by_reference(ASR::call_arg_t* args, size_t n_args,
        ASR::symbol_t* procedure, const std::vector<bool>& old) {
    const ASR::Function_t* function = get_function(procedure);
    bool is_elemental = function != nullptr && n_args == function->n_args &&
        ASRUtils::get_FunctionType(function)->m_elemental;
    for (size_t i = 0; i < n_args && i < old.size(); i++) {
        if (!args[i].m_by_reference) continue;
        // An element that replaced the array is not passed by reference to a VALUE
        // dummy argument
        const ASR::Variable_t* dummy = is_elemental ?
            get_dummy_or_null(function, i) : nullptr;
        if (!old[i] || (dummy != nullptr && dummy->m_value_attr)) {
            args[i].m_by_reference = can_pass_by_reference(args[i].m_value, i, procedure);
        }
    }
}

void set_by_value(ASR::call_arg_t* args, size_t n_args) {
    for (size_t i = 0; i < n_args; i++) {
        args[i].m_by_reference = false;
    }
}

void set_by_value(ASR::call_arg_t& arg, const ASR::Variable_t* dummy) {
    if (dummy != nullptr && (is_allocatable_or_pointer(dummy->m_type) ||
            dummy->m_intent == ASR::intentType::Out ||
            dummy->m_intent == ASR::intentType::InOut)) {
        return;
    }
    arg.m_by_reference = false;
}

bool is_launch_argument_by_reference(ASR::expr_t* value) {
    ASR::ttype_t* type = ASRUtils::type_get_past_allocatable_pointer(
        ASRUtils::expr_type(value));
    return is_variable_designator(value) &&
        (ASRUtils::is_array(type) || ASR::is_a<ASR::StructType_t>(*type));
}

void set_launch_by_reference(ASR::call_arg_t* args, size_t n_args) {
    for (size_t i = 0; i < n_args; i++) {
        args[i].m_by_reference = is_launch_argument_by_reference(args[i].m_value);
    }
}

ASR::asr_t* make_FunctionCall_t_from_args(Allocator &al, const Location &loc,
        ASR::symbol_t* name, ASR::symbol_t* original_name, ASR::call_arg_t* args,
        size_t n_args, ASR::ttype_t* type, ASR::expr_t* value, ASR::expr_t* dt) {
    set_by_reference(args, n_args, name);
    return ASR::make_FunctionCall_t(al, loc, name, original_name, args, n_args,
        type, value, dt);
}

ASR::asr_t* make_SubroutineCall_t_from_args(Allocator &al, const Location &loc,
        ASR::symbol_t* name, ASR::symbol_t* original_name, ASR::call_arg_t* args,
        size_t n_args, ASR::expr_t* dt, bool strict_bounds_checking) {
    set_by_reference(args, n_args, name);
    return ASR::make_SubroutineCall_t(al, loc, name, original_name, args, n_args,
        dt, strict_bounds_checking);
}

bool is_intrinsic_max(const ASR::IntrinsicElementalFunction_t &f) {
    return f.m_intrinsic_id
        == static_cast<int64_t>(IntrinsicElementalFunctions::Max);
}

// Whether `arg` is a complex(10) array without a folded value. An
// ArrayConstant cannot hold complex(10) elements, so a constant complex(10)
// array is an ArrayConstructor of ComplexConstructor elements.
static bool is_unfolded_complex10_array(ASR::expr_t *arg) {
    ASR::ttype_t *type = ASRUtils::expr_type(arg);
    return ASRUtils::is_array(type) && ASRUtils::is_complex(*type) &&
        ASRUtils::extract_kind_from_ttype_t(type) == 10 &&
        ASRUtils::expr_value(arg) == nullptr;
}

// Whether `arg`, an operand of an expression, lets the expression be a
// constant. An unfolded complex(10) array is a constant only as a whole
// initializer, which is emitted element by element, or as the source of a
// reshape, which is emitted the same way: nothing folds any other
// expression of it (a conversion, an intrinsic, an enclosing array or
// structure constructor, ...), so such an expression is evaluated at run
// time instead.
static bool is_constant_operand(ASR::expr_t *arg) {
    return is_value_constant(arg) && !is_unfolded_complex10_array(arg);
}

bool is_value_constant(ASR::expr_t *a_value) {
    if( a_value == nullptr ) {
        return false;
    }
    switch ( a_value->type ) {
        case ASR::exprType::IntegerConstant:
        case ASR::exprType::UnsignedIntegerConstant:
        case ASR::exprType::RealConstant:
        case ASR::exprType::ComplexConstant:
        case ASR::exprType::LogicalConstant:
        case ASR::exprType::ImpliedDoLoop:
        case ASR::exprType::PointerNullConstant:
        case ASR::exprType::ArrayConstant:
        case ASR::exprType::StringConstant:
        case ASR::exprType::StructConstant: {
            return true;
        }
        case ASR::exprType::ComplexConstructor: {
            // A complex(10) constant is a constructor from two real(10)
            // constants, as a ComplexConstant cannot hold its value.
            ASR::ComplexConstructor_t* cc = ASR::down_cast<ASR::ComplexConstructor_t>(a_value);
            return ASRUtils::extract_kind_from_ttype_t(cc->m_type) == 10 &&
                is_value_constant(expr_value(cc->m_re)) &&
                is_value_constant(expr_value(cc->m_im));
        }
        case ASR::exprType::RealBinOp:
        case ASR::exprType::ComplexBinOp:
        case ASR::exprType::IntegerUnaryMinus:
        case ASR::exprType::RealUnaryMinus:
        case ASR::exprType::ComplexUnaryMinus:
        case ASR::exprType::IntegerBinOp:
        case ASR::exprType::StructInstanceMember:
        case ASR::exprType::StringLen:
        case ASR::exprType::ArrayItem:
        case ASR::exprType::ArraySection: {
            return is_value_constant(expr_value(a_value));
        }
        case ASR::exprType::ArrayConstructor: {
            if (is_value_constant(expr_value(a_value))) {
                return true;
            }
            ASR::ArrayConstructor_t* ac = ASR::down_cast<ASR::ArrayConstructor_t>(a_value);
            for (size_t i = 0; i < ac->n_args; i++) {
                if (!is_constant_operand(ac->m_args[i]) &&
                    !is_value_constant(expr_value(ac->m_args[i]))) {
                    return false;
                }
            }
            return true;
        } case ASR::exprType::ListConstant: {
            ASR::ListConstant_t* list_constant = ASR::down_cast<ASR::ListConstant_t>(a_value);
            for( size_t i = 0; i < list_constant->n_args; i++ ) {
                if( !ASRUtils::is_value_constant(list_constant->m_args[i]) &&
                    !ASRUtils::is_value_constant(ASRUtils::expr_value(list_constant->m_args[i])) ) {
                    return false;
                }
            }
            return true;
        } case ASR::exprType::TypeInquiry: {
            ASR::TypeInquiry_t* ti = ASR::down_cast<ASR::TypeInquiry_t>(a_value);
            if (ti->m_value != nullptr) {
                return ASRUtils::is_value_constant(ti->m_value);
            }
            return true;
        } case ASR::exprType::IntrinsicElementalFunction: {
            ASR::IntrinsicElementalFunction_t* intrinsic_elemental_function =
                ASR::down_cast<ASR::IntrinsicElementalFunction_t>(a_value);

            if (ASRUtils::is_value_constant(intrinsic_elemental_function->m_value)) {
                return true;
            }

            for( size_t i = 0; i < intrinsic_elemental_function->n_args; i++ ) {
                if( !is_constant_operand(intrinsic_elemental_function->m_args[i]) ) {
                    return false;
                }
            }
            return true;
        } case ASR::exprType::IntrinsicArrayFunction: {
            ASR::IntrinsicArrayFunction_t* intrinsic_array_function =
                ASR::down_cast<ASR::IntrinsicArrayFunction_t>(a_value);

            if (ASRUtils::is_value_constant(intrinsic_array_function->m_value)) {
                return true;
            }

            for( size_t i = 0; i < intrinsic_array_function->n_args; i++ ) {
                if( !is_constant_operand(intrinsic_array_function->m_args[i]) ) {
                    return false;
                }
            }
            return true;
        } case ASR::exprType::FunctionCall: {
            ASR::FunctionCall_t* func_call_t = ASR::down_cast<ASR::FunctionCall_t>(a_value);
            if( !ASRUtils::is_intrinsic_symbol(ASRUtils::symbol_get_past_external(func_call_t->m_name)) ) {
                return false;
            }

            ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(
                ASRUtils::symbol_get_past_external(func_call_t->m_name));
            for( size_t i = 0; i < func_call_t->n_args; i++ ) {
                if (func_call_t->m_args[i].m_value == nullptr &&
                    ASRUtils::EXPR2VAR(func->m_args[i])->m_presence == ASR::presenceType::Optional) {
                    continue;
                }
                if( !is_constant_operand(func_call_t->m_args[i].m_value) ) {
                    return false;
                }
            }
            return true;
        } case ASR::exprType::ArrayBroadcast: {
            ASR::ArrayBroadcast_t* array_broadcast = ASR::down_cast<ASR::ArrayBroadcast_t>(a_value);
            return is_value_constant(array_broadcast->m_value) ||
                is_constant_operand(array_broadcast->m_array);
        } case ASR::exprType::Var: {
            ASR::Var_t* var_t = ASR::down_cast<ASR::Var_t>(a_value);
            if( ASR::is_a<ASR::Variable_t>(*ASRUtils::symbol_get_past_external(var_t->m_v)) ) {
                ASR::Variable_t* variable_t = ASR::down_cast<ASR::Variable_t>(
                    ASRUtils::symbol_get_past_external(var_t->m_v));
                return variable_t->m_storage == ASR::storage_typeType::Parameter;
            } else if(ASR::is_a<ASR::Function_t>(*ASRUtils::symbol_get_past_external(var_t->m_v))){
                return true;
            } else {
                return false;
            }
        } case ASR::exprType::Cast: {
            ASR::Cast_t* cast_t = ASR::down_cast<ASR::Cast_t>(a_value);
            return is_constant_operand(cast_t->m_arg);
        } case ASR::exprType::FunctionPointerCast: {
            ASR::FunctionPointerCast_t* fpc = ASR::down_cast<ASR::FunctionPointerCast_t>(a_value);
            return is_constant_operand(fpc->m_arg);
        } case ASR::exprType::ArrayReshape: {
            ASR::ArrayReshape_t*
                array_reshape = ASR::down_cast<ASR::ArrayReshape_t>(a_value);
            return is_value_constant(array_reshape->m_array) && is_value_constant(array_reshape->m_shape);
        } case ASR::exprType::ArrayIsContiguous: {
            ASR::ArrayIsContiguous_t*
                array_is_contiguous = ASR::down_cast<ASR::ArrayIsContiguous_t>(a_value);
            return is_constant_operand(array_is_contiguous->m_array);
        } case ASR::exprType::ArrayPhysicalCast: {
            ASR::ArrayPhysicalCast_t*
                array_physical_t = ASR::down_cast<ASR::ArrayPhysicalCast_t>(a_value);
            return is_constant_operand(array_physical_t->m_arg);
        } case ASR::exprType::StructConstructor: {
            ASR::StructConstructor_t* struct_type_constructor =
                ASR::down_cast<ASR::StructConstructor_t>(a_value);
            // The arguments hold the members of the parent types first.
            std::vector<ASR::symbol_t*> members;
            std::vector<ASR::Struct_t*> struct_chain;
            ASR::symbol_t* dt_sym = struct_type_constructor->m_dt_sym ?
                symbol_get_past_external(struct_type_constructor->m_dt_sym) : nullptr;
            while( dt_sym && ASR::is_a<ASR::Struct_t>(*dt_sym) ) {
                ASR::Struct_t* st = ASR::down_cast<ASR::Struct_t>(dt_sym);
                struct_chain.push_back(st);
                dt_sym = st->m_parent ? symbol_get_past_external(st->m_parent) : nullptr;
            }
            for( auto it = struct_chain.rbegin(); it != struct_chain.rend(); ++it ) {
                for( size_t j = 0; j < (*it)->n_members; j++ ) {
                    members.push_back((*it)->m_symtab->get_symbol((*it)->m_members[j]));
                }
            }
            for( size_t i = 0; i < struct_type_constructor->n_args; i++ ) {
                ASR::symbol_t* member = i < members.size() ? members[i] : nullptr;
                if( !is_constant_struct_component_value(member,
                        struct_type_constructor->m_args[i].m_value) ) {
                    return false;
                }
            }
            return true;
        } default: {
            return false;
        }
    }
}

bool is_constant_struct_component_value(ASR::symbol_t* member,
        ASR::expr_t* value) {
    if( value == nullptr ) {
        return true;
    }
    if( member ) {
        member = symbol_get_past_external(member);
    }
    if( member && ASR::is_a<ASR::Variable_t>(*member) &&
            is_allocatable(ASR::down_cast<ASR::Variable_t>(member)->m_type) ) {
        ASR::expr_t* folded = expr_value(value);
        return ASR::is_a<ASR::PointerNullConstant_t>(*value) ||
            (folded && ASR::is_a<ASR::PointerNullConstant_t>(*folded));
    }
    // A structure constant holds an array for an array component, so a
    // scalar given for one keeps the constructor constant only once it is
    // spread into an array constant, which a complex(10) value cannot be.
    std::complex<long double> c10;
    if( member && ASR::is_a<ASR::Variable_t>(*member) &&
            is_array(ASR::down_cast<ASR::Variable_t>(member)->m_type) &&
            !is_array(expr_type(value)) &&
            extract_complex_r10(expr_value(value), c10) ) {
        return false;
    }
    return is_constant_operand(value) || is_value_constant(expr_value(value));
}

void update_common_block_role(ASR::CommonBlock_t *block) {
    if (block->m_role == ASR::common_block_roleType::External) {
        return;
    }
    bool initialized = false;
    auto check = [&](ASR::symbol_t *s) {
        ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(s);
        initialized = initialized || v->m_symbolic_value != nullptr
            || v->m_value != nullptr;
    };
    for (size_t i = 0; i < block->n_members; i++) {
        check(block->m_members[i]);
    }
    for (size_t i = 0; i < block->n_associations; i++) {
        check(block->m_associations[i].m_variable);
    }
    block->m_role = initialized ? ASR::common_block_roleType::Initialized
        : ASR::common_block_roleType::Tentative;
}

bool is_value_constant(ASR::expr_t *a_value, double& const_value) {
    if( a_value == nullptr ) {
        return false;
    }
    if (ASR::is_a<ASR::IntegerConstant_t>(*a_value)) {
        ASR::IntegerConstant_t* const_int = ASR::down_cast<ASR::IntegerConstant_t>(a_value);
        if (ASRUtils::extract_kind_from_ttype_t(const_int->m_type) == 16) {
            const_value = lf_i128_to_f64(ASRUtils::int128_constant_get(const_int));
        } else {
            const_value = static_cast<double>(const_int->m_n);
        }
    } else if (ASR::is_a<ASR::RealConstant_t>(*a_value)) {
        ASR::RealConstant_t* const_real = ASR::down_cast<ASR::RealConstant_t>(a_value);
        const_value = ASRUtils::real_constant_get_double(const_real);
    } else {
        return false;
    }
    return true;
}

bool is_value_equal(ASR::expr_t* test_expr, ASR::expr_t* desired_expr) {
    ASR::expr_t* test_value = expr_value(test_expr);
    ASR::expr_t* desired_value = expr_value(desired_expr);
    if( !is_value_constant(test_value) ||
        !is_value_constant(desired_value) ||
        test_value->type != desired_value->type ) {
        return false;
    }

    switch( desired_value->type ) {
        case ASR::exprType::IntegerConstant: {
            return lf_i128_eq(
                ASRUtils::extract_int128_value(test_value),
                ASRUtils::extract_int128_value(desired_value));
        }
        case ASR::exprType::StringConstant: {
            ASR::StringConstant_t* test_str = ASR::down_cast<ASR::StringConstant_t>(test_value);
            ASR::StringConstant_t* desired_str = ASR::down_cast<ASR::StringConstant_t>(desired_value);
            return std::string(test_str->m_s) == std::string(desired_str->m_s);
        }
        default: {
            return false;
        }
    }
}

bool is_value_in_range(ASR::expr_t* start, ASR::expr_t* end, ASR::expr_t* value) {
    ASR::expr_t *start_value = nullptr, *end_value = nullptr;
    if( start ) {
        start_value = expr_value(start);
    }
    if( end ) {
        end_value = expr_value(end);
    }
    ASR::expr_t* test_value = expr_value(value);

    if (test_value && ASR::is_a<ASR::IntegerConstant_t>(*test_value)) {
        if ((!start && !end) ||
            (start && (!start_value || !ASR::is_a<ASR::IntegerConstant_t>(*start_value))) ||
            (end && (!end_value || !ASR::is_a<ASR::IntegerConstant_t>(*end_value)))) {
            return false;
        }
        lf_int128 v = ASRUtils::extract_int128_value(test_value);
        if (start_value && lf_i128_cmp(v, ASRUtils::extract_int128_value(start_value)) < 0) {
            return false;
        }
        if (end_value && lf_i128_cmp(v, ASRUtils::extract_int128_value(end_value)) > 0) {
            return false;
        }
        return true;
    }

    double start_double = std::numeric_limits<double>::min();
    double end_double = std::numeric_limits<double>::max();
    double value_double;
    bool start_const = is_value_constant(start_value, start_double);
    bool end_const = is_value_constant(end_value, end_double);
    bool value_const = is_value_constant(test_value, value_double);
    if( !value_const || (!start_const && !end_const) ) {
        return false;
    }
    return value_double >= start_double && value_double <= end_double;
}

bool all_args_evaluated(const Vec<ASR::array_index_t> &args) {
    for (auto &a : args) {
        bool is_m_left_const, is_m_right_const, is_m_step_const;
        is_m_left_const = is_m_right_const = is_m_step_const = false;
        if( a.m_left != nullptr ) {
            ASR::expr_t *m_left_value = ASRUtils::expr_value(a.m_left);
            is_m_left_const = is_value_constant(m_left_value);
        } else {
            is_m_left_const = true;
        }
        if( a.m_right != nullptr ) {
            ASR::expr_t *m_right_value = ASRUtils::expr_value(a.m_right);
            is_m_right_const = is_value_constant(m_right_value);
        } else {
            is_m_right_const = true;
        }
        if( a.m_step != nullptr ) {
            ASR::expr_t *m_step_value = ASRUtils::expr_value(a.m_step);
            is_m_step_const = is_value_constant(m_step_value);
        } else {
            is_m_step_const = true;
        }
        if( !(is_m_left_const && is_m_right_const && is_m_step_const) ) {
            return false;
        }
    }
    return true;
}

ASR::Variable_t* extract_ExternalSymbol_Variable(ASR::expr_t* a_expr) {
    ASR::expr_t* variable_expr = nullptr;
    if (ASR::is_a<ASR::ArrayItem_t>(*a_expr)) {
        ASR::ArrayItem_t* array_item = ASR::down_cast<ASR::ArrayItem_t>(a_expr);
        variable_expr = array_item->m_v;
    } else if (ASR::is_a<ASR::Var_t>(*a_expr)) {
        variable_expr = a_expr;
    } else if (ASR::is_a<ASR::ArraySection_t>(*a_expr)) {
        ASR::ArraySection_t* array_section = ASR::down_cast<ASR::ArraySection_t>(a_expr);
        variable_expr = array_section->m_v;
    } else if (ASR::is_a<ASR::StructInstanceMember_t>(*a_expr)) {
        ASR::StructInstanceMember_t* struct_instance_mem = ASR::down_cast<ASR::StructInstanceMember_t>(a_expr);
        variable_expr = struct_instance_mem->m_v;
    }

    if (variable_expr && ASR::is_a<ASR::Var_t>(*variable_expr)) {
        bool is_external_sym = ASR::is_a<ASR::ExternalSymbol_t>(*ASR::down_cast<ASR::Var_t>(variable_expr)->m_v);
        if (is_external_sym) {
            return ASRUtils::EXPR2VAR(variable_expr);
        }
    }
    return nullptr;
}

bool extract_value(ASR::expr_t* value_expr,
    std::complex<double>& value) {
    if ( ASR::is_a<ASR::ComplexConstructor_t>(*value_expr) ) {
        value_expr = ASR::down_cast<ASR::ComplexConstructor_t>(value_expr)->m_value;
        if (!value_expr) {
            return false;
        }
    }
    if( !ASR::is_a<ASR::ComplexConstant_t>(*value_expr) ) {
        return false;
    }

    ASR::ComplexConstant_t* value_const = ASR::down_cast<ASR::ComplexConstant_t>(value_expr);
    if (ASRUtils::complex_constant_is_r16(value_const)) {
        return false;
    }
    value = std::complex(value_const->m_re, value_const->m_im);
    return true;
}

bool extract_string_value(ASR::expr_t* value_expr,
    std::string& value) {
    if( !is_value_constant(value_expr) ) {
        return false;
    }
    switch (value_expr->type)
    {
        case ASR::exprType::StringConstant: {
            ASR::StringConstant_t* const_string = ASR::down_cast<ASR::StringConstant_t>(value_expr);
            value = std::string(const_string->m_s);
            break;
        }
        case ASR::exprType::Var: {
            ASR::Variable_t* var = EXPR2VAR(value_expr);
            if (var->m_storage == ASR::storage_typeType::Parameter
                    && !extract_string_value(var->m_value, value)) {
                return false;
            }
            break;
        }
        case ASR::exprType::FunctionCall: {
            ASR::FunctionCall_t* func_call = ASR::down_cast<ASR::FunctionCall_t>(value_expr);
            if (!extract_string_value(func_call->m_value, value)) {
                return false;
            }
            break;
        }
        default:
            return false;
    }
    return true;
}

std::string type_encode_dims(size_t n_dims, ASR::dimension_t* m_dims )
{
    std::string dims_str = "[";
    for( size_t i = 0; i < n_dims; i++ ) {
        ASR::dimension_t dim = m_dims[i];
        dims_str += extract_dim_value(dim.m_length);
        if (i + 1 < n_dims) {
            dims_str += ",";
        }
    }
    dims_str += "]";
    return dims_str;
}

std::string get_type_code(const ASR::ttype_t *t, bool use_underscore_sep,
    bool encode_dimensions_, bool set_dimensional_hint, ASR::expr_t* expr,
    ASR::symbol_t* type_declaration)
{
    bool is_dimensional = false;
    std::string res = "";
    switch (t->type) {
        case ASR::ttypeType::Array: {
            ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(t);
            res = get_type_code(array_t->m_type, use_underscore_sep, false, false, expr,
                type_declaration);
            if( encode_dimensions_ ) {
                encode_dimensions(array_t->n_dims, res, use_underscore_sep);
                return res;
            }
            is_dimensional = true;
            break;
        }
        case ASR::ttypeType::Integer: {
            ASR::Integer_t *integer = ASR::down_cast<ASR::Integer_t>(t);
            res = "i" + std::to_string(integer->m_kind * 8);
            break;
        }
        case ASR::ttypeType::UnsignedInteger: {
            ASR::UnsignedInteger_t *integer = ASR::down_cast<ASR::UnsignedInteger_t>(t);
            res = "u" + std::to_string(integer->m_kind * 8);
            break;
        }
        case ASR::ttypeType::Real: {
            ASR::Real_t *real = ASR::down_cast<ASR::Real_t>(t);
            res = "r" + std::to_string(real->m_kind * 8);
            break;
        }
        case ASR::ttypeType::Complex: {
            ASR::Complex_t *complx = ASR::down_cast<ASR::Complex_t>(t);
            res = "c" + std::to_string(complx->m_kind * 8);
            break;
        }
        case ASR::ttypeType::Logical: {
            ASR::Logical_t *logical_type = ASR::down_cast<ASR::Logical_t>(t);
            res = "l" + std::to_string(logical_type->m_kind * 8);
            break;
        }
        case ASR::ttypeType::String: {
            return "str";
        }
        case ASR::ttypeType::Tuple: {
            ASR::Tuple_t *tup = ASR::down_cast<ASR::Tuple_t>(t);
            std::string result = "tuple";
            if( use_underscore_sep ) {
                result += "_";
            } else {
                result += "[";
            }
            for (size_t i = 0; i < tup->n_type; i++) {
                result += get_type_code(tup->m_type[i], use_underscore_sep,
                                        encode_dimensions_, set_dimensional_hint);
                if (i + 1 != tup->n_type) {
                    if( use_underscore_sep ) {
                        result += "_";
                    } else {
                        result += ", ";
                    }
                }
            }
            if( use_underscore_sep ) {
                result += "_";
            } else {
                result += "]";
            }
            return result;
        }
        case ASR::ttypeType::Set: {
            ASR::Set_t *s = ASR::down_cast<ASR::Set_t>(t);
            if( use_underscore_sep ) {
                return "set_" + get_type_code(s->m_type, use_underscore_sep,
                                              encode_dimensions_, set_dimensional_hint) + "_";
            }
            return "set[" + get_type_code(s->m_type, use_underscore_sep,
                                          encode_dimensions_, set_dimensional_hint) + "]";
        }
        case ASR::ttypeType::Dict: {
            ASR::Dict_t *d = ASR::down_cast<ASR::Dict_t>(t);
            if( use_underscore_sep ) {
                return "dict_" + get_type_code(d->m_key_type, use_underscore_sep,
                                               encode_dimensions_, set_dimensional_hint) +
                    "_" + get_type_code(d->m_value_type, use_underscore_sep,
                                        encode_dimensions_, set_dimensional_hint) + "_";
            }
            return "dict[" + get_type_code(d->m_key_type, use_underscore_sep,
                                           encode_dimensions_, set_dimensional_hint) +
                    ", " + get_type_code(d->m_value_type, use_underscore_sep,
                                         encode_dimensions_, set_dimensional_hint) + "]";
        }
        case ASR::ttypeType::List: {
            ASR::List_t *l = ASR::down_cast<ASR::List_t>(t);
            if( use_underscore_sep ) {
                return "list_" + get_type_code(l->m_type, use_underscore_sep,
                                               encode_dimensions_, set_dimensional_hint) + "_";
            }
            return "list[" + get_type_code(l->m_type, use_underscore_sep,
                                           encode_dimensions_, set_dimensional_hint) + "]";
        }
        case ASR::ttypeType::CPtr: {
            ASR::cptr_kindType kind = ASRUtils::get_cptr_kind_from_type(
                const_cast<ASR::ttype_t*>(t));
            if (kind != ASR::cptr_kindType::CPtrUnspecified) {
                std::string name = kind == ASR::cptr_kindType::CFunPointer
                    ? "c_funptr" : "c_ptr";
                return use_underscore_sep ? "CPtr_" + name + "_" : "CPtr[" + name + "]";
            }
            return "CPtr";
        }
        case ASR::ttypeType::StructType: {
            ASR::StructType_t* struct_type = ASR::down_cast<ASR::StructType_t>(t);
            if ( expr != nullptr || type_declaration != nullptr ) {
                ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(expr != nullptr
                    ? ASRUtils::get_struct_sym_from_struct_expr(expr) : type_declaration);
                res = symbol_name(sym);
                if (sym != nullptr && !res.empty() && res[0] != '~' &&
                        ASR::is_a<ASR::Struct_t>(*sym)) {
                    ASR::Struct_t* struct_decl = ASR::down_cast<ASR::Struct_t>(sym);
                    if (struct_decl->m_symtab && struct_decl->m_symtab->parent &&
                            struct_decl->m_symtab->parent->asr_owner &&
                            ASR::is_a<ASR::symbol_t>(*struct_decl->m_symtab->parent->asr_owner)) {
                        ASR::symbol_t* parent_sym = ASR::down_cast<ASR::symbol_t>(
                            struct_decl->m_symtab->parent->asr_owner);
                        res = std::string(symbol_name(parent_sym)) + "." + res;
                    }
                }
            } else {
                res = "StructType";
            }
            if (!struct_type->m_is_cstruct) {
                res = res + "_Class";
            }
            break;
        }
        case ASR::ttypeType::EnumType: {
            ASR::EnumType_t* enum_type = ASR::down_cast<ASR::EnumType_t>(t);
            res = ASRUtils::symbol_name(
                ASRUtils::symbol_get_past_external(enum_type->m_enum_type));
            break;
        }
        case ASR::ttypeType::UnionType: {
            if ( expr != nullptr || type_declaration != nullptr ) {
                ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(expr != nullptr
                    ? ASRUtils::get_union_sym_from_union_expr(expr) : type_declaration);
                res = symbol_name(sym);
            } else {
                res = "UnionType";
            }
            break;
        }
        case ASR::ttypeType::Pointer: {
            ASR::Pointer_t* p = ASR::down_cast<ASR::Pointer_t>(t);
            if( use_underscore_sep ) {
                return "Pointer_" + get_type_code(p->m_type, use_underscore_sep,
                                                  encode_dimensions_, set_dimensional_hint) + "_";
            }
            return "Pointer[" + get_type_code(p->m_type, use_underscore_sep,
                                              encode_dimensions_, set_dimensional_hint) + "]";
        }
        case ASR::ttypeType::Allocatable: {
            ASR::Allocatable_t* p = ASR::down_cast<ASR::Allocatable_t>(t);
            if( use_underscore_sep ) {
                return "Allocatable_" + get_type_code(p->m_type, use_underscore_sep,
                                                  encode_dimensions_, set_dimensional_hint) + "_";
            }
            return "Allocatable[" + get_type_code(p->m_type, use_underscore_sep,
                                              encode_dimensions_, set_dimensional_hint) + "]";
        }
        case ASR::ttypeType::Reference: {
            ASR::Reference_t* p = ASR::down_cast<ASR::Reference_t>(t);
            if( use_underscore_sep ) {
                return "Reference_" + get_type_code(p->m_type, use_underscore_sep,
                                                  encode_dimensions_, set_dimensional_hint) + "_";
            }
            return "Reference[" + get_type_code(p->m_type, use_underscore_sep,
                                              encode_dimensions_, set_dimensional_hint) + "]";
        }
        case ASR::ttypeType::SymbolicExpression: {
            return "S";
        }
        case ASR::ttypeType::TypeParameter: {
            ASR::TypeParameter_t *tp = ASR::down_cast<ASR::TypeParameter_t>(t);
            return tp->m_param;
        }
        default: {
            throw LCompilersException("Type encoding not implemented for "
                                      + ASRUtils::type_to_str_python_expr(t, expr));
        }
    }
    if( is_dimensional && set_dimensional_hint ) {
        res += "dim";
    }
    return res;
}

std::string type_to_str_python_symbol(const ASR::ttype_t *t, ASR::symbol_t* struct_sym)
{
    switch (t->type) {
        case ASR::ttypeType::Array: {
            ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(t);
            std::string res = type_to_str_python_symbol(array_t->m_type, struct_sym);
            std::string dim_info = type_encode_dims(array_t->n_dims, array_t->m_dims);
            res += dim_info;
            return res;
        }
        case ASR::ttypeType::Integer: {
            ASR::Integer_t *i = ASR::down_cast<ASR::Integer_t>(t);
            std::string res = "";
            switch (i->m_kind) {
                case 1: { res = "i8"; break; }
                case 2: { res = "i16"; break; }
                case 4: { res = "i32"; break; }
                case 8: { res = "i64"; break; }
                case 16: { res = "i128"; break; }
                default: { throw LCompilersException("Integer kind not supported"); }
            }
            return res;
        }
        case ASR::ttypeType::UnsignedInteger: {
            ASR::UnsignedInteger_t *i = ASR::down_cast<ASR::UnsignedInteger_t>(t);
            std::string res = "";
            switch (i->m_kind) {
                case 1: { res = "u8"; break; }
                case 2: { res = "u16"; break; }
                case 4: { res = "u32"; break; }
                case 8: { res = "u64"; break; }
                default: { throw LCompilersException("UnsignedInteger kind not supported"); }
            }
            return res;
        }
        case ASR::ttypeType::Real: {
            ASR::Real_t *r = (ASR::Real_t*)t;
            std::string res = "";
            switch (r->m_kind) {
                case 4: { res = "f32"; break; }
                case 8: { res = "f64"; break; }
                case 10: { res = "f80"; break; }
                case 16: { res = "f128"; break; }
                default: { throw LCompilersException("Float kind not supported"); }
            }
            return res;
        }
        case ASR::ttypeType::Complex: {
            ASR::Complex_t *c = (ASR::Complex_t*)t;
            switch (c->m_kind) {
                case 4: { return "c32"; }
                case 8: { return "c64"; }
                case 10: { return "c80"; }
                case 16: { return "c128"; }
                default: { throw LCompilersException("Complex kind not supported"); }
            }
        }
        case ASR::ttypeType::Logical: {
            return "bool";
        }
        case ASR::ttypeType::String: {
            return "str";
        }
        case ASR::ttypeType::Tuple: {
            ASR::Tuple_t *tup = ASR::down_cast<ASR::Tuple_t>(t);
            std::string result = "tuple[";
            for (size_t i=0; i<tup->n_type; i++) {
                result += type_to_str_python_symbol(tup->m_type[i], nullptr);
                if (i+1 != tup->n_type) {
                    result += ", ";
                }
            }
            result += "]";
            return result;
        }
        case ASR::ttypeType::Set: {
            ASR::Set_t *s = (ASR::Set_t *)t;
            return "set[" + type_to_str_python_symbol(s->m_type, nullptr) + "]";
        }
        case ASR::ttypeType::Dict: {
            ASR::Dict_t *d = (ASR::Dict_t *)t;
            std::string key = type_to_str_python_symbol(d->m_key_type, nullptr);
            std::string value = type_to_str_python_symbol(d->m_value_type, nullptr);
            return "dict[" + key + ", " + value + "]";
        }
        case ASR::ttypeType::List: {
            ASR::List_t *l = (ASR::List_t *)t;
            return "list[" + type_to_str_python_symbol(l->m_type, nullptr) + "]";
        }
        case ASR::ttypeType::CPtr: {
            ASR::cptr_kindType kind = ASRUtils::get_cptr_kind_from_type(
                const_cast<ASR::ttype_t*>(t));
            if (kind != ASR::cptr_kindType::CPtrUnspecified) {
                return kind == ASR::cptr_kindType::CFunPointer
                    ? "CPtr[c_funptr]" : "CPtr[c_ptr]";
            }
            return "CPtr";
        }
        case ASR::ttypeType::StructType: {
            if (struct_sym != nullptr) {
                return ASRUtils::symbol_name(struct_sym);
            }
            ASR::StructType_t* st = ASR::down_cast<ASR::StructType_t>(t);
            std::string s = "struct";
            for (size_t i = 0; i < st->n_data_member_types; i++) {
                s += "_" + type_to_str_python_symbol(st->m_data_member_types[i], nullptr);
            }
            return s;
        }
        case ASR::ttypeType::EnumType: {
            ASR::EnumType_t* d = ASR::down_cast<ASR::EnumType_t>(t);
            return "enum " + std::string(symbol_name(d->m_enum_type));
        }
        case ASR::ttypeType::UnionType: {
            /*ASR::UnionType_t* d = ASR::down_cast<ASR::UnionType_t>(t);*/
            return "UnionType";
        }
        case ASR::ttypeType::Pointer: {
            ASR::Pointer_t* p = ASR::down_cast<ASR::Pointer_t>(t);
            return "Pointer[" + type_to_str_python_symbol(p->m_type, struct_sym) + "]";
        }
        case ASR::ttypeType::Allocatable: {
            ASR::Allocatable_t* p = ASR::down_cast<ASR::Allocatable_t>(t);
            return "Allocatable[" + type_to_str_python_symbol(p->m_type, struct_sym) + "]";
        }
        case ASR::ttypeType::Reference: {
            ASR::Reference_t* p = ASR::down_cast<ASR::Reference_t>(t);
            return "Reference[" + type_to_str_python_symbol(p->m_type, struct_sym) + "]";
        }
        case ASR::ttypeType::TypeParameter: {
            ASR::TypeParameter_t *p = ASR::down_cast<ASR::TypeParameter_t>(t);
            return p->m_param;
        }
        case ASR::ttypeType::SymbolicExpression: {
            return "S";
        }
        case ASR::ttypeType::FunctionType: {
            ASR::FunctionType_t* ft = ASR::down_cast<ASR::FunctionType_t>(t);
            std::string result = "Func[";
            for (size_t i = 0; i < ft->n_arg_types; i++) {
                if (i > 0) {
                    result += ",";
                }
                if (ft->m_arg_types[i] != nullptr) {
                    result += type_to_str_python_symbol(ft->m_arg_types[i], nullptr);
                } else {
                    result += "null";
                }
            }
            result += "]->";
            if (ft->m_return_var_type != nullptr) {
                result += type_to_str_python_symbol(ft->m_return_var_type, nullptr);
            } else {
                result += "null";
            }
            return result;
        }
        default : throw LCompilersException("Not implemented " + std::to_string(t->type));
    }
}

std::string binop_to_str_python(const ASR::binopType t) {
    switch (t) {
        case (ASR::binopType::Add): { return " + "; }
        case (ASR::binopType::Sub): { return " - "; }
        case (ASR::binopType::Mul): { return "*"; }
        case (ASR::binopType::Div): { return "/"; }
        case (ASR::binopType::BitAnd): { return "&"; }
        case (ASR::binopType::BitOr): { return "|"; }
        case (ASR::binopType::BitXor): { return "^"; }
        case (ASR::binopType::BitLShift): { return "<<"; }
        case (ASR::binopType::BitRShift): { return ">>"; }
        case (ASR::binopType::LBitRShift): { return ">>"; }
        default : throw LCompilersException("Cannot represent the binary operator as a string");
    }
}

Vec<ASR::call_arg_t> get_arg_values(Allocator &al, const Vec<ASR::call_arg_t>& args) {
    Vec<ASR::call_arg_t> values;
    values.reserve(al, args.size());
    for (auto &a : args) {
        ASR::expr_t *v = expr_value(a.m_value);
        if (v == nullptr) return values;
        ASR::call_arg_t v_arg;
        v_arg.loc = v->base.loc, v_arg.m_value = v;
        values.push_back(al, v_arg);
    }
    return values;
}

Vec<char*> get_scope_names(Allocator &al, const SymbolTable *symtab) {
    Vec<char*> scope_names;
    scope_names.reserve(al, 4);
    const SymbolTable *s = symtab;
    while (s->parent != nullptr && !is_tu_scope(s)) {
        char *owner_name = symbol_name(ASR::down_cast<ASR::symbol_t>(s->asr_owner));
        scope_names.push_back(al, owner_name);
        s = s->parent;
    }
    return scope_names;
}

ASR::expr_t* get_constant_zero_with_given_type(Allocator& al, ASR::ttype_t* asr_type) {
    asr_type = ASRUtils::type_get_past_pointer(asr_type);
    asr_type = ASRUtils::type_get_past_array(asr_type);
    switch (asr_type->type) {
        case ASR::ttypeType::Integer: {
            return ASRUtils::make_IntegerConstant_util(al, asr_type->base.loc, 0, asr_type);
        }
        case ASR::ttypeType::Real: {
            return ASRUtils::make_RealConstant_util(al, asr_type->base.loc, 0.0, asr_type);
        }
        case ASR::ttypeType::Complex: {
            return ASRUtils::EXPR(ASRUtils::make_ComplexConstant_util(al, asr_type->base.loc, 0.0, 0.0, asr_type));
        }
        case ASR::ttypeType::Logical: {
            return ASRUtils::EXPR(ASR::make_LogicalConstant_t(al, asr_type->base.loc, false, asr_type));
        }
        case ASR::ttypeType::String: {
            ASR::String_t* str_type = ASR::down_cast<ASR::String_t>(asr_type);
            int64_t len = 1;
            if (str_type->m_len) {
                ASRUtils::extract_value(str_type->m_len, len);
            }
            std::string blank(len, ' ');
            return ASRUtils::EXPR(ASR::make_StringConstant_t(al, asr_type->base.loc,
                s2c(al, blank), asr_type));
        }
        default: {
            throw LCompilersException("get_constant_zero_with_given_type: Not implemented " + std::to_string(asr_type->type));
        }
    }
    return nullptr;
}

ASR::expr_t* get_constant_one_with_given_type(Allocator& al, ASR::ttype_t* asr_type) {
    asr_type = ASRUtils::type_get_past_array(asr_type);
    switch (asr_type->type) {
        case ASR::ttypeType::Integer: {
            return ASRUtils::make_IntegerConstant_util(al, asr_type->base.loc, 1, asr_type);
        }
        case ASR::ttypeType::Real: {
            return ASRUtils::make_RealConstant_util(al, asr_type->base.loc, 1.0, asr_type);
        }
        case ASR::ttypeType::Complex: {
            return ASRUtils::EXPR(ASRUtils::make_ComplexConstant_util(al, asr_type->base.loc, 1.0, 0.0, asr_type));
        }
        case ASR::ttypeType::Logical: {
            return ASRUtils::EXPR(ASR::make_LogicalConstant_t(al, asr_type->base.loc, true, asr_type));
        }
        default: {
            throw LCompilersException("get_constant_one_with_given_type: Not implemented " + std::to_string(asr_type->type));
        }
    }
    return nullptr;
}

ASR::expr_t* get_string_filled_with_char(Allocator& al,
        ASR::ttype_t* string_type, unsigned char fill) {
    ASR::String_t* str_type = ASR::down_cast<ASR::String_t>(string_type);
    int64_t len = -1;
    if (!str_type->m_len || !ASRUtils::extract_value(str_type->m_len, len) || len < 0) {
        return nullptr;
    }
    std::string value((size_t) len, (char) fill);
    return ASRUtils::EXPR(ASR::make_StringConstant_t(al, string_type->base.loc,
        s2c(al, value), string_type));
}

ASR::expr_t* get_minimum_value_with_given_type(Allocator& al, ASR::ttype_t* asr_type) {
    asr_type = ASRUtils::type_get_past_array(asr_type);
    int kind = ASRUtils::extract_kind_from_ttype_t(asr_type);
    switch (asr_type->type) {
        case ASR::ttypeType::Integer: {
            if (kind == 16) {
                return ASRUtils::make_IntegerConstant_i16(al, asr_type->base.loc, lf_i128_min(), asr_type);
            }
            int64_t val;
            switch (kind) {
                case 1: val = std::numeric_limits<int8_t>::min(); break;
                case 2: val = std::numeric_limits<int16_t>::min(); break;
                case 4: val = std::numeric_limits<int32_t>::min(); break;
                case 8: val = std::numeric_limits<int64_t>::min(); break;
                default:
                    // integer kinds are restricted to 1, 2, 4, 8 and 16 in semantics
                    LCOMPILERS_ASSERT(false);
                    val = 0;
            }
            return ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, asr_type->base.loc, val, asr_type));
        }
        case ASR::ttypeType::Real: {
            if (kind == 16) {
                // The largest binary128 number is 0x7FFEFFFF...FF.
                lf_float128 v;
                std::memset(v.bytes, 0xFF, 14);
                v.bytes[14] = 0xFE;
                v.bytes[15] = 0xFF;
                return ASRUtils::make_RealConstant_r16(al, asr_type->base.loc, v, asr_type);
            }
            if (kind == 10) {
                return ASRUtils::make_RealConstant_r10(al, asr_type->base.loc,
                    std::numeric_limits<long double>::lowest(), asr_type);
            }
            double val;
            switch (kind) {
                case 4: val = std::numeric_limits<float>::lowest(); break;
                case 8: val = std::numeric_limits<double>::lowest(); break;
                default:
                    throw LCompilersException("get_minimum_value_with_given_type: Unsupported real kind " + std::to_string(kind));
            }
            return ASRUtils::EXPR(ASR::make_RealConstant_t(al, asr_type->base.loc, val, asr_type));
        }
        default: {
            // MaxVal and MinVal only accept integer, real and character arrays,
            // and a character reduction is seeded with its identity instead
            LCOMPILERS_ASSERT(false);
        }
    }
    return nullptr;
}

ASR::expr_t* get_maximum_value_with_given_type(Allocator& al, ASR::ttype_t* asr_type) {
    asr_type = ASRUtils::type_get_past_array(asr_type);
    int kind = ASRUtils::extract_kind_from_ttype_t(asr_type);
    switch (asr_type->type) {
        case ASR::ttypeType::Integer: {
            if (kind == 16) {
                return ASRUtils::make_IntegerConstant_i16(al, asr_type->base.loc, lf_i128_max(), asr_type);
            }
            int64_t val;
            switch (kind) {
                case 1: val = std::numeric_limits<int8_t>::max(); break;
                case 2: val = std::numeric_limits<int16_t>::max(); break;
                case 4: val = std::numeric_limits<int32_t>::max(); break;
                case 8: val = std::numeric_limits<int64_t>::max(); break;
                default:
                    // integer kinds are restricted to 1, 2, 4, 8 and 16 in semantics
                    LCOMPILERS_ASSERT(false);
                    val = 0;
            }
            return ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, asr_type->base.loc, val, asr_type));
        }
        case ASR::ttypeType::Real: {
            if (kind == 16) {
                // The largest binary128 number is 0x7FFEFFFF...FF.
                lf_float128 v;
                std::memset(v.bytes, 0xFF, 14);
                v.bytes[14] = 0xFE;
                v.bytes[15] = 0x7F;
                return ASRUtils::make_RealConstant_r16(al, asr_type->base.loc, v, asr_type);
            }
            if (kind == 10) {
                return ASRUtils::make_RealConstant_r10(al, asr_type->base.loc,
                    std::numeric_limits<long double>::max(), asr_type);
            }
            double val;
            switch (kind) {
                case 4: val = std::numeric_limits<float>::max(); break;
                case 8: val = std::numeric_limits<double>::max(); break;
                default:
                    throw LCompilersException("get_maximum_value_with_given_type: Unsupported real kind " + std::to_string(kind));
            }
            return ASRUtils::EXPR(ASR::make_RealConstant_t(al, asr_type->base.loc, val, asr_type));
        }
        default: {
            // MaxVal and MinVal only accept integer, real and character arrays,
            // and a character reduction is seeded with its identity instead
            LCOMPILERS_ASSERT(false);
        }
    }
    return nullptr;
}

ASR::expr_t* fold_complex_cast(Allocator& al, const Location& loc,
        const ASR::ComplexConstant_t* c, ASR::cast_kindType cast_kind,
        ASR::ttype_t* dest_type) {
    if (cast_kind == ASR::cast_kindType::ComplexToComplex) {
        if (ASRUtils::complex_constant_is_r16(c) &&
                ASRUtils::extract_kind_from_ttype_t(dest_type) == 16) {
            return ASRUtils::make_ComplexConstant_r16(al, loc,
                ASRUtils::complex_constant_re_r16(c),
                ASRUtils::complex_constant_im_r16(c), dest_type);
        }
        return ASRUtils::EXPR(ASRUtils::make_ComplexConstant_util(al, loc,
            ASRUtils::complex_constant_re(c), ASRUtils::complex_constant_im(c),
            dest_type));
    }
    LCOMPILERS_ASSERT(cast_kind == ASR::cast_kindType::ComplexToReal);
    return ASRUtils::complex_constant_part_to_real(al, loc, c, false, dest_type);
}

namespace {

double real_constant_as_double(const ASR::RealConstant_t* r) {
    int kind = ASRUtils::extract_kind_from_ttype_t(r->m_type);
    if (kind == 16) {
        return _lfortran_f128_to_double(ASRUtils::real_constant_get_r16(r));
    } else if (kind == 10) {
        return static_cast<double>(ASRUtils::real_constant_get_r10(r));
    }
    return r->m_r;
}

// The real constant `part` converted to the kind of `dest_real`. A conversion
// between real(10) and real(16) is left to run time (nullptr).
ASR::expr_t* convert_real_constant(Allocator& al, const Location& loc,
        ASR::expr_t* part, ASR::ttype_t* dest_real) {
    ASR::RealConstant_t* r = ASR::down_cast<ASR::RealConstant_t>(part);
    int src_kind = ASRUtils::extract_kind_from_ttype_t(r->m_type);
    int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_real);
    if (src_kind == dest_kind) {
        return part;
    }
    if (ASRUtils::is_wide_float_kind(src_kind) && ASRUtils::is_wide_float_kind(dest_kind)) {
        return nullptr;
    }
    return ASRUtils::make_RealConstant_util(al, loc, real_constant_as_double(r), dest_real);
}

ASR::ttype_t* make_real_type(Allocator& al, const Location& loc, int kind) {
    return ASRUtils::TYPE(ASR::make_Real_t(al, loc, kind));
}

}

ASR::expr_t* fold_wide_complex_cast(Allocator& al, const Location& loc,
        ASR::expr_t* value, ASR::cast_kindType cast_kind, ASR::ttype_t* dest_type) {
    ASR::expr_t *re, *im;
    if (ASR::is_a<ASR::ComplexConstant_t>(*value)) {
        ASR::ComplexConstant_t* c = ASR::down_cast<ASR::ComplexConstant_t>(value);
        ASR::ttype_t* src_real = make_real_type(al, loc,
            ASRUtils::extract_kind_from_ttype_t(c->m_type));
        re = ASRUtils::complex_constant_part_to_real(al, loc, c, false, src_real);
        im = ASRUtils::complex_constant_part_to_real(al, loc, c, true, src_real);
    } else if (ASR::is_a<ASR::ComplexConstructor_t>(*value)) {
        ASR::ComplexConstructor_t* c = ASR::down_cast<ASR::ComplexConstructor_t>(value);
        int src_kind = ASRUtils::extract_kind_from_ttype_t(c->m_type);
        re = ASRUtils::expr_value(c->m_re);
        im = ASRUtils::expr_value(c->m_im);
        if (src_kind != 10 ||
                !re || !ASR::is_a<ASR::RealConstant_t>(*re) ||
                !im || !ASR::is_a<ASR::RealConstant_t>(*im) ||
                ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(re)) != src_kind ||
                ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(im)) != src_kind) {
            return nullptr;
        }
    } else {
        return nullptr;
    }
    int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type);
    if (cast_kind == ASR::cast_kindType::ComplexToComplex) {
        if (ASRUtils::is_wide_float_kind(dest_kind)) {
            ASR::ttype_t* dest_real = make_real_type(al, loc, dest_kind);
            ASR::expr_t* dest_re = convert_real_constant(al, loc, re, dest_real);
            ASR::expr_t* dest_im = convert_real_constant(al, loc, im, dest_real);
            if (dest_re == nullptr || dest_im == nullptr) {
                return nullptr;
            }
            if (dest_kind == 16) {
                return ASRUtils::make_ComplexConstant_r16(al, loc,
                    ASRUtils::real_constant_get_r16(ASR::down_cast<ASR::RealConstant_t>(dest_re)),
                    ASRUtils::real_constant_get_r16(ASR::down_cast<ASR::RealConstant_t>(dest_im)),
                    dest_type);
            }
            return ASRUtils::EXPR(ASR::make_ComplexConstructor_t(al, loc,
                dest_re, dest_im, dest_type, nullptr));
        }
        return ASRUtils::EXPR(ASRUtils::make_ComplexConstant_util(al, loc,
            real_constant_as_double(ASR::down_cast<ASR::RealConstant_t>(re)),
            real_constant_as_double(ASR::down_cast<ASR::RealConstant_t>(im)),
            dest_type));
    }
    if (cast_kind == ASR::cast_kindType::ComplexToReal) {
        return convert_real_constant(al, loc, re, dest_type);
    }
    return nullptr;
}

ASR::expr_t* make_wide_complex_from_real(Allocator& al, const Location& loc,
        ASR::expr_t* value, ASR::ttype_t* dest_type) {
    int dest_kind = ASRUtils::extract_kind_from_ttype_t(dest_type);
    ASR::ttype_t* dest_real = make_real_type(al, loc, dest_kind);
    ASR::expr_t* re = convert_real_constant(al, loc, value, dest_real);
    if (re == nullptr) {
        return nullptr;
    }
    LCOMPILERS_ASSERT(dest_kind == 10);
    return ASRUtils::EXPR(ASR::make_ComplexConstructor_t(al, loc, re,
        ASRUtils::make_RealConstant_util(al, loc, 0.0, dest_real), dest_type, nullptr));
}

ASR::expr_t* make_wide_complex_from_integer(Allocator& al, const Location& loc,
        int64_t value, ASR::ttype_t* dest_type) {
    LCOMPILERS_ASSERT(ASRUtils::extract_kind_from_ttype_t(dest_type) == 10);
    ASR::ttype_t* dest_real = make_real_type(al, loc, 10);
    ASR::expr_t* re = ASRUtils::make_RealConstant_r10(al, loc,
        static_cast<long double>(value), dest_real);
    return ASRUtils::EXPR(ASR::make_ComplexConstructor_t(al, loc, re,
        ASRUtils::make_RealConstant_util(al, loc, 0.0, dest_real), dest_type, nullptr));
}

bool has_hidden_string_lengths(const ASR::FunctionType_t &ft) {
    switch (ft.m_abi) {
        case ASR::abiType::Source:
        case ASR::abiType::LFortranModule:
        case ASR::abiType::GFortranModule:
        case ASR::abiType::ExternalUndefined:
            break;
        default:
            return false;
    }
    return ft.m_exec_space == ASR::exec_spaceType::Host;
}

bool is_string_dummy_with_hidden_length(
        const ASR::FunctionType_t &ft, const ASR::Variable_t &v) {
    if (!has_hidden_string_lengths(ft) || !is_arg_dummy(v.m_intent) ||
            v.m_value_attr || v.n_codims > 0) {
        return false;
    }
    ASR::ttype_t *t = v.m_type;
    if (ASR::is_a<ASR::Array_t>(*t)) {
        ASR::Array_t *array = ASR::down_cast<ASR::Array_t>(t);
        if (array->m_physical_type != ASR::array_physical_typeType::PointerArray &&
                array->m_physical_type !=
                    ASR::array_physical_typeType::UnboundedPointerArray) {
            return false;
        }
        t = array->m_type;
    }
    if (!ASR::is_a<ASR::String_t>(*t)) {
        return false;
    }
    ASR::String_t *str = ASR::down_cast<ASR::String_t>(t);
    return str->m_physical_type == ASR::string_physical_typeType::DescriptorString &&
        str->m_len_kind != ASR::string_length_kindType::DeferredLength;
}

bool is_string_dummy_with_hidden_length(
        const ASR::Function_t &fn, ASR::expr_t *x) {
    if (!ASR::is_a<ASR::Var_t>(*x)) {
        return false;
    }
    ASR::symbol_t *sym = symbol_get_past_external(
        ASR::down_cast<ASR::Var_t>(x)->m_v);
    return ASR::is_a<ASR::Variable_t>(*sym) && is_string_dummy_with_hidden_length(
        *ASR::down_cast<ASR::FunctionType_t>(fn.m_function_signature),
        *ASR::down_cast<ASR::Variable_t>(sym));
}

bool is_bindc_string_dummy_with_descriptor(
        const ASR::FunctionType_t &ft, const ASR::Variable_t &v) {
    ASR::ttype_t* t = type_get_past_allocatable_pointer(v.m_type);
    if (ft.m_abi != ASR::abiType::BindC || !is_arg_dummy(v.m_intent) ||
            v.m_value_attr) {
        return false;
    }
    if (ASR::is_a<ASR::Array_t>(*t)) {
        // Explicit shape or assumed size; the other arrays have array
        // descriptors.
        ASR::Array_t* array = ASR::down_cast<ASR::Array_t>(t);
        return (array->m_physical_type == ASR::array_physical_typeType::PointerArray ||
                array->m_physical_type ==
                    ASR::array_physical_typeType::UnboundedPointerArray) &&
            ASR::is_a<ASR::String_t>(*array->m_type) &&
            ASR::down_cast<ASR::String_t>(array->m_type)->m_len_kind ==
                ASR::string_length_kindType::AssumedLength;
    }
    if (!ASR::is_a<ASR::String_t>(*t)) {
        return false;
    }
    return ASR::down_cast<ASR::String_t>(t)->m_len_kind == (
        is_allocatable_or_pointer(v.m_type)
            ? ASR::string_length_kindType::DeferredLength
            : ASR::string_length_kindType::AssumedLength);
}

bool procedure_types_identical(ASR::FunctionType_t *a,
        ASR::FunctionType_t *b) {
    if (is_bare_implicit_interface(*a) != is_bare_implicit_interface(*b)
            || a->n_arg_types != b->n_arg_types || a->m_abi != b->m_abi
            || (a->m_return_var_type == nullptr)
                != (b->m_return_var_type == nullptr)) {
        return false;
    }
    if (a->m_return_var_type && !types_equal(a->m_return_var_type,
            b->m_return_var_type, nullptr, nullptr, true)) {
        return false;
    }
    for (size_t i = 0; i < a->n_arg_types; i++) {
        if (!types_equal(a->m_arg_types[i], b->m_arg_types[i], nullptr,
                nullptr, true)) {
            return false;
        }
    }
    return true;
}

std::vector<std::string> string_value_characters(
        const ASR::StringConstant_t* s) {
    ASR::String_t* str_type = get_string_type(s->m_type);
    int64_t kind = str_type->m_kind;
    if (kind == 1) {
        int64_t len = -1;
        if (str_type->m_len && extract_value(str_type->m_len, len) && len >= 0) {
            std::vector<std::string> characters;
            characters.reserve(len);
            for (int64_t i = 0; i < len; i++) {
                characters.push_back(std::string(1, s->m_s[i]));
            }
            return characters;
        }
        std::string str(s->m_s);
        std::vector<std::string> characters;
        characters.reserve(str.size());
        for (char c : str) characters.push_back(std::string(1, c));
        return characters;
    }
    return utf8_split(std::string(s->m_s));
}

bool is_type_parameter(ASR::ttype_t &x) {
    switch (x.type) {
        case ASR::ttypeType::List: {
            ASR::List_t *list_type = ASR::down_cast<ASR::List_t>(type_get_past_pointer(&x));
            return is_type_parameter(*list_type->m_type);
        }
        case ASR::ttypeType::Array: {
            ASR::Array_t *arr_type = ASR::down_cast<ASR::Array_t>(type_get_past_pointer(&x));
            return is_type_parameter(*arr_type->m_type);
        }
        default : return ASR::is_a<ASR::TypeParameter_t>(*type_get_past_pointer(&x));
    }
}

bool is_generic_function(ASR::symbol_t *x) {
    ASR::symbol_t* x2 = symbol_get_past_external(x);
    switch (x2->type) {
        case ASR::symbolType::Function: {
            if (is_requirement_function(x2)) {
                return false;
            }
            ASR::Function_t *func = ASR::down_cast<ASR::Function_t>(x2);
            ASR::FunctionType_t *func_type
                = ASR::down_cast<ASR::FunctionType_t>(func->m_function_signature);
            for (size_t i=0; i<func_type->n_arg_types; i++) {
                if (is_type_parameter(*func_type->m_arg_types[i])) {
                    return true;
                }
            }
            return func_type->m_return_var_type
                   && is_type_parameter(*func_type->m_return_var_type);
        }
        default: return false;
    }
}

bool is_template_arg(ASR::symbol_t *x, std::string arg_name) {
    switch (x->type) {
        case ASR::symbolType::Template: {
            ASR::Template_t *t = ASR::down_cast<ASR::Template_t>(x);
            for (size_t i=0; i < t->n_args; i++) {
                std::string arg = t->m_args[i];
                if (arg.compare(arg_name) == 0) {
                    return true;
                }
            }
            break;
        }
        default: {
            return false;
        }
    }
    return false;
}

int get_body_size(ASR::symbol_t* s) {
    int n_body = 0;
    switch (s->type) {
        case ASR::symbolType::Function: {
            ASR::Function_t* f = ASR::down_cast<ASR::Function_t>(s);
            n_body = checked_integer_cast<int>(f->n_body);
            break;
        }
        case ASR::symbolType::Program: {
            ASR::Program_t* p = ASR::down_cast<ASR::Program_t>(s);
            n_body = checked_integer_cast<int>(p->n_body);
            break;
        }
        default: {
            n_body = -1;
        }
    }
    return n_body;
}

size_t extract_dimensions_from_ttype(ASR::ttype_t *x,
                                         ASR::dimension_t*& m_dims) {
    size_t n_dims {};
    switch (x->type) {
        case ASR::ttypeType::Array: {
            ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(x);
            n_dims = array_t->n_dims;
            m_dims = array_t->m_dims;
            break;
        }
        case ASR::ttypeType::Pointer: {
            n_dims = extract_dimensions_from_ttype(ASR::down_cast<ASR::Pointer_t>(x)->m_type, m_dims);
            break;
        }
        case ASR::ttypeType::Allocatable: {
            n_dims = extract_dimensions_from_ttype(ASR::down_cast<ASR::Allocatable_t>(x)->m_type, m_dims);
            break;
        }
        case ASR::ttypeType::SymbolicExpression:
        case ASR::ttypeType::Integer:
        case ASR::ttypeType::UnsignedInteger:
        case ASR::ttypeType::Real:
        case ASR::ttypeType::Complex:
        case ASR::ttypeType::String:
        case ASR::ttypeType::Logical:
        case ASR::ttypeType::StructType:
        case ASR::ttypeType::EnumType:
        case ASR::ttypeType::UnionType:
        case ASR::ttypeType::List:
        case ASR::ttypeType::Tuple:
        case ASR::ttypeType::Dict:
        case ASR::ttypeType::Set:
        case ASR::ttypeType::CPtr:
        case ASR::ttypeType::TypeParameter:
        case ASR::ttypeType::FunctionType:
        // A reference is an address, not the array it may refer to.
        case ASR::ttypeType::Reference: {
            n_dims = 0;
            m_dims = nullptr;
            break;
        }
        default:
            throw LCompilersException("Not implemented " + std::to_string(x->type) + ".");
    }
    return n_dims;
}

bool is_fixed_size_array(ASR::dimension_t* m_dims, size_t n_dims) {
    if( n_dims == 0 ) {
        return false;
    }
    for( size_t i = 0; i < n_dims; i++ ) {
        int64_t dim_size = -1;
        if( m_dims[i].m_length == nullptr ) {
            return false;
        }
        if( !ASRUtils::extract_value(ASRUtils::expr_value(m_dims[i].m_length), dim_size) ) {
            return false;
        }
    }
    return true;
}

int64_t get_fixed_size_of_array(ASR::dimension_t* m_dims, size_t n_dims) {
    if( n_dims == 0 ) {
        return 0;
    }
    int64_t array_size = 1;
    for( size_t i = 0; i < n_dims; i++ ) {
        int64_t dim_size = -1;
        if( (m_dims[i].m_length == nullptr) ||
            !ASRUtils::extract_value(ASRUtils::expr_value(m_dims[i].m_length), dim_size) ) {
            return -1;
        }
        array_size *= dim_size;
    }
    return array_size;
}

int64_t get_fixed_size_of_ArraySection(ASR::ArraySection_t* x) {
    if (x->n_args == 0) {
        return 0;
    }
    int64_t array_size = 1;
    for (size_t i = 0; i < x->n_args; i++) {
        if (x->m_args[i].m_step != nullptr) {
            int64_t start = 0, end = 0, step = 1;
            if (x->m_args[i].m_left && x->m_args[i].m_right &&
                ASRUtils::extract_value(ASRUtils::expr_value(x->m_args[i].m_left), start) &&
                ASRUtils::extract_value(ASRUtils::expr_value(x->m_args[i].m_right), end) &&
                ASRUtils::extract_value(ASRUtils::expr_value(x->m_args[i].m_step), step) &&
                step != 0) {
                int64_t dim_len = ((step > 0 && start > end) || (step < 0 && start < end))
                    ? 0
                    : (end - start) / step + 1;
                array_size *= dim_len;
            } else {
                return -1;
            }
        } else if (x->m_args[i].m_right != nullptr &&
                   ASRUtils::is_array(ASRUtils::expr_type(x->m_args[i].m_right))) {
            int64_t vs_size = ASRUtils::get_fixed_size_of_array(
                ASRUtils::expr_type(x->m_args[i].m_right));
            if (vs_size < 0) {
                return -1;
            }
            array_size *= vs_size;
        }
        // Scalar subscript drops a dimension and contributes factor 1.
    }
    return array_size;
}

std::pair<int64_t, int64_t> compute_type_size_align(ASR::ttype_t* type) {
    if (ASR::is_a<ASR::Array_t>(*type)) {
        ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(type);
        int64_t n_elem = get_fixed_size_of_array(arr->m_dims, arr->n_dims);
        if (n_elem <= 0) return {-1, -1};
        auto [elem_size, elem_align] = compute_type_size_align(arr->m_type);
        if (elem_size < 0) return {-1, -1};
        return {n_elem * elem_size, elem_align};
    }
    type = type_get_past_array(
               type_get_past_allocatable(
                   type_get_past_pointer(type)));
    if (ASR::is_a<ASR::Integer_t>(*type) ||
        ASR::is_a<ASR::UnsignedInteger_t>(*type) ||
        ASR::is_a<ASR::Real_t>(*type) ||
        ASR::is_a<ASR::Logical_t>(*type)) {
        int64_t kind = extract_kind_from_ttype_t(type);
        if (kind == 10 && ASR::is_a<ASR::Real_t>(*type)) {
#if defined(__APPLE__) && !defined(__aarch64__)
            // macOS x86-64: long double mapped to 64-bit double by Apple
            return {8, 8};
#else
            // Linux x86-64 (x86_fp80, padded to 16) or Apple Silicon (fp128)
            return {16, 16};
#endif
        }
        if (kind > 0) return {kind, kind};
        return {-1, -1};
    } else if (ASR::is_a<ASR::Complex_t>(*type)) {
        int64_t kind = extract_kind_from_ttype_t(type);
        if (kind <= 0) return {-1, -1};
        if (kind == 10) {
#if defined(__APPLE__) && !defined(__aarch64__)
            // macOS x86-64: the parts are 64-bit doubles
            return {16, 8};
#else
            return {32, 16};
#endif
        }
        // complex(16) is the unpacked LLVM struct {fp128,fp128}, aligned
        // like its parts.
        if (kind == 16) return {32, 16};
        // LFortran maps complex to a packed LLVM struct {float,float}
        // or {double,double}, so alignment is 1 (packed).
        return {2 * kind, 1};
    } else if (ASR::is_a<ASR::CPtr_t>(*type)) {
        return {8, 8};
    } else if (ASR::is_a<ASR::String_t>(*type)) {
        ASR::String_t* st = ASR::down_cast<ASR::String_t>(type);
        int64_t kind = st->m_kind;
        if (kind <= 0) return {-1, -1};
        int64_t len = 1;
        if (st->m_len == nullptr ||
            !ASRUtils::extract_value(st->m_len, len)) {
            return {-1, -1};
        }
        if (len < 0) return {-1, -1};
        return {kind * len, 1};
    } else if (ASR::is_a<ASR::StructType_t>(*type)) {
        ASR::StructType_t* st = ASR::down_cast<ASR::StructType_t>(type);
        int64_t offset = 0;
        int64_t max_align = 1;
        for (size_t i = 0; i < st->n_data_member_types; i++) {
            auto [size, align] = compute_struct_member_size_align(
                st->m_data_member_types[i]);
            if (size < 0) return {-1, -1};
            offset = ((offset + align - 1) / align) * align;
            offset += size;
            if (align > max_align) max_align = align;
        }
        // Pad struct to its alignment
        offset = ((offset + max_align - 1) / max_align) * max_align;
        if (offset == 0) offset = 1;
        return {offset, max_align};
    } else {
        return {-1, -1};
    }
}

// Size and alignment of a character component of `struct_type`, matching the
// member types LLVMUtils::getStructType gives it. A bind(C) or SEQUENCE type
// stores it inline; otherwise it is a string descriptor {char*, int64}, which
// for a fixed-size array of characters describes all the elements at once.
// A pointer or allocatable array is a pointer to its array descriptor.
static std::pair<int64_t, int64_t> compute_character_member_size_align(
        ASR::Struct_t* struct_type, ASR::ttype_t* member_type) {
    if (is_inline_character_struct_member(struct_type, member_type)) {
        return {inline_character_storage_size(member_type), 1};
    }
    ASR::ttype_t* type = type_get_past_allocatable_pointer(member_type);
    if (ASR::is_a<ASR::Array_t>(*type) && type != member_type) {
        return compute_struct_member_size_align(member_type);
    }
    if (get_string_type(type)->m_physical_type !=
            ASR::string_physical_typeType::DescriptorString) {
        return {-1, -1};
    }
    // The data pointer and the length of the descriptor are 8 bytes each on
    // the LP64 targets this layout assumes.
    std::pair<int64_t, int64_t> descriptor = {16, 8};
    if (!ASR::is_a<ASR::Array_t>(*type)) {
        return descriptor;
    }
    switch (ASR::down_cast<ASR::Array_t>(type)->m_physical_type) {
        case ASR::array_physical_typeType::PointerArray:
        case ASR::array_physical_typeType::UnboundedPointerArray:
            return descriptor;
        case ASR::array_physical_typeType::FixedSizeArray: {
            int64_t n_elem = get_fixed_size_of_array(type);
            if (n_elem <= 0) return {-1, -1};
            return {n_elem * descriptor.first, descriptor.second};
        }
        default:
            return {-1, -1};
    }
}

std::pair<int64_t, int64_t>
    compute_struct_type_size_align(ASR::Struct_t* struct_type) {
        int64_t offset = 0;
        int64_t max_align = 1;

        if (struct_type->m_parent != nullptr) {
            ASR::symbol_t* parent_sym = ASRUtils::symbol_get_past_external(
                struct_type->m_parent);
            if (parent_sym == nullptr || !ASR::is_a<ASR::Struct_t>(*parent_sym)) {
                return {-1, -1};
            }
            auto [size, align] = compute_struct_type_size_align(
                ASR::down_cast<ASR::Struct_t>(parent_sym));
            if (size < 0) return {-1, -1};
            offset += size;
            max_align = align;
        }

        for (size_t i = 0; i < struct_type->n_members; i++) {
            ASR::symbol_t* member_sym = struct_type->m_symtab->get_symbol(
                struct_type->m_members[i]);
            member_sym = ASRUtils::symbol_get_past_external(member_sym);
            if (member_sym == nullptr || !ASR::is_a<ASR::Variable_t>(*member_sym)) {
                return {-1, -1};
            }
            ASR::Variable_t* member_var = ASR::down_cast<ASR::Variable_t>(member_sym);
            ASR::ttype_t* member_type = member_var->m_type;
            ASR::symbol_t* member_struct = member_var->m_type_declaration == nullptr
                ? nullptr
                : ASRUtils::symbol_get_past_external(member_var->m_type_declaration);
            std::pair<int64_t, int64_t> member_layout;
            if (ASRUtils::is_character(*member_type)) {
                member_layout = compute_character_member_size_align(
                    struct_type, member_type);
            } else if (member_struct != nullptr && ASR::is_a<ASR::Struct_t>(*member_struct) &&
                    !ASR::is_a<ASR::Pointer_t>(*member_type) &&
                    !ASR::is_a<ASR::Allocatable_t>(*member_type) &&
                    ASR::is_a<ASR::StructType_t>(*type_get_past_array(member_type))) {
                // A component of derived type is laid out from its own declared
                // type, which is the only place its inherited components live.
                member_layout = compute_struct_type_size_align(
                    ASR::down_cast<ASR::Struct_t>(member_struct));
                if (member_layout.first < 0) return {-1, -1};
                if (ASR::is_a<ASR::Array_t>(*member_type)) {
                    int64_t n_elem = get_fixed_size_of_array(member_type);
                    if (n_elem <= 0) return {-1, -1};
                    member_layout.first *= n_elem;
                }
            } else {
                member_layout = compute_struct_member_size_align(member_type);
            }
            int64_t size = member_layout.first;
            int64_t align = member_layout.second;
            if (size < 0) return {-1, -1};
            if (!struct_type->m_is_packed) {
                offset = ((offset + align - 1) / align) * align;
                if (align > max_align) max_align = align;
            }
            offset += size;
        }

        if (!struct_type->m_is_packed) {
            offset = ((offset + max_align - 1) / max_align) * max_align;
        }
        if (offset == 0) offset = 1;
        return {offset, struct_type->m_is_packed ? 1 : max_align};
    }

int64_t get_struct_expr_byte_size(ASR::expr_t* expr) {
        if (expr == nullptr) {
            return -1;
        }
        ASR::symbol_t* struct_sym = ASRUtils::symbol_get_past_external(
            ASRUtils::get_struct_sym_from_struct_expr(expr));
        if (struct_sym == nullptr || !ASR::is_a<ASR::Struct_t>(*struct_sym)) {
            return -1;
        }
        auto [size, _align] = compute_struct_type_size_align(
            ASR::down_cast<ASR::Struct_t>(struct_sym));
        (void)_align;
        return size;
    }

int64_t get_expr_element_byte_size(ASR::expr_t* expr) {
    ASR::ttype_t* elem_type = extract_type(expr_type(expr));
    if (ASR::is_a<ASR::StructType_t>(*elem_type)) {
        int64_t struct_bytes = get_struct_expr_byte_size(expr);
        if (struct_bytes > 0) {
            return struct_bytes;
        }
    }
    return get_type_byte_size(elem_type);
}

int64_t get_type_byte_size(ASR::ttype_t* type) {
    if (type == nullptr) {
        return -1;
    }
    if (ASR::is_a<ASR::Array_t>(*type)) {
        ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(type);
        int64_t n_elem = get_fixed_size_of_array(
            arr->m_dims, arr->n_dims);
        if (n_elem <= 0) return -1;
        int64_t elem_size = get_type_byte_size(arr->m_type);
        if (elem_size < 0) return -1;
        return n_elem * elem_size;
    }
    auto [size, _align] = compute_type_size_align(type);
    (void)_align;
    return size;
}

size_t rectangular_loop_nest_depth(
        const std::vector<ASR::DoLoop_t*> &loops) {
    for (size_t level = 0; level < loops.size(); level++) {
        const ASR::do_loop_head_t &head = loops[level]->m_head;
        for (size_t outer = 0; outer < level; outer++) {
            ASR::expr_t *index = loops[outer]->m_head.m_v;
            if (index == nullptr || !ASR::is_a<ASR::Var_t>(*index)) continue;
            ASR::symbol_t *index_sym = ASR::down_cast<ASR::Var_t>(index)->m_v;
            if (expr_references_symbol(head.m_start, index_sym)
                    || expr_references_symbol(head.m_end, index_sym)
                    || expr_references_symbol(head.m_increment, index_sym)) {
                return level;
            }
        }
    }
    return loops.size();
}

bool is_dimension_dependent_only_on_arguments(ASR::dimension_t* m_dims, size_t n_dims, bool only_intent_in_args,
    bool allow_deferred_shape_members) {
    ExprDependentOnlyOnArguments visitor;
    visitor.only_intent_in_args = only_intent_in_args;
    visitor.allow_deferred_shape_members = allow_deferred_shape_members;
    for( size_t i = 0; i < n_dims; i++ ) {
        visitor.is_dependent_only_on_argument = true;
        if( m_dims[i].m_length == nullptr ) {
            return false;
        }
        visitor.visit_expr(*m_dims[i].m_length);
        if( !visitor.is_dependent_only_on_argument ) {
            return false;
        }
    }
    return true;
}

bool is_binop_expr(ASR::expr_t* x) {
    switch( x->type ) {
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
        case ASR::exprType::StringConcat: {
            return true;
        }
        default: {
            return false;
        }
    }
}

bool is_unaryop_expr(ASR::expr_t* x) {
    switch( x->type ) {
        case ASR::exprType::IntegerUnaryMinus:
        case ASR::exprType::RealUnaryMinus:
        case ASR::exprType::ComplexUnaryMinus:
        case ASR::exprType::LogicalNot: {
            return true;
        }
        default: {
            return false;
        }
    }
}

ASR::expr_t* extract_member_from_unaryop(ASR::expr_t* x) {
    #define UNARYOP_MEMBER_CASE(X, X_t) \
    case (ASR::exprType::X) : { \
        return ASR::down_cast<ASR::X_t>(x)->m_arg; \
    }

    switch (x->type) {
        UNARYOP_MEMBER_CASE(IntegerUnaryMinus, IntegerUnaryMinus_t)
        UNARYOP_MEMBER_CASE(RealUnaryMinus, RealUnaryMinus_t)
        UNARYOP_MEMBER_CASE(ComplexUnaryMinus, ComplexUnaryMinus_t)
        UNARYOP_MEMBER_CASE(LogicalNot, LogicalNot_t)
        default: {
            LCOMPILERS_ASSERT(false)
        }
    }

    return nullptr;
}

ASR::expr_t* extract_member_from_binop(ASR::expr_t* x, int8_t member) {
    #define BINOP_MEMBER_CASE(X, X_t) \
    case (ASR::exprType::X) : { \
        if( member == 0 ) { \
            return ASR::down_cast<ASR::X_t>(x)->m_left; \
        } else { \
            return ASR::down_cast<ASR::X_t>(x)->m_right; \
        } \
    }

    switch (x->type) {
        BINOP_MEMBER_CASE(IntegerBinOp, IntegerBinOp_t)
        BINOP_MEMBER_CASE(RealBinOp, RealBinOp_t)
        BINOP_MEMBER_CASE(ComplexBinOp, ComplexBinOp_t)
        BINOP_MEMBER_CASE(LogicalBinOp, LogicalBinOp_t)
        BINOP_MEMBER_CASE(UnsignedIntegerBinOp, UnsignedIntegerBinOp_t)
        BINOP_MEMBER_CASE(IntegerCompare, IntegerCompare_t)
        BINOP_MEMBER_CASE(RealCompare, RealCompare_t)
        BINOP_MEMBER_CASE(ComplexCompare, ComplexCompare_t)
        BINOP_MEMBER_CASE(LogicalCompare, LogicalCompare_t)
        BINOP_MEMBER_CASE(UnsignedIntegerCompare, UnsignedIntegerCompare_t)
        BINOP_MEMBER_CASE(StringCompare, StringCompare_t)
        BINOP_MEMBER_CASE(StringConcat, StringConcat_t)
        default: {
            LCOMPILERS_ASSERT(false)
        }
    }

    return nullptr;
}

ASR::symbol_t* import_symbol(Allocator &al, ASR::symbol_t* sym,
        SymbolTable* scope, ASR::accessType access,
        const std::string &name_prefix, const std::string &name_suffix) {
    if (is_named_from(sym, scope)) return sym;
    ASR::symbol_t* definition = symbol_get_past_external(sym);
    if (definition == nullptr || symbol_parent_symtab(definition) == nullptr) {
        return sym;
    }
    if (is_named_from(definition, scope)) return definition;
    std::string name = symbol_name(definition);
    std::string local_name = name_prefix + name + name_suffix;
    for (const std::string &candidate : {name, local_name}) {
        ASR::symbol_t* existing = scope->resolve_symbol(candidate);
        if (existing != nullptr &&
                symbol_get_past_external(existing) == definition &&
                is_named_from(existing, scope)) {
            return existing;
        }
    }
    for (auto &item : scope->get_scope()) {
        if (ASR::is_a<ASR::ExternalSymbol_t>(*item.second) &&
                symbol_get_past_external(item.second) == definition &&
                is_named_from(item.second, scope)) {
            return item.second;
        }
    }
    ASR::symbol_t* module_sym = get_asr_owner(definition);
    if (module_sym == nullptr || (!ASR::is_a<ASR::Module_t>(*module_sym) &&
            !ASR::is_a<ASR::Struct_t>(*module_sym))) {
        return sym;
    }
    for (int i = 1; scope->resolve_symbol(local_name) != nullptr; i++) {
        local_name = name_prefix + name + name_suffix + std::to_string(i);
    }
    ASR::symbol_t* imported = nullptr;
    if (ASR::is_a<ASR::Struct_t>(*module_sym)) {
        imported = ASRUtils::make_struct_member_external_symbol(
            al, definition->base.loc, scope, local_name, definition,
            symbol_name(module_sym), access);
    } else {
        imported = ASR::down_cast<ASR::symbol_t>(
            ASR::make_ExternalSymbol_t(al, definition->base.loc, scope,
                s2c(al, local_name), definition, symbol_name(module_sym),
                nullptr, 0, s2c(al, name), access));
    }
    scope->add_symbol(local_name, imported);
    return imported;
}

ASR::ttype_t* import_procedure_type(Allocator &al,
        ASR::ttype_t* type, SymbolTable* scope) {
    if (type == nullptr || scope == nullptr ||
            !ASR::is_a<ASR::FunctionType_t>(*type_get_past_pointer(type))) {
        return type;
    }
    ProcedureTypeImporter checker(al, scope, false);
    checker.replace_ttype(type);
    if (!checker.needed) return type;
    ASR::ttype_t* new_type = ExprStmtDuplicator(al).duplicate_ttype(type);
    ProcedureTypeImporter(al, scope, true).replace_ttype(new_type);
    return new_type;
}

ASR::symbol_t* import_type_declaration(Allocator &al,
        ASR::symbol_t* type_declaration, SymbolTable* scope) {
    if (type_declaration == nullptr || scope == nullptr) {
        return type_declaration;
    }
    ASR::symbol_t* definition = symbol_get_past_external(type_declaration);
    if (definition == nullptr) return type_declaration;
    // An unlimited polymorphic type is synthesised per scope rather than
    // declared anywhere, so there is no module to import it from; every
    // scope that needs one already has its own.
    if (ASR::is_a<ASR::Struct_t>(*definition)) {
        ASR::ttype_t* signature =
            ASR::down_cast<ASR::Struct_t>(definition)->m_struct_signature;
        if (signature != nullptr && ASR::is_a<ASR::StructType_t>(*signature) &&
                ASR::down_cast<ASR::StructType_t>(
                    signature)->m_is_unlimited_polymorphic) {
            return import_struct_type(al, definition, scope);
        }
    }
    // A type declaration names either a type or, for `procedure(iface) ::`,
    // the procedure whose interface it takes. Both are imported the same way.
    if (!ASR::is_a<ASR::Struct_t>(*definition) &&
            !ASR::is_a<ASR::Enum_t>(*definition) &&
            !ASR::is_a<ASR::Union_t>(*definition) &&
            !ASR::is_a<ASR::Function_t>(*definition)) {
        return type_declaration;
    }
    // The import is made under a `1_`-prefixed name no user code can spell:
    // the type need not be accessible under its own name in `scope`, and a
    // name the user can spell could be taken by a later declaration (an
    // ASSOCIATE name, an implicitly typed variable) or by the copy of a
    // sibling symbol that a pass duplicates after this one.
    ASR::symbol_t* imported = import_symbol(al, type_declaration, scope,
        ASR::accessType::Public, "1_");
    if (is_named_from(imported, scope) || is_visible_from(imported, scope)) {
        return imported;
    }
    // A procedure interface declared in a local `interface` block inside
    // another procedure has a non-module owner (e.g. Function_t), so
    // import_symbol cannot create an ExternalSymbol to it. Duplicate the
    // interface declaration into `scope` under a `1_`-prefixed name so the
    // variable's m_type_declaration stays in scope.
    ASR::symbol_t* owner = get_asr_owner(definition);
    if (ASR::is_a<ASR::Function_t>(*definition) && owner != nullptr &&
            (ASR::is_a<ASR::Function_t>(*owner) ||
             ASR::is_a<ASR::Program_t>(*owner) ||
             ASR::is_a<ASR::Block_t>(*owner) ||
             ASR::is_a<ASR::AssociateBlock_t>(*owner))) {
        ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(definition);
        ASR::deftypeType deftype = ASRUtils::get_FunctionType(fn)->m_deftype;
        if (deftype == ASR::deftypeType::Interface ||
                deftype == ASR::deftypeType::ImplicitInterface) {
            thread_local std::vector<const ASR::Function_t*> active_imports;
            if (std::find(active_imports.begin(), active_imports.end(), fn)
                    == active_imports.end()) {
                struct ActiveImportGuard {
                    std::vector<const ASR::Function_t*>& list;
                    ActiveImportGuard(std::vector<const ASR::Function_t*>& l,
                            const ASR::Function_t* f) : list(l) {
                        list.push_back(f);
                    }
                    ~ActiveImportGuard() { list.pop_back(); }
                } guard(active_imports, fn);

                std::string local_name = "1_" + std::string(fn->m_name);
                for (int i = 1; scope->resolve_symbol(local_name) != nullptr; i++) {
                    local_name = "1_" + std::string(fn->m_name) + std::to_string(i);
                }
                SymbolDuplicator duplicator(al);
                ASR::symbol_t* copy_sym = duplicator.duplicate_Function(fn, scope);
                if (copy_sym != nullptr) {
                    ASR::Function_t* copy_fn = ASR::down_cast<ASR::Function_t>(copy_sym);
                    copy_fn->m_name = s2c(al, local_name);
                    copy_fn->m_dependencies = nullptr;
                    copy_fn->n_dependencies = 0;
                    scope->add_symbol(local_name, copy_sym);
                    PassUtils::UpdateDependenciesVisitor(al).visit_Function(*copy_fn);
                    return copy_sym;
                }
            }
        }
    }
    return imported;
}

ASR::ttype_t* set_cptr_type_declaration(Allocator& al, ASR::ttype_t* type,
        ASR::symbol_t* type_declaration) {
    if (type == nullptr || type_declaration == nullptr) {
        return type;
    }
    ASR::ttype_t* scalar = ASRUtils::extract_type(type);
    if (ASR::is_a<ASR::CPtr_t>(*scalar) && ASR::down_cast<ASR::CPtr_t>(
            scalar)->m_kind == ASR::cptr_kindType::CPtrUnspecified) {
        std::string name = ASRUtils::symbol_name(
            ASRUtils::symbol_get_past_external(type_declaration));
        if (name == "c_funptr" || name == "c_ptr") {
            ASR::cptr_kindType kind = name == "c_funptr"
                ? ASR::cptr_kindType::CFunPointer
                : ASR::cptr_kindType::CPointer;
            return with_changed<ASR::CPtr_t>(al, type,
                [&](ASR::CPtr_t &c) { c.m_kind = kind; });
        }
    }
    return type;
}

ASR::asr_t* make_Variable_t_util(Allocator &al, const Location &a_loc,
    SymbolTable* a_parent_symtab, char* a_name, char** a_dependencies, size_t n_dependencies,
    ASR::intentType a_intent, ASR::expr_t* a_symbolic_value, ASR::expr_t* a_value, ASR::storage_typeType a_storage,
    ASR::ttype_t* a_type, ASR::symbol_t* a_type_declaration, ASR::abiType a_abi, ASR::accessType a_access, ASR::presenceType a_presence,
    bool a_value_attr, bool a_target_attr, bool a_contiguous_attr,
    char* a_bindc_name, bool a_is_volatile, bool a_is_asynchronous, bool a_is_protected,
    ASR::pass_attrType a_pass_attr, char* a_self_argument,
    ASR::codimension_t* a_codims, size_t n_codims,
    ASR::symbol_t* a_common_block,
    ASR::ignore_tkr_t* a_ignore_tkr) {
    a_type_declaration = import_type_declaration(
        al, a_type_declaration, a_parent_symtab);
    a_type = import_procedure_type(al, a_type, a_parent_symtab);
    a_type = set_cptr_type_declaration(al, a_type, a_type_declaration);
    return ASR::make_Variable_t(al, a_loc, a_parent_symtab, a_name, a_dependencies,
        n_dependencies, a_intent, a_symbolic_value,  a_value,  a_storage, a_type,
        a_type_declaration,  a_abi, a_access, a_presence, a_value_attr,
        a_target_attr, a_contiguous_attr, a_bindc_name, a_is_volatile, a_is_asynchronous,
        a_is_protected, a_pass_attr, a_self_argument, a_codims, n_codims, a_common_block,
        a_ignore_tkr
    );
}

ASR::ttype_t* make_Array_t_util(Allocator& al, const Location& loc,
    ASR::ttype_t* type, ASR::dimension_t* m_dims, size_t n_dims,
    ASR::abiType abi, bool is_argument,
    ASR::array_physical_typeType physical_type,
    bool override_physical_type, bool is_dimension_star, bool for_type,
    ASR::memory_spaceType memory_space) {
    if( n_dims == 0 ) {
        // An Array with no dimensions is a scalar, with one exception: an
        // assumed-rank array is represented as an Array carrying no
        // dimensions, because its rank is unknown until a `select rank`
        // selects one. Asking for that physical type is therefore a request
        // for an assumed-rank array, not for the element type.
        if( physical_type != ASR::array_physical_typeType::AssumedRankArray ) {
            return type;
        }
        // The detection below infers the physical type from the dimensions,
        // and there are none here, so keep the one the caller asked for.
        override_physical_type = true;
    }

    for( size_t i = 0; i < n_dims; i++ ) {
        if( m_dims[i].m_length && ASR::is_a<ASR::ArraySize_t>(*m_dims[i].m_length) ) {
            ASR::ArraySize_t* as = ASR::down_cast<ASR::ArraySize_t>(m_dims[i].m_length);
            int64_t compile_time_size = -1;
            if( ASRUtils::extract_value(as->m_value, compile_time_size) ) {
                // Rebuilding the size from the operand's dimensions would
                // drop its compile-time value and turn a fixed-size array,
                // e.g. the result of `spread(x, 1, size(a))` for a parameter
                // `a`, into one of unknown size. Keep the extent constant.
                m_dims[i].m_length = ASRUtils::make_IntegerConstant_util(
                    al, as->base.base.loc, compile_time_size, as->m_type);
                continue;
            }
            m_dims[i].m_length = ASRUtils::EXPR(ASRUtils::make_ArraySize_t_util(
                al, as->base.base.loc, as->m_v, as->m_dim, as->m_type, nullptr, for_type));
        }
    }

    if( !override_physical_type && type && ASRUtils::is_character(*type) &&
            is_argument && abi == ASR::abiType::BindC &&
            ASRUtils::get_string_type(type)->m_len_kind !=
                ASR::string_length_kindType::AssumedLength &&
            (is_dimension_star || ASRUtils::is_fixed_size_array(m_dims, n_dims) ||
             !ASRUtils::is_dimension_empty(m_dims, n_dims)) ) {
        // A bind(C) dummy array of strings of explicit shape or assumed size
        // is one C character buffer. One of assumed length is passed as a C
        // descriptor instead, which carries the length
        // (is_bindc_string_dummy_with_descriptor).
        physical_type = ASR::array_physical_typeType::StringArraySinglePointer;
    } else if( !override_physical_type ) {
        if( abi == ASR::abiType::BindC ) {
            if( ASRUtils::is_fixed_size_array(m_dims, n_dims) && !is_argument ) {
                // bind(C) module/global fixed-size arrays use inline storage
                // to match C layout (e.g., int32_t arr[4] is 16 bytes inline)
                physical_type = ASR::array_physical_typeType::FixedSizeArray;
            } else if( is_dimension_star ||
                ASRUtils::is_fixed_size_array(m_dims, n_dims) ||
                !ASRUtils::is_dimension_empty(m_dims, n_dims) ) {
                physical_type = ASR::array_physical_typeType::PointerArray;
            } else {
                physical_type = ASR::array_physical_typeType::DescriptorArray;
            }
        } else {
            if( ASRUtils::is_fixed_size_array(m_dims, n_dims) ) {
                if( is_argument || (type && ASRUtils::is_character(*type)) ) {
                    physical_type = ASR::array_physical_typeType::PointerArray;
                } else {
                    physical_type = ASR::array_physical_typeType::FixedSizeArray;
                }
            } else if( !ASRUtils::is_dimension_empty(m_dims, n_dims) ) {
                physical_type = ASR::array_physical_typeType::PointerArray;
            } else if (is_dimension_star && is_argument) {
                physical_type = ASR::array_physical_typeType::UnboundedPointerArray;
            }
        }
    }

    // Compile-time-know-size Array of strings must be `PointerArray` physical type
    if(type && is_character(*type) && (physical_type == ASR::FixedSizeArray)){physical_type = ASR::PointerArray;}

    // A `StringArraySinglePointer` array is one flat character buffer, so its
    // elements are plain C characters rather than string descriptors. Keeping
    // the two physical types consistent here, at the single place Array types
    // are built, means no consumer has to reconcile a contradictory pair.
    // Rebuild the element type instead of mutating it, as the String node may
    // be shared with other types.
    if(type && ASR::is_a<ASR::String_t>(*type) &&
            physical_type == ASR::StringArraySinglePointer) {
        ASR::String_t* str = ASR::down_cast<ASR::String_t>(type);
        if(str->m_physical_type != ASR::CChar) {
            type = ASRUtils::TYPE(ASR::make_String_t(al, str->base.base.loc,
                str->m_kind, str->m_len, str->m_len_kind, ASR::CChar));
        }
    }

    // A descriptor-backed array (assumed-shape, assumed-rank, allocatable or
    // pointer) of strings stores its elements' length in the descriptor, so
    // its elements are string descriptors even when the dummy is a bind(C)
    // C character one: the C descriptor's elem_len is the length of
    // `character(kind=c_char, len=*) :: s(:)`, which a plain C character
    // cannot carry. So does any other array of strings of assumed length,
    // such as `character(kind=c_char, len=*) :: s(2)`.
    if(type && ASR::is_a<ASR::String_t>(*type) &&
            (physical_type == ASR::DescriptorArray ||
             physical_type == ASR::AssumedRankArray ||
             (physical_type != ASR::StringArraySinglePointer &&
              ASR::down_cast<ASR::String_t>(type)->m_len_kind ==
                ASR::string_length_kindType::AssumedLength))) {
        ASR::String_t* str = ASR::down_cast<ASR::String_t>(type);
        if(str->m_physical_type == ASR::CChar) {
            type = ASRUtils::TYPE(ASR::make_String_t(al, str->base.base.loc,
                str->m_kind, str->m_len, str->m_len_kind, ASR::DescriptorString));
        }
    }

    return ASRUtils::TYPE(ASR::make_Array_t(
        al, loc, type, m_dims, n_dims, physical_type, memory_space));
}

bool ttype_set_dimensions(ASR::ttype_t** x,
            ASR::dimension_t *m_dims, int64_t n_dims,
            Allocator& al, ASR::abiType abi,
            bool is_argument, bool is_dimension_star) {
    // *x may be shared (interned), so the type is rebuilt, not changed.
    switch ((*x)->type) {
        case ASR::ttypeType::Array: {
            ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(*x);
            *x = ASRUtils::TYPE(ASR::make_Array_t(al, (*x)->base.loc,
                array_t->m_type, m_dims, n_dims, array_t->m_physical_type,
                array_t->m_memory_space));
            return true;
        }
        case ASR::ttypeType::Pointer: {
            ASR::ttype_t *t = ASR::down_cast<ASR::Pointer_t>(*x)->m_type;
            if (!ttype_set_dimensions(&t, m_dims, n_dims, al)) {
                return false;
            }
            *x = ASRUtils::TYPE(ASR::make_Pointer_t(al, (*x)->base.loc, t));
            return true;
        }
        case ASR::ttypeType::Allocatable: {
            ASR::ttype_t *t = ASR::down_cast<ASR::Allocatable_t>(*x)->m_type;
            if (!ttype_set_dimensions(&t, m_dims, n_dims, al)) {
                return false;
            }
            *x = ASRUtils::TYPE(ASR::make_Allocatable_t(al, (*x)->base.loc, t));
            return true;
        }
        case ASR::ttypeType::Integer:
        case ASR::ttypeType::UnsignedInteger:
        case ASR::ttypeType::Real:
        case ASR::ttypeType::Complex:
        case ASR::ttypeType::String:
        case ASR::ttypeType::Logical:
        case ASR::ttypeType::StructType:
        case ASR::ttypeType::EnumType:
        case ASR::ttypeType::UnionType:
        case ASR::ttypeType::TypeParameter: {
            *x = ASRUtils::make_Array_t_util(al,
                (*x)->base.loc, *x, m_dims, n_dims, abi, is_argument, ASR::array_physical_typeType::DescriptorArray, false, is_dimension_star);
            return true;
        }
        default:
            return false;
    }
    return false;
}

bool is_aggregate_type(ASR::ttype_t* asr_type) {
    return ASRUtils::is_array(asr_type) ||
            !(ASR::is_a<ASR::Integer_t>(*asr_type) ||
              ASR::is_a<ASR::UnsignedInteger_t>(*asr_type) ||
              ASR::is_a<ASR::Real_t>(*asr_type) ||
              ASR::is_a<ASR::Complex_t>(*asr_type) ||
              ASR::is_a<ASR::Logical_t>(*asr_type) ||
              ASR::is_a<ASR::String_t>(
                *ASRUtils::type_get_past_pointer(
                    ASRUtils::type_get_past_allocatable(asr_type))) ||
              ASR::is_a<ASR::TypeParameter_t>(*asr_type));
}

Vec<ASR::dimension_t> make_dimensions_with_lower_bounds_one(Allocator& al,
        const Location &loc, ASR::dimension_t* m_dims, int n_dims) {
    Vec<ASR::dimension_t> dim_vec;
    dim_vec.reserve(al, n_dims);
    ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
    for (int i = 0; i < n_dims; i++) {
        ASR::dimension_t dim;
        dim.loc = loc;
        dim.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 1, int_type));
        dim.m_length = m_dims[i].m_length;
        dim_vec.push_back(al, dim);
    }
    return dim_vec;
}

ASR::ttype_t* duplicate_type_mutable(Allocator& al, const ASR::ttype_t* t,
    Vec<ASR::dimension_t>* dims,
    ASR::array_physical_typeType physical_type,
    bool override_physical_type) {
    ASR::TypeInterningPause pause(al);
    return duplicate_type(al, t, dims, physical_type, override_physical_type);
}

ASR::ttype_t* duplicate_type(Allocator& al, const ASR::ttype_t* t,
    Vec<ASR::dimension_t>* dims,
    ASR::array_physical_typeType physical_type,
    bool override_physical_type) {
    if (dims == nullptr && !override_physical_type
            && ASR::ttype_is_own_interned(al, t)) {
        // An interned type is its own copy.
        return const_cast<ASR::ttype_t*>(t);
    }
    size_t dimsn = 0;
    ASR::dimension_t* dimsp = nullptr;
    if (dims != nullptr) {
        dimsp = dims->p;
        dimsn = dims->n;
    }
    ASR::ttype_t* t_ = nullptr;
    switch (t->type) {
        case ASR::ttypeType::Array: {
            ASR::Array_t* tnew = ASR::down_cast<ASR::Array_t>(t);
            ASR::ttype_t* duplicated_element_type = duplicate_type(al, tnew->m_type);
            if (dims == nullptr) {
                dimsp = duplicate_dimensions(al, tnew->m_dims, tnew->n_dims);
                dimsn = tnew->n_dims;
                // A duplicate with the same dimensions is the same type, so
                // it keeps the physical type, which the dimensions alone do
                // not determine: an explicit-shape dummy and a local of the
                // same shape differ in it, and UnboundedPointerArray needs
                // flags only semantics has.
                if (!override_physical_type) {
                    physical_type = tnew->m_physical_type;
                    override_physical_type = true;
                }
            }
            // An assumed-rank array is the one Array that carries no
            // dimensions, so duplicating it would otherwise hand
            // make_Array_t_util zero dimensions and collapse it to its element
            // type. Its physical type cannot be re-derived from dimensions
            // that do not exist either, which is the same reason
            // UnboundedPointerArray is preserved above. Only preserve it when
            // the duplicate really ends up rankless: a caller supplying
            // dimensions is selecting a rank, as `select rank` does.
            if (!override_physical_type && dimsn == 0 &&
                tnew->m_physical_type == ASR::array_physical_typeType::AssumedRankArray) {
                physical_type = ASR::array_physical_typeType::AssumedRankArray;
                override_physical_type = true;
            }
            return ASRUtils::make_Array_t_util(al, tnew->base.base.loc,
                duplicated_element_type, dimsp, dimsn, ASR::abiType::Source,
                false, physical_type, override_physical_type, false, true,
                tnew->m_memory_space);
        }
        case ASR::ttypeType::Integer: {
            ASR::Integer_t* tnew = ASR::down_cast<ASR::Integer_t>(t);
            t_ = ASRUtils::TYPE(ASR::make_Integer_t(al, t->base.loc, tnew->m_kind));
            break;
        }
        case ASR::ttypeType::UnsignedInteger: {
            ASR::UnsignedInteger_t* tnew = ASR::down_cast<ASR::UnsignedInteger_t>(t);
            t_ = ASRUtils::TYPE(ASR::make_UnsignedInteger_t(al, t->base.loc, tnew->m_kind));
            break;
        }
        case ASR::ttypeType::Real: {
            ASR::Real_t* tnew = ASR::down_cast<ASR::Real_t>(t);
            t_ = ASRUtils::TYPE(ASR::make_Real_t(al, t->base.loc, tnew->m_kind));
            break;
        }
        case ASR::ttypeType::Complex: {
            ASR::Complex_t* tnew = ASR::down_cast<ASR::Complex_t>(t);
            t_ = ASRUtils::TYPE(ASR::make_Complex_t(al, t->base.loc, tnew->m_kind));
            break;
        }
        case ASR::ttypeType::Logical: {
            ASR::Logical_t* tnew = ASR::down_cast<ASR::Logical_t>(t);
            t_ = ASRUtils::TYPE(ASR::make_Logical_t(al, t->base.loc, tnew->m_kind));
            break;
        }
        case ASR::ttypeType::String: {
            ASR::String_t* tnew = ASR::down_cast<ASR::String_t>(t);
            ASR::expr_t* len_expr;
            if(tnew->m_len){
                ASRUtils::ExprStmtDuplicator duplicator_instance(al);
                len_expr = duplicator_instance.duplicate_expr(tnew->m_len);
            } else {
                len_expr = nullptr;
            }
            t_ = ASRUtils::TYPE(ASR::make_String_t(al, t->base.loc,
                    tnew->m_kind, len_expr, 
                    tnew->m_len_kind,
                    tnew->m_physical_type));
            break;
        }
        case ASR::ttypeType::StructType: {
            ASR::StructType_t* tnew = ASR::down_cast<ASR::StructType_t>(t);

            t_ = ASRUtils::TYPE(ASR::make_StructType_t(al,
                                                       t->base.loc,
                                                       tnew->m_data_member_types,
                                                       tnew->n_data_member_types,
                                                       nullptr,
                                                       0,
                                                       tnew->m_is_cstruct,
                                                       tnew->m_is_unlimited_polymorphic));
            break;
        }
        case ASR::ttypeType::UnionType: {
            ASR::UnionType_t* tnew = ASR::down_cast<ASR::UnionType_t>(t);
            t_ = ASRUtils::TYPE(ASR::make_UnionType_t(al, t->base.loc,
                tnew->m_data_member_types, tnew->n_data_member_types));
            break;
        }
        case ASR::ttypeType::Pointer: {
            ASR::Pointer_t* ptr = ASR::down_cast<ASR::Pointer_t>(t);
            ASR::ttype_t* dup_type = duplicate_type(al, ptr->m_type, dims,
                physical_type, override_physical_type);
            if( override_physical_type &&
                (physical_type == ASR::array_physical_typeType::FixedSizeArray ||
                (physical_type == ASR::array_physical_typeType::PointerArray && 
                dims != nullptr) || 
                (physical_type == ASR::array_physical_typeType::StringArraySinglePointer &&
                dims != nullptr) ) ) {
                return dup_type;
            }
            return ASRUtils::TYPE(ASR::make_Pointer_t(al, ptr->base.base.loc,
                ASRUtils::type_get_past_allocatable(dup_type)));
        }
        case ASR::ttypeType::Reference: {
            ASR::Reference_t* ref = ASR::down_cast<ASR::Reference_t>(t);
            return ASRUtils::TYPE(ASR::make_Reference_t(al, ref->base.base.loc,
                duplicate_type(al, ref->m_type, dims, physical_type,
                    override_physical_type)));
        }
        case ASR::ttypeType::Allocatable: {
            ASR::Allocatable_t* alloc_ = ASR::down_cast<ASR::Allocatable_t>(t);
            ASR::ttype_t* dup_type = duplicate_type(al, alloc_->m_type, dims,
                physical_type, override_physical_type);
            if( override_physical_type &&
                physical_type == ASR::array_physical_typeType::FixedSizeArray ) {
                return dup_type;
            }
            return ASRUtils::TYPE(ASR::make_Allocatable_t(al, alloc_->base.base.loc,
                ASRUtils::type_get_past_allocatable(dup_type)));
        }
        case ASR::ttypeType::CPtr: {
            ASR::CPtr_t* ptr = ASR::down_cast<ASR::CPtr_t>(t);
            return ASRUtils::TYPE(ASR::make_CPtr_t(al, ptr->base.base.loc, ptr->m_kind));
        }
        case ASR::ttypeType::List: {
            ASR::List_t* l = ASR::down_cast<ASR::List_t>(t);
            ASR::ttype_t* dup_type = duplicate_type(al, l->m_type);
            return ASRUtils::TYPE(ASR::make_List_t(al, l->base.base.loc,
                        dup_type));
        }
        case ASR::ttypeType::Dict: {
            ASR::Dict_t* d = ASR::down_cast<ASR::Dict_t>(t);
            ASR::ttype_t* dup_key_type = duplicate_type(al, d->m_key_type);
            ASR::ttype_t* dup_value_type = duplicate_type(al, d->m_value_type);
            return ASRUtils::TYPE(ASR::make_Dict_t(al, d->base.base.loc,
                        dup_key_type, dup_value_type));
        }
        case ASR::ttypeType::TypeParameter: {
            ASR::TypeParameter_t* tp = ASR::down_cast<ASR::TypeParameter_t>(t);
            t_ = ASRUtils::TYPE(ASR::make_TypeParameter_t(al, t->base.loc,
                tp->m_param, tp->m_deferred_attr, tp->m_is_class));
            break;
        }
        case ASR::ttypeType::FunctionType: {
            ASR::FunctionType_t* ft = ASR::down_cast<ASR::FunctionType_t>(t);
            //ASR::ttype_t* dup_type = duplicate_type(al, c->m_type, dims);
            Vec<ASR::ttype_t*> arg_types;
            arg_types.reserve(al, ft->n_arg_types);
            for( size_t i = 0; i < ft->n_arg_types; i++ ) {
                auto const t = ft->m_arg_types[i];
                ASR::ttype_t *duplicate_t = 
                    ASRUtils::duplicate_type(al, t, nullptr, 
                        is_array_t(t) ? extract_physical_type(t) : physical_type
                        , true);
                arg_types.push_back(al, duplicate_t);
            }
            return ASRUtils::TYPE(ASR::make_FunctionType_t(al, ft->base.base.loc,
                arg_types.p, arg_types.size(), ft->m_return_var_type, ft->m_abi,
                ft->m_deftype, ft->m_bindc_name, ft->m_elemental, ft->m_pure, ft->m_module, ft->m_inline,
                ft->m_static, ft->m_restrictions, ft->n_restrictions,
                ft->m_is_restriction, ft->m_exec_space));
        }
        case ASR::ttypeType::SymbolicExpression: {
            return ASRUtils::TYPE(ASR::make_SymbolicExpression_t(al, t->base.loc));
        }
        case ASR::ttypeType::Tuple: {
            ASR::Tuple_t* tup = ASR::down_cast<ASR::Tuple_t>(t);
            Vec<ASR::ttype_t*> types;
            types.reserve(al, tup->n_type);
            for( size_t i = 0; i < tup->n_type; i++ ) {
                ASR::ttype_t *t = ASRUtils::duplicate_type(al, tup->m_type[i],
                    nullptr, physical_type, override_physical_type);
                types.push_back(al, t);
            }
            return ASRUtils::TYPE(ASR::make_Tuple_t(al, tup->base.base.loc,
                types.p, types.size()));
        }
        default : throw LCompilersException("Not implemented " + std::to_string(t->type));
    }
    LCOMPILERS_ASSERT(t_ != nullptr);
    return ASRUtils::make_Array_t_util(
        al, t_->base.loc, t_, dimsp, dimsn,
        ASR::abiType::Source, false, physical_type,
        override_physical_type);
}

void set_absent_optional_arguments_to_null(
    Vec<ASR::call_arg_t>& args, ASR::Function_t* func, Allocator& al,
    ASR::expr_t* dt, bool nopass, size_t pass_index) {
    int offset = (dt != nullptr) && (!nopass);
    for( size_t i = args.size(); i + offset < func->n_args; i++ ) {
        const size_t formal_index = i + (offset && i >= pass_index ? 1 : 0);
        if( ASR::is_a<ASR::Variable_t>(
                *ASR::down_cast<ASR::Var_t>(func->m_args[formal_index])->m_v) ) {
            LCOMPILERS_ASSERT(ASRUtils::EXPR2VAR(func->m_args[formal_index])->m_presence ==
                                ASR::presenceType::Optional);
            ASR::call_arg_t empty_arg;
            Location loc;
            loc.first = 1, loc.last = 1;
            empty_arg.loc = loc;
            empty_arg.m_value = nullptr;
            args.push_back(al, empty_arg);
        }
    }
    LCOMPILERS_ASSERT(args.size() + offset == (func->n_args));
}

bool is_allocatable_descriptor_string(ASR::ttype_t* t) {
    if (!ASR::is_a<ASR::Allocatable_t>(*t))
        return false;

    ASR::ttype_t* t1 = ASR::down_cast<ASR::Allocatable_t>(t)->m_type;

    if (!ASR::is_a<ASR::String_t>(*t1))
        return false;
    ASR::String_t* string = ASR::down_cast<ASR::String_t>(t1);
    return string->m_physical_type == ASR::string_physical_typeType::DescriptorString &&
            string->m_len_kind == ASR::string_length_kindType::DeferredLength;
}

int64_t inline_character_storage_size(ASR::ttype_t* member_type) {
    ASR::String_t* string_type = get_string_type(member_type);
    int64_t length = 1;
    if (string_type->m_len) {
        extract_value(string_type->m_len, length);
    }
    if (length < 1) {
        length = 1;
    }
    int64_t count = is_array(member_type)
        ? get_fixed_size_of_array(member_type) : 1;
    return length * string_type->m_kind * count;
}

bool is_inline_character_struct_member(ASR::expr_t* expr) {
    if (!ASR::is_a<ASR::StructInstanceMember_t>(*expr)) {
        return false;
    }
    ASR::StructInstanceMember_t* sim =
        ASR::down_cast<ASR::StructInstanceMember_t>(expr);
    ASR::symbol_t* member_sym = symbol_get_past_external(sim->m_m);
    if (!ASR::is_a<ASR::Variable_t>(*member_sym)) {
        return false;
    }
    ASR::Variable_t* member_var = ASR::down_cast<ASR::Variable_t>(member_sym);
    if (!member_var->m_parent_symtab
            || !member_var->m_parent_symtab->asr_owner) {
        return false;
    }
    ASR::symbol_t* struct_sym = symbol_get_past_external(
        ASR::down_cast<ASR::symbol_t>(member_var->m_parent_symtab->asr_owner));
    if (!ASR::is_a<ASR::Struct_t>(*struct_sym)) {
        return false;
    }
    return is_inline_character_struct_member(
        ASR::down_cast<ASR::Struct_t>(struct_sym), sim->m_type);
}

ASR::expr_t* create_string_physical_cast(Allocator& al, ASR::expr_t* string,
        ASR::string_physical_typeType to, bool make_allocatable){
    LCOMPILERS_ASSERT(is_character(*ASRUtils::expr_type(string)))
    ASR::String_t* str_type = ASR::down_cast<ASR::String_t>(ASRUtils::extract_type(expr_type(string)));
    LCOMPILERS_ASSERT(to != str_type->m_physical_type)
    ASR::ttype_t* cast_expr_type = ASRUtils::TYPE(
        ASR::make_String_t(al, string->base.loc,
            str_type->m_kind, nullptr,
            ASR::ImplicitLength, to));
    if (make_allocatable) {
        cast_expr_type = ASRUtils::TYPE(
            ASR::make_Allocatable_t(al, string->base.loc, cast_expr_type));
    }
    return ASRUtils::EXPR(
        ASR::make_StringPhysicalCast_t(al, string->base.loc , string,
        str_type->m_physical_type, to, cast_expr_type, nullptr));
}

ASR::ttype_t* duplicate_type_with_empty_dims(Allocator& al, ASR::ttype_t* t,
    ASR::array_physical_typeType physical_type,
    bool override_physical_type) {
    size_t n_dims = ASRUtils::extract_n_dims_from_ttype(t);
    Vec<ASR::dimension_t> empty_dims;
    empty_dims.reserve(al, n_dims);
    for( size_t i = 0; i < n_dims; i++ ) {
        ASR::dimension_t empty_dim;
        empty_dim.loc = t->base.loc;
        empty_dim.m_start = nullptr;
        empty_dim.m_length = nullptr;
        empty_dims.push_back(al, empty_dim);
    }
    return duplicate_type(al, t, &empty_dims, physical_type, override_physical_type);
}

ASR::ttype_t* duplicate_type_without_dims(Allocator& al, const ASR::ttype_t* t, const Location& loc) {
    switch (t->type) {
        case ASR::ttypeType::Array: {
            return duplicate_type_without_dims(al, ASR::down_cast<ASR::Array_t>(t)->m_type, loc);
        }
        case ASR::ttypeType::Integer: {
            ASR::Integer_t* tnew = ASR::down_cast<ASR::Integer_t>(t);
            return ASRUtils::TYPE(ASR::make_Integer_t(al, loc, tnew->m_kind));
        }
        case ASR::ttypeType::UnsignedInteger: {
            ASR::UnsignedInteger_t* tnew = ASR::down_cast<ASR::UnsignedInteger_t>(t);
            return ASRUtils::TYPE(ASR::make_UnsignedInteger_t(al, loc, tnew->m_kind));
        }
        case ASR::ttypeType::Real: {
            ASR::Real_t* tnew = ASR::down_cast<ASR::Real_t>(t);
            return ASRUtils::TYPE(ASR::make_Real_t(al, loc, tnew->m_kind));
        }
        case ASR::ttypeType::Complex: {
            ASR::Complex_t* tnew = ASR::down_cast<ASR::Complex_t>(t);
            return ASRUtils::TYPE(ASR::make_Complex_t(al, loc, tnew->m_kind));
        }
        case ASR::ttypeType::Logical: {
            ASR::Logical_t* tnew = ASR::down_cast<ASR::Logical_t>(t);
            return ASRUtils::TYPE(ASR::make_Logical_t(al, loc, tnew->m_kind));
        }
        case ASR::ttypeType::String: {
            ASR::String_t* tnew = ASR::down_cast<ASR::String_t>(t);
            return ASRUtils::TYPE(ASR::make_String_t(al, loc,
                        tnew->m_kind, tnew->m_len, 
                        tnew->m_len_kind,
                        ASR::string_physical_typeType::DescriptorString));
        }
        case ASR::ttypeType::StructType: {
            ASR::StructType_t* tstruct = ASR::down_cast<ASR::StructType_t>(t);
            return ASRUtils::TYPE(ASR::make_StructType_t(al, t->base.loc,
                tstruct->m_data_member_types,
                tstruct->n_data_member_types,
                nullptr,
                0,
                tstruct->m_is_cstruct,
                tstruct->m_is_unlimited_polymorphic));
        }
        case ASR::ttypeType::Pointer: {
            ASR::Pointer_t* ptr = ASR::down_cast<ASR::Pointer_t>(t);
            ASR::ttype_t* dup_type = duplicate_type_without_dims(al, ptr->m_type, loc);
            return ASRUtils::TYPE(ASR::make_Pointer_t(al, ptr->base.base.loc,
                ASRUtils::type_get_past_allocatable(dup_type)));
        }
        case ASR::ttypeType::Reference: {
            ASR::Reference_t* ref = ASR::down_cast<ASR::Reference_t>(t);
            return ASRUtils::TYPE(ASR::make_Reference_t(al, ref->base.base.loc,
                duplicate_type_without_dims(al, ref->m_type, loc)));
        }
        case ASR::ttypeType::Allocatable: {
            ASR::Allocatable_t* alloc_ = ASR::down_cast<ASR::Allocatable_t>(t);
            ASR::ttype_t* dup_type = duplicate_type_without_dims(al, alloc_->m_type, loc);
            return ASRUtils::TYPE(ASR::make_Allocatable_t(al, alloc_->base.base.loc,
                ASRUtils::type_get_past_allocatable(dup_type)));
        }
        case ASR::ttypeType::TypeParameter: {
            ASR::TypeParameter_t* tp = ASR::down_cast<ASR::TypeParameter_t>(t);
            return ASRUtils::TYPE(ASR::make_TypeParameter_t(al, loc,
                tp->m_param, tp->m_deferred_attr, tp->m_is_class));
        }
        case ASR::ttypeType::CPtr: {
            ASR::CPtr_t* ptr = ASR::down_cast<ASR::CPtr_t>(t);
            return ASRUtils::TYPE(ASR::make_CPtr_t(al, loc, ptr->m_kind));
        }
        default : throw LCompilersException("Not implemented " + std::to_string(t->type));
    }
}

bool is_same_type_pointer(ASR::ttype_t* source, ASR::ttype_t* dest) {
    bool is_source_pointer = is_pointer(source), is_dest_pointer = is_pointer(dest);
    if( (!is_source_pointer && !is_dest_pointer) ||
        (is_source_pointer && is_dest_pointer) ) {
        return false;
    }
    if( is_source_pointer && !is_dest_pointer ) {
        ASR::ttype_t* temp = source;
        source = dest;
        dest = temp;
    }
    dest = ASRUtils::type_get_past_array(ASR::down_cast<ASR::Pointer_t>(dest)->m_type);
    if( (ASRUtils::is_class_type(source) || ASR::is_a<ASR::StructType_t>(*source)) &&
        (ASRUtils::is_class_type(dest) || ASR::is_a<ASR::StructType_t>(*dest)) ) {
        return true;
    }
    bool res = source->type == dest->type;
    return res;
}

int extract_kind_str(char* m_n, char *&kind_str, int default_kind,
        int double_kind) {
    char *p = m_n;
    while (*p != '\0') {
        if (*p == '_') {
            p++;
            int ikind = std::atoi(p);
            if (ikind == 0) {
                // Not an integer, return a string
                kind_str = p;
                return 0;
            } else {
                return ikind;
            }
        }
        if (*p == 'd' || *p == 'D') {
            // Double precision
            return double_kind;
        }
        if (*p == 'q' || *p == 'Q') {
            // Quad precision (real(16))
            return 16;
        }
        p++;
    }
    return default_kind;
}

void collect_allocatable_array_members(ASR::Struct_t* st,
        std::vector<std::pair<std::string, ASR::Variable_t*>>& members,
        std::set<ASR::Struct_t*>& visited) {
    if( !st || !visited.insert(st).second ) {
        return;
    }
    if( st->m_parent ) {
        ASR::symbol_t* parent = symbol_get_past_external(st->m_parent);
        if( ASR::is_a<ASR::Struct_t>(*parent) ) {
            collect_allocatable_array_members(
                ASR::down_cast<ASR::Struct_t>(parent), members, visited);
        }
    }
    for( size_t i = 0; i < st->n_members; i++ ) {
        ASR::symbol_t* mem = st->m_symtab->get_symbol(st->m_members[i]);
        if( !mem || !ASR::is_a<ASR::Variable_t>(*mem) ) {
            continue;
        }
        ASR::Variable_t* mv = ASR::down_cast<ASR::Variable_t>(mem);
        if( !ASR::is_a<ASR::Allocatable_t>(*mv->m_type) ) {
            continue;
        }
        if( !ASR::is_a<ASR::Array_t>(
                *type_get_past_allocatable(mv->m_type)) ) {
            continue;
        }
        members.push_back(std::make_pair(std::string(st->m_members[i]), mv));
    }
}

bool is_parent(ASR::Struct_t* a, ASR::Struct_t* b) {
    ASR::symbol_t* current_parent = b->m_parent;
    while( current_parent ) {
        current_parent = ASRUtils::symbol_get_past_external(current_parent);
        if( current_parent == (ASR::symbol_t*) a ) {
            return true;
        }
        LCOMPILERS_ASSERT(ASR::is_a<ASR::Struct_t>(*current_parent));
        current_parent = ASR::down_cast<ASR::Struct_t>(current_parent)->m_parent;
    }
    return false;
}

ASR::expr_t* get_identity_operand(ASR::IntegerBinOp_t* binop) {
    int64_t val = 0;
    if (binop->m_op == ASR::binopType::Add || binop->m_op == ASR::binopType::Sub) {
        // x+0, 0+x, x-0 are identity
        if (ASR::is_a<ASR::IntegerConstant_t>(*binop->m_right)) {
            if (extract_value(binop->m_right, val) && val == 0) {
                return binop->m_left;
            }
        }
        if (binop->m_op == ASR::binopType::Add &&
            ASR::is_a<ASR::IntegerConstant_t>(*binop->m_left)) {
            if (extract_value(binop->m_left, val) && val == 0) {
                return binop->m_right;
            }
        }
    }
    return nullptr;
}

bool expr_equal(ASR::expr_t* x, ASR::expr_t* y) {
    if( x->type != y->type ) {
        // Handle identity operations: compare x with y+0, y-0, etc.
        if (ASR::is_a<ASR::IntegerBinOp_t>(*y)) {
            ASR::expr_t* y_simple = get_identity_operand(
                ASR::down_cast<ASR::IntegerBinOp_t>(y));
            if (y_simple) return expr_equal(x, y_simple);
        }
        if (ASR::is_a<ASR::IntegerBinOp_t>(*x)) {
            ASR::expr_t* x_simple = get_identity_operand(
                ASR::down_cast<ASR::IntegerBinOp_t>(x));
            if (x_simple) return expr_equal(x_simple, y);
        }
        return false;
    }

    switch( x->type ) {
        case ASR::exprType::IntegerBinOp: {
            ASR::IntegerBinOp_t* intbinop_x = ASR::down_cast<ASR::IntegerBinOp_t>(x);
            ASR::IntegerBinOp_t* intbinop_y = ASR::down_cast<ASR::IntegerBinOp_t>(y);
            if( intbinop_x->m_op != intbinop_y->m_op ) {
                return false;
            }
            bool left_left = expr_equal(intbinop_x->m_left, intbinop_y->m_left);
            bool left_right = expr_equal(intbinop_x->m_left, intbinop_y->m_right);
            bool right_left = expr_equal(intbinop_x->m_right, intbinop_y->m_left);
            bool right_right = expr_equal(intbinop_x->m_right, intbinop_y->m_right);
            switch( intbinop_x->m_op ) {
                case ASR::binopType::Add:
                case ASR::binopType::Mul:
                case ASR::binopType::BitAnd:
                case ASR::binopType::BitOr:
                case ASR::binopType::BitXor: {
                    return (left_left && right_right) || (left_right && right_left);
                }
                case ASR::binopType::Sub:
                case ASR::binopType::Div:
                case ASR::binopType::Pow:
                case ASR::binopType::BitLShift:
                case ASR::binopType::BitRShift:
                case ASR::binopType::LBitRShift: {
                    return (left_left && right_right);
                }
            }
            break;
        }
        case ASR::exprType::Var: {
            ASR::Var_t* var_x = ASR::down_cast<ASR::Var_t>(x);
            ASR::Var_t* var_y = ASR::down_cast<ASR::Var_t>(y);
            return var_x->m_v == var_y->m_v;
        }
        case ASR::exprType::IntegerConstant: {
            return lf_i128_eq(extract_int128_value(x), extract_int128_value(y));
        }
        case ASR::exprType::RealConstant: {
            ASR::RealConstant_t* realconst_x = ASR::down_cast<ASR::RealConstant_t>(x);
            ASR::RealConstant_t* realconst_y = ASR::down_cast<ASR::RealConstant_t>(y);
            return realconst_x->m_r == realconst_y->m_r;
        }
        default: {
            // Let it pass for now.
            return true;
        }
    }

    // Let it pass for now.
    return true;
}

bool dimension_expr_equal(
    ASR::expr_t* dim_a,
    ASR::expr_t* dim_b
) {
    // If either dimension is null, consider them equal by default.
    if (!(dim_a && dim_b)) {
        return true;
    }
    int dim_a_int {-1};
    int dim_b_int {-1};

    if (ASRUtils::extract_value(ASRUtils::expr_value(dim_a), dim_a_int) &&
        ASRUtils::extract_value(ASRUtils::expr_value(dim_b), dim_b_int)) {
        return dim_a_int == dim_b_int;
    }

    if (!ASRUtils::expr_equal(dim_a, dim_b)) {
        return false;
    }

    return true;
}

bool cptr_type_declarations_match(ASR::ttype_t* left_type,
        ASR::ttype_t* right_type, ASR::expr_t* left_expr,
        ASR::expr_t* right_expr) {
    ASR::cptr_kindType left_kind = ASRUtils::get_cptr_kind_from_type(left_type);
    ASR::cptr_kindType right_kind = ASRUtils::get_cptr_kind_from_type(right_type);
    if (left_kind != ASR::cptr_kindType::CPtrUnspecified
            && right_kind != ASR::cptr_kindType::CPtrUnspecified) {
        return left_kind == right_kind;
    }
    ASR::symbol_t* left = left_expr != nullptr
        ? ASRUtils::get_cptr_type_declaration_from_expr(left_expr) : nullptr;
    ASR::symbol_t* right = right_expr != nullptr
        ? ASRUtils::get_cptr_type_declaration_from_expr(right_expr) : nullptr;
    if (left == nullptr || right == nullptr) {
        return true;
    }
    return ASRUtils::symbol_get_past_external(left)
        == ASRUtils::symbol_get_past_external(right);
}

bool types_equal(ASR::ttype_t *a, ASR::ttype_t *b, ASR::expr_t* a_expr, ASR::expr_t* b_expr,
    bool check_for_dimensions) {
    // TODO: If anyone of the input or argument is derived type then
    // add support for checking member wise types and do not compare
    // directly. From stdlib_string len(pattern) error
    if( a == nullptr && b == nullptr ) {
        return true;
    }
    a = ASRUtils::type_get_past_allocatable(ASRUtils::type_get_past_pointer(a));
    b = ASRUtils::type_get_past_allocatable(ASRUtils::type_get_past_pointer(b));
    if( !check_for_dimensions ) {
        a = ASRUtils::type_get_past_array(a);
        b = ASRUtils::type_get_past_array(b);
    }
    // If either argument is a polymorphic type, return true.
    if (ASRUtils::is_class_type(a)) {
        if (ASR::down_cast<ASR::StructType_t>(a)->m_is_unlimited_polymorphic) {
            return true;
        }
    } else if (ASRUtils::is_class_type(b)) {
        if (ASR::down_cast<ASR::StructType_t>(b)->m_is_unlimited_polymorphic) {
            return true;
        }
    }
    // Assumed-rank arrays (dimension(..)) accept any rank, including scalar
    if (check_for_dimensions) {
        if (ASR::is_a<ASR::Array_t>(*b) && is_assumed_rank_array(b)) {
            return types_equal(a, ASR::down_cast<ASR::Array_t>(b)->m_type,
                               a_expr, b_expr, false);
        }
        if (ASR::is_a<ASR::Array_t>(*a) && is_assumed_rank_array(a)) {
            return types_equal(ASR::down_cast<ASR::Array_t>(a)->m_type, b,
                               a_expr, b_expr, false);
        }
    }
    if (a->type == b->type) {
        // TODO: check dims
        // TODO: check all types
        switch (a->type) {
            case (ASR::ttypeType::Array): {
                ASR::Array_t* a2 = ASR::down_cast<ASR::Array_t>(a);
                ASR::Array_t* b2 = ASR::down_cast<ASR::Array_t>(b);
                if( !types_equal(a2->m_type, b2->m_type, a_expr, b_expr) ) {
                    return false;
                }

                return ASRUtils::dimensions_compatible(
                            a2->m_dims, a2->n_dims,
                            b2->m_dims, b2->n_dims);
            }
            case (ASR::ttypeType::TypeParameter) : {
                ASR::TypeParameter_t* left_tp = ASR::down_cast<ASR::TypeParameter_t>(a);
                ASR::TypeParameter_t* right_tp = ASR::down_cast<ASR::TypeParameter_t>(b);
                std::string left_param = left_tp->m_param;
                std::string right_param = right_tp->m_param;
                return left_param == right_param;
            }
            case (ASR::ttypeType::Reference) : {
                return types_equal(ASR::down_cast<ASR::Reference_t>(a)->m_type,
                    ASR::down_cast<ASR::Reference_t>(b)->m_type, a_expr, b_expr,
                    check_for_dimensions);
            }
            case (ASR::ttypeType::Integer) : {
                ASR::Integer_t *a2 = ASR::down_cast<ASR::Integer_t>(a);
                ASR::Integer_t *b2 = ASR::down_cast<ASR::Integer_t>(b);
                return (a2->m_kind == b2->m_kind);
            }
            case (ASR::ttypeType::UnsignedInteger) : {
                ASR::UnsignedInteger_t *a2 = ASR::down_cast<ASR::UnsignedInteger_t>(a);
                ASR::UnsignedInteger_t *b2 = ASR::down_cast<ASR::UnsignedInteger_t>(b);
                return (a2->m_kind == b2->m_kind);
            }
            case ASR::ttypeType::CPtr: {
                return cptr_type_declarations_match(a, b, a_expr, b_expr);
            }
            case ASR::ttypeType::SymbolicExpression: {
                return true;
            }
            case (ASR::ttypeType::Real) : {
                ASR::Real_t *a2 = ASR::down_cast<ASR::Real_t>(a);
                ASR::Real_t *b2 = ASR::down_cast<ASR::Real_t>(b);
                return (a2->m_kind == b2->m_kind);
            }
            case (ASR::ttypeType::Complex) : {
                ASR::Complex_t *a2 = ASR::down_cast<ASR::Complex_t>(a);
                ASR::Complex_t *b2 = ASR::down_cast<ASR::Complex_t>(b);
                return (a2->m_kind == b2->m_kind);
            }
            case (ASR::ttypeType::Logical) : {
                ASR::Logical_t *a2 = ASR::down_cast<ASR::Logical_t>(a);
                ASR::Logical_t *b2 = ASR::down_cast<ASR::Logical_t>(b);
                return (a2->m_kind == b2->m_kind);
            }
            case (ASR::ttypeType::String) : {
                ASR::String_t *a2 = ASR::down_cast<ASR::String_t>(a);
                ASR::String_t *b2 = ASR::down_cast<ASR::String_t>(b);
                return (a2->m_kind == b2->m_kind);
            }
            case (ASR::ttypeType::List) : {
                ASR::List_t *a2 = ASR::down_cast<ASR::List_t>(a);
                ASR::List_t *b2 = ASR::down_cast<ASR::List_t>(b);
                return types_equal(a2->m_type, b2->m_type, a_expr, b_expr);
            }
            case (ASR::ttypeType::StructType) : {
                ASR::symbol_t* a_struct_sym = (a_expr != nullptr)
                    ? ASRUtils::symbol_get_past_external(
                          ASRUtils::get_struct_sym_from_struct_expr(a_expr))
                    : nullptr;
                ASR::symbol_t* b_struct_sym = (b_expr != nullptr)
                    ? ASRUtils::symbol_get_past_external(
                          ASRUtils::get_struct_sym_from_struct_expr(b_expr))
                    : nullptr;
                if (a_struct_sym != nullptr && b_struct_sym != nullptr
                    && ASR::is_a<ASR::Struct_t>(*a_struct_sym)
                    && ASR::is_a<ASR::Struct_t>(*b_struct_sym)) {
                    ASR::Struct_t* x_struct = ASR::down_cast<ASR::Struct_t>(a_struct_sym);
                    ASR::Struct_t* y_struct = ASR::down_cast<ASR::Struct_t>(b_struct_sym);
                    return is_derived_type_similar(x_struct, y_struct);
                }
                // Structural comparison when struct symbols unavailable
                ASR::StructType_t* a2 = ASR::down_cast<ASR::StructType_t>(a);
                ASR::StructType_t* b2 = ASR::down_cast<ASR::StructType_t>(b);
                if (a2->m_is_cstruct != b2->m_is_cstruct) return false;
                if (a2->m_is_unlimited_polymorphic != b2->m_is_unlimited_polymorphic) return false;
                if (a2->n_data_member_types != b2->n_data_member_types) return false;
                for (size_t i = 0; i < a2->n_data_member_types; i++) {
                    if (!types_equal(a2->m_data_member_types[i], b2->m_data_member_types[i],
                                     nullptr, nullptr, check_for_dimensions)) {
                        return false;
                    }
                }
                if (a2->n_member_function_types != b2->n_member_function_types) return false;
                for (size_t i = 0; i < a2->n_member_function_types; i++) {
                    if (!types_equal(a2->m_member_function_types[i], b2->m_member_function_types[i],
                                     nullptr, nullptr, check_for_dimensions)) {
                        return false;
                    }
                }
                return true;
            }
            case (ASR::ttypeType::UnionType) : {
                if (a_expr == nullptr || b_expr == nullptr) {
                    ASR::UnionType_t* a2 = ASR::down_cast<ASR::UnionType_t>(a);
                    ASR::UnionType_t* b2 = ASR::down_cast<ASR::UnionType_t>(b);
                    if (a2->n_data_member_types != b2->n_data_member_types) return false;
                    for (size_t i = 0; i < a2->n_data_member_types; i++) {
                        if (!types_equal(a2->m_data_member_types[i], b2->m_data_member_types[i],
                                         nullptr, nullptr, check_for_dimensions)) {
                            return false;
                        }
                    }
                    return true;
                }
                ASR::Union_t* x_union = ASR::down_cast<ASR::Union_t>(ASRUtils::symbol_get_past_external(
                    ASRUtils::get_union_sym_from_union_expr(a_expr)));
                ASR::Union_t* y_union = ASR::down_cast<ASR::Union_t>(ASRUtils::symbol_get_past_external(
                    ASRUtils::get_union_sym_from_union_expr(b_expr)));
                
                if (x_union == y_union) return true;

                return false;
            }
            case ASR::ttypeType::FunctionType: {
                ASR::FunctionType_t* a2 = ASR::down_cast<ASR::FunctionType_t>(a);
                ASR::FunctionType_t* b2 = ASR::down_cast<ASR::FunctionType_t>(b);

                if (a_expr == nullptr || b_expr == nullptr) {
                    if( a2->n_arg_types != b2->n_arg_types ||
                        (a2->m_return_var_type != nullptr && b2->m_return_var_type == nullptr) ||
                        (a2->m_return_var_type == nullptr && b2->m_return_var_type != nullptr) ) {
                        return false;
                    }
                    for (size_t i = 0; i < a2->n_arg_types; i++) {
                        if (!types_equal(a2->m_arg_types[i], b2->m_arg_types[i], nullptr, nullptr, true)) {
                            return false;
                        }
                    }
                    if (!types_equal(a2->m_return_var_type, b2->m_return_var_type, nullptr, nullptr, true)) {
                        return false;
                    }
                    return true;
                }

                ASR::Function_t* left_func = const_cast<ASR::Function_t*>(ASRUtils::get_function_from_expr(a_expr));
                ASR::Function_t* right_func = const_cast<ASR::Function_t*>(ASRUtils::get_function_from_expr(b_expr));

                // A Function's argument count should always match the
                // FunctionType_t signature we're comparing against. Mismatches
                // here indicate an inconsistency somewhere upstream; fall back
                // to a type-only comparison but flag it in debug builds.
                LCOMPILERS_ASSERT(left_func == nullptr || left_func->n_args == a2->n_arg_types);
                LCOMPILERS_ASSERT(right_func == nullptr || right_func->n_args == b2->n_arg_types);
                if (left_func == nullptr || right_func == nullptr
                    || left_func->n_args != a2->n_arg_types
                    || right_func->n_args != b2->n_arg_types) {
                    return types_equal(a, b, nullptr, nullptr, true);
                }

                if( a2->n_arg_types != b2->n_arg_types ||
                    (a2->m_return_var_type != nullptr && b2->m_return_var_type == nullptr) ||
                    (a2->m_return_var_type == nullptr && b2->m_return_var_type != nullptr) ) {
                    return false;
                }
                for( size_t i = 0; i < a2->n_arg_types; i++ ) {
                    if( !types_equal(a2->m_arg_types[i], b2->m_arg_types[i], left_func->m_args[i],
                         right_func->m_args[i], true) ) {
                        return false;
                    }
                }
                if( !types_equal(a2->m_return_var_type, b2->m_return_var_type, left_func->m_return_var,
                     right_func->m_return_var, true) ) {
                    return false;
                }
                return true;
            }
            default : return false;
        }
    }
    return false;
}

bool types_equal_with_substitution(ASR::ttype_t *a, ASR::ttype_t *b,
    std::map<std::string, std::pair<ASR::ttype_t*, ASR::symbol_t*>> subs, ASR::expr_t* a_expr, ASR::expr_t* b_expr,
    bool check_for_dimensions) {
    ASR::Struct_t* a_struct = nullptr;
    // TODO: If anyone of the input or argument is derived type then
    // add support for checking member wise types and do not compare
    // directly. From stdlib_string len(pattern) error
    if( a == nullptr && b == nullptr ) {
        return true;
    }
    a = ASRUtils::type_get_past_allocatable(ASRUtils::type_get_past_pointer(a));
    b = ASRUtils::type_get_past_allocatable(ASRUtils::type_get_past_pointer(b));
    if( !check_for_dimensions ) {
        a = ASRUtils::type_get_past_array(a);
        b = ASRUtils::type_get_past_array(b);
    }
    if (ASR::is_a<ASR::TypeParameter_t>(*a)) {
        ASR::TypeParameter_t* a_tp = ASR::down_cast<ASR::TypeParameter_t>(a);
        a = subs[a_tp->m_param].first;
        if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(a))) {
            a_struct = ASR::down_cast<ASR::Struct_t>(ASRUtils::symbol_get_past_external(subs[a_tp->m_param].second));
        }
    }
    if (a->type == b->type) {
        // TODO: check dims
        // TODO: check all types
        switch (a->type) {
            case (ASR::ttypeType::Array): {
                ASR::Array_t* a2 = ASR::down_cast<ASR::Array_t>(a);
                ASR::Array_t* b2 = ASR::down_cast<ASR::Array_t>(b);
                if( !types_equal_with_substitution(a2->m_type, b2->m_type, subs, a_expr, b_expr) ) {
                    return false;
                }

                return ASRUtils::dimensions_compatible(
                            a2->m_dims, a2->n_dims,
                            b2->m_dims, b2->n_dims);
            }
            case (ASR::ttypeType::TypeParameter) : {
                ASR::TypeParameter_t* left_tp = ASR::down_cast<ASR::TypeParameter_t>(a);
                ASR::TypeParameter_t* right_tp = ASR::down_cast<ASR::TypeParameter_t>(b);
                std::string left_param = left_tp->m_param;
                std::string right_param = right_tp->m_param;
                return left_param == right_param;
            }
            case (ASR::ttypeType::Reference) : {
                return types_equal_with_substitution(
                    ASR::down_cast<ASR::Reference_t>(a)->m_type,
                    ASR::down_cast<ASR::Reference_t>(b)->m_type, subs, a_expr,
                    b_expr, check_for_dimensions);
            }
            case (ASR::ttypeType::Integer) : {
                ASR::Integer_t *a2 = ASR::down_cast<ASR::Integer_t>(a);
                ASR::Integer_t *b2 = ASR::down_cast<ASR::Integer_t>(b);
                return (a2->m_kind == b2->m_kind);
            }
            case (ASR::ttypeType::UnsignedInteger) : {
                ASR::UnsignedInteger_t *a2 = ASR::down_cast<ASR::UnsignedInteger_t>(a);
                ASR::UnsignedInteger_t *b2 = ASR::down_cast<ASR::UnsignedInteger_t>(b);
                return (a2->m_kind == b2->m_kind);
            }
            case ASR::ttypeType::CPtr: {
                return cptr_type_declarations_match(a, b, a_expr, b_expr);
            }
            case ASR::ttypeType::SymbolicExpression: {
                return true;
            }
            case (ASR::ttypeType::Real) : {
                ASR::Real_t *a2 = ASR::down_cast<ASR::Real_t>(a);
                ASR::Real_t *b2 = ASR::down_cast<ASR::Real_t>(b);
                return (a2->m_kind == b2->m_kind);
            }
            case (ASR::ttypeType::Complex) : {
                ASR::Complex_t *a2 = ASR::down_cast<ASR::Complex_t>(a);
                ASR::Complex_t *b2 = ASR::down_cast<ASR::Complex_t>(b);
                return (a2->m_kind == b2->m_kind);
            }
            case (ASR::ttypeType::Logical) : {
                ASR::Logical_t *a2 = ASR::down_cast<ASR::Logical_t>(a);
                ASR::Logical_t *b2 = ASR::down_cast<ASR::Logical_t>(b);
                return (a2->m_kind == b2->m_kind);
            }
            case (ASR::ttypeType::String) : {
                ASR::String_t *a2 = ASR::down_cast<ASR::String_t>(a);
                ASR::String_t *b2 = ASR::down_cast<ASR::String_t>(b);
                return (a2->m_kind == b2->m_kind);
            }
            case (ASR::ttypeType::List) : {
                ASR::List_t *a2 = ASR::down_cast<ASR::List_t>(a);
                ASR::List_t *b2 = ASR::down_cast<ASR::List_t>(b);
                return types_equal_with_substitution(a2->m_type, b2->m_type, subs, nullptr, nullptr);
            }
            case (ASR::ttypeType::StructType) : {
                ASR::Struct_t* x_struct = nullptr;
                if (a_struct) {
                    x_struct = a_struct;
                } else if (a_expr != nullptr) {
                    ASR::symbol_t* a_sym = ASRUtils::symbol_get_past_external(
                        ASRUtils::get_struct_sym_from_struct_expr(a_expr));
                    if (a_sym != nullptr && ASR::is_a<ASR::Struct_t>(*a_sym)) {
                        x_struct = ASR::down_cast<ASR::Struct_t>(a_sym);
                    }
                }
                ASR::Struct_t* y_struct = nullptr;
                if (b_expr != nullptr) {
                    ASR::symbol_t* b_sym = ASRUtils::symbol_get_past_external(
                        ASRUtils::get_struct_sym_from_struct_expr(b_expr));
                    if (b_sym != nullptr && ASR::is_a<ASR::Struct_t>(*b_sym)) {
                        y_struct = ASR::down_cast<ASR::Struct_t>(b_sym);
                    }
                }

                if (x_struct != nullptr && y_struct != nullptr) {
                    return is_derived_type_similar(x_struct, y_struct);
                }
                return types_equal(a, b, nullptr, nullptr, check_for_dimensions);
            }
            case (ASR::ttypeType::UnionType) : {
                ASR::Union_t* x_union = ASR::down_cast<ASR::Union_t>(ASRUtils::symbol_get_past_external(
                    ASRUtils::get_union_sym_from_union_expr(a_expr)));
                ASR::Union_t* y_union = ASR::down_cast<ASR::Union_t>(ASRUtils::symbol_get_past_external(
                    ASRUtils::get_union_sym_from_union_expr(b_expr)));
                
                if (x_union == y_union) return true;

                return false;
            }
            case ASR::ttypeType::FunctionType: {
                ASR::FunctionType_t* a2 = ASR::down_cast<ASR::FunctionType_t>(a);
                ASR::FunctionType_t* b2 = ASR::down_cast<ASR::FunctionType_t>(b);

                ASR::Function_t* left_func = const_cast<ASR::Function_t*>(ASRUtils::get_function_from_expr(a_expr));
                ASR::Function_t* right_func = const_cast<ASR::Function_t*>(ASRUtils::get_function_from_expr(b_expr));

                LCOMPILERS_ASSERT(left_func == nullptr || left_func->n_args == a2->n_arg_types);
                LCOMPILERS_ASSERT(right_func == nullptr || right_func->n_args == b2->n_arg_types);
                if (left_func == nullptr || right_func == nullptr
                    || left_func->n_args != a2->n_arg_types
                    || right_func->n_args != b2->n_arg_types) {
                    return types_equal(a, b, nullptr, nullptr, true);
                }

                if( a2->n_arg_types != b2->n_arg_types ||
                    (a2->m_return_var_type != nullptr && b2->m_return_var_type == nullptr) ||
                    (a2->m_return_var_type == nullptr && b2->m_return_var_type != nullptr) ) {
                    return false;
                }
                for( size_t i = 0; i < a2->n_arg_types; i++ ) {
                    if( !types_equal_with_substitution(a2->m_arg_types[i], b2->m_arg_types[i], subs, left_func->m_args[i], right_func->m_args[i], true) ) {
                        return false;
                    }
                }
                if( !types_equal_with_substitution(a2->m_return_var_type, b2->m_return_var_type, subs, left_func->m_return_var, right_func->m_return_var, true) ) {
                    return false;
                }
                return true;
            }
            default : return false;
        }
    }
    return false;
}

bool check_equal_type(ASR::ttype_t* x, ASR::ttype_t* y, ASR::expr_t* x_expr, ASR::expr_t* y_expr, bool check_for_dimensions) {
    ASR::ttype_t *x_underlying, *y_underlying;
    x_underlying = nullptr;
    y_underlying = nullptr;
    if( ASR::is_a<ASR::EnumType_t>(*x) ) {
        ASR::EnumType_t *x_enum = ASR::down_cast<ASR::EnumType_t>(x);
        ASR::Enum_t *x_enum_type = ASR::down_cast<ASR::Enum_t>(
            ASRUtils::symbol_get_past_external(x_enum->m_enum_type));
        x_underlying = x_enum_type->m_type;
    }
    if( ASR::is_a<ASR::EnumType_t>(*y) ) {
        ASR::EnumType_t *y_enum = ASR::down_cast<ASR::EnumType_t>(y);
        ASR::Enum_t *y_enum_type = ASR::down_cast<ASR::Enum_t>(
            ASRUtils::symbol_get_past_external(y_enum->m_enum_type));
        y_underlying = y_enum_type->m_type;
    }
    if( x_underlying || y_underlying ) {
        if( x_underlying ) {
            x = x_underlying;
        }
        if( y_underlying ) {
            y = y_underlying;
        }
        return check_equal_type(x, y, x_expr, y_expr);
    }
    if( ASR::is_a<ASR::Pointer_t>(*x) ||
        ASR::is_a<ASR::Pointer_t>(*y) ) {
        x = ASRUtils::type_get_past_pointer(x);
        y = ASRUtils::type_get_past_pointer(y);
        return check_equal_type(x, y, x_expr, y_expr);
    } else if( ASR::is_a<ASR::Allocatable_t>(*x) ||
               ASR::is_a<ASR::Allocatable_t>(*y) ) {
        x = ASRUtils::type_get_past_allocatable(x);
        y = ASRUtils::type_get_past_allocatable(y);
        return check_equal_type(x, y, x_expr, y_expr);
    } else if (ASR::is_a<ASR::List_t>(*x) && ASR::is_a<ASR::List_t>(*y)) {
        x = ASR::down_cast<ASR::List_t>(x)->m_type;
        y = ASR::down_cast<ASR::List_t>(y)->m_type;
        return check_equal_type(x, y, x_expr, y_expr);
    } else if (ASR::is_a<ASR::Set_t>(*x) && ASR::is_a<ASR::Set_t>(*y)) {
        x = ASR::down_cast<ASR::Set_t>(x)->m_type;
        y = ASR::down_cast<ASR::Set_t>(y)->m_type;
        return check_equal_type(x, y, x_expr, y_expr);
    } else if (ASR::is_a<ASR::Dict_t>(*x) && ASR::is_a<ASR::Dict_t>(*y)) {
        ASR::ttype_t *x_key_type = ASR::down_cast<ASR::Dict_t>(x)->m_key_type;
        ASR::ttype_t *y_key_type = ASR::down_cast<ASR::Dict_t>(y)->m_key_type;
        ASR::ttype_t *x_value_type = ASR::down_cast<ASR::Dict_t>(x)->m_value_type;
        ASR::ttype_t *y_value_type = ASR::down_cast<ASR::Dict_t>(y)->m_value_type;
        return (check_equal_type(x_key_type, y_key_type, nullptr, nullptr) &&
                check_equal_type(x_value_type, y_value_type, nullptr, nullptr));
    } else if (ASR::is_a<ASR::Tuple_t>(*x) && ASR::is_a<ASR::Tuple_t>(*y)) {
        ASR::Tuple_t *a = ASR::down_cast<ASR::Tuple_t>(x);
        ASR::Tuple_t *b = ASR::down_cast<ASR::Tuple_t>(y);
        if(a->n_type != b->n_type) {
            return false;
        }
        bool result = true;
        for (size_t i=0; i<a->n_type; i++) {
            result = result && check_equal_type(a->m_type[i], b->m_type[i], nullptr, nullptr);
            if (!result) {
                return false;
            }
        }
        return result;
    } else if (ASR::is_a<ASR::TypeParameter_t>(*x) && ASR::is_a<ASR::TypeParameter_t>(*y)) {
        ASR::TypeParameter_t* left_tp = ASR::down_cast<ASR::TypeParameter_t>(x);
        ASR::TypeParameter_t* right_tp = ASR::down_cast<ASR::TypeParameter_t>(y);
        std::string left_param = left_tp->m_param;
        std::string right_param = right_tp->m_param;
        return left_param.compare(right_param) == 0;
    } else if (ASR::is_a<ASR::FunctionType_t>(*x) && ASR::is_a<ASR::FunctionType_t>(*y)) {
        ASR::FunctionType_t* left_ft = ASR::down_cast<ASR::FunctionType_t>(x);
        ASR::FunctionType_t* right_ft = ASR::down_cast<ASR::FunctionType_t>(y);

        if (x_expr == nullptr || y_expr == nullptr) {
            return types_equal(x, y, nullptr, nullptr, true);
        }

        ASR::Function_t* left_func = const_cast<ASR::Function_t*>(ASRUtils::get_function_from_expr(x_expr));
        ASR::Function_t* right_func = const_cast<ASR::Function_t*>(ASRUtils::get_function_from_expr(y_expr));

        LCOMPILERS_ASSERT(left_func == nullptr || left_func->n_args == left_ft->n_arg_types);
        LCOMPILERS_ASSERT(right_func == nullptr || right_func->n_args == right_ft->n_arg_types);
        if (left_func == nullptr || right_func == nullptr
            || left_func->n_args != left_ft->n_arg_types
            || right_func->n_args != right_ft->n_arg_types) {
            return types_equal(x, y, nullptr, nullptr, true);
        }

        if (left_ft->n_arg_types != right_ft->n_arg_types) {
            return false;
        }
        bool result;
        for (size_t i=0; i<left_ft->n_arg_types; i++) {
            result = check_equal_type(left_ft->m_arg_types[i],
                        right_ft->m_arg_types[i], left_func->m_args[i], right_func->m_args[i]);
            if (!result) return false;
        }
        if (left_ft->m_return_var_type == nullptr &&
                right_ft->m_return_var_type == nullptr) {
                return true;
        } else if (left_ft->m_return_var_type != nullptr &&
                right_ft->m_return_var_type != nullptr) {
                return check_equal_type(left_ft->m_return_var_type,
                        right_ft->m_return_var_type, left_func->m_return_var, right_func->m_return_var);
        }
        return false;
    }

    return types_equal(x, y, x_expr, y_expr, check_for_dimensions);
}

bool check_class_assignment_compatibility(ASR::expr_t* target, ASR::expr_t* value) {
    ASR::ttype_t* tar_ext = ASRUtils::extract_type(ASRUtils::expr_type(target));
    ASR::ttype_t* val_ext = ASRUtils::extract_type(ASRUtils::expr_type(value));
    bool is_class_same = false;
    if (ASR::is_a<ASR::StructType_t>(*tar_ext) && ASR::is_a<ASR::StructType_t>(*val_ext)) {
        ASR::symbol_t* sym_target = ASRUtils::get_struct_sym_from_struct_expr(target);
        sym_target = ASRUtils::symbol_get_past_external(sym_target);
        ASR::symbol_t* sym_value = ASRUtils::get_struct_sym_from_struct_expr(value);
        sym_value = ASRUtils::symbol_get_past_external(sym_value);
        ASR::Struct_t* tar_struct = ASR::down_cast<ASR::Struct_t>(sym_target);
        ASR::Struct_t* val_struct = ASR::down_cast<ASR::Struct_t>(sym_value);
        bool tar_is_upoly = tar_struct->m_struct_signature != nullptr &&
            ASR::down_cast<ASR::StructType_t>(
                tar_struct->m_struct_signature)->m_is_unlimited_polymorphic;
        is_class_same = (sym_target == sym_value);
        is_class_same = is_class_same || tar_is_upoly;
        is_class_same = is_class_same || ASRUtils::is_parent(tar_struct, val_struct);
    }
    return is_class_same;
}

bool check_class_assignment_compatibility(ASR::symbol_t* target, ASR::symbol_t* value) {
    target = ASRUtils::symbol_get_past_external(target);
    value = ASRUtils::symbol_get_past_external(value);
    bool is_class_same = false;
    if (ASR::is_a<ASR::Struct_t>(*target) && ASR::is_a<ASR::Struct_t>(*value)) {
        ASR::Struct_t* tar_struct = ASR::down_cast<ASR::Struct_t>(target);
        ASR::Struct_t* val_struct = ASR::down_cast<ASR::Struct_t>(value);
        bool tar_is_upoly = tar_struct->m_struct_signature != nullptr &&
            ASR::down_cast<ASR::StructType_t>(
                tar_struct->m_struct_signature)->m_is_unlimited_polymorphic;
        is_class_same = (target == value)
            || tar_is_upoly
            || ASRUtils::is_parent(tar_struct, val_struct);
    }
    return is_class_same;
}

bool is_elemental(ASR::symbol_t* x) {
    ASR::symbol_t* proc = ASRUtils::symbol_get_past_external(x);
    if (ASR::is_a<ASR::StructMethodDeclaration_t>(*proc)) {
        proc = ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::StructMethodDeclaration_t>(proc)->m_proc);
    }
    if( !ASR::is_a<ASR::Function_t>(*proc) ) {
        return false;
    }
    return ASRUtils::get_FunctionType(
        ASR::down_cast<ASR::Function_t>(proc))->m_elemental;
}

void insert_module_dependency(ASR::symbol_t* a,
    Allocator& al, SetChar& module_dependencies) {
    if( ASR::is_a<ASR::ExternalSymbol_t>(*a) ) {
        ASR::ExternalSymbol_t* a_ext = ASR::down_cast<ASR::ExternalSymbol_t>(a);
        ASR::symbol_t* a_sym_module = ASRUtils::get_asr_owner(a_ext->m_external);
        if( a_sym_module ) {
            while( a_sym_module && !ASR::is_a<ASR::Module_t>(*a_sym_module) ) {
                a_sym_module = ASRUtils::get_asr_owner(a_sym_module);
            }
            if( a_sym_module ) {
                module_dependencies.push_back(al, ASRUtils::symbol_name(a_sym_module));
            }
        }
    }
}

ASR::ttype_t* get_type_parameter(ASR::ttype_t* t) {
    switch (t->type) {
        case ASR::ttypeType::TypeParameter: {
            return t;
        }
        case ASR::ttypeType::List: {
            ASR::List_t *tl = ASR::down_cast<ASR::List_t>(t);
            return get_type_parameter(tl->m_type);
        }
        case ASR::ttypeType::Array: {
            ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(t);
            return get_type_parameter(array_t->m_type);
        }
        default: throw LCompilersException("Cannot get type parameter from this type.");
    }
}

bool set_struct_member_owner_path(Allocator& al,
        ASR::ExternalSymbol_t* e) {
    ASR::symbol_t* struct_t = ASRUtils::get_asr_owner(
        ASRUtils::symbol_get_past_external(e->m_external));
    std::vector<ASR::symbol_t*> path = {struct_t};
    ASR::symbol_t* owner = ASRUtils::get_asr_owner(struct_t);
    while (owner != nullptr && !ASR::is_a<ASR::Module_t>(*owner)) {
        path.push_back(owner);
        owner = ASRUtils::get_asr_owner(owner);
    }
    if (owner == nullptr) {
        // A struct copied into a device kernel lives in that function, and
        // the function is not in a module. The external symbol is placed in
        // the kernel, where the verifier accepts the struct's own name.
        // The name the caller had (`1_<type>` when another symbol hides the
        // type) does not resolve to the struct from the kernel.
        if (struct_t != nullptr) {
            e->m_module_name = s2c(al, ASRUtils::symbol_name(struct_t));
            e->n_scope_names = 0;
            e->m_scope_names = nullptr;
        }
        return false;
    }
    e->m_module_name = s2c(al, ASRUtils::symbol_name(owner));
    e->n_scope_names = path.size();
    e->m_scope_names = al.allocate<char*>(e->n_scope_names);
    for (size_t i = 0; i < e->n_scope_names; i++) {
        e->m_scope_names[i] = s2c(al,
            ASRUtils::symbol_name(path[e->n_scope_names - 1 - i]));
    }
    return true;
}

ASR::symbol_t* make_struct_member_external_symbol(Allocator& al,
        const Location& loc, SymbolTable* scope, const std::string& name,
        ASR::symbol_t* struct_member, const std::string& struct_local_name,
        ASR::accessType access) {
    struct_member = ASRUtils::symbol_get_past_external(struct_member);
    ASR::symbol_t* e = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al,
        loc, scope, s2c(al, name), struct_member, s2c(al, struct_local_name),
        nullptr, 0, s2c(al, ASRUtils::symbol_name(struct_member)), access));
    set_struct_member_owner_path(al, ASR::down_cast<ASR::ExternalSymbol_t>(e));
    return e;
}

ASR::symbol_t* import_struct_instance_member(Allocator& al,
                                                           ASR::symbol_t* struct_member,
                                                           SymbolTable* scope)
{
    struct_member = ASRUtils::symbol_get_past_external(struct_member);
    std::string struct_member_name = ASRUtils::symbol_name(struct_member);

    ASR::symbol_t* struct_t = ASRUtils::get_asr_owner(struct_member);
    // A parent component is the parent type itself; one declared in a
    // program, a block or the global scope cannot be imported from and is
    // referenced directly.
    if (ASR::is_a<ASR::Struct_t>(*struct_member) && (struct_t == nullptr ||
            ASR::is_a<ASR::Program_t>(*struct_t) ||
            ASR::is_a<ASR::Block_t>(*struct_t))) {
        return struct_member;
    }
    std::string struct_t_name = ASRUtils::symbol_name(struct_t);

    std::string struct_external_symbol_name = struct_t_name;

    if (ASRUtils::symbol_get_past_external(scope->resolve_symbol(struct_t_name)) != struct_t) {
        ASR::symbol_t* struct_t_module = ASRUtils::get_asr_owner(
                                            ASRUtils::symbol_get_past_external(struct_t));
        LCOMPILERS_ASSERT(struct_t_module != nullptr);

        if (ASR::is_a<ASR::Program_t>(*struct_t_module) ||
                ASR::is_a<ASR::Block_t>(*struct_t_module)) {
            return struct_member;
        }

        SymbolTable* struct_t_import_scope = scope;
        while (struct_t_import_scope->asr_owner == nullptr
               || !(ASR::is_a<ASR::Module_t>(
                       *ASR::down_cast<ASR::symbol_t>(struct_t_import_scope->asr_owner)) ||
                    ASRUtils::is_device_kernel(
                       ASR::down_cast<ASR::symbol_t>(struct_t_import_scope->asr_owner)))) {
            // Outside a module the import stays in the outermost procedure
            // or program. A symbol in the global scope is visible from the
            // modules of the same file too, and their module files could not
            // reference it.
            SymbolTable* parent = struct_t_import_scope->parent;
            if (parent == nullptr || parent->parent == nullptr
                || (parent->asr_owner != nullptr
                    && !ASR::is_a<ASR::symbol_t>(*parent->asr_owner))) {
                break;
            }
            struct_t_import_scope = parent;
        }
        LCOMPILERS_ASSERT(struct_t_import_scope != nullptr);

        if (find_or_name_external_symbol(struct_t_import_scope, struct_t,
                "1_" + struct_t_name, true, struct_external_symbol_name) == nullptr) {
            ASR::symbol_t* struct_external_symbol = ASR::down_cast<ASR::symbol_t>(
                                                        ASR::make_ExternalSymbol_t(al,
                                                                                struct_member->base.loc,
                                                                                struct_t_import_scope,
                                                                                s2c(al, struct_external_symbol_name),
                                                                                struct_t,
                                                                                ASRUtils::symbol_name(struct_t_module),
                                                                                nullptr,
                                                                                0,
                                                                                s2c(al, struct_t_name),
                                                                                ASR::accessType::Public));

            struct_t_import_scope->add_symbol(struct_external_symbol_name, struct_external_symbol);
        }
    }

    // A procedure-pointer component stores this member in its interface
    // when the interface uses it as an array bound (`dimension(me%n)`).
    // The derived type is loaded before that procedure, so the member
    // symbol has to live in the module: that symbol table already exists
    // while the type is read back. A symbol in the procedure does not.
    // It stays private. A public module symbol is imported by `use`, and
    // that import does not keep the component scope, so the next module
    // file cannot resolve the member.
    SymbolTable* member_scope = scope;
    for (SymbolTable* candidate = scope; candidate != nullptr;
            candidate = candidate->parent) {
        if (candidate->asr_owner == nullptr ||
                !ASR::is_a<ASR::symbol_t>(*candidate->asr_owner)) {
            continue;
        }
        ASR::symbol_t* owner = ASR::down_cast<ASR::symbol_t>(candidate->asr_owner);
        if (ASR::is_a<ASR::Module_t>(*owner) || ASRUtils::is_device_kernel(owner)) {
            member_scope = candidate;
            break;
        }
    }

    // The type and the component are not a unique name. Several procedures
    // of one module, including the procedures of a template, may each
    // declare a type of that name. The procedure is part of the name then,
    // so each component keeps its own symbol. A type of the template itself
    // keeps the short name. A specialised procedure finds the symbol in the
    // module and retargets it at its own copy of the type.
    std::string owner_prefix;
    bool declared_in_procedure = false;
    {
        std::vector<std::string> owners;
        for (ASR::symbol_t* owner = ASRUtils::get_asr_owner(struct_t);
                owner != nullptr && !ASR::is_a<ASR::Module_t>(*owner)
                && !ASRUtils::is_device_kernel(owner);
                owner = ASRUtils::get_asr_owner(owner)) {
            if (ASR::is_a<ASR::Function_t>(*owner) || ASR::is_a<ASR::Program_t>(*owner)
                    || ASR::is_a<ASR::Block_t>(*owner)
                    || ASR::is_a<ASR::AssociateBlock_t>(*owner)) {
                declared_in_procedure = true;
                owners.push_back(ASRUtils::symbol_name(owner));
            } else if (ASR::is_a<ASR::Template_t>(*owner)) {
                owners.push_back(ASRUtils::symbol_name(owner));
            }
        }
        if (declared_in_procedure) {
            for (size_t i = owners.size(); i > 0; i--) {
                owner_prefix += owners[i - 1] + "_";
            }
        }
    }
    std::string base_member_name =
        "1_" + owner_prefix + struct_t_name + "_" + struct_member_name;
    std::string struct_member_external_symbol_name;
    if (ASR::symbol_t* existing = find_or_name_external_symbol(
            member_scope, struct_member, base_member_name, false,
            struct_member_external_symbol_name)) {
        return existing;
    }
    ASR::symbol_t* struct_member_external_symbol = make_struct_member_external_symbol(
        al, struct_member->base.loc, member_scope, struct_member_external_symbol_name,
        struct_member, struct_external_symbol_name, ASR::accessType::Private);
    member_scope->add_symbol(struct_member_external_symbol_name, struct_member_external_symbol);

    return struct_member_external_symbol;
}

ASR::symbol_t* import_enum_member(Allocator& al, ASR::symbol_t* v,
    SymbolTable* scope) {
    v = ASRUtils::symbol_get_past_external(v);
    ASR::symbol_t* enum_t = ASRUtils::get_asr_owner(v);
    std::string v_name = ASRUtils::symbol_name(v);
    std::string enum_t_name = ASRUtils::symbol_name(enum_t);
    std::string enum_ext_name = enum_t_name;
    if( scope->resolve_symbol(enum_t_name) != enum_t ) {
        enum_ext_name = "1_" + enum_ext_name;
    }
    if( scope->resolve_symbol(enum_ext_name) == nullptr ) {
        ASR::symbol_t* enum_t_module = ASRUtils::get_asr_owner(
            ASRUtils::symbol_get_past_external(enum_t));
        LCOMPILERS_ASSERT(enum_t_module != nullptr);
        SymbolTable* import_enum_t_scope = scope;
        while( import_enum_t_scope->asr_owner == nullptr ||
               !ASR::is_a<ASR::Module_t>(*ASR::down_cast<ASR::symbol_t>(
                import_enum_t_scope->asr_owner)) ) {
            import_enum_t_scope = import_enum_t_scope->parent;
        }
        LCOMPILERS_ASSERT(import_enum_t_scope != nullptr);
        ASR::symbol_t* enum_ext = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al,
                                    v->base.loc, import_enum_t_scope, s2c(al, enum_ext_name), enum_t,
                                    ASRUtils::symbol_name(enum_t_module),
                                    nullptr, 0, s2c(al, enum_t_name), ASR::accessType::Public));
        import_enum_t_scope->add_symbol(enum_ext_name, enum_ext);
    }
    std::string v_ext_name = "1_" + enum_t_name + "_" + v_name;
    if( scope->get_symbol(v_ext_name) == nullptr ) {
        ASR::symbol_t* v_ext = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al,
                                    v->base.loc, scope, s2c(al, v_ext_name), ASRUtils::symbol_get_past_external(v),
                                    s2c(al, enum_ext_name), nullptr, 0, s2c(al, v_name), ASR::accessType::Public));
        scope->add_symbol(v_ext_name, v_ext);
    }

    return scope->get_symbol(v_ext_name);
}

ASR::symbol_t* import_struct_type(Allocator& al, ASR::symbol_t* struct_sym,
    SymbolTable* scope) {
    struct_sym = ASRUtils::symbol_get_past_external(struct_sym);
    if (!ASR::is_a<ASR::Struct_t>(*struct_sym)) {
        return struct_sym;
    }
    std::string struct_name = ASRUtils::symbol_name(struct_sym);
    ASR::Struct_t* struct_t = ASR::down_cast<ASR::Struct_t>(struct_sym);
    if (struct_t->m_struct_signature != nullptr &&
        ASR::down_cast<ASR::StructType_t>(
            struct_t->m_struct_signature)->m_is_unlimited_polymorphic) {
        // Unlimited polymorphic is a per-scope synthetic type that cannot
        // be imported as an ExternalSymbol.  Find a local instance in the
        // scope chain or create one so the modfile serializer never writes
        // a dangling symtab reference from the foreign module.
        ASR::symbol_t* local = scope->resolve_symbol(struct_name);
        if (local != nullptr) {
            return local;
        }
        SymbolTable* upt_symtab = al.make_new<SymbolTable>(scope);
        ASR::asr_t* dtype = ASR::make_Struct_t(al, struct_sym->base.loc,
            upt_symtab, s2c(al, struct_name), nullptr, nullptr, 0,
            nullptr, 0, nullptr, 0, ASR::abiType::Source,
            ASR::accessType::Public, false, true, false, nullptr, 0,
            nullptr, nullptr, nullptr, 0, nullptr);
        ASR::symbol_t* new_sym = ASR::down_cast<ASR::symbol_t>(dtype);
        ASR::ttype_t* sig = ASRUtils::make_StructType_t_util(
            al, struct_sym->base.loc, new_sym, true);
        ASR::down_cast<ASR::Struct_t>(new_sym)->m_struct_signature = sig;
        scope->add_symbol(struct_name, new_sym);
        return new_sym;
    }

    // Get the module that owns this struct
    ASR::symbol_t* struct_module = ASRUtils::get_asr_owner(struct_sym);
    if (struct_module == nullptr) {
        return struct_sym;
    }

    // Get the module symtab for the target scope
    SymbolTable* target_module_scope = scope;
    while (target_module_scope->asr_owner == nullptr ||
           !ASR::is_a<ASR::Module_t>(*ASR::down_cast<ASR::symbol_t>(target_module_scope->asr_owner))) {
        target_module_scope = target_module_scope->parent;
        if (target_module_scope == nullptr || target_module_scope->asr_owner == nullptr) {
            return struct_sym;
        }
        if (!ASR::is_a<ASR::symbol_t>(*target_module_scope->asr_owner)) {
            return struct_sym;
        }
    }

    // Check if the struct is from the same module as target scope
    ASR::symbol_t* target_module = ASR::down_cast<ASR::symbol_t>(target_module_scope->asr_owner);
    if (struct_module == target_module) {
        return struct_sym;  // Local symbol, no need to externalize
    }

    // Import under a `1_`-prefixed Private name no user code can spell (reusing
    // any existing import of `struct_sym` in `target_module_scope`, including
    // renamed imports), so the synthetic import never collides with a user
    // declaration of the same name or leaks into downstream modules.
    return import_symbol(al, struct_sym, target_module_scope,
        ASR::accessType::Private, "1_");
}

ASR::expr_t* externalize_struct_refs_in_init(Allocator& al,
    ASR::expr_t* init_expr, SymbolTable* scope) {
    if (init_expr == nullptr) return nullptr;

    if (ASR::is_a<ASR::StructConstant_t>(*init_expr)) {
        ASR::StructConstant_t* sc = ASR::down_cast<ASR::StructConstant_t>(init_expr);
        ASR::symbol_t* ext_sym = import_struct_type(al, sc->m_dt_sym, scope);

        // Recursively process arguments
        Vec<ASR::call_arg_t> new_args;
        new_args.reserve(al, sc->n_args);
        for (size_t i = 0; i < sc->n_args; i++) {
            ASR::call_arg_t arg;
            arg.loc = sc->m_args[i].loc;
            arg.m_value = externalize_struct_refs_in_init(al, sc->m_args[i].m_value, scope);
            arg.m_by_reference = false;
            new_args.push_back(al, arg);
        }

        ASR::ttype_t* new_type = ASRUtils::make_StructType_t_util(al, init_expr->base.loc, ext_sym, true);
        return ASRUtils::EXPR(ASR::make_StructConstant_t(al, init_expr->base.loc,
            ext_sym, new_args.p, new_args.size(), new_type));
    } else if (ASR::is_a<ASR::StructConstructor_t>(*init_expr)) {
        ASR::StructConstructor_t* sc = ASR::down_cast<ASR::StructConstructor_t>(init_expr);
        ASR::symbol_t* ext_sym = import_struct_type(al, sc->m_dt_sym, scope);

        // Recursively process arguments
        Vec<ASR::call_arg_t> new_args;
        new_args.reserve(al, sc->n_args);
        for (size_t i = 0; i < sc->n_args; i++) {
            ASR::call_arg_t arg;
            arg.loc = sc->m_args[i].loc;
            arg.m_value = externalize_struct_refs_in_init(al, sc->m_args[i].m_value, scope);
            arg.m_by_reference = false;
            new_args.push_back(al, arg);
        }

        ASR::ttype_t* new_type = ASRUtils::make_StructType_t_util(al, init_expr->base.loc, ext_sym, true);
        ASR::expr_t* new_value = externalize_struct_refs_in_init(al, sc->m_value, scope);
        return ASRUtils::EXPR(ASR::make_StructConstructor_t(al, init_expr->base.loc,
            ext_sym, new_args.p, new_args.size(), new_type, new_value));
    } else if (ASR::is_a<ASR::PointerNullConstant_t>(*init_expr)) {
        ASR::PointerNullConstant_t* pnc = ASR::down_cast<ASR::PointerNullConstant_t>(init_expr);
        ASR::ttype_t* pnc_type = import_procedure_type(al, pnc->m_type, scope);
        if (pnc->m_var_expr != nullptr) {
            // The var_expr references a type-identity symbol in another scope
            // which may not be accessible from the current scope. Replace it
            // with that symbol as imported or otherwise visible here.
            ASR::symbol_t* struct_sym = ASRUtils::get_struct_sym_from_struct_expr(pnc->m_var_expr);
            if (struct_sym != nullptr) {
                ASR::symbol_t* resolved = ASRUtils::import_type_declaration(
                    al, struct_sym, scope);
                if (resolved != nullptr) {
                    ASR::expr_t* new_var_expr = ASRUtils::EXPR(
                        ASR::make_Var_t(al, init_expr->base.loc, resolved));
                    return ASRUtils::EXPR(ASR::make_PointerNullConstant_t(
                        al, init_expr->base.loc, pnc_type, new_var_expr));
                }
            }
            // If we can't resolve, strip var_expr to avoid scope violations
            return ASRUtils::EXPR(ASR::make_PointerNullConstant_t(
                al, init_expr->base.loc, pnc_type, nullptr));
        } else if (pnc_type != pnc->m_type) {
            return ASRUtils::EXPR(ASR::make_PointerNullConstant_t(
                al, init_expr->base.loc, pnc_type, nullptr));
        }
    } else if (ASR::is_a<ASR::ArrayBroadcast_t>(*init_expr)) {
        ASR::ArrayBroadcast_t* ab = ASR::down_cast<ASR::ArrayBroadcast_t>(init_expr);
        ASR::expr_t* new_array = externalize_struct_refs_in_init(al, ab->m_array, scope);
        ASR::expr_t* new_value = externalize_struct_refs_in_init(al, ab->m_value, scope);
        if (new_array != ab->m_array || new_value != ab->m_value) {
            return ASRUtils::EXPR(ASR::make_ArrayBroadcast_t(al, init_expr->base.loc,
                new_array, ab->m_shape, ab->m_type, new_value));
        }
    } else if (ASR::is_a<ASR::ArrayConstant_t>(*init_expr)) {
        ASR::ArrayConstant_t* ac = ASR::down_cast<ASR::ArrayConstant_t>(init_expr);
        if (ASRUtils::array_constant_stores_expr_ptrs(ac->m_type) &&
                ac->m_data != nullptr && ac->m_n_data > 0) {
            int64_t n = ac->m_n_data / static_cast<int64_t>(sizeof(ASR::expr_t*));
            ASR::expr_t** data = static_cast<ASR::expr_t**>(ac->m_data);
            bool changed = false;
            Vec<ASR::expr_t*> copied;
            copied.reserve(al, n);
            for (int64_t i = 0; i < n; i++) {
                ASR::expr_t* elem = data[i];
                if (elem != nullptr) {
                    ASR::expr_t* ext = externalize_struct_refs_in_init(al, elem, scope);
                    if (ext != elem) {
                        changed = true;
                        elem = ext;
                    }
                }
                copied.push_back(al, elem);
            }
            if (changed) {
                ASR::expr_t** fresh = new ASR::expr_t*[n];
                for (int64_t i = 0; i < n; i++) {
                    fresh[i] = copied[i];
                }
                return ASRUtils::EXPR(ASR::make_ArrayConstant_t(
                    al, init_expr->base.loc, ac->m_n_data, fresh, ac->m_type,
                    ac->m_storage_format));
            }
        }
    } else if (ASR::is_a<ASR::ArrayConstructor_t>(*init_expr)) {
        ASR::ArrayConstructor_t* ac = ASR::down_cast<ASR::ArrayConstructor_t>(init_expr);
        Vec<ASR::expr_t*> new_args;
        new_args.reserve(al, ac->n_args);
        bool changed = false;
        for (size_t i = 0; i < ac->n_args; i++) {
            ASR::expr_t* na = externalize_struct_refs_in_init(al, ac->m_args[i], scope);
            if (na != ac->m_args[i]) changed = true;
            new_args.push_back(al, na);
        }
        ASR::expr_t* new_value = externalize_struct_refs_in_init(al, ac->m_value, scope);
        if (changed || new_value != ac->m_value) {
            return ASRUtils::EXPR(ASR::make_ArrayConstructor_t(al, init_expr->base.loc,
                new_args.p, new_args.size(), ac->m_type, new_value, ac->m_storage_format, ac->m_struct_var));
        }
    } else if (ASR::is_a<ASR::Var_t>(*init_expr)) {
        ASR::Var_t* var = ASR::down_cast<ASR::Var_t>(init_expr);
        if (var->m_v != nullptr && !is_named_from(var->m_v, scope)) {
            ASR::symbol_t* imported = import_symbol(al, var->m_v, scope,
                ASR::accessType::Private, "1_");
            if (imported != var->m_v) {
                return ASRUtils::EXPR(ASR::make_Var_t(al, init_expr->base.loc, imported));
            }
        }
    } else if (ASR::is_a<ASR::FunctionPointerCast_t>(*init_expr)) {
        ASR::FunctionPointerCast_t* fpc = ASR::down_cast<ASR::FunctionPointerCast_t>(init_expr);
        ASR::expr_t* new_arg = externalize_struct_refs_in_init(al, fpc->m_arg, scope);
        ASR::symbol_t* new_to = fpc->m_to;
        if (new_to != nullptr && !is_named_from(new_to, scope)) {
            new_to = import_symbol(al, new_to, scope, ASR::accessType::Private, "1_");
        }
        ASR::ttype_t* new_type = import_procedure_type(al, fpc->m_type, scope);
        ASR::expr_t* new_value = externalize_struct_refs_in_init(al, fpc->m_value, scope);
        if (new_arg != fpc->m_arg || new_to != fpc->m_to
                || new_type != fpc->m_type || new_value != fpc->m_value) {
            return ASRUtils::EXPR(ASR::make_FunctionPointerCast_t(al, init_expr->base.loc,
                new_arg, new_to, new_type, new_value));
        }
    }

    // For other expression types, return as-is (they don't contain struct references in their construction)
    return init_expr;
}

ASR::asr_t* make_FunctionType_t_util(Allocator &al,
    const Location &a_loc, ASR::expr_t** a_args, size_t n_args,
    ASR::expr_t* a_return_var, ASR::abiType a_abi, ASR::deftypeType a_deftype,
    char* a_bindc_name, bool a_elemental, bool a_pure, bool a_module, bool a_inline,
    bool a_static,
    ASR::symbol_t** a_restrictions, size_t n_restrictions, bool a_is_restriction, SymbolTable* current_scope,
    ASR::exec_spaceType a_exec_space) {
    Vec<ASR::ttype_t*> arg_types;
    arg_types.reserve(al, n_args);
    ReplaceWithFunctionParamVisitor replacer(al, a_args, n_args);
    for( size_t i = 0; i < n_args; i++ ) {
        // We need to substitute all direct argument variable references with
        // FunctionParam.
        ASR::ttype_t *t = replacer.replace_args_with_FunctionParam(
                            expr_type(a_args[i]), current_scope);
        arg_types.push_back(al, t);
    }
    ASR::ttype_t* return_var_type = nullptr;
    if( a_return_var ) {
        return_var_type = replacer.replace_args_with_FunctionParam(
                            ASRUtils::expr_type(a_return_var), current_scope);
    }

    LCOMPILERS_ASSERT(arg_types.size() == n_args);
    return ASR::make_FunctionType_t(
        al, a_loc, arg_types.p, arg_types.size(), return_var_type, a_abi, a_deftype,
        a_bindc_name, a_elemental, a_pure, a_module, a_inline,
        a_static, a_restrictions, n_restrictions,
        a_is_restriction, a_exec_space);
}

ASR::asr_t* make_Function_t_util(Allocator& al, const Location& loc,
    SymbolTable* m_symtab, char* m_name, char** m_dependencies, size_t n_dependencies,
    ASR::expr_t** a_args, size_t n_args, ASR::stmt_t** m_body, size_t n_body,
    ASR::expr_t* m_return_var, ASR::abiType m_abi, ASR::accessType m_access,
    ASR::deftypeType m_deftype, char* m_bindc_name, bool m_elemental, bool m_pure,
    bool m_module, bool m_inline, bool m_static,
    ASR::symbol_t** m_restrictions, size_t n_restrictions, bool m_is_restriction,
    bool m_deterministic, bool m_side_effect_free, char *m_c_header, Location* m_start_name,
    Location* m_end_name,
    ASR::exec_spaceType m_exec_space) {
    ASR::ttype_t* func_type = ASRUtils::TYPE(ASRUtils::make_FunctionType_t_util(
        al, loc, a_args, n_args, m_return_var, m_abi, m_deftype, m_bindc_name,
        m_elemental, m_pure, m_module, m_inline, m_static,
        m_restrictions, n_restrictions, m_is_restriction, m_symtab, m_exec_space));
    return ASR::make_Function_t(
        al, loc, m_symtab, m_name, func_type, m_dependencies, n_dependencies,
        a_args, n_args, m_body, n_body, m_return_var, m_access, m_deterministic,
        m_side_effect_free, m_c_header, nullptr, nullptr, m_start_name,
        m_end_name);
}

void cast_to_wider_kind(Allocator& al, ASR::expr_t*& a, ASR::expr_t*& b) {
    ASR::ttype_t* a_type = ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(a));
    ASR::ttype_t* b_type = ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(b));
    if( !ASRUtils::is_integer(*a_type) || !ASRUtils::is_integer(*b_type) ) {
        return;
    }
    int a_kind = ASRUtils::extract_kind_from_ttype_t(a_type);
    int b_kind = ASRUtils::extract_kind_from_ttype_t(b_type);
    if( a_kind < b_kind ) {
        a = ASRUtils::EXPR(ASRUtils::make_Cast_t_value(al, a->base.loc, a,
            ASR::cast_kindType::IntegerToInteger, b_type));
    } else if( b_kind < a_kind ) {
        b = ASRUtils::EXPR(ASRUtils::make_Cast_t_value(al, b->base.loc, b,
            ASR::cast_kindType::IntegerToInteger, a_type));
    }
}

ASR::expr_t* compute_length_from_start_end(Allocator& al, ASR::expr_t* start, ASR::expr_t* end) {
    ASR::expr_t* start_value = nullptr;
    ASR::expr_t* end_value = nullptr;
    if (start != nullptr) {
        start_value = ASRUtils::expr_value(start);
    }
    if (end != nullptr) {
        end_value = ASRUtils::expr_value(end);
    }

    // If both start and end have compile time values
    // then length can be computed easily by extracting
    // compile time values of end and start.
    int64_t start_int = -1, end_int = -1;
    if( start_value && end_value &&
        ASRUtils::extract_int64_from_constant(start_value, start_int) &&
        ASRUtils::extract_int64_from_constant(end_value, end_int) ) {
        int64_t size = 0;
        if (end_int - start_int + 1 > 0) {
            size = end_int - start_int + 1;
        }
        return ASRUtils::make_IntegerConstant_util(al, start->base.loc,
                              size,
                              ASRUtils::expr_type(start));
    }

    // If start has a compile time value and
    // end is a variable then length can be
    // simplified by computing 1 - start as a constant
    // and then analysing the end expression.
    if( start_value && !end_value &&
        ASRUtils::extract_int64_from_constant(start_value, start_int) ) {
        int64_t remaining_portion = 1 - start_int;

        // If 1 - start is 0 then length is clearly the
        // end expression.
        if( remaining_portion == 0 ) {
            return end;
        }

        // If end is a binary expression of Add, Sub
        // type.
        if( ASR::is_a<ASR::IntegerBinOp_t>(*end) ) {
            ASR::IntegerBinOp_t* end_binop = ASR::down_cast<ASR::IntegerBinOp_t>(end);
            if( end_binop->m_op == ASR::binopType::Add ||
                end_binop->m_op == ASR::binopType::Sub) {
                ASR::expr_t* end_left = end_binop->m_left;
                ASR::expr_t* end_right = end_binop->m_right;
                ASR::expr_t* end_leftv = ASRUtils::expr_value(end_left);
                ASR::expr_t* end_rightv = ASRUtils::expr_value(end_right);
                int64_t el_int = -1, er_int = -1;
                if( end_leftv && ASRUtils::extract_int64_from_constant(end_leftv, el_int) ) {
                    // If left part of end is a compile time constant
                    // then it can be merged with 1 - start.
                    remaining_portion += el_int;

                    // If 1 - start + end_left is 0
                    // and end is an addition operation
                    // then clearly end_right is the length.
                    if( remaining_portion == 0 &&
                        end_binop->m_op == ASR::binopType::Add ) {
                        return end_right;
                    }

                    // In all other cases the length would be (1 - start + end_left) endop end_right
                    // endop is the operation of end expression and 1 - start + end_left is a constant.
                    ASR::expr_t* remaining_expr = ASRUtils::make_IntegerConstant_util(al,
                                                    end->base.loc, remaining_portion,
                                                    ASRUtils::expr_type(end));
                    return ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, end->base.loc, remaining_expr,
                                end_binop->m_op, end_right, end_binop->m_type, end_binop->m_value));
                } else if( end_rightv && ASRUtils::extract_int64_from_constant(end_rightv, er_int) ) {
                    // If right part of end is a compile time constant
                    // then it can be merged with 1 - start. The sign
                    // of end_right depends on the operation in
                    // end expression.
                    if( end_binop->m_op == ASR::binopType::Sub ) {
                        er_int = -er_int;
                    }
                    remaining_portion += er_int;

                    // If (1 - start endop end_right) is 0
                    // then clearly end_left is the length expression.
                    if( remaining_portion == 0 ) {
                        return end_left;
                    }

                    // Otherwise, length is end_left Add (1 - start endop end_right)
                    // where endop is the operation in end expression and
                    // (1 - start endop end_right) is a compile time constant.
                    ASR::expr_t* remaining_expr = ASRUtils::make_IntegerConstant_util(al,
                                                    end->base.loc, remaining_portion,
                                                    ASRUtils::expr_type(end));
                    return ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, end->base.loc, end_left,
                                ASR::binopType::Add, remaining_expr, end_binop->m_type, end_binop->m_value));
                }
            }
        }

        // If start is a variable and end is a compile time constant
        // then compute (end + 1) as a constant and then return
        // (end + 1) - start as the length expression.
        if( !start_value && end_value && ASRUtils::extract_int64_from_constant(end_value, end_int) ) {
            int64_t remaining_portion = end_int + 1;
            ASR::expr_t* remaining_expr = ASRUtils::make_IntegerConstant_util(al,
                                                end->base.loc, remaining_portion,
                                                ASRUtils::expr_type(end));
            return ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, end->base.loc, remaining_expr,
                        ASR::binopType::Sub, start, ASRUtils::expr_type(end), nullptr));
        }

        // For all the other cases
        ASR::expr_t* remaining_expr = ASRUtils::make_IntegerConstant_util(al,
                                                end->base.loc, remaining_portion,
                                                ASRUtils::expr_type(end));
        return ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, end->base.loc, end,
                    ASR::binopType::Add, remaining_expr, ASRUtils::expr_type(end),
                    nullptr));
    }

    cast_to_wider_kind(al, start, end);
    ASR::expr_t* diff = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, end->base.loc, end,
                                       ASR::binopType::Sub, start, ASRUtils::expr_type(end),
                                       nullptr));
    ASR::expr_t *constant_one = ASRUtils::make_IntegerConstant_util(
                                            al, diff->base.loc, 1, ASRUtils::expr_type(diff));
    return ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, end->base.loc, diff,
                          ASR::binopType::Add, constant_one, ASRUtils::expr_type(end),
                          nullptr));
}

ASR::expr_t* compute_length_from_start_end_step(Allocator& al,
        ASR::expr_t* start, ASR::expr_t* end, ASR::expr_t* step) {
    if( start == nullptr || end == nullptr ) {
        return compute_length_from_start_end(al, start, end);
    }
    int64_t step_int = 1;
    bool step_is_known = true;
    if( step != nullptr ) {
        ASR::expr_t* step_value = ASRUtils::expr_value(step);
        step_is_known = step_value != nullptr &&
            ASRUtils::extract_int64_from_constant(step_value, step_int);
    }
    if( step_is_known && step_int == 1 ) {
        return compute_length_from_start_end(al, start, end);
    }
    ASR::ttype_t* int_type = ASRUtils::expr_type(end);
    if( step_is_known && step_int == 0 ) {
        // A zero step is not a valid section. Nothing can be computed from it,
        // so give it no elements rather than an extent that is not a constant,
        // which later phases require for a section with constant bounds.
        return ASRUtils::make_IntegerConstant_util(al, end->base.loc,
            0, int_type);
    } else if( step_is_known ) {
        ASR::expr_t* start_value = ASRUtils::expr_value(start);
        ASR::expr_t* end_value = ASRUtils::expr_value(end);
        int64_t start_int = 0, end_int = 0;
        if( start_value != nullptr && end_value != nullptr &&
            ASRUtils::extract_int64_from_constant(start_value, start_int) &&
            ASRUtils::extract_int64_from_constant(end_value, end_int) ) {
            int64_t size = (end_int - start_int + step_int) / step_int;
            if( size < 0 ) {
                size = 0;
            }
            return ASRUtils::make_IntegerConstant_util(al, end->base.loc,
                size, int_type);
        }
    }
    ASR::expr_t* end_minus_start = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(
        al, end->base.loc, end, ASR::binopType::Sub, start, int_type, nullptr));
    ASR::expr_t* plus_step = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(
        al, end->base.loc, end_minus_start, ASR::binopType::Add, step, int_type,
        nullptr));
    return ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, end->base.loc, plus_step,
        ASR::binopType::Div, step, int_type, nullptr));
}

bool is_pass_array_by_data_possible(ASR::Function_t* x, std::vector<size_t>& v) {
    // bind(C) procedures keep their C interface
    if (ASRUtils::get_FunctionType(x)->m_abi == ASR::abiType::BindC) {
        return false;
    }
    // BindPython interfaces already pass array by data pointer so we don't need to track
    // them and use extra variables for their dimensional information. Only those functions
    // need to be tracked which by default pass arrays by using descriptors.
    if (ASRUtils::get_FunctionType(x)->m_abi == ASR::abiType::BindPython
        && (ASRUtils::is_declaration_deftype(ASRUtils::get_FunctionType(x)->m_deftype)
            || ASRUtils::get_FunctionType(x)->m_bindc_name)) {
        return false;
    }

    ASR::ttype_t* typei = nullptr;
    ASR::dimension_t* dims = nullptr;
    for( size_t i = 0; i < x->n_args; i++ ) {
        typei = ASRUtils::expr_type(x->m_args[i]);
        if (ASR::is_a<ASR::Array_t>(*typei)) {
            ASR::Array_t* arr_type = ASR::down_cast<ASR::Array_t>(typei);
            if (arr_type->m_physical_type == ASR::array_physical_typeType::AssumedRankArray) return false;
        }
        ASR::Var_t* arg_Var = ASR::down_cast<ASR::Var_t>(x->m_args[i]);
        if( !ASR::is_a<ASR::Variable_t>(*arg_Var->m_v) ) {
            continue;
        }
        ASR::Variable_t* argi = ASRUtils::EXPR2VAR(x->m_args[i]);
        if( ASRUtils::has_ignore_tkr(argi) ) {
            return false;
        }
        ASR::ttype_t* typei_noarray = ASRUtils::type_get_past_array(typei);
        if( ASRUtils::is_class_type(typei_noarray) ||
            ASR::is_a<ASR::FunctionType_t>(*typei_noarray) ) {
            continue ;
        }
        int n_dims = checked_integer_cast<int>(
            ASRUtils::extract_dimensions_from_ttype(typei, dims));
        if( ASR::is_a<ASR::Pointer_t>(*argi->m_type) ) {
            return false;
        }
        // A coarray dummy is reached on other images through the storage of
        // its actual argument, which must not be replaced by a copy.
        if( argi->n_codims > 0 ) {
            continue;
        }

        // The following if check determines whether the i-th argument
        // can be called by just passing the data pointer and
        // dimensional information spearately via extra arguments.
        // Only descriptor arguments qualify: assumed-size and bind(C)
        // arrays (UnboundedPointerArray, PointerArray) are already passed
        // as a bare data pointer and carry no dimension info by design.
        ASR::array_physical_typeType phys_type = ASR::array_physical_typeType::DescriptorArray;
        if (ASR::is_a<ASR::Array_t>(*ASRUtils::type_get_past_allocatable_pointer(argi->m_type))) {
            phys_type = ASR::down_cast<ASR::Array_t>(
                ASRUtils::type_get_past_allocatable_pointer(argi->m_type))->m_physical_type;
        }
        if( n_dims > 0 && ASRUtils::is_dimension_empty(dims, n_dims) &&
            phys_type == ASR::array_physical_typeType::DescriptorArray &&
            (argi->m_intent == ASRUtils::intent_in ||
             argi->m_intent == ASRUtils::intent_out ||
             argi->m_intent == ASRUtils::intent_inout) &&
            !ASR::is_a<ASR::Allocatable_t>(*argi->m_type) &&
            !ASR::is_a<ASR::StructType_t>(*argi->m_type) &&
            !ASRUtils::is_class_type(ASRUtils::type_get_past_array(argi->m_type)) &&
            !ASR::is_a<ASR::String_t>(*argi->m_type) &&
            !argi->m_target_attr &&
            argi->m_presence != ASR::presenceType::Optional) {
            v.push_back(i);
        }
    }
    return v.size() > 0;
}

ASR::ttype_t* get_union_type(Allocator &al, const Location &loc, ASR::symbol_t* union_sym) {
    Vec<ASR::ttype_t *> member_type_vec;
    member_type_vec.reserve(al, 1);
    ASR::Union_t* union_sym_ = ASR::down_cast<ASR::Union_t>(union_sym);
    for (size_t i=0;i<union_sym_->n_members;i++) {
        ASR::symbol_t* member_sym = union_sym_->m_symtab->resolve_symbol(union_sym_->m_members[i]);
        ASR::Variable_t* member_var = ASR::down_cast<ASR::Variable_t>(member_sym);
        member_type_vec.push_back(al, member_var->m_type);
    }
    return ASRUtils::TYPE(ASR::make_UnionType_t(al, loc, member_type_vec.p, member_type_vec.n));
}

void set_enum_value_type(ASR::enumtypeType &enum_value_type,
        SymbolTable *scope) {
    int8_t IntegerConsecutiveFromZero = 1;
    int8_t IntegerNotUnique = 0;
    int8_t IntegerUnique = 1;
    std::map<int64_t, int64_t> value2count;
    for( auto sym: scope->get_scope() ) {
        ASR::Variable_t* member_var = ASR::down_cast<ASR::Variable_t>(sym.second);
        ASR::expr_t* value = ASRUtils::expr_value(member_var->m_symbolic_value);
        int64_t value_int64 = -1;
        ASRUtils::extract_value(value, value_int64);
        if( value2count.find(value_int64) == value2count.end() ) {
            value2count[value_int64] = 0;
        }
        value2count[value_int64] += 1;
    }
    int64_t prev = -1;
    for( auto itr: value2count ) {
        if( itr.second > 1 ) {
            IntegerNotUnique = 1;
            IntegerUnique = 0;
            IntegerConsecutiveFromZero = 0;
            break ;
        }
        if( itr.first - prev != 1 ) {
            IntegerConsecutiveFromZero = 0;
        }
        prev = itr.first;
    }
    if( IntegerConsecutiveFromZero ) {
        if( value2count.find(0) == value2count.end() ) {
            IntegerConsecutiveFromZero = 0;
            IntegerUnique = 1;
        } else {
            IntegerUnique = 0;
        }
    }
    LCOMPILERS_ASSERT(IntegerConsecutiveFromZero + IntegerNotUnique + IntegerUnique == 1);
    if( IntegerConsecutiveFromZero ) {
        enum_value_type = ASR::enumtypeType::IntegerConsecutiveFromZero;
    } else if( IntegerNotUnique ) {
        enum_value_type = ASR::enumtypeType::IntegerNotUnique;
    } else if( IntegerUnique ) {
        enum_value_type = ASR::enumtypeType::IntegerUnique;
    }
}

void collect_variable_dependencies(Allocator& al, SetChar& deps_vec,
    ASR::ttype_t* type, ASR::expr_t* init_expr,
    ASR::expr_t* value, std::string current_name) {
    ASRUtils::CollectIdentifiersFromASRExpression collector(al, deps_vec, current_name);
    if( init_expr ) {
        collector.visit_expr(*init_expr);
    }
    if( value ) {
        collector.visit_expr(*value);
    }
    if( type ) {
        collector.visit_ttype(*type);
    }
}

int KMP_string_match(std::string &s_var, std::string &sub) {
    int str_len = checked_integer_cast<int>(s_var.size());
    int sub_len = checked_integer_cast<int>(sub.size());
    bool flag = 0;
    int res = -1;
    std::vector<int> lps(sub_len, 0);
    if (str_len == 0 || sub_len == 0) {
        res = (!sub_len || (sub_len == str_len))? 0: -1;
    } else {
        for(int i = 1, len = 0; i < sub_len;) {
            if (sub[i] == sub[len]) {
                lps[i++] = ++len;
            } else {
                if (len != 0) {
                    len = lps[len - 1];
                } else {
                    lps[i++] = 0;
                }
            }
        }
        for (int i = 0, j = 0; (str_len - i) >= (sub_len - j) && !flag;) {
            if (sub[j] == s_var[i]) {
                j++, i++;
            }
            if (j == sub_len) {
                res = i - j;
                flag = 1;
                j = lps[j - 1];
            } else if (i < str_len && sub[j] != s_var[i]) {
                if (j != 0) {
                    j = lps[j - 1];
                } else {
                    i = i + 1;
                }
            }
        }
    }
    return res;
}

int KMP_string_match_count(std::string &s_var, std::string &sub) {
    int str_len = checked_integer_cast<int>(s_var.size());
    int sub_len = checked_integer_cast<int>(sub.size());
    int count = 0;
    std::vector<int> lps(sub_len, 0);
    if (sub_len == 0) {
        count = str_len + 1;
    } else {
        for(int i = 1, len = 0; i < sub_len;) {
            if (sub[i] == sub[len]) {
                lps[i++] = ++len;
            } else {
                if (len != 0) {
                    len = lps[len - 1];
                } else {
                    lps[i++] = 0;
                }
            }
        }
        for (int i = 0, j = 0; (str_len - i) >= (sub_len - j);) {
            if (sub[j] == s_var[i]) {
                j++, i++;
            }
            if (j == sub_len) {
                count++;
                j = lps[j - 1];
            } else if (i < str_len && sub[j] != s_var[i]) {
                if (j != 0) {
                    j = lps[j - 1];
                } else {
                    i = i + 1;
                }
            }
        }
    }
    return count;
}

ASR::dimension_t* duplicate_dimensions(Allocator& al, ASR::dimension_t* m_dims, size_t n_dims) {
    Vec<ASR::dimension_t> dims;
    dims.reserve(al, n_dims);
    ASRUtils::ExprStmtDuplicator expr_duplicator(al);
    for (size_t i = 0; i < n_dims; i++) {
        ASR::expr_t* start = m_dims[i].m_start;
        if( start != nullptr ) {
            start = expr_duplicator.duplicate_expr(start);
        }
        ASR::expr_t* length = m_dims[i].m_length;
        if( length != nullptr ) {
            length = expr_duplicator.duplicate_expr(length);
        }
        ASR::dimension_t t;
        t.loc = m_dims[i].loc;
        t.m_start = start;
        t.m_length = length;
        dims.push_back(al, t);
    }
    return dims.p;
}

bool is_move_alloc_type_compatible(ASR::expr_t* from,
        ASR::expr_t* to) {
    ASR::ttype_t* from_type = extract_type(expr_type(from));
    ASR::ttype_t* to_type = extract_type(expr_type(to));
    if (is_unlimited_polymorphic_type(to_type)) {
        return true;
    }
    if (is_unlimited_polymorphic_type(from_type)) {
        return false;
    }
    bool is_from_struct = ASR::is_a<ASR::StructType_t>(*from_type);
    bool is_to_struct = ASR::is_a<ASR::StructType_t>(*to_type);
    if (is_from_struct != is_to_struct) {
        return false;
    }
    if (!is_to_struct) {
        return check_equal_type(to_type, from_type, to, from);
    }
    if (is_class_type(to_type)) {
        return check_class_assignment_compatibility(to, from);
    }
    ASR::symbol_t* from_sym = symbol_get_past_external(
        get_struct_sym_from_struct_expr(from));
    ASR::symbol_t* to_sym = symbol_get_past_external(
        get_struct_sym_from_struct_expr(to));
    if (ASR::is_a<ASR::Struct_t>(*from_sym) && ASR::is_a<ASR::Struct_t>(*to_sym)) {
        return is_same_derived_type(ASR::down_cast<ASR::Struct_t>(from_sym),
            ASR::down_cast<ASR::Struct_t>(to_sym));
    }
    return from_sym == to_sym;
}

bool is_move_allocation_pair(ASR::expr_t* target,
        ASR::expr_t* value) {
    ASR::ttype_t* target_type = expr_type(target);
    ASR::ttype_t* value_type = expr_type(value);
    if (!is_allocatable(target_type) || !is_allocatable(value_type)) {
        return false;
    }
    if (is_array(target_type) || is_array(value_type)) {
        return is_array(target_type) && is_array(value_type) &&
            extract_physical_type(target_type) == ASR::array_physical_typeType::DescriptorArray &&
            extract_physical_type(value_type) == ASR::array_physical_typeType::DescriptorArray;
    }
    if (is_character(*target_type) || is_character(*value_type)) {
        return false;
    }
    if (is_class_type(extract_type(value_type)) &&
            !is_class_type(extract_type(target_type))) {
        return false;
    }
    return is_move_alloc_type_compatible(value, target);
}

bool is_byte_representable_struct(ASR::Struct_t* st,
        std::set<ASR::Struct_t*>& visited) {
    if( !st ) {
        return false;
    }
    if( !visited.insert(st).second ) {
        // Already on the chain being checked. A type can only reach itself
        // through a pointer or an allocatable component, and that component
        // is rejected where it is declared.
        return true;
    }
    if( st->m_parent ) {
        ASR::symbol_t* parent = symbol_get_past_external(st->m_parent);
        // `m_parent` names the inherited type, so it resolves to a Struct.
        // The assert states that invariant; the test below is still kept
        // because this function only gates a constant fold, so on a malformed
        // symbol it should decline to fold rather than down_cast through the
        // wrong type, which a -DNDEBUG build would do with the assert gone.
        LCOMPILERS_ASSERT(parent && ASR::is_a<ASR::Struct_t>(*parent))
        if( !parent || !ASR::is_a<ASR::Struct_t>(*parent) ||
            !is_byte_representable_struct(
                ASR::down_cast<ASR::Struct_t>(parent), visited) ) {
            return false;
        }
    }
    for( size_t i = 0; i < st->n_members; i++ ) {
        ASR::symbol_t* mem = st->m_symtab->get_symbol(st->m_members[i]);
        if( !mem || !ASR::is_a<ASR::Variable_t>(*mem) ) {
            return false;
        }
        ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(mem);
        if( is_allocatable_or_pointer(var->m_type) ) {
            return false;
        }
        ASR::ttype_t* element_type = type_get_past_array(var->m_type);
        if( !ASR::is_a<ASR::StructType_t>(*element_type) ) {
            continue;
        }
        if( !ASR::down_cast<ASR::StructType_t>(element_type)->m_is_cstruct ) {
            // A `class(...)` component.
            return false;
        }
        ASR::symbol_t* mem_struct = var->m_type_declaration ?
            symbol_get_past_external(var->m_type_declaration) : nullptr;
        if( !mem_struct || !ASR::is_a<ASR::Struct_t>(*mem_struct) ||
            !is_byte_representable_struct(
                ASR::down_cast<ASR::Struct_t>(mem_struct), visited) ) {
            return false;
        }
    }
    return true;
}

int64_t expr_corank(const ASR::expr_t* expr) {
    if (!expr) return 0;
    while (expr) {
        if (ASR::is_a<ASR::Var_t>(*expr)) {
            ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(expr)->m_v);
            return symbol_corank(sym);
        } else if (ASR::is_a<ASR::StructInstanceMember_t>(*expr)) {
            ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::StructInstanceMember_t>(expr)->m_m);
            return symbol_corank(sym);
        } else if (ASR::is_a<ASR::CoarrayRef_t>(*expr)) {
            const ASR::CoarrayRef_t* ref = ASR::down_cast<ASR::CoarrayRef_t>(expr);
            int64_t r = expr_corank(ref->m_var);
            if (r > 0) return r;
            return ref->n_coindices;
        } else if (ASR::is_a<ASR::ArrayItem_t>(*expr)) {
            expr = ASR::down_cast<ASR::ArrayItem_t>(expr)->m_v;
        } else if (ASR::is_a<ASR::ArraySection_t>(*expr)) {
            expr = ASR::down_cast<ASR::ArraySection_t>(expr)->m_v;
        } else if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*expr)) {
            expr = ASR::down_cast<ASR::ArrayPhysicalCast_t>(expr)->m_arg;
        } else if (ASR::is_a<ASR::Cast_t>(*expr)) {
            expr = ASR::down_cast<ASR::Cast_t>(expr)->m_arg;
        } else {
            break;
        }
    }
    return 0;
}

void import_struct_t(Allocator& al,
    const Location& loc, ASR::ttype_t*& var_type,
    ASR::intentType intent, SymbolTable* current_scope, ASR::expr_t* var) {
    bool is_pointer = ASRUtils::is_pointer(var_type);
    bool is_allocatable = ASRUtils::is_allocatable(var_type);
    bool is_array = ASRUtils::is_array(var_type);
    ASR::dimension_t* m_dims = nullptr;
    size_t n_dims = ASRUtils::extract_dimensions_from_ttype(var_type, m_dims);
    ASR::array_physical_typeType ptype = ASR::array_physical_typeType::DescriptorArray;
    if( is_array ) {
        ptype = ASRUtils::extract_physical_type(var_type);
    }
    ASR::ttype_t* var_type_unwrapped = ASRUtils::type_get_past_allocatable(
        ASRUtils::type_get_past_pointer(ASRUtils::type_get_past_array(var_type)));
    if( var && ASR::is_a<ASR::StructType_t>(*var_type_unwrapped) && !ASRUtils::is_class_type(var_type_unwrapped) ) {
        ASR::symbol_t* der_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(var));
        if( (ASR::asr_t*) ASRUtils::get_asr_owner(der_sym) != current_scope->asr_owner ) {
            std::string sym_name = ASRUtils::symbol_name(ASRUtils::symbol_get_past_external(der_sym));
            if( current_scope->resolve_symbol(sym_name) == nullptr ) {
                std::string unique_name = current_scope->get_unique_name(sym_name);
                der_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(
                    al, loc, current_scope, s2c(al, unique_name), ASRUtils::symbol_get_past_external(der_sym),
                    ASRUtils::symbol_name(ASRUtils::get_asr_owner(ASRUtils::symbol_get_past_external(der_sym))), nullptr, 0,
                    ASRUtils::symbol_name(ASRUtils::symbol_get_past_external(der_sym)), ASR::accessType::Public));
                current_scope->add_symbol(unique_name, der_sym);
            } else {
                ASR::symbol_t* resolved = current_scope->resolve_symbol(sym_name);
                ASR::symbol_t* resolved_underlying = ASRUtils::symbol_get_past_external(resolved);
                if (resolved_underlying && ASR::is_a<ASR::Struct_t>(*resolved_underlying)) {
                    der_sym = resolved;
                } else {
                    std::string unique_name = current_scope->get_unique_name(sym_name);
                    der_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(
                        al, loc, current_scope, s2c(al, unique_name), ASRUtils::symbol_get_past_external(der_sym),
                        ASRUtils::symbol_name(ASRUtils::get_asr_owner(ASRUtils::symbol_get_past_external(der_sym))), nullptr, 0,
                        ASRUtils::symbol_name(ASRUtils::symbol_get_past_external(der_sym)), ASR::accessType::Public));
                    current_scope->add_symbol(unique_name, der_sym);
                }
            }
            var_type = ASRUtils::make_StructType_t_util(al, loc, der_sym, true);
            if( is_array ) {
                var_type = ASRUtils::make_Array_t_util(al, loc, var_type, m_dims, n_dims,
                    ASR::abiType::Source, false, ptype, true);
            }
            if( is_pointer ) {
                var_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, var_type));
            } else if( is_allocatable ) {
                var_type = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(al, loc, var_type));
            }
        }
    } else if( ASR::is_a<ASR::String_t>(*var_type_unwrapped) ) {
        ASR::String_t* char_t = ASR::down_cast<ASR::String_t>(var_type_unwrapped);
        if( char_t->m_len_kind == ASR::string_length_kindType::AssumedLength &&
            intent == ASR::intentType::Local ) {
            var_type = ASRUtils::TYPE(ASR::make_String_t(al, loc, char_t->m_kind,
                ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0,
                    ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
                ASR::string_length_kindType::ExpressionLength,
                ASR::string_physical_typeType::DescriptorString));
            if( is_array ) {
                var_type = ASRUtils::make_Array_t_util(al, loc, var_type, m_dims, n_dims,
                    ASR::abiType::Source, false, ptype, true);
            }
            if( is_pointer ) {
                var_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, var_type));
            } else if( is_allocatable ) {
                var_type = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(al, loc, var_type));
            }
        }
    }
}

ASR::symbol_t* import_struct_sym_as_external(Allocator& al,
    ASR::expr_t* v_expr, SymbolTable* current_scope) {
    ASR::symbol_t* struct_sym = get_struct_sym_from_struct_expr(v_expr);
    if (struct_sym == nullptr) return nullptr;
    // Expressions like s%component can yield a type that is only reached
    // transitively and is not accessible in `current_scope` under its own
    // name, so it is imported the way a type declaration is.
    return import_type_declaration(al, struct_sym, current_scope);
}

ASR::asr_t* make_ArrayPhysicalCast_t_util(Allocator &al, const Location &a_loc,
    ASR::expr_t* a_arg, ASR::array_physical_typeType a_old, ASR::array_physical_typeType a_new,
    ASR::ttype_t* a_type, ASR::expr_t* a_value) {
    // A cast of a cast is folded into one cast of the original array, except
    // for a cast of an assumed-rank array to an assumed-size array (the
    // selector of a `rank (*)` block, F2023 11.1.10.3): its shape is not the
    // shape in the assumed-rank descriptor, so it must be kept.
    if( ASR::is_a<ASR::ArrayPhysicalCast_t>(*a_arg) &&
        !(ASR::down_cast<ASR::ArrayPhysicalCast_t>(a_arg)->m_old ==
            ASR::array_physical_typeType::AssumedRankArray &&
          ASRUtils::is_assumed_size_array(ASRUtils::expr_type(a_arg))) ) {
        ASR::ArrayPhysicalCast_t* a_arg_ = ASR::down_cast<ASR::ArrayPhysicalCast_t>(a_arg);
        a_arg = a_arg_->m_arg;
        a_old = ASRUtils::extract_physical_type(ASRUtils::expr_type(a_arg_->m_arg));
    }

    LCOMPILERS_ASSERT(ASRUtils::extract_physical_type(ASRUtils::expr_type(a_arg)) == a_old);
    // Only a descriptor can be allocatable or a pointer, so the result of a
    // cast to any other physical type is a plain array.
    if( a_new != ASR::array_physical_typeType::DescriptorArray &&
        a_new != ASR::array_physical_typeType::AssumedRankArray ) {
        a_type = ASRUtils::type_get_past_allocatable_pointer(a_type);
    }
    // TODO: Allow for DescriptorArray to DescriptorArray physical cast for allocatables
    // later on
    if( a_old == a_new ) {
        if( a_old != ASR::array_physical_typeType::DescriptorArray ) {
            return (ASR::asr_t*) a_arg;
        }
        if( (ASR::is_a<ASR::Allocatable_t>(*ASRUtils::expr_type(a_arg)) ||
             ASR::is_a<ASR::Pointer_t>(*ASRUtils::expr_type(a_arg))) &&
            ASRUtils::check_equal_type(ASRUtils::expr_type(a_arg), a_type, nullptr, nullptr) ) {
            // Keep cast when narrowing from class(*) to concrete type
            bool arg_is_poly = ASRUtils::is_unlimited_polymorphic_type(ASRUtils::expr_type(a_arg));
            bool type_is_poly = ASRUtils::is_unlimited_polymorphic_type(a_type);
            // Keep cast when dimension counts differ (e.g., assumed-rank target
            // with rank-15 descriptor vs a lower-rank source descriptor).
            int arg_n_dims = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(a_arg));
            int type_n_dims = ASRUtils::extract_n_dims_from_ttype(a_type);
            if (arg_is_poly == type_is_poly && arg_n_dims == type_n_dims) {
                return (ASR::asr_t*) a_arg;
            }
        }
    }

    return ASR::make_ArrayPhysicalCast_t(al, a_loc, a_arg, a_old, a_new, a_type, a_value);
}

void set_ArrayConstant_value(ASR::ArrayConstant_t* x, ASR::expr_t* value, int64_t i) {
    value = ASRUtils::expr_value(value);

    ASR::ttype_t* type = ASRUtils::type_get_past_array(ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(value)));
    int kind = ASRUtils::extract_kind_from_ttype_t(type);

    switch (type->type) {
        case ASR::ttypeType::Integer: {
            ASR::IntegerConstant_t* value_int = ASR::down_cast<ASR::IntegerConstant_t>(value);
            switch (kind) {
                case 1: ((int8_t*)x->m_data)[i] = checked_bit_pattern_cast<int8_t>(value_int->m_n); break;
                case 2: ((int16_t*)x->m_data)[i] = checked_bit_pattern_cast<int16_t>(value_int->m_n); break;
                case 4: ((int32_t*)x->m_data)[i] = checked_bit_pattern_cast<int32_t>(value_int->m_n); break;
                case 8: ((int64_t*)x->m_data)[i] = value_int->m_n; break;
                default:
                    throw LCompilersException("Unsupported kind for integer array constant.");
            }
            break;
        }
        case ASR::ttypeType::Real: {
            ASR::RealConstant_t* value_real = ASR::down_cast<ASR::RealConstant_t>(value);
            switch (kind) {
                case 4: ((float*)x->m_data)[i] = static_cast<float>(value_real->m_r); break;
                case 8: ((double*)x->m_data)[i] = value_real->m_r; break;
                case 10:
                    set_extended_real_element<long double>(static_cast<uint8_t*>(
                        x->m_data) + sizeof(long double)*i, value_real);
                    break;
                case 16:
                    set_extended_real_element<lf_float128>(static_cast<uint8_t*>(
                        x->m_data) + 16*i, value_real);
                    break;
                default:
                    throw LCompilersException("Unsupported kind for real array constant.");
            }
            break;
        }
        case ASR::ttypeType::UnsignedInteger: {
            ASR::UnsignedIntegerConstant_t* value_int = ASR::down_cast<ASR::UnsignedIntegerConstant_t>(value);
            switch (kind) {
                case 1: ((uint8_t*)x->m_data)[i] = checked_bit_pattern_cast<uint8_t>(value_int->m_n); break;
                case 2: ((uint16_t*)x->m_data)[i] = checked_bit_pattern_cast<uint16_t>(value_int->m_n); break;
                case 4: ((uint32_t*)x->m_data)[i] = checked_bit_pattern_cast<uint32_t>(value_int->m_n); break;
                case 8: ((uint64_t*)x->m_data)[i] = value_int->m_n; break;
                default:
                    throw LCompilersException("Unsupported kind for unsigned integer array constant.");
            }
            break;
        }
        case ASR::ttypeType::Complex: {
            ASR::ComplexConstant_t* value_complex = ASR::down_cast<ASR::ComplexConstant_t>(value);
            switch (kind) {
                case 4:
                    ((float*)x->m_data)[2*i] = static_cast<float>(value_complex->m_re);
                    ((float*)x->m_data)[2*i+1] = static_cast<float>(value_complex->m_im); break;
                case 8:
                    ((double*)x->m_data)[2*i] = value_complex->m_re;
                    ((double*)x->m_data)[2*i+1] = value_complex->m_im; break;
                case 16:
                    std::memcpy(static_cast<uint8_t*>(x->m_data) + 32*i,
                        complex_constant_re_r16(value_complex).bytes, 16);
                    std::memcpy(static_cast<uint8_t*>(x->m_data) + 32*i + 16,
                        complex_constant_im_r16(value_complex).bytes, 16);
                    break;
                default:
                    throw LCompilersException("Unsupported kind for complex array constant.");
            }
            break;
        }
        case ASR::ttypeType::Logical: {
            ASR::LogicalConstant_t* value_logical = ASR::down_cast<ASR::LogicalConstant_t>(value);
            ((bool*)x->m_data)[i] = value_logical->m_value;
            break;
        }
        case ASR::ttypeType::String: {
            ASR::String_t* char_type = ASR::down_cast<ASR::String_t>(type);
            int len = 0;
            ASRUtils::extract_value(char_type->m_len, len);
            std::string storage = string_constant_storage(
                ASR::down_cast<ASR::StringConstant_t>(value), len, kind);
            std::memcpy((char*)x->m_data + i*storage.size(), storage.data(), storage.size());
            break;
        }
        default:
            throw LCompilersException("Unsupported type for array constant.");
    }
}

std::string fetch_ArrayConstant_value(void *data, ASR::ttype_t* type, int64_t i) {
   int kind = ASRUtils::extract_kind_from_ttype_t(type);

    switch (type->type) {
        case ASR::ttypeType::Integer: {
            switch (kind) {
                case 1: return std::to_string(((int8_t*)data)[i]);
                case 2: return std::to_string(((int16_t*)data)[i]);
                case 4: return std::to_string(((int32_t*)data)[i]);
                case 8: return std::to_string(((int64_t*)data)[i]);
                case 16: {
                    lf_int128 v;
                    std::memcpy(v.bytes, static_cast<const uint8_t*>(data) + 16*i, 16);
                    char buf[64];
                    lf_i128_to_decimal(buf, sizeof(buf), v);
                    return std::string(buf);
                }
                default:
                    throw LCompilersException("Unsupported kind for integer array constant.");
            }
        }
        case ASR::ttypeType::Real: {
            switch (kind) {
                case 4: return to_string_with_precision(((float*)data)[i], 8);
                case 8: return to_string_with_precision(((double*)data)[i], 16);
                case 10: return to_string_with_precision(load_long_double(
                    static_cast<const uint8_t*>(data) + sizeof(long double)*i),
                    std::numeric_limits<long double>::max_digits10 - 1);
                case 16: return float128_to_string(
                    static_cast<const uint8_t*>(data) + 16*i);
                default:
                    throw LCompilersException("Unsupported kind for real array constant.");
            }
        }
        case ASR::ttypeType::UnsignedInteger: {
            switch (kind) {
                case 1: return std::to_string(((uint8_t*)data)[i]);
                case 2: return std::to_string(((uint16_t*)data)[i]);
                case 4: return std::to_string(((uint32_t*)data)[i]);
                case 8: return std::to_string(((uint64_t*)data)[i]);
                default:
                    throw LCompilersException("Unsupported kind for unsigned integer array constant.");
            }
        }
        case ASR::ttypeType::Complex: {
            switch (kind) {
                case 4: return "("+(to_string_with_precision(*(((float*)data) + 2*i), 8))+", "+ (to_string_with_precision(*(((float*)data) + 2*i + 1), 8)) + ")";
                case 8: return "("+(to_string_with_precision(*(((double*)data) + 2*i), 16))+"_8, "+ (to_string_with_precision(*(((double*)data) + 2*i + 1), 16)) + "_8)";
                case 16: return "(" + float128_to_string(
                        static_cast<const uint8_t*>(data) + 32*i) + ", "
                    + float128_to_string(
                        static_cast<const uint8_t*>(data) + 32*i + 16) + ")";
                default:
                    throw LCompilersException("Unsupported kind for complex array constant.");
            }
        }
        case ASR::ttypeType::Logical: {
            if (((bool*)data)[i] == 1) return ".true.";
            return ".false.";
        }
        case ASR::ttypeType::String: {
            ASR::String_t* char_type = ASR::down_cast<ASR::String_t>(type);
            int len = 0;
            ASRUtils::extract_value(char_type->m_len, len);
            if (kind > 1) {
                return '\"' + unicode_bytes_to_utf8(
                    (uint8_t*)data + i*len*kind, len, kind) + '\"';
            }
            char* data_char = (char*)data + i*len;
            // take first len characters
            char* new_char = new char[len + 1];
            for (int j = 0; j < len; j++) {
                new_char[j] = data_char[j];
            }
            new_char[len] = '\0';
            return '\"' + std::string(new_char) + '\"';
        }
        case ASR::ttypeType::StructType:
        case ASR::ttypeType::CPtr: {
            ASR::expr_t* value = ((ASR::expr_t**)data)[i];
            if (value == nullptr) {
                return "()";
            }
            switch (value->type) {
                case ASR::exprType::StructConstant: {
                    return "StructConstant";
                }
                case ASR::exprType::PointerNullConstant: {
                    return "PointerNullConstant";
                }
                default: {
                    return "Constant";
                }
            }
        }
        default:
            throw LCompilersException("Unsupported type for array constant.");
    }
}

ASR::expr_t* fetch_ArrayConstant_value_helper(Allocator &al, const Location& loc, void *data, ASR::ttype_t* type, int64_t i) {
    int kind = ASRUtils::extract_kind_from_ttype_t(type);
    ASR::expr_t* value = nullptr;
    switch (type->type) {
        case ASR::ttypeType::Integer : {
            switch (kind) {
                case 1: value = EXPR(ASR::make_IntegerConstant_t(al, loc,
                                    ((int8_t*)data)[i], type)); break;
                case 2: value = EXPR(ASR::make_IntegerConstant_t(al, loc,
                                    ((int16_t*)data)[i], type)); break;
                case 4: value = EXPR(ASR::make_IntegerConstant_t(al, loc,
                                    ((int32_t*)data)[i], type)); break;
                case 8: value = EXPR(ASR::make_IntegerConstant_t(al, loc,
                                    ((int64_t*)data)[i], type)); break;
                case 16: {
                    lf_int128 v;
                    std::memcpy(v.bytes, static_cast<const uint8_t*>(data) + 16*i, 16);
                    value = make_IntegerConstant_i16(al, loc, v, type);
                    break;
                }
                default:
                    throw LCompilersException("Unsupported kind for integer array constant.");
            }
            return value;
        }
        case ASR::ttypeType::Real: {
            switch (kind) {
                case 4: value = EXPR(ASR::make_RealConstant_t(al, loc,
                                    ((float*)data)[i], type)); break;
                case 8: value = EXPR(ASR::make_RealConstant_t(al, loc,
                                    ((double*)data)[i], type)); break;
                case 10: value = make_RealConstant_r10(al, loc,
                                    load_long_double(static_cast<const uint8_t*>(data)
                                        + sizeof(long double)*i),
                                    type); break;
                case 16: value = make_RealConstant_r16(al, loc,
                                    load_float128(static_cast<const uint8_t*>(data) + 16*i),
                                    type); break;
                default:
                    throw LCompilersException("Unsupported kind for real array constant.");
            }
            return value;
        }
        case ASR::ttypeType::UnsignedInteger: {
            switch (kind) {
                case 1: value = EXPR(ASR::make_UnsignedIntegerConstant_t(al, loc,
                                    ((uint8_t*)data)[i], type)); break;
                case 2: value = EXPR(ASR::make_UnsignedIntegerConstant_t(al, loc,
                                    ((uint16_t*)data)[i], type)); break;
                case 4: value = EXPR(ASR::make_UnsignedIntegerConstant_t(al, loc,
                                    ((uint32_t*)data)[i], type)); break;
                case 8: value = EXPR(ASR::make_UnsignedIntegerConstant_t(al, loc,
                                    ((uint64_t*)data)[i], type)); break;
                default:
                    throw LCompilersException("Unsupported kind for unsigned integer array constant.");
            }
            return value;
        }
        case ASR::ttypeType::Complex: {
            switch (kind) {
                case 4: value = EXPR(ASRUtils::make_ComplexConstant_util(al, loc,
                                    *(((float*)data) + 2*i), *(((float*)data) + 2*i + 1), type)); break;
                case 8: value = EXPR(ASRUtils::make_ComplexConstant_util(al, loc,
                                    *(((double*)data) + 2*i), *(((double*)data) + 2*i + 1), type)); break;
                case 16: value = make_ComplexConstant_r16(al, loc,
                                    load_float128(static_cast<const uint8_t*>(data) + 32*i),
                                    load_float128(static_cast<const uint8_t*>(data) + 32*i + 16),
                                    type); break;
                default:
                    throw LCompilersException("Unsupported kind for complex array constant.");
            }
            return value;
        }
        case ASR::ttypeType::Logical: {
            value = EXPR(ASR::make_LogicalConstant_t(al, loc,
                                ((bool*)data)[i], type));
            return value;
        }
        case ASR::ttypeType::String: {
            ASR::String_t* char_type = ASR::down_cast<ASR::String_t>(type);
            LCOMPILERS_ASSERT(ASRUtils::is_value_constant(char_type->m_len))
            int len {};
            ASRUtils::extract_value(char_type->m_len, len);
            char* data_char = (char*)data;
            std::string str = kind > 1
                ? unicode_bytes_to_utf8((uint8_t*)data + i*len*kind, len, kind)
                : std::string(data_char + i*len, len);
            value = EXPR(ASR::make_StringConstant_t(al, loc,
                                s2c(al, str), type));
            return value;
        }
        case ASR::ttypeType::StructType:
        case ASR::ttypeType::CPtr: {
            value = ((ASR::expr_t**)data)[i];
            return value;
        }
        default:
            throw LCompilersException("Unsupported type for array constant.");
    }
}

// The symbolic value of a parameter array, when it is a flat array
// constructor. Kinds that are not packed into an ArrayConstant (real(16))
// still have a constant element there.
static ASR::ArrayConstructor_t* parameter_array_constructor(ASR::expr_t* array) {
    if (array == nullptr) {
        return nullptr;
    }
    if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*array)) {
        return parameter_array_constructor(
            ASR::down_cast<ASR::ArrayPhysicalCast_t>(array)->m_arg);
    }
    if (ASR::is_a<ASR::ArrayConstructor_t>(*array)) {
        return ASR::down_cast<ASR::ArrayConstructor_t>(array);
    }
    if (!ASR::is_a<ASR::Var_t>(*array)) {
        return nullptr;
    }
    ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
        ASR::down_cast<ASR::Var_t>(array)->m_v);
    if (sym == nullptr || !ASR::is_a<ASR::Variable_t>(*sym)) {
        return nullptr;
    }
    ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
    if (var->m_storage != ASR::storage_typeType::Parameter
            || var->m_symbolic_value == nullptr
            || !ASR::is_a<ASR::ArrayConstructor_t>(*var->m_symbolic_value)) {
        return nullptr;
    }
    return ASR::down_cast<ASR::ArrayConstructor_t>(var->m_symbolic_value);
}

ASR::expr_t* fold_ArrayItem_value(Allocator &al, ASR::expr_t* array,
        ASR::array_index_t* indices, size_t n_indices) {
    if (n_indices == 0) {
        return nullptr;
    }
    ASR::expr_t* base_value = ASRUtils::designator_constant_value(al, array);
    bool have_array_constant = base_value != nullptr
        && ASR::is_a<ASR::ArrayConstant_t>(*base_value);
    ASR::dimension_t* dims = nullptr;
    size_t n_dims = ASRUtils::extract_dimensions_from_ttype(
        ASRUtils::expr_type(array), dims);
    if (n_dims != n_indices) {
        return nullptr;
    }
    int64_t flat_index = 0;
    int64_t stride = 1;
    for (size_t i = 0; i < n_indices; i++) {
        if (indices[i].m_left != nullptr
                || indices[i].m_step != nullptr
                || indices[i].m_right == nullptr) {
            return nullptr;
        }
        ASR::expr_t* index_value =
            ASRUtils::expr_value(indices[i].m_right);
        if (index_value == nullptr ||
                !ASR::is_a<ASR::IntegerConstant_t>(*index_value)) {
            return nullptr;
        }
        int64_t lower_bound = 1;
        if (dims[i].m_start) {
            ASR::expr_t* lb_value =
                ASRUtils::expr_value(dims[i].m_start);
            if (lb_value == nullptr ||
                    !ASRUtils::extract_value(lb_value, lower_bound)) {
                return nullptr;
            }
        }
        int64_t length = 0;
        if (dims[i].m_length == nullptr ||
                !ASRUtils::extract_value(dims[i].m_length, length)) {
            return nullptr;
        }
        int64_t idx_val = 0;
        if (!ASRUtils::extract_int64_from_constant(index_value, idx_val)) {
            return nullptr;
        }
        int64_t index = idx_val - lower_bound;
        // An element outside the bounds has no value, even when its flat
        // position lies inside the array, as for `m(3, 1)` of an `m(2, 2)`.
        if (index < 0 || index >= length) {
            return nullptr;
        }
        flat_index += index * stride;
        stride *= length;
    }
    if (flat_index < 0 || flat_index >= stride) {
        return nullptr;
    }
    if (have_array_constant) {
        ASR::ArrayConstant_t* array_constant =
            ASR::down_cast<ASR::ArrayConstant_t>(base_value);
        if (flat_index >= ASRUtils::get_fixed_size_of_array(
                array_constant->m_type)) {
            return nullptr;
        }
        return ASRUtils::fetch_ArrayConstant_value(al, array_constant,
            flat_index);
    }
    ASR::ArrayConstructor_t* constructor = parameter_array_constructor(array);
    if (constructor == nullptr
            || flat_index >= (int64_t) constructor->n_args) {
        return nullptr;
    }
    ASR::expr_t* element = constructor->m_args[flat_index];
    // The element's own value, not the element. A deferred parameter is a
    // named constant with no value yet, and is_value_constant is true for
    // every parameter, so the element itself must not be returned: a bound
    // such as arr(1) + 1 would then name that parameter in a compile-time
    // value the dependency check does not walk.
    ASR::expr_t* element_value = ASRUtils::expr_value(element);
    if (element_value != nullptr && !ASR::is_a<ASR::Var_t>(*element_value)
            && ASRUtils::is_value_constant(element_value)) {
        return element_value;
    }
    return nullptr;
}

void resize_character_storage(std::string &storage, int64_t len, int kind) {
    size_t size = len * kind;
    size_t given = storage.size();
    storage.resize(size, '\0');
    for (size_t i = given; i < size; i += kind) {
        storage[i] = ' ';
    }
}

std::string string_constant_storage(const ASR::StringConstant_t* s,
        int64_t len, int kind) {
    std::string storage;
    if (kind > 1) {
        // The value is stored in UTF-8
        std::vector<uint8_t> bytes = utf8_to_unicode_bytes(s->m_s, kind);
        storage.assign(bytes.begin(), bytes.end());
    } else {
        int64_t s_len = len;
        extract_value(get_string_type(s->m_type)->m_len, s_len);
        storage.assign(s->m_s, std::min(len, s_len));
    }
    resize_character_storage(storage, len, kind);
    return storage;
}

void* set_ArrayConstant_data(ASR::expr_t** a_args, size_t n_args, ASR::ttype_t* a_type) {
    int kind = ASRUtils::extract_kind_from_ttype_t(a_type);
    switch (a_type->type) {
        case ASR::ttypeType::Integer: {
            switch (kind) {
                case 1: return set_data_int(new int8_t[n_args], a_args, n_args);
                case 2: return set_data_int(new int16_t[n_args], a_args, n_args);
                case 4: return set_data_int(new int32_t[n_args], a_args, n_args);
                case 8: return set_data_int(new int64_t[n_args], a_args, n_args);
                case 16: {
                    uint8_t* data = new uint8_t[16 * n_args];
                    for (size_t i = 0; i < n_args; i++) {
                        lf_int128 v = extract_int128_value(ASRUtils::expr_value(a_args[i]));
                        std::memcpy(data + 16 * i, v.bytes, 16);
                    }
                    return (void*)data;
                }
                default:
                    throw LCompilersException("Unsupported kind for integer array constant.");
            }
        }
        case ASR::ttypeType::Real: {
            switch (kind) {
                case 4: return set_data_real(new float[n_args], a_args, n_args);
                case 8: return set_data_real(new double[n_args], a_args, n_args);
                case 10: return set_data_extended_real<long double>(a_args, n_args);
                case 16: return set_data_extended_real<lf_float128>(a_args, n_args);
                default:
                    throw LCompilersException("Unsupported kind for real array constant.");
            }
        }
        case ASR::ttypeType::UnsignedInteger: {
            switch (kind) {
                case 1: return set_data_uint(new uint8_t[n_args], a_args, n_args);
                case 2: return set_data_uint(new uint16_t[n_args], a_args, n_args);
                case 4: return set_data_uint(new uint32_t[n_args], a_args, n_args);
                case 8: return set_data_uint(new uint64_t[n_args], a_args, n_args);
                default:
                    throw LCompilersException("Unsupported kind for unsigned integer array constant.");
            }
        }
        case ASR::ttypeType::Complex: {
            switch (kind) {
                case 4: return set_data_complex(new float[2*n_args], a_args, n_args);
                case 8: return set_data_complex(new double[2*n_args], a_args, n_args);
                case 16: return set_data_complex16(new uint8_t[32*n_args], a_args, n_args);
                default:
                    throw LCompilersException("Unsupported kind for complex array constant.");
            }
        }
        case ASR::ttypeType::Logical: {
            bool* data = new bool[n_args];
            for (size_t i = 0; i < n_args; i++) {
                data[i] = ASR::down_cast<ASR::LogicalConstant_t>(ASRUtils::expr_value(a_args[i]))->m_value;
            }
            return (void*) data;
        }
        case ASR::ttypeType::String: {
            int len = -1;
            ASRUtils::extract_value(
                ASR::down_cast<ASR::String_t>(a_type)->m_len, len);
            char* data = new char[len*kind*n_args + 1];
            for (size_t i = 0; i < n_args; i++) {
                std::string storage = string_constant_storage(
                    ASR::down_cast<ASR::StringConstant_t>(
                        ASRUtils::expr_value(a_args[i])), len, kind);
                std::memcpy(data + i*storage.size(), storage.data(), storage.size());
            }
            data[len*kind*n_args] = '\0';
            return (void*) data;
        }
        case ASR::ttypeType::StructType: {
            ASR::expr_t** data = new ASR::expr_t*[n_args];
            for (size_t i = 0; i < n_args; i++) {
                data[i] = ASRUtils::expr_value(a_args[i]);
                LCOMPILERS_ASSERT(ASR::is_a<ASR::StructConstant_t>(*data[i]));
            }
            return (void*) data;
        }
        case ASR::ttypeType::CPtr: {
            ASR::expr_t** data = new ASR::expr_t*[n_args];
            for (size_t i = 0; i < n_args; i++) {
                data[i] = ASRUtils::expr_value(a_args[i]);
            }
            return (void*) data;
        }
        default:
            throw LCompilersException("Unsupported type for array constant.");
    }
}

int64_t get_ArrayConstant_data_size(size_t n_args, ASR::ttype_t* a_type) {
    if (ASRUtils::is_character(*a_type)) {
        int len = 0;
        if(!ASRUtils::extract_value(ASR::down_cast<ASR::String_t>(a_type)->m_len, len)){LCOMPILERS_ASSERT(false);}
        return n_args * len * ASRUtils::extract_kind_from_ttype_t(a_type);
    }
    if (ASR::is_a<ASR::StructType_t>(*a_type)) {
        return n_args * sizeof(ASR::expr_t*);
    }
    if (ASR::is_a<ASR::CPtr_t>(*a_type)) {
        return n_args * sizeof(void*);
    }
    // Logical data is stored as one `bool` per element, whatever the kind.
    if (ASR::is_a<ASR::Logical_t>(*a_type)) {
        return n_args * sizeof(bool);
    }
    int64_t element_size = ASRUtils::extract_kind_from_ttype_t(a_type);
    // A real(10) element is stored as a host `long double`
    if (ASR::is_a<ASR::Real_t>(*a_type) && element_size == 10) {
        return n_args * sizeof(long double);
    }
    if (ASR::is_a<ASR::Complex_t>(*a_type)) {
        element_size *= 2;
    }
    return n_args * element_size;
}

ASR::expr_t* convert_string_constant_kind(Allocator& al, const Location& loc,
        ASR::StringConstant_t* s, int kind) {
    ASR::String_t* s_type = get_string_type(s->m_type);
    int64_t len = 0;
    if (!s_type->m_len || !extract_value(s_type->m_len, len) || len < 0) {
        return nullptr;
    }
    std::string text;
    if (s_type->m_kind == 1 && kind == 4) {
        for (int64_t i = 0; i < len; i++) {
            utf8_encode_constant_character(text,
                static_cast<unsigned char>(s->m_s[i]));
        }
    } else if (s_type->m_kind == 4 && kind == 1) {
        std::vector<uint32_t> code_points = utf8_decode(std::string(s->m_s));
        if (static_cast<int64_t>(code_points.size()) != len) {
            return nullptr;
        }
        for (uint32_t code_point : code_points) {
            text += static_cast<char>(static_cast<uint8_t>(code_point & 0xFFu));
        }
    } else {
        return nullptr;
    }
    ASR::ttype_t* type = TYPE(ASR::make_String_t(al, s_type->base.base.loc, kind,
        s_type->m_len, ASR::string_length_kindType::ExpressionLength,
        ASR::string_physical_typeType::DescriptorString));
    return EXPR(ASR::make_StringConstant_t(al, loc, s2c(al, text), type));
}

ASR::expr_t* adjust_character_length(ASR::expr_t* value, int64_t lhs_len, int64_t rhs_len, const Location& loc, Allocator& al) {
    value = ASRUtils::expr_value(value);
    ASR::StringConstant_t* string_constant = ASR::down_cast<ASR::StringConstant_t>(value);
    int kind = checked_integer_cast<int>(get_string_type(string_constant->m_type)->m_kind);
    char* original_str = string_constant->m_s;
    size_t new_length = static_cast<size_t>(lhs_len);
    char* adjusted_str = nullptr;

    if (kind > 1) {
        std::string storage = string_constant_storage(string_constant, lhs_len, kind);
        adjusted_str = s2c(al, unicode_bytes_to_utf8(
            (const uint8_t*)storage.data(), new_length, kind));
    } else {
        adjusted_str = al.allocate<char>(new_length + 1);
        if (lhs_len < rhs_len) { // trim
            std::memcpy(adjusted_str, original_str, new_length);
        } else { // pad
            std::memcpy(adjusted_str, original_str, rhs_len);
            std::memset(adjusted_str + rhs_len, ' ', new_length - rhs_len);
        }
        adjusted_str[new_length] = '\0'; // null-terminate the string
    }

    ASR::ttype_t* value_type = ASRUtils::TYPE(ASR::make_String_t(
        al, loc, kind,
        ASRUtils::EXPR(ASR::make_IntegerConstant_t(
            al, loc, new_length, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
            ASR::string_length_kindType::ExpressionLength,
            ASR::string_physical_typeType::DescriptorString));

    return ASRUtils::EXPR(ASR::make_StringConstant_t(
        al, loc, adjusted_str, value_type));
}

ASR::expr_t* adjust_array_character_length(ASR::expr_t* value, int64_t lhs_len, int64_t rhs_len, Allocator& al) {
    ASR::ArrayConstant_t* array_constant = ASR::down_cast<ASR::ArrayConstant_t>(ASRUtils::expr_value(value));
    Vec<ASR::expr_t*> body;
    size_t array_size = ASRUtils::get_fixed_size_of_array(array_constant->m_type);

    body.reserve(al, array_size);

    for (size_t i = 0; i < array_size; i++) {
        ASR::expr_t* item = ASRUtils::fetch_ArrayConstant_value(al, array_constant, i);

        if (ASR::is_a<ASR::ArrayConstant_t>(*item)) {
            item = adjust_array_character_length(item, lhs_len, rhs_len,  al);
        } else {
            item = adjust_character_length(item, lhs_len, rhs_len, item->base.loc, al);
        }

        body.push_back(al, item);
    }

    ASR::String_t* str_t = ASRUtils::get_string_type(array_constant->m_type);
    LCOMPILERS_ASSERT(ASRUtils::is_value_constant(str_t->m_len))
    ASR::expr_t* len = ASRUtils::make_IntegerConstant_util(al,
        str_t->m_len->base.loc, lhs_len, ASRUtils::expr_type(str_t->m_len));
    ASR::ttype_t* new_type = ASRUtils::with_changed<ASR::String_t>(al,
        array_constant->m_type, [&](ASR::String_t &s) { s.m_len = len; });
    void* new_data = ASRUtils::set_ArrayConstant_data(
        body.p, body.size(), ASRUtils::extract_type(new_type));
    return ASRUtils::EXPR(ASRUtils::make_ArrayConstant_t_util(
        al, value->base.loc, new_data, new_type, array_constant->m_storage_format));
}

ASR::expr_t* conform_character_constant_length(ASR::expr_t* value,
        int64_t len, const Location& loc, Allocator& al) {
    ASR::String_t* value_str = ASRUtils::get_string_type(ASRUtils::expr_type(value));
    int64_t value_len = 0;
    if (value_str == nullptr || value_str->m_len == nullptr
            || !ASRUtils::extract_value(ASRUtils::expr_value(value_str->m_len), value_len)
            || value_len == len) {
        return nullptr;
    }
    if (ASR::is_a<ASR::StringConstant_t>(*value)) {
        return adjust_character_length(value, len, value_len, loc, al);
    }
    if (!ASR::is_a<ASR::ArrayConstant_t>(*value)) {
        return nullptr;
    }
    ASR::ArrayConstant_t* array = ASR::down_cast<ASR::ArrayConstant_t>(value);
    if (ASRUtils::get_fixed_size_of_array(array->m_type) < 0
            || !ASR::is_a<ASR::Array_t>(*array->m_type)) {
        return nullptr;
    }
    // Materialize a constant `m_len` before `adjust_array_character_length`
    // fetches elements from `array`.
    ASR::expr_t* adjusted_len = ASRUtils::EXPR(
        ASR::make_IntegerConstant_t(al, loc, value_len,
            ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4))));
    ASR::ttype_t* adjusted_type = ASRUtils::with_changed<ASR::String_t>(al,
        array->m_type, [&](ASR::String_t &s) { s.m_len = adjusted_len; });
    ASR::expr_t* adjusted = ASRUtils::EXPR(ASRUtils::make_ArrayConstant_t_util(al, loc,
        array->m_data, adjusted_type, array->m_storage_format));
    return adjust_array_character_length(adjusted, len, value_len, al);
}

void flatten_ArrayConstant_data(Allocator &al, Vec<ASR::expr_t*> &data, ASR::expr_t** a_args, size_t n_args, ASR::ttype_t* a_type, int &curr_idx, ASR::ArrayConstant_t* x) {
    if (x != nullptr) {
        // this is array constant, we have it's data available
        void* x_data = x->m_data;
        for (size_t i = 0; i < (size_t) ASRUtils::get_fixed_size_of_array(x->m_type); i++) {
            ASR::expr_t* value = fetch_ArrayConstant_value_helper(al, x->base.base.loc, x_data, a_type, i);
            if (ASR::is_a<ASR::ArrayConstant_t>(*value)) {
                ASR::ArrayConstant_t* value_ = ASR::down_cast<ASR::ArrayConstant_t>(value);
                flatten_ArrayConstant_data(al, data, a_args, n_args, a_type, curr_idx, value_);
            } else {
                data.push_back(al, value);
                curr_idx++;
            }
        }
        return;
    }
    for (size_t i = 0; i < n_args; i++) {
        ASR::expr_t* a_value = ASRUtils::expr_value(a_args[i]);
        if (ASR::is_a<ASR::ArrayConstant_t>(*a_value)) {
            ASR::ArrayConstant_t* a_value_ = ASR::down_cast<ASR::ArrayConstant_t>(a_value);
            flatten_ArrayConstant_data(al, data, a_args, n_args, a_type, curr_idx, a_value_);
        } else {
            data.push_back(al, a_value);
            curr_idx++;
        }
    }
}

ASR::asr_t* make_ArrayConstructor_t_util(Allocator &al, const Location &a_loc,
    ASR::expr_t** a_args, size_t n_args, ASR::ttype_t* a_type, ASR::arraystorageType a_storage_format,
    ASR::expr_t* a_struct_var) {
    if( !ASRUtils::is_array(a_type) ) {
        Vec<ASR::dimension_t> dims;
        dims.reserve(al, 1);
        ASR::dimension_t dim;
        dim.loc = a_loc;
        dim.m_length = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
            al, a_loc, n_args, ASRUtils::TYPE(ASR::make_Integer_t(al, a_loc, 4))));
        dim.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
            al, a_loc, 1, ASRUtils::TYPE(ASR::make_Integer_t(al, a_loc, 4))));
        dims.push_back(al, dim);
        ASR::array_physical_typeType phys_type =
            (n_args > 0 && !ASRUtils::is_character(*a_type) &&
             !ASRUtils::is_class_type(a_type))
                ? ASR::array_physical_typeType::FixedSizeArray
                : ASR::array_physical_typeType::PointerArray;
        a_type = ASRUtils::make_Array_t_util(al, dim.loc,
            a_type, dims.p, dims.size(), ASR::abiType::Source,
            false, phys_type, true);
    } else if( ASR::is_a<ASR::Allocatable_t>(*a_type) ) {
        ASR::dimension_t* m_dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(a_type, m_dims);
        if( !ASRUtils::is_dimension_empty(m_dims, n_dims) ) {
            a_type = ASRUtils::duplicate_type_with_empty_dims(al, a_type);
        }
    }

    LCOMPILERS_ASSERT(ASRUtils::is_array(a_type));
    bool all_expr_evaluated = true;
    // A complex(10) constant is a ComplexConstructor, which an ArrayConstant
    // cannot hold. Let such an array initialise at runtime instead: an
    // ArrayConstructor that lowers element by element.
    {
        ASR::ttype_t* elt_type = ASRUtils::type_get_past_pointer(
            ASRUtils::type_get_past_allocatable(a_type));
        if (ASRUtils::is_array(elt_type)) {
            elt_type = ASR::down_cast<ASR::Array_t>(elt_type)->m_type;
        }
        if (ASRUtils::is_complex(*elt_type) &&
            ASRUtils::extract_kind_from_ttype_t(elt_type) == 10) {
            all_expr_evaluated = false;
        }
    }
    bool is_array_item_constant = n_args > 0 && (ASR::is_a<ASR::IntegerConstant_t>(*a_args[0]) ||
                                ASR::is_a<ASR::UnsignedIntegerConstant_t>(*a_args[0]) ||
                                ASR::is_a<ASR::RealConstant_t>(*a_args[0]) ||
                                ASR::is_a<ASR::ComplexConstant_t>(*a_args[0]) ||
                                ASR::is_a<ASR::LogicalConstant_t>(*a_args[0]) ||
                                ASR::is_a<ASR::StringConstant_t>(*a_args[0]) ||
                                ASR::is_a<ASR::StructConstant_t>(*a_args[0]) ||
                                ASR::is_a<ASR::IntegerUnaryMinus_t>(*a_args[0]) ||
                                ASR::is_a<ASR::RealUnaryMinus_t>(*a_args[0]));
    if( n_args > 0 ) {
        is_array_item_constant = is_array_item_constant || ASR::is_a<ASR::ArrayConstant_t>(*a_args[0]);
    }
    ASR::expr_t* value = nullptr;
    for (size_t i = 0; i < n_args; i++) {
        ASR::expr_t* a_value = ASRUtils::expr_value(a_args[i]);
        if (!is_value_constant(a_value)) {
            all_expr_evaluated = false;
        }
    }
    if (all_expr_evaluated && n_args == 0) {
        ASR::ttype_t* array_type = ASRUtils::type_get_past_pointer(a_type);
        ASR::Array_t* array = ASR::down_cast<ASR::Array_t>(array_type);
        if (is_character(*array->m_type)) {
            int len = 0;
            if (!ASRUtils::extract_value(ASR::down_cast<ASR::String_t>(array->m_type)->m_len, len)) {
                all_expr_evaluated = false;
            }
        }
    }
    if (all_expr_evaluated) {
        Vec<ASR::expr_t*> a_args_values; a_args_values.reserve(al, n_args);
        int curr_idx = 0;
        a_type = ASRUtils::type_get_past_pointer(a_type);
        ASR::Array_t* a_type_ = ASR::down_cast<ASR::Array_t>(a_type);
        flatten_ArrayConstant_data(al, a_args_values, a_args, n_args, a_type_->m_type, curr_idx, nullptr);
        Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
        ASR::dimension_t dim; dim.loc = a_type_->m_dims[0].loc; dim.m_start = a_type_->m_dims[0].m_start;
        dim.m_length = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, a_type_->m_dims[0].loc,
                        curr_idx,
                        ASRUtils::TYPE(ASR::make_Integer_t(al, a_loc, 4))));
        dims.push_back(al, dim);
        ASR::ttype_t* new_type = ASRUtils::TYPE(ASR::make_Array_t(al, a_type->base.loc, a_type_->m_type,
            dims.p, dims.n, a_type_->m_physical_type, a_type_->m_memory_space));
        void *data = set_ArrayConstant_data(a_args_values.p, curr_idx, a_type_->m_type);
        value = ASRUtils::EXPR(ASRUtils::make_ArrayConstant_t_util(
            al, a_loc, data, new_type, a_storage_format));
    }

    if (is_array_item_constant && all_expr_evaluated) {
        return (ASR::asr_t*) value;
    }

    ASR::asr_t* arr_ctor_asr = ASR::make_ArrayConstructor_t(
        al, a_loc, a_args, n_args, a_type, value, a_storage_format, a_struct_var);
    ASR::ArrayConstructor_t* arr_ctor = ASR::down_cast<ASR::ArrayConstructor_t>(
        ASRUtils::EXPR(arr_ctor_asr));
    int64_t ctor_size_val = 0;
    bool size_known = false;
    bool all_scalars = true;
    bool can_compute_size = true;
    for (size_t i = 0; i < n_args; i++) {
        ASR::expr_t* arg = a_args[i];
        if (ASR::is_a<ASR::ImpliedDoLoop_t>(*arg) ||
            ASR::is_a<ASR::ArrayConstructor_t>(*arg) ||
            ASR::is_a<ASR::ArrayConstant_t>(*arg)) {
            all_scalars = false;
        }
        if (ASRUtils::is_array(ASRUtils::expr_type(arg))) {
            all_scalars = false;
            if (!ASRUtils::is_fixed_size_array(ASRUtils::expr_type(arg))) {
                can_compute_size = false;
                break;
            }
        }
    }
    if (all_scalars) {
        ctor_size_val = static_cast<int64_t>(n_args);
        size_known = true;
    } else if (can_compute_size) {
        ASR::expr_t* ctor_size_expr = ASRUtils::get_ArrayConstructor_size(al, arr_ctor);
        if (ctor_size_expr != nullptr &&
                ASRUtils::extract_value(ASRUtils::expr_value(ctor_size_expr), ctor_size_val)) {
            size_known = true;
        }
    }
    if (size_known && ctor_size_val > 0) {
        ASR::ttype_t* ctor_type = ASRUtils::type_get_past_pointer(arr_ctor->m_type);
        if (ASR::is_a<ASR::Array_t>(*ctor_type)) {
            ASR::Array_t* ctor_arr = ASR::down_cast<ASR::Array_t>(ctor_type);
            if (ctor_arr->n_dims == 1) {
                int64_t dim_len = 0;
                bool has_len = ctor_arr->m_dims[0].m_length != nullptr &&
                    ASRUtils::extract_value(ASRUtils::expr_value(ctor_arr->m_dims[0].m_length), dim_len);
                if (!has_len) {
                    Vec<ASR::dimension_t> dims;
                    dims.reserve(al, 1);
                    ASR::dimension_t dim = ctor_arr->m_dims[0];
                    ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, a_loc, 4));
                    if (dim.m_start == nullptr) {
                        dim.m_start = ASRUtils::EXPR(
                            ASR::make_IntegerConstant_t(al, a_loc, 1, int_type));
                    }
                    dim.m_length = ASRUtils::EXPR(
                        ASR::make_IntegerConstant_t(al, a_loc, ctor_size_val, int_type));
                    dims.push_back(al, dim);
                    arr_ctor->m_type = ASRUtils::TYPE(ASR::make_Array_t(
                        al, a_loc, ctor_arr->m_type, dims.p, dims.size(),
                        ctor_arr->m_physical_type, ctor_arr->m_memory_space));
                }
            }
        }
    }

    return arr_ctor_asr;
}

ASR::expr_t* broadcast_scalar_constant_to_array(Allocator& al,
        const Location& loc, ASR::expr_t* value, ASR::ttype_t* array_type) {
    int64_t size = ASRUtils::get_fixed_size_of_array(array_type);
    if (size < 0) {
        return nullptr;
    }
    array_type = ASRUtils::duplicate_type(al, array_type);
    if (size == 0) {
        return ASRUtils::EXPR(ASRUtils::make_ArrayConstant_t_util(al, loc,
            nullptr, array_type, ASR::arraystorageType::ColMajor));
    }
    Vec<ASR::expr_t*> elements;
    elements.reserve(al, size);
    for (int64_t j = 0; j < size; j++) {
        elements.push_back(al, value);
    }
    ASR::expr_t* broadcast = ASRUtils::expr_value(ASRUtils::EXPR(
        ASRUtils::make_ArrayConstructor_t_util(al, loc, elements.p,
            elements.n, array_type, ASR::arraystorageType::ColMajor)));
    if (broadcast == nullptr || !ASR::is_a<ASR::ArrayConstant_t>(*broadcast)) {
        return nullptr;
    }
    // The elements are stored in column-major order; keep the rank and
    // bounds of `array_type`.
    ASR::down_cast<ASR::ArrayConstant_t>(broadcast)->m_type = array_type;
    return broadcast;
}

ASR::asr_t* make_print_t_util(Allocator& al, const Location& loc,
    ASR::expr_t** a_args, size_t n_args){
    LCOMPILERS_ASSERT(n_args > 0);
    if(n_args == 1 && ASRUtils::is_character(*ASRUtils::expr_type(a_args[0]))){
        return ASR::make_Print_t(al, loc, a_args[0]);
    } else {
        ASR::ttype_t *char_type = ASRUtils::TYPE(
            ASR::make_Allocatable_t(al, loc, ASRUtils::TYPE(ASR::make_String_t(
                al, loc, 1, nullptr,
                ASR::string_length_kindType::DeferredLength,
                ASR::string_physical_typeType::DescriptorString))));
        return ASR::make_Print_t(al, loc,
            ASRUtils::EXPR(ASR::make_StringFormat_t(al, loc, nullptr, a_args,n_args,
            ASR::string_format_kindType::FormatFortran, nullptr, 0, nullptr,
            char_type, nullptr)));
    }
}

ASR::expr_t* get_sequence_dummy_string_length(ASR::ttype_t* arg_type,
        ASR::ttype_t* dummy_type, ASR::array_physical_typeType cast_physical_type) {
    if ((cast_physical_type != ASR::array_physical_typeType::PointerArray &&
         cast_physical_type != ASR::array_physical_typeType::FixedSizeArray) ||
        !is_character(*arg_type) || !is_character(*dummy_type) ||
        !is_array(arg_type) || !is_array(dummy_type) ||
        extract_physical_type(arg_type) ==
            ASR::array_physical_typeType::StringArraySinglePointer) {
        return nullptr;
    }
    ASR::String_t* arg_str = get_string_type(arg_type);
    ASR::String_t* dummy_str = get_string_type(dummy_type);
    if (arg_str->m_kind != 1 || dummy_str->m_kind != 1 ||
        dummy_str->m_len_kind != ASR::string_length_kindType::ExpressionLength) {
        return nullptr;
    }
    return dummy_str->m_len;
}

void Call_t_body(Allocator& al, ASR::symbol_t* a_name,
    ASR::call_arg_t* a_args, size_t n_args, ASR::expr_t* a_dt, ASR::stmt_t** cast_stmt,
    bool implicit_argument_casting, SymbolTable* current_scope, std::optional<std::reference_wrapper<SetChar>> current_function_dependencies) {
    ASR::symbol_t* a_name_ = ASRUtils::symbol_get_past_external(a_name);
    ASR::FunctionType_t* func_type = get_FunctionType(a_name);
    // Skip arg processing for implicit interfaces (no declared parameter types)
    if (func_type->n_arg_types == 0) {
        return;
    }
    ASR::Function_t* func = ASRUtils::get_function(a_name);

    struct DeferredCastDims {
        size_t arg_idx;
        ASR::expr_t* arg;
        ASR::Array_t* arg_array_t;
        ASR::ttype_t* orig_arg_type;
        ASR::Array_t* orig_arg_array_t;
        ASR::ttype_t* physical_cast_type;
        ASR::array_physical_typeType cast_physical_type;
        bool is_orig_assumed_rank;
    };
    std::vector<DeferredCastDims> deferred_cast_dims;

    auto build_cast_target_type = [&](ASR::expr_t* arg, ASR::Array_t* arg_array_t,
            ASR::ttype_t* orig_arg_type, ASR::ttype_t* physical_cast_type,
            Vec<ASR::dimension_t>* dimensions,
            ASR::array_physical_typeType cast_physical_type,
            bool is_orig_assumed_rank, ASR::ttype_t* raw_param_type,
            ASR::expr_t* string_length) -> ASR::ttype_t* {
        ASR::ttype_t* cast_target_type = ASRUtils::duplicate_type(al,
            physical_cast_type, dimensions, cast_physical_type, true);
        if (string_length != nullptr) {
            // The target has the dummy's declared extents, so it has the
            // dummy's declared character length as well.
            cast_target_type = ASRUtils::with_changed<ASR::String_t>(al,
                cast_target_type, [&](ASR::String_t &str) {
                    str.m_len = string_length;
                    str.m_len_kind = ASR::string_length_kindType::ExpressionLength;
                });
        }
        // A `StringArraySinglePointer` actual is one flat buffer of C
        // characters, while a dummy with string descriptor elements
        // takes a string descriptor over its characters. The cast
        // converts the one into the other, so its result has the
        // dummy's string physical type. The descriptor holds the
        // element length, which such an actual always declares: an
        // assumed-length bind(C) array dummy is not one flat buffer
        // but a C descriptor (is_bindc_string_dummy_with_descriptor).
        if (arg_array_t->m_physical_type ==
                ASR::array_physical_typeType::StringArraySinglePointer &&
            cast_physical_type !=
                ASR::array_physical_typeType::StringArraySinglePointer &&
            ASRUtils::is_character(*orig_arg_type) &&
            ASRUtils::get_string_type(orig_arg_type)->m_physical_type ==
                ASR::DescriptorString &&
            ASR::is_a<ASR::Array_t>(*cast_target_type)) {
            ASR::Array_t* cast_array_t = ASR::down_cast<ASR::Array_t>(
                cast_target_type);
            ASR::String_t* cast_str = ASRUtils::get_string_type(
                cast_target_type);
            ASR::ttype_t* descriptor_str = ASRUtils::TYPE(ASR::make_String_t(
                al, cast_str->base.base.loc, cast_str->m_kind,
                cast_str->m_len, cast_str->m_len_kind,
                ASR::DescriptorString));
            cast_target_type = ASRUtils::TYPE(ASR::make_Array_t(al,
                cast_array_t->base.base.loc, descriptor_str,
                cast_array_t->m_dims, cast_array_t->n_dims,
                cast_array_t->m_physical_type,
                cast_array_t->m_memory_space));
        }
        // For assumed-rank allocatable/pointer parameters, preserve the
        // Allocatable/Pointer wrapper so the LLVM backend knows to use
        // pointer-to-pointer semantics (%array.15**).
        // Only wrap if not already wrapped (physical_cast_type may
        // already include Pointer/Allocatable).
        // Skip for BindC — CFI descriptors use single-pointer semantics.
        if (is_orig_assumed_rank &&
            func_type->m_abi != ASR::abiType::BindC &&
            ASR::is_a<ASR::Allocatable_t>(*raw_param_type) &&
            ASR::is_a<ASR::Allocatable_t>(*ASRUtils::expr_type(arg)) &&
            !ASR::is_a<ASR::Allocatable_t>(*cast_target_type)) {
            cast_target_type = ASRUtils::TYPE(ASR::make_Allocatable_t(al,
                arg->base.loc, cast_target_type));
        } else if (is_orig_assumed_rank &&
                   func_type->m_abi != ASR::abiType::BindC &&
                   ASR::is_a<ASR::Pointer_t>(*raw_param_type) &&
                   ASR::is_a<ASR::Pointer_t>(*ASRUtils::expr_type(arg)) &&
                   !ASR::is_a<ASR::Pointer_t>(*cast_target_type)) {
            cast_target_type = ASRUtils::TYPE(ASR::make_Pointer_t(al,
                arg->base.loc, cast_target_type));
        }
        return cast_target_type;
    };

    struct HasFunctionParam : public ASR::BaseWalkVisitor<HasFunctionParam> {
        bool found = false;
        void visit_FunctionParam(const ASR::FunctionParam_t&) {
            found = true;
        }
    };

    auto expr_has_function_param = [](ASR::expr_t* e) -> bool {
        if (!e) return false;
        HasFunctionParam v;
        v.visit_expr(*e);
        return v.found;
    };

    auto make_caller_safe_expr = [&](ASR::expr_t* e) -> ASR::expr_t* {
        if (!e) return nullptr;
        ReplaceFunctionParamWithArg r(al, a_args, n_args);
        ASR::expr_t* replaced = r.replace_FunctionParam_with_arg(e);
        if (expr_has_function_param(replaced)) {
            return nullptr;
        }
        if (replaced == e) {
            ASRUtils::ExprStmtDuplicator dup(al);
            dup.allow_procedure_calls = true;
            dup.success = true;
            replaced = dup.duplicate_expr(e);
            if (!dup.success) return nullptr;
        }
        if (ASR::expr_t* cv = ASRUtils::expr_value(replaced);
                cv != nullptr && ASRUtils::is_value_constant(cv)) {
            ASRUtils::ExprStmtDuplicator dup(al);
            dup.success = true;
            ASR::expr_t* dup_cv = dup.duplicate_expr(cv);
            if (dup.success && dup_cv != nullptr) {
                return dup_cv;
            }
        }
        if (current_scope == nullptr) {
            return ASRUtils::is_value_constant(replaced) &&
                !ASR::is_a<ASR::Var_t>(*replaced) ? replaced : nullptr;
        }
        SetChar temp_deps;
        CheckSymbolReplacer checker(al, current_scope, temp_deps);
        if (!checker.check_and_update_symbols(replaced) ||
                ASRUtils::has_unbounded_pointer_array_item(replaced)) {
            return nullptr;
        }
        if (current_function_dependencies.has_value()) {
            for (size_t j = 0; j < temp_deps.n; j++) {
                current_function_dependencies->get().push_back(al, temp_deps[j]);
            }
        }
        return replaced;
    };

    std::function<ASR::ttype_t*(ASR::ttype_t*, const Location&)>
    build_caller_safe_formal_type = [&](ASR::ttype_t* t, const Location& loc) -> ASR::ttype_t* {
        if (!t) return nullptr;
        if (ASR::is_a<ASR::Allocatable_t>(*t)) {
            ASR::ttype_t* inner = build_caller_safe_formal_type(
                ASR::down_cast<ASR::Allocatable_t>(t)->m_type, loc);
            return ASRUtils::TYPE(ASR::make_Allocatable_t(al, loc, inner));
        }
        if (ASR::is_a<ASR::Pointer_t>(*t)) {
            ASR::ttype_t* inner = build_caller_safe_formal_type(
                ASR::down_cast<ASR::Pointer_t>(t)->m_type, loc);
            return ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, inner));
        }
        if (ASR::is_a<ASR::String_t>(*t)) {
            ASR::String_t* st = ASR::down_cast<ASR::String_t>(t);
            if (st->m_len == nullptr) {
                ASR::string_length_kindType lk =
                    (st->m_len_kind == ASR::string_length_kindType::ImplicitLength)
                        ? ASR::string_length_kindType::AssumedLength
                        : st->m_len_kind;
                return ASRUtils::TYPE(ASR::make_String_t(al, loc,
                    st->m_kind, nullptr, lk, st->m_physical_type));
            }
            ASR::expr_t* safe_len = make_caller_safe_expr(st->m_len);
            if (safe_len != nullptr) {
                return ASRUtils::TYPE(ASR::make_String_t(al, loc,
                    st->m_kind, safe_len, ASR::string_length_kindType::ExpressionLength,
                    st->m_physical_type));
            }
            return ASRUtils::TYPE(ASR::make_String_t(al, loc,
                st->m_kind, nullptr, ASR::string_length_kindType::AssumedLength,
                st->m_physical_type));
        }
        if (ASR::is_a<ASR::Array_t>(*t)) {
            ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(t);
            ASR::ttype_t* safe_elem = build_caller_safe_formal_type(arr->m_type, loc);
            if (arr->m_physical_type == ASR::array_physical_typeType::AssumedRankArray) {
                return ASRUtils::TYPE(ASR::make_Array_t(al, loc, safe_elem,
                    nullptr, 0, arr->m_physical_type, arr->m_memory_space));
            }
            Vec<ASR::dimension_t> safe_dims;
            safe_dims.reserve(al, arr->n_dims);
            bool any_bound_dropped = false;
            for (size_t d = 0; d < arr->n_dims; d++) {
                ASR::dimension_t dim;
                dim.loc = loc;
                if (arr->m_dims[d].m_start == nullptr && arr->m_dims[d].m_length == nullptr) {
                    dim.m_start = nullptr;
                    dim.m_length = nullptr;
                } else {
                    ASR::expr_t* s = make_caller_safe_expr(arr->m_dims[d].m_start);
                    ASR::expr_t* l = make_caller_safe_expr(arr->m_dims[d].m_length);
                    bool s_ok = (arr->m_dims[d].m_start == nullptr) || (s != nullptr);
                    bool l_ok = (arr->m_dims[d].m_length == nullptr) || (l != nullptr);
                    if (s_ok && l_ok) {
                        dim.m_start = s;
                        dim.m_length = l;
                    } else {
                        dim.m_start = nullptr;
                        dim.m_length = nullptr;
                        any_bound_dropped = true;
                    }
                }
                safe_dims.push_back(al, dim);
            }
            ASR::array_physical_typeType safe_phys = arr->m_physical_type;
            if (safe_phys == ASR::array_physical_typeType::FixedSizeArray &&
                    any_bound_dropped) {
                safe_phys = ASR::array_physical_typeType::PointerArray;
            }
            return ASRUtils::TYPE(ASR::make_Array_t(al, loc, safe_elem,
                safe_dims.p, safe_dims.size(), safe_phys,
                arr->m_memory_space));
        }
        return t;
    };

    for( size_t i = 0; i < n_args; i++ ) {
        if( i >= func_type->n_arg_types ) {
            break;
        }
        if( a_args[i].m_value == nullptr ) {
            continue;
        }
        // Idempotency: unwrap any existing BufferCast so rematch_call_args
        // never double-wraps.
        if (ASR::is_a<ASR::BufferCast_t>(*a_args[i].m_value)) {
            a_args[i].m_value = ASR::down_cast<ASR::BufferCast_t>(a_args[i].m_value)->m_arg;
        }
        ASR::expr_t* arg = a_args[i].m_value;
        ASR::expr_t* orig_arg = func->m_args[i];
        ASR::Variable_t* orig_arg_var = nullptr;
        if (ASR::is_a<ASR::Var_t>(*orig_arg)) {
            ASR::symbol_t* orig_sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(orig_arg)->m_v);
            if (ASR::is_a<ASR::Variable_t>(*orig_sym)) {
                orig_arg_var = ASR::down_cast<ASR::Variable_t>(orig_sym);
            }
        }
        ASR::ignore_tkr_t* tkr = orig_arg_var ? orig_arg_var->m_ignore_tkr : nullptr;
        bool ignore_any_tkr = tkr != nullptr && (tkr->m_type || tkr->m_kind || tkr->m_rank);
        ASR::ttype_t* arg_type = ASRUtils::type_get_past_allocatable(
            ASRUtils::type_get_past_pointer(ASRUtils::expr_type(arg)));
        ASR::ttype_t* orig_arg_type = ASRUtils::type_get_past_allocatable(
            ASRUtils::type_get_past_pointer(func_type->m_arg_types[i]));

        if (ignore_any_tkr) {
            bool both_array = ASRUtils::is_array(arg_type) && ASRUtils::is_array(orig_arg_type);
            bool both_scalar = !ASRUtils::is_array(arg_type) && !ASRUtils::is_array(orig_arg_type);
            bool exact_struct_match = true;
            ASR::ttype_t* arg_elem = ASRUtils::extract_type(arg_type);
            ASR::ttype_t* orig_elem = ASRUtils::extract_type(orig_arg_type);
            if (ASR::is_a<ASR::StructType_t>(*arg_elem) || ASR::is_a<ASR::StructType_t>(*orig_elem)) {
                if (!ASR::is_a<ASR::StructType_t>(*arg_elem) || !ASR::is_a<ASR::StructType_t>(*orig_elem) ||
                        ASRUtils::is_class_type(arg_elem) != ASRUtils::is_class_type(orig_elem) ||
                        ASRUtils::is_unlimited_polymorphic_type(arg_elem) != ASRUtils::is_unlimited_polymorphic_type(orig_elem)) {
                    exact_struct_match = false;
                } else {
                    ASR::symbol_t* s1 = ASRUtils::get_struct_sym_from_struct_expr(arg);
                    ASR::symbol_t* s2 = ASRUtils::get_struct_sym_from_struct_expr(orig_arg);
                    exact_struct_match = (s1 != nullptr && s2 != nullptr &&
                        ASRUtils::symbol_get_past_external(s1) == ASRUtils::symbol_get_past_external(s2));
                }
            }
            bool exact_array_shape = false;
            if (both_array) {
                ASR::Array_t* a_arr = ASR::down_cast<ASR::Array_t>(arg_type);
                ASR::Array_t* o_arr = ASR::down_cast<ASR::Array_t>(orig_arg_type);
                bool same_rank = (a_arr->n_dims == o_arr->n_dims) ||
                    (o_arr->m_physical_type == ASR::array_physical_typeType::AssumedRankArray);
                exact_array_shape = same_rank &&
                    a_arr->m_physical_type != ASR::array_physical_typeType::SIMDArray &&
                    dimensions_compatible(a_arr->m_dims, a_arr->n_dims,
                        o_arr->m_dims, o_arr->n_dims, false);
            }
            bool exact_type_match = exact_struct_match &&
                (both_scalar || exact_array_shape) &&
                ASRUtils::check_equal_type(arg_type, orig_arg_type, arg, orig_arg);

            if (!exact_type_match) {
                ASR::expr_t* inner = arg;
                bool formal_is_descriptor = ASRUtils::is_descriptor_dummy_for_ignore_tkr(orig_arg_var);
                bool formal_is_bindc_str_desc = ASRUtils::is_bindc_string_dummy_with_descriptor(
                    *func_type, *orig_arg_var);
                if (ASRUtils::is_array(arg_type) && !formal_is_descriptor) {
                    ASR::Array_t* arg_arr = ASR::down_cast<ASR::Array_t>(arg_type);
                    ASR::array_physical_typeType src_pt = arg_arr->m_physical_type;
                    if (ASRUtils::is_character(*arg_arr->m_type)) {
                        if (src_pt != ASR::array_physical_typeType::StringArraySinglePointer) {
                            ASR::String_t* old_str = ASR::down_cast<ASR::String_t>(arg_arr->m_type);
                            ASR::ttype_t* cchar_str = ASRUtils::TYPE(ASR::make_String_t(
                                al, arg->base.loc, old_str->m_kind, old_str->m_len,
                                old_str->m_len_kind, ASR::CChar));
                            Vec<ASR::dimension_t> dims;
                            if (src_pt == ASR::array_physical_typeType::AssumedRankArray) {
                                dims.reserve(al, 1);
                                dims.push_back(al, {arg->base.loc, nullptr, nullptr});
                            } else {
                                dims.from_pointer_n_copy(al, arg_arr->m_dims, arg_arr->n_dims);
                            }
                            ASR::ttype_t* target_arr_type = ASRUtils::TYPE(ASR::make_Array_t(
                                al, arg->base.loc, cchar_str, dims.p, dims.size(),
                                ASR::array_physical_typeType::StringArraySinglePointer,
                                arg_arr->m_memory_space));
                            inner = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                                al, arg->base.loc, arg, src_pt,
                                ASR::array_physical_typeType::StringArraySinglePointer,
                                target_arr_type, nullptr));
                        }
                    } else if (src_pt == ASR::array_physical_typeType::DescriptorArray ||
                               src_pt == ASR::array_physical_typeType::AssumedRankArray ||
                               src_pt == ASR::array_physical_typeType::FixedSizeArray ||
                               src_pt == ASR::array_physical_typeType::SIMDArray) {
                        Vec<ASR::dimension_t> dims;
                        if (src_pt == ASR::array_physical_typeType::AssumedRankArray) {
                            dims.reserve(al, 1);
                            dims.push_back(al, {arg->base.loc, nullptr, nullptr});
                        } else {
                            dims.from_pointer_n_copy(al, arg_arr->m_dims, arg_arr->n_dims);
                        }
                        ASR::ttype_t* target_arr_type = ASRUtils::TYPE(ASR::make_Array_t(
                            al, arg->base.loc, arg_arr->m_type, dims.p, dims.size(),
                            ASR::array_physical_typeType::UnboundedPointerArray,
                            arg_arr->m_memory_space));
                        inner = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                            al, arg->base.loc, arg, src_pt,
                            ASR::array_physical_typeType::UnboundedPointerArray,
                            target_arr_type, nullptr));
                    }
                } else if (!ASRUtils::is_array(arg_type) &&
                           ASRUtils::is_character(*arg_type) &&
                           !formal_is_descriptor &&
                           !formal_is_bindc_str_desc) {
                    if (ASRUtils::get_string_type(arg_type)->m_physical_type == ASR::DescriptorString) {
                        inner = create_string_physical_cast(al, arg, ASR::CChar, false);
                    }
                } else if (!ASRUtils::is_array(arg_type) &&
                           ASRUtils::is_character(*arg_type) &&
                           formal_is_descriptor) {
                    if (ASRUtils::get_string_type(arg_type)->m_physical_type != ASR::DescriptorString) {
                        inner = create_string_physical_cast(al, arg, ASR::DescriptorString, false);
                    }
                } else if (ASRUtils::is_array(arg_type) && formal_is_descriptor) {
                    ASR::Array_t* arg_arr = ASR::down_cast<ASR::Array_t>(arg_type);
                    ASR::array_physical_typeType src_pt = arg_arr->m_physical_type;
                    if (src_pt != ASR::array_physical_typeType::DescriptorArray &&
                            src_pt != ASR::array_physical_typeType::AssumedRankArray) {
                        ASR::ttype_t* elem_t = arg_arr->m_type;
                        if (ASRUtils::is_character(*elem_t) &&
                                ASRUtils::get_string_type(elem_t)->m_physical_type != ASR::DescriptorString) {
                            ASR::String_t* old_str = ASR::down_cast<ASR::String_t>(elem_t);
                            elem_t = ASRUtils::TYPE(ASR::make_String_t(
                                al, arg->base.loc, old_str->m_kind, old_str->m_len,
                                old_str->m_len_kind, ASR::DescriptorString));
                        }
                        Vec<ASR::dimension_t> dims;
                        dims.from_pointer_n_copy(al, arg_arr->m_dims, arg_arr->n_dims);
                        ASR::ttype_t* target_arr_type = ASRUtils::TYPE(ASR::make_Array_t(
                            al, arg->base.loc, elem_t, dims.p, dims.size(),
                            ASR::array_physical_typeType::DescriptorArray,
                            arg_arr->m_memory_space));
                        inner = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                            al, arg->base.loc, arg, src_pt,
                            ASR::array_physical_typeType::DescriptorArray,
                            target_arr_type, nullptr));
                    }
                }
                ASR::ttype_t* formal_param_type = build_caller_safe_formal_type(
                    func_type->m_arg_types[i], arg->base.loc);
                a_args[i].m_value = ASRUtils::EXPR(ASR::make_BufferCast_t(
                    al, arg->base.loc, inner, formal_param_type, nullptr));
                continue;
            }
            // Exact type/rank match with ignore_any_tkr: handle string physical
            // cast if needed, skip StringSection truncation & implicit argument
            // casting, and fall through to normal array physical cast if array.
            if (both_scalar) {
                if (ASRUtils::is_string_only(orig_arg_type) &&
                        ASRUtils::is_string_only(arg_type) &&
                        !is_character_phsyical_types_matched(orig_arg_type, arg_type)) {
                    a_args[i].m_value = create_string_physical_cast(
                        al, arg, get_string_type(orig_arg_type)->m_physical_type,
                        is_allocatable(func_type->m_arg_types[i]));
                }
                continue;
            }
        }


        if (ASR::is_a<ASR::FunctionType_t>(*arg_type) && ASR::is_a<ASR::FunctionType_t>(*orig_arg_type)) {
            // Implicit interface reconciliation is handled at the LLVM codegen level.
            // No ASR-level cast is needed for procedure arguments.
            continue;
        }
        // cast string source based on the dest
        if( ASRUtils::is_string_only(orig_arg_type) &&
            ASRUtils::is_string_only(arg_type) &&
            !is_character_phsyical_types_matched(orig_arg_type, arg_type)){
            arg = a_args[i].m_value = 
                create_string_physical_cast(al, arg, 
                    get_string_type(orig_arg_type)->m_physical_type,
                    is_allocatable(func_type->m_arg_types[i]));
        }

        if( !ignore_any_tkr &&
            func_type->m_abi != ASR::abiType::BindC &&
            ASRUtils::is_string_only(orig_arg_type) &&
            ASRUtils::is_string_only(arg_type) ) {
            ASR::String_t* arg_str_type = get_string_type(arg_type);
            ASR::String_t* orig_arg_str_type = get_string_type(orig_arg_type);
            
            if (arg_str_type->m_len_kind == ASR::string_length_kindType::ExpressionLength &&
                orig_arg_str_type->m_len_kind == ASR::string_length_kindType::ExpressionLength &&
                arg_str_type->m_len && orig_arg_str_type->m_len &&
                ASRUtils::is_value_constant(arg_str_type->m_len) &&
                ASRUtils::is_value_constant(orig_arg_str_type->m_len)) {
                
                int64_t arg_len = ASRUtils::extract_dim_value_int(arg_str_type->m_len);
                int64_t orig_arg_len = ASRUtils::extract_dim_value_int(orig_arg_str_type->m_len);
                
                if (arg_len > orig_arg_len) {
                    ASR::expr_t* one = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                        al, arg->base.loc, 1, ASRUtils::TYPE(ASR::make_Integer_t(al, arg->base.loc, 4))));
                    ASR::expr_t* end = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                        al, arg->base.loc, orig_arg_len, ASRUtils::TYPE(ASR::make_Integer_t(al, arg->base.loc, 4))));
                    
                    ASR::ttype_t* section_type = ASRUtils::TYPE(ASR::make_String_t(
                        al, arg->base.loc, orig_arg_str_type->m_kind,
                        orig_arg_str_type->m_len, orig_arg_str_type->m_len_kind,
                        arg_str_type->m_physical_type));
                    
                    arg = a_args[i].m_value = ASRUtils::EXPR(ASR::make_StringSection_t(
                        al, arg->base.loc, arg, one, end, one, section_type, nullptr));
                }
            } else if (orig_arg_str_type->m_len_kind == ASR::string_length_kindType::ExpressionLength &&
                     orig_arg_str_type->m_len &&
                     ASRUtils::is_value_constant(orig_arg_str_type->m_len)) {
                int64_t orig_arg_len = ASRUtils::extract_dim_value_int(orig_arg_str_type->m_len);
                
                ASR::expr_t* one = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                    al, arg->base.loc, 1, ASRUtils::TYPE(ASR::make_Integer_t(al, arg->base.loc, 4))));
                ASR::expr_t* end = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                    al, arg->base.loc, orig_arg_len, ASRUtils::TYPE(ASR::make_Integer_t(al, arg->base.loc, 4))));
                
                ASR::ttype_t* section_type = ASRUtils::TYPE(ASR::make_String_t(
                    al, arg->base.loc, orig_arg_str_type->m_kind,
                    orig_arg_str_type->m_len, orig_arg_str_type->m_len_kind,
                    arg_str_type->m_physical_type));
                
                arg = a_args[i].m_value = ASRUtils::EXPR(ASR::make_StringSection_t(
                    al, arg->base.loc, arg, one, end, one, section_type, nullptr));
            }
        }
        if( !ASRUtils::is_intrinsic_symbol(a_name_) &&
            !(ASRUtils::is_class_type(ASRUtils::type_get_past_array(arg_type)) ||
              ASRUtils::is_class_type(ASRUtils::type_get_past_array(orig_arg_type))) &&
            !(ASR::is_a<ASR::FunctionType_t>(*ASRUtils::type_get_past_array(arg_type)) ||
              ASR::is_a<ASR::FunctionType_t>(*ASRUtils::type_get_past_array(orig_arg_type))) &&
            a_dt == nullptr ) {
                // Pass actual argument expression to `check_equal_type()` if the expression is
                // `ASR::FunctionParam_t`.
                ASR::expr_t* arg_expr = arg;
                ASR::expr_t* orig_arg_expr = func->m_args[i];
                // A FunctionParam can also be a dummy argument of the
                // procedure whose signature contains the call (such as the
                // frame of its host, see nested_vars), which need not be one
                // of the callee's.
                if (ASR::is_a<ASR::FunctionParam_t>(*arg_expr) &&
                        (size_t) ASR::down_cast<ASR::FunctionParam_t>(arg_expr)->m_param_number
                            < func->n_args) {
                    ASR::FunctionParam_t* func_param = ASR::down_cast<ASR::FunctionParam_t>(arg_expr);
                    arg_expr = func->m_args[func_param->m_param_number];
                }
                if (ASR::is_a<ASR::FunctionParam_t>(*orig_arg_expr) &&
                        (size_t) ASR::down_cast<ASR::FunctionParam_t>(orig_arg_expr)->m_param_number
                            < func->n_args) {
                    ASR::FunctionParam_t* func_param = ASR::down_cast<ASR::FunctionParam_t>(orig_arg_expr);
                    orig_arg_expr = func->m_args[func_param->m_param_number];
                }
            if (implicit_argument_casting && !ignore_any_tkr && !ASRUtils::check_equal_type(arg_type, orig_arg_type, arg_expr, orig_arg_expr)) {
                // Handle scalar integer kind mismatch (e.g., integer(8) to integer(4))
                if (ASR::is_a<ASR::Integer_t>(*ASRUtils::type_get_past_array(arg_type)) &&
                    ASR::is_a<ASR::Integer_t>(*ASRUtils::type_get_past_array(orig_arg_type)) &&
                    !ASRUtils::is_array(arg_type) && !ASRUtils::is_array(orig_arg_type)) {
                    int arg_kind = ASRUtils::extract_kind_from_ttype_t(arg_type);
                    int orig_kind = ASRUtils::extract_kind_from_ttype_t(orig_arg_type);
                    if (arg_kind != orig_kind) {
                        // Create IntegerToInteger cast to convert argument to expected kind
                        a_args[i].m_value = ASRUtils::EXPR(ASR::make_Cast_t(
                            al, arg->base.loc, arg,
                            ASR::cast_kindType::IntegerToInteger,
                            orig_arg_type, nullptr, nullptr));
                        continue;
                    }
                }
                if (ASR::is_a<ASR::Function_t>(*a_name_)) {
                    // get current_scope
                    SymbolTable* current_scope = nullptr;
                    std::string sym_name = "";
                    if (ASR::is_a<ASR::Var_t>(*arg)) {
                        ASR::Var_t* arg_var = ASR::down_cast<ASR::Var_t>(arg);
                        if (ASR::is_a<ASR::Variable_t>(*(arg_var->m_v))) {
                            ASR::Variable_t* arg_var_ = ASR::down_cast<ASR::Variable_t>(arg_var->m_v);
                            current_scope = arg_var_->m_parent_symtab;
                            sym_name = arg_var_->m_name;
                        }
                    } else if (ASR::is_a<ASR::ArrayItem_t>(*arg)) {
                        ASR::expr_t* arg_expr = ASR::down_cast<ASR::ArrayItem_t>(arg)->m_v;
                        ASR::Variable_t* arg_var = ASRUtils::EXPR2VAR(arg_expr);
                        current_scope = arg_var->m_parent_symtab;
                        sym_name = arg_var->m_name;
                    }
                    if (current_scope) {
                        ASR::Array_t* orig_arg_array_t = nullptr;
                        ASR::Array_t* arg_array_t = nullptr;
                        if (orig_arg_type->type == ASR::ttypeType::Array) {
                            orig_arg_array_t = ASR::down_cast<ASR::Array_t>(orig_arg_type);
                            Vec<ASR::dimension_t> dim;
                            dim.reserve(al, 1);
                            ASR::dimension_t dim_;
                            dim_.m_start = nullptr;
                            dim_.m_length = nullptr;
                            dim_.loc = arg->base.loc;
                            dim.push_back(al, dim_);
                            arg_array_t = (ASR::Array_t*) ASR::make_Array_t(al, arg->base.loc, orig_arg_array_t->m_type,
                            dim.p, dim.size(), ASR::array_physical_typeType::DescriptorArray, ASR::memory_spaceType::Global);
                        }
                        ASR::ttype_t* arg_array_type = (ASR::ttype_t*) arg_array_t;
                        ASR::ttype_t* pointer_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, orig_arg_type->base.loc, arg_array_type));

                        std::string cast_sym_name = current_scope->get_unique_name(sym_name + "_cast", false);
                        ASR::asr_t* cast_ = ASRUtils::make_Variable_t_util(al, arg->base.loc,
                                        current_scope, s2c(al, cast_sym_name), nullptr,
                                        0, ASR::intentType::Local, nullptr, nullptr,
                                        ASR::storage_typeType::Default, pointer_type, nullptr,
                                        ASR::abiType::Source, ASR::accessType::Public,
                                        ASR::presenceType::Required, false,
                                        false, false, nullptr, false, false, false,
                                        ASR::pass_attrType::NotMethod, nullptr);

                        ASR::symbol_t* cast_sym = ASR::down_cast<ASR::symbol_t>(cast_);
                        current_scope->add_symbol(cast_sym_name, cast_sym);

                        ASR::expr_t* cast_expr = ASRUtils::EXPR(ASR::make_Var_t(al,arg->base.loc, cast_sym));

                        ASR::ttype_t* pointer_type_ = ASRUtils::TYPE(ASR::make_Pointer_t(al, arg->base.loc, ASRUtils::type_get_past_array(arg_type)));

                        ASR::asr_t* get_pointer = ASR::make_GetPointer_t(al, arg->base.loc, arg, pointer_type_, nullptr);

                        ASR::ttype_t* cptr = ASRUtils::TYPE(ASR::make_CPtr_t(al, arg->base.loc, ASR::cptr_kindType::CPtrUnspecified));

                        ASR::asr_t* pointer_to_cptr = ASR::make_PointerToCPtr_t(al, arg->base.loc, ASRUtils::EXPR(get_pointer), cptr, nullptr);

                        Vec<ASR::expr_t*> args_;
                        args_.reserve(al, 1);

                        ASR::ttype_t *int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, arg->base.loc, 4));
                        ASR::expr_t* thousand = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, arg->base.loc, 1000, int32_type));
                        ASR::expr_t* one = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, arg->base.loc, 1, int32_type));

                        args_.push_back(al, thousand);

                        Vec<ASR::dimension_t> dim;
                        dim.reserve(al, 1);
                        ASR::dimension_t dim_;
                        dim_.m_start = one;
                        dim_.m_length = one;
                        dim_.loc = arg->base.loc;
                        dim.push_back(al, dim_);

                        ASR::ttype_t* array_type = ASRUtils::TYPE(ASR::make_Array_t(al, arg->base.loc, int32_type, dim.p, dim.size(), ASR::array_physical_typeType::FixedSizeArray, ASR::memory_spaceType::Global));
                        ASR::asr_t* array_constant = ASRUtils::make_ArrayConstructor_t_util(al, arg->base.loc, args_.p, args_.size(), array_type, ASR::arraystorageType::ColMajor);

                        ASR::asr_t* cptr_to_pointer = ASR::make_CPtrToPointer_t(al, arg->base.loc, ASRUtils::EXPR(pointer_to_cptr), cast_expr, ASRUtils::EXPR(array_constant), nullptr);
                        *cast_stmt = ASRUtils::STMT(cptr_to_pointer);

                        ASR::asr_t* array_t = nullptr;

                        Vec<ASR::dimension_t> dims;
                        dims.reserve(al, 1);
                        ASR::dimension_t dims_;
                        dims_.m_start = nullptr;
                        dims_.m_length = nullptr;
                        dims_.loc = arg->base.loc;
                        dims.push_back(al, dims_);

                        array_t = ASR::make_Array_t(al, arg->base.loc, orig_arg_array_t->m_type,
                        dims.p, dims.size(), ASR::array_physical_typeType::PointerArray, ASR::memory_spaceType::Global);
                        ASR::asr_t* array_physical_cast = ASR::make_ArrayPhysicalCast_t(al, arg->base.loc, cast_expr, ASR::array_physical_typeType::DescriptorArray,
                                                        ASR::array_physical_typeType::PointerArray, ASRUtils::TYPE(array_t), nullptr);

                        a_args[i].m_value = ASRUtils::EXPR(array_physical_cast);
                    }
                }
            } else {
                // TODO: Make this a regular error. The current asr_utils.h is
                // not setup to return errors, so we need to refactor things.
                // For now we just do an assert.
                /*TODO: Remove this if check once intrinsic procedures are implemented correctly*/
                LCOMPILERS_ASSERT_MSG( ASRUtils::check_equal_type(arg_type, orig_arg_type, arg_expr, orig_arg_expr),
                    "ASRUtils::check_equal_type(" + ASRUtils::get_type_code(arg_type) + ", " +
                        ASRUtils::get_type_code(orig_arg_type) + ")");
            }
        }
        if( ASRUtils::is_array(arg_type) && ASRUtils::is_array(orig_arg_type) ) {
            ASR::Array_t* arg_array_t = ASR::down_cast<ASR::Array_t>(
                ASRUtils::type_get_past_pointer(arg_type));
            ASR::Array_t* orig_arg_array_t = ASR::down_cast<ASR::Array_t>(
                ASRUtils::type_get_past_pointer(orig_arg_type));
            bool is_orig_assumed_rank = false;
            if (orig_arg_array_t->m_physical_type == ASR::array_physical_typeType::AssumedRankArray) {
                is_orig_assumed_rank = true;
            }
            const bool char_to_assumed_type =
                (orig_arg_array_t->m_physical_type == ASR::array_physical_typeType::PointerArray ||
                 orig_arg_array_t->m_physical_type == ASR::array_physical_typeType::UnboundedPointerArray) &&
                ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(orig_arg_type)) &&
                ASRUtils::is_character(*ASRUtils::extract_type(arg_type));
            if( char_to_assumed_type ||
                (arg_array_t->m_physical_type != orig_arg_array_t->m_physical_type) ||
                (arg_array_t->m_physical_type == ASR::array_physical_typeType::DescriptorArray &&
                 arg_array_t->m_physical_type == orig_arg_array_t->m_physical_type &&
                 !ASRUtils::is_intrinsic_symbol(a_name_)) ) {
                ASR::call_arg_t physical_cast_arg;
                physical_cast_arg.loc = arg->base.loc;
                physical_cast_arg.m_by_reference = a_args[i].m_by_reference;
                Vec<ASR::dimension_t>* dimensions = nullptr;
                Vec<ASR::dimension_t> dimension_;
                dimension_.from_pointer_n_copy(al, orig_arg_array_t->m_dims, orig_arg_array_t->n_dims);
                ASR::ttype_t* physical_cast_type = ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(arg));
                ASR::expr_t* string_length = nullptr;
                // An assumed-rank dummy receives a descriptor of the actual
                // argument's rank. The dummy's own type is shared by every
                // call, so the target physical type is kept separately.
                ASR::array_physical_typeType cast_physical_type = orig_arg_array_t->m_physical_type;
                if (char_to_assumed_type) {
                    // A character actual passed to a bind(c) `type(*)` array
                    // dummy is received as the flat C buffer of its characters,
                    // not as an array of string descriptors.
                    cast_physical_type = ASR::array_physical_typeType::StringArraySinglePointer;
                }

                if (ASRUtils::is_pointer(physical_cast_type) &&
                    orig_arg_array_t->m_physical_type == ASR::array_physical_typeType::AssumedRankArray) {
                    // Use the actual argument's dimensions for the descriptor.
                    // Assumed-rank descriptors are passed by pointer, so the
                    // callee reads the rank field — no need for 15-slot descriptors.
                    dimension_.from_pointer_n_copy(al, arg_array_t->m_dims, arg_array_t->n_dims);
                    dimensions = &dimension_;
                    cast_physical_type = ASR::array_physical_typeType::DescriptorArray;
                } else if (ASRUtils::is_pointer(physical_cast_type) &&
                           orig_arg_array_t->m_physical_type != ASR::array_physical_typeType::FixedSizeArray) {
                    // A pointer actual keeps its own extents: leaving the
                    // dimensions empty keeps the actual argument's dimensions
                    // in the cast target, so the target is not the dummy's
                    // declared shape. A deferred-shape pointer stays deferred,
                    // for which the size gate emits no check (pre-existing).
                    dimensions = nullptr;
                } else if (ASRUtils::is_fixed_size_array(orig_arg_array_t->m_dims, orig_arg_array_t->n_dims)) {
                    dimensions = &dimension_;
                    string_length = ASRUtils::get_sequence_dummy_string_length(
                        arg_type, orig_arg_type, cast_physical_type);
                    if (string_length != nullptr &&
                            !ASRUtils::is_value_constant(string_length)) {
                        string_length = nullptr;
                        if (current_scope) {
                            // The length depends on the other arguments, like
                            // the extents below.
                            deferred_cast_dims.push_back({
                                i, arg, arg_array_t, orig_arg_type, orig_arg_array_t,
                                physical_cast_type, cast_physical_type,
                                is_orig_assumed_rank
                            });
                        }
                    }
                } else if (orig_arg_array_t->m_physical_type == ASR::array_physical_typeType::AssumedRankArray) {
                    // Use the actual argument's dimensions for the descriptor.
                    // Assumed-rank descriptors are passed by pointer, so the
                    // callee reads the rank field — no need for 15-slot descriptors.
                    dimension_.from_pointer_n_copy(al, arg_array_t->m_dims, arg_array_t->n_dims);
                    dimensions = &dimension_;
                    cast_physical_type = ASR::array_physical_typeType::DescriptorArray;
                } else if (arg_array_t->m_physical_type == ASR::array_physical_typeType::AssumedRankArray) {
                    // Assumed-rank actual argument (0 compile-time dims) passed
                    // to a known-rank formal parameter (e.g. inside select rank).
                    // Use the formal parameter's dimensions so the cast target
                    // type is a proper Array, not a bare element type.
                    dimensions = &dimension_;
                } else if (current_scope) {
                    bool has_non_deferred_dim = false;
                    for (size_t d = 0; d < dimension_.size(); d++) {
                        if (dimension_[d].m_length != nullptr ||
                                dimension_[d].m_start != nullptr) {
                            has_non_deferred_dim = true;
                            break;
                        }
                    }
                    if (!has_non_deferred_dim) {
                        // A deferred extent is part of the dummy's declared
                        // shape, not a symbol that has to be reachable from
                        // the caller: an assumed-size `a(*)` keeps it deferred
                        // for a data-pointer cast, while a descriptor cast
                        // keeps the actual argument's shape.
                        if (cast_physical_type !=
                                ASR::array_physical_typeType::DescriptorArray) {
                            for (size_t d = 0; d < dimension_.size(); d++) {
                                dimension_.p[d].loc = arg->base.loc;
                            }
                            dimensions = &dimension_;
                        } else {
                            dimensions = nullptr;
                        }
                    } else {
                        // Defer FunctionParam substitution in dependent dummy
                        // dimensions until all arguments have their physical
                        // casts so parameter order (e.g. `buf(dims(1))` before
                        // `dims(*)`) cannot expose un-cast actuals.
                        dimensions = nullptr;
                        deferred_cast_dims.push_back({
                            i, arg, arg_array_t, orig_arg_type, orig_arg_array_t,
                            physical_cast_type, cast_physical_type,
                            is_orig_assumed_rank
                        });
                    }
                }

                ASR::ttype_t* cast_target_type = build_cast_target_type(
                    arg, arg_array_t, orig_arg_type, physical_cast_type,
                    dimensions, cast_physical_type, is_orig_assumed_rank,
                    func_type->m_arg_types[i], string_length);
                physical_cast_arg.m_value = ASRUtils::EXPR(
                                                ASRUtils::make_ArrayPhysicalCast_t_util(
                                                    al,
                                                    arg->base.loc,
                                                    arg,
                                                    arg_array_t->m_physical_type,
                                                    cast_physical_type,
                                                    cast_target_type,
                                                    nullptr));
                a_args[i] = physical_cast_arg;
            }
        }
        if (ASRUtils::is_array(orig_arg_type) &&
                !ASRUtils::is_assumed_rank_array(orig_arg_type) &&
                (func_type->m_abi == ASR::abiType::BindC ||
                 ASRUtils::extract_physical_type(orig_arg_type) ==
                    ASR::array_physical_typeType::UnboundedPointerArray) &&
                ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(orig_arg_type)) &&
                ASRUtils::type_get_past_allocatable_pointer(arg_type)->type == ASR::String) {
            // A character scalar passed to a bind(c) `type(*)` array dummy is
            // received as the C buffer of its characters.
            Vec<ASR::dimension_t> one_dim; one_dim.reserve(al, 1);
            one_dim.push_back(al, {arg->base.loc, nullptr, nullptr});
            ASR::ttype_t* c_buffer_type = ASRUtils::make_Array_t_util(al, arg->base.loc,
                ASRUtils::type_get_past_allocatable_pointer(arg_type),
                one_dim.p, one_dim.size(), ASR::abiType::BindC, true,
                ASR::array_physical_typeType::StringArraySinglePointer, true, true);
            a_args[i].m_value = &cast_string_to_array(al, arg, c_buffer_type)->base;
            continue;
        }
        if(is_stringToArray_cast_needed(arg_type, orig_arg_type) &&
                !ASRUtils::is_assumed_rank_array(orig_arg_type)){
            a_args[i].m_value = &cast_string_to_array(al, arg, orig_arg_type)->base;
        }
    }

    if (!deferred_cast_dims.empty()) {
        // Resolve deferred dependent dimensions in dependency order so that
        // `FunctionParam(k)` always sees the finalized cast of `a_args[k]`.
        std::map<size_t, size_t> deferred_index_by_arg;
        for (size_t idx = 0; idx < deferred_cast_dims.size(); idx++) {
            deferred_index_by_arg[deferred_cast_dims[idx].arg_idx] = idx;
        }
        std::vector<int> resolve_state(deferred_cast_dims.size(), 0); // 0=unvisited, 1=visiting, 2=done

        struct CollectParamDeps : public ASR::BaseWalkVisitor<CollectParamDeps> {
            std::vector<size_t> params;
            void visit_FunctionParam(const ASR::FunctionParam_t& fp) {
                if (fp.m_param_number >= 0) {
                    params.push_back(static_cast<size_t>(fp.m_param_number));
                }
            }
        };

        std::function<void(size_t)> resolve_deferred = [&](size_t idx) {
            if (resolve_state[idx] != 0) {
                return;
            }
            resolve_state[idx] = 1;
            const DeferredCastDims& entry = deferred_cast_dims[idx];

            CollectParamDeps param_deps;
            for (size_t d = 0; d < entry.orig_arg_array_t->n_dims; d++) {
                if (entry.orig_arg_array_t->m_dims[d].m_start) {
                    param_deps.visit_expr(*entry.orig_arg_array_t->m_dims[d].m_start);
                }
                if (entry.orig_arg_array_t->m_dims[d].m_length) {
                    param_deps.visit_expr(*entry.orig_arg_array_t->m_dims[d].m_length);
                }
            }
            ASR::expr_t* string_length = ASRUtils::get_sequence_dummy_string_length(
                ASRUtils::expr_type(entry.arg), entry.orig_arg_type,
                entry.cast_physical_type);
            if (string_length != nullptr) {
                param_deps.visit_expr(*string_length);
            }
            for (size_t dep_arg : param_deps.params) {
                auto it = deferred_index_by_arg.find(dep_arg);
                if (it != deferred_index_by_arg.end() && resolve_state[it->second] == 0) {
                    resolve_deferred(it->second);
                }
            }

            Vec<ASR::dimension_t> dimension_;
            dimension_.from_pointer_n_copy(al, entry.orig_arg_array_t->m_dims,
                entry.orig_arg_array_t->n_dims);
            // Replace FunctionParam in dimensions and check whether its symbols are accessible from current_scope
            // Self is already in a_args (at the PASS position), so
            // FunctionParam indices align 1:1 with a_args indices.
            ReplaceFunctionParamWithArg r(al, a_args, n_args);
            SetChar temp_function_dependencies;
            CheckSymbolReplacer c(al, current_scope, temp_function_dependencies);
            ASRUtils::ExprStmtDuplicator caller_dup(al);
            caller_dup.allow_procedure_calls = true;
            caller_dup.success = true;

            bool valid_symbols = true;
            for (size_t d = 0; d < dimension_.size(); d++) {
                dimension_.p[d].loc = entry.arg->base.loc;
                if (dimension_[d].m_length == nullptr &&
                        dimension_[d].m_start == nullptr) {
                    if (entry.cast_physical_type ==
                            ASR::array_physical_typeType::DescriptorArray) {
                        valid_symbols = false;
                        break;
                    }
                    continue;
                }
                ASR::expr_t* replaced_length = r.replace_FunctionParam_with_arg(dimension_[d].m_length);
                ASR::expr_t* replaced_start = r.replace_FunctionParam_with_arg(dimension_[d].m_start);
                dimension_.p[d].m_length = (replaced_length == dimension_[d].m_length)
                    ? caller_dup.duplicate_expr(replaced_length) : replaced_length;
                dimension_.p[d].m_start = (replaced_start == dimension_[d].m_start)
                    ? caller_dup.duplicate_expr(replaced_start) : replaced_start;
                valid_symbols = c.check_and_update_symbols(dimension_[d].m_length) &&
                                c.check_and_update_symbols(dimension_[d].m_start) &&
                                !ASRUtils::has_unbounded_pointer_array_item(dimension_[d].m_length) &&
                                !ASRUtils::has_unbounded_pointer_array_item(dimension_[d].m_start);
                if (!valid_symbols) {
                    break;
                }
            }
            if (valid_symbols && string_length != nullptr) {
                ASR::expr_t* replaced_length = r.replace_FunctionParam_with_arg(string_length);
                string_length = (replaced_length == string_length)
                    ? caller_dup.duplicate_expr(replaced_length) : replaced_length;
                valid_symbols = c.check_and_update_symbols(string_length) &&
                                !ASRUtils::has_unbounded_pointer_array_item(string_length);
            }
            if (valid_symbols) {
                if (current_function_dependencies.has_value()) {
                    for (size_t j = 0; j < temp_function_dependencies.n; j++) {
                        current_function_dependencies->get().push_back(
                            al, temp_function_dependencies[j]);
                    }
                }
                ASR::ttype_t* cast_target_type = build_cast_target_type(
                    entry.arg, entry.arg_array_t, entry.orig_arg_type,
                    entry.physical_cast_type, &dimension_,
                    entry.cast_physical_type, entry.is_orig_assumed_rank,
                    func_type->m_arg_types[entry.arg_idx], string_length);
                a_args[entry.arg_idx].m_value = ASRUtils::EXPR(
                    ASRUtils::make_ArrayPhysicalCast_t_util(
                        al, entry.arg->base.loc, entry.arg,
                        entry.arg_array_t->m_physical_type,
                        entry.cast_physical_type, cast_target_type, nullptr));
            }
            resolve_state[idx] = 2;
        };

        for (size_t idx = 0; idx < deferred_cast_dims.size(); idx++) {
            resolve_deferred(idx);
        }
    }
}

// Whether `dt` is the designator `object%component` of the procedure pointer
// component `proc` itself, rather than the object the component belongs to.
// The object can be a component too, as `o%in` in `call o%in%p()`.
static bool is_procedure_component_designator(ASR::expr_t* dt, ASR::symbol_t* proc) {
    return ASR::is_a<ASR::StructInstanceMember_t>(*dt) &&
        ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::StructInstanceMember_t>(dt)->m_m) ==
        ASRUtils::symbol_get_past_external(proc);
}

void insert_self_arg(
    Allocator& al, ASR::symbol_t* a_name,
    ASR::call_arg_t*& a_args, size_t& n_args,
    ASR::expr_t* a_dt) {
    if (a_dt == nullptr) return;
    bool nopass = get_class_proc_nopass_val(a_name);
    if (nopass) return;

    size_t pass_idx = get_pass_arg_index(a_name);
    size_t total_args = std::max(n_args + 1, pass_idx + 1);
    Vec<ASR::call_arg_t> new_args;
    new_args.reserve(al, total_args);
    ASR::call_arg_t self_arg;
    self_arg.loc = a_dt->base.loc;
    if (ASR::is_a<ASR::Variable_t>(*symbol_get_past_external(a_name)) &&
        is_procedure_component_designator(a_dt, a_name)) {
        self_arg.m_value = ASR::down_cast<ASR::StructInstanceMember_t>(a_dt)->m_v;
    } else {
        self_arg.m_value = a_dt;
    }
    size_t explicit_i = 0;
    for (size_t i = 0; i < total_args; i++) {
        if (i == pass_idx) {
            new_args.push_back(al, self_arg);
        } else if (explicit_i < n_args) {
            new_args.push_back(al, a_args[explicit_i]);
            explicit_i++;
        } else {
            ASR::call_arg_t absent;
            absent.loc = a_dt->base.loc;
            absent.m_value = nullptr;
            new_args.push_back(al, absent);
        }
    }
    a_args = new_args.p;
    n_args = new_args.size();
}

// The type of a function reference whose result is an explicit-shape array
// with a constant extent below zero, or a character entity with a constant
// length below zero, which the actual arguments can give (`f(-3)` for a
// result `r(n)` or `character(len=n) :: r`), has extent or length zero there
// (Fortran 2018, 8.5.8.2 and 7.4.4.2).
static ASR::ttype_t* clamp_constant_result_extents(Allocator &al,
        ASR::ttype_t* type) {
    if (!type) {
        return type;
    }
    if (ASR::is_a<ASR::Allocatable_t>(*type)) {
        ASR::Allocatable_t* alloc = ASR::down_cast<ASR::Allocatable_t>(type);
        ASR::ttype_t* inner = clamp_constant_result_extents(al, alloc->m_type);
        if (inner == alloc->m_type) {
            return type;
        }
        return ASRUtils::TYPE(ASR::make_Allocatable_t(al, type->base.loc, inner));
    }
    if (ASR::is_a<ASR::Pointer_t>(*type)) {
        ASR::Pointer_t* ptr = ASR::down_cast<ASR::Pointer_t>(type);
        ASR::ttype_t* inner = clamp_constant_result_extents(al, ptr->m_type);
        if (inner == ptr->m_type) {
            return type;
        }
        return ASRUtils::TYPE(ASR::make_Pointer_t(al, type->base.loc, inner));
    }
    if (ASR::is_a<ASR::String_t>(*type)) {
        ASR::String_t* str = ASR::down_cast<ASR::String_t>(type);
        ASR::expr_t* value = str->m_len ? ASRUtils::expr_value(str->m_len) : nullptr;
        int64_t length = 0;
        if (value && ASRUtils::extract_value(value, length) && length < 0) {
            ASR::expr_t* zero = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al,
                str->m_len->base.loc, 0, ASRUtils::expr_type(str->m_len)));
            return ASRUtils::TYPE(ASR::make_String_t(al, type->base.loc,
                str->m_kind, zero, str->m_len_kind, str->m_physical_type));
        }
        return type;
    }
    if (!ASR::is_a<ASR::Array_t>(*type)) {
        return type;
    }
    ASR::Array_t* array = ASR::down_cast<ASR::Array_t>(type);
    ASR::ttype_t* elem_type = clamp_constant_result_extents(al, array->m_type);
    Vec<ASR::dimension_t> dims;
    dims.reserve(al, array->n_dims);
    bool clamped = (elem_type != array->m_type);
    for (size_t i = 0; i < array->n_dims; i++) {
        ASR::dimension_t dim = array->m_dims[i];
        ASR::expr_t* value = dim.m_length ? ASRUtils::expr_value(dim.m_length) : nullptr;
        int64_t length = 0;
        if (value && ASRUtils::extract_value(value, length) && length < 0) {
            dim.m_length = ASRUtils::make_IntegerConstant_util(al,
                dim.m_length->base.loc, 0, ASRUtils::expr_type(dim.m_length));
            clamped = true;
        }
        dims.push_back(al, dim);
    }
    if (!clamped) {
        return type;
    }
    return ASRUtils::TYPE(ASR::make_Array_t(al, type->base.loc, elem_type,
        dims.p, dims.size(), array->m_physical_type, array->m_memory_space));
}

ASR::asr_t* make_FunctionCall_t_util(
    Allocator &al, const Location &a_loc, ASR::symbol_t* a_name,
    ASR::symbol_t* a_original_name, ASR::call_arg_t* a_args, size_t n_args,
    ASR::ttype_t* a_type, ASR::expr_t* a_value, ASR::expr_t* a_dt, SymbolTable* current_scope, std::optional<std::reference_wrapper<SetChar>> current_function_dependencies,
    bool implicit_argument_casting) {

    Call_t_body(al, a_name, a_args, n_args, a_dt, nullptr, implicit_argument_casting,
        current_scope, current_function_dependencies);

    if( ASRUtils::is_array(a_type) && ASRUtils::is_elemental(a_name) &&
        !ASRUtils::is_fixed_size_array(a_type) &&
        !ASRUtils::is_dimension_dependent_only_on_arguments(a_type) ) {
        ASR::ttype_t* type_ = ASRUtils::extract_type(a_type);
        #define i32j(j) ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, a_loc, j, \
            ASRUtils::TYPE(ASR::make_Integer_t(al, a_loc, 4))))
        ASR::expr_t* i32one = i32j(1);
        // An argument of an optional dummy can be absent, and has no shape then
        ASR::Function_t* function = ASRUtils::get_function(a_name);
        ASR::expr_t* shape_arg = nullptr;
        if (function != nullptr) {
            Vec<ASR::call_arg_t> args;
            args.from_pointer_n(a_args, n_args);
            shape_arg = find_first_array_arg_if_elemental(function, args);
        }
        for( size_t i = 0; i < n_args; i++ ) {
            if (a_args[i].m_value == nullptr ||
                    (shape_arg != nullptr && a_args[i].m_value != shape_arg)) {
                continue;
            }

            ASR::ttype_t* type = ASRUtils::expr_type(a_args[i].m_value);
            if (ASRUtils::is_array(type)) {
                ASR::dimension_t* m_dims = nullptr;
                size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, m_dims);
                if( ASRUtils::is_dimension_empty(m_dims, n_dims) ) {
                    Vec<ASR::dimension_t> m_dims_vec; m_dims_vec.reserve(al, n_dims);
                    for( size_t j = 0; j < n_dims; j++ ) {
                        ASR::dimension_t m_dim_vec;
                        m_dim_vec.loc = m_dims[j].loc;
                        m_dim_vec.m_start = i32one;
                        // `dim` of ArraySize is a dimension of the argument
                        // itself; for a section such as `x(1,:)` that skips
                        // the scalar-subscripted dimensions of `x`.
                        m_dim_vec.m_length = ASRUtils::EXPR(ASRUtils::make_ArraySize_t_util(al, m_dims[j].loc,
                            a_args[i].m_value, i32j(j + 1), ASRUtils::expr_type(i32one), nullptr));
                        m_dims_vec.push_back(al, m_dim_vec);
                    }
                    m_dims = m_dims_vec.p;
                    n_dims = m_dims_vec.size();
                }
                a_type = ASRUtils::make_Array_t_util(al, type->base.loc, type_, m_dims, n_dims,
                    ASR::abiType::Source, false, ASR::array_physical_typeType::DescriptorArray, true);
                break;
            }
        }
    }

    return make_FunctionCall_t_from_args(al, a_loc, a_name, a_original_name,
            a_args, n_args, clamp_constant_result_extents(al, a_type), a_value, a_dt);
}

ASR::asr_t* make_SubroutineCall_t_util(
    Allocator &al, const Location &a_loc, ASR::symbol_t* a_name,
    ASR::symbol_t* a_original_name, ASR::call_arg_t* a_args, size_t n_args,
    ASR::expr_t* a_dt, ASR::stmt_t** cast_stmt, bool implicit_argument_casting, SymbolTable* current_scope, std::optional<std::reference_wrapper<SetChar>> current_function_dependencies, bool a_strict_bounds_checking) {

    // Wrap a_dt as StructInstanceMember for procedure pointer components
    if( a_dt && ASR::is_a<ASR::Variable_t>(
        *ASRUtils::symbol_get_past_external(a_name)) &&
        ASR::is_a<ASR::FunctionType_t>(*ASRUtils::type_get_past_pointer(ASRUtils::symbol_type(a_name))) &&
        !is_procedure_component_designator(a_dt, a_name) ) {
        a_dt = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, a_loc,
            a_dt, a_name, import_procedure_type(al, ASRUtils::duplicate_type(al,
                ASRUtils::symbol_type(a_name)), current_scope), nullptr));
    }

    Call_t_body(al, a_name, a_args, n_args, a_dt, cast_stmt, implicit_argument_casting,
         current_scope, current_function_dependencies);

    return make_SubroutineCall_t_from_args(al, a_loc, a_name, a_original_name, a_args, n_args, a_dt, a_strict_bounds_checking);
}

ASR::expr_t* ASRBuilder::SubstringLen(ASR::expr_t* start, ASR::expr_t* end) {
    LCOMPILERS_ASSERT(start && end)
    ASR::ttype_t* type = type_get_past_allocatable_pointer(expr_type(start));
    int64_t start_const = 0, end_const = 0;
    bool is_start_const = extract_value(expr_value(start), start_const);
    if (is_start_const && extract_value(expr_value(end), end_const)) {
        return i_t(std::max<int64_t>(0, end_const - start_const + 1), type);
    }
    // A single character `(i:i)` and the whole string `(1:)` or `(:)` need no
    // check.
    bool is_single = ASR::is_a<ASR::Var_t>(*start) && ASR::is_a<ASR::Var_t>(*end) &&
        ASR::down_cast<ASR::Var_t>(start)->m_v == ASR::down_cast<ASR::Var_t>(end)->m_v;
    bool is_whole = ASR::is_a<ASR::StringLen_t>(*end) && is_start_const && start_const == 1;
    if (is_single || is_whole) {
        return Add(Sub(end, start), i_t(1, type));
    }
    // The difference of two bounds far out of range can overflow their kind.
    // `create_extent` holds the length only once, so that a function call in a
    // bound is not repeated and nested substrings do not grow exponentially.
    ASR::expr_t* len = Add(Sub(i2i_t(end, int64), i2i_t(start, int64)), i_t(1, int64));
    return i2i_t(Max::create_extent(al, len), type);
}

// Whether dummy argument `i` of `f` is optional, also after
// transform_optional_argument_functions, which adds a presence flag after it
static bool is_optional_dummy(const ASR::Function_t* f, size_t i) {
    ASR::Variable_t* dummy = i < f->n_args
        ? expr_to_variable_or_null(f->m_args[i]) : nullptr;
    if (dummy == nullptr) {
        return false;
    }
    ASR::Variable_t* next = i + 1 < f->n_args
        ? expr_to_variable_or_null(f->m_args[i + 1]) : nullptr;
    return dummy->m_presence == ASR::presenceType::Optional || (next &&
        std::string(next->m_name).rfind("__libasr_is_present_", 0) == 0);
}

ASR::expr_t* find_first_array_arg_if_elemental(
    const ASR::Function_t* f,
    const Vec<ASR::call_arg_t>& args
) {
    ASR::expr_t* first_array_argument = nullptr;
    bool is_elemental = ASRUtils::get_FunctionType(f)->m_elemental;
    if (!is_elemental || f->n_args == 0) {
        return first_array_argument;
    }
    for (size_t i=0; i < args.size(); i++) {
        if (args[i].m_value && is_array(ASRUtils::expr_type(args[i].m_value))) {
            if (is_optional_dummy(f, i)) {
                if (first_array_argument == nullptr) {
                    first_array_argument = args[i].m_value;
                }
                continue;
            }
            return args[i].m_value;
        }
    }
    return first_array_argument;
}

ASR::expr_t* elemental_call_shape_arg(const ASR::FunctionCall_t& call) {
    ASR::Function_t* function = get_function(call.m_name);
    if (function == nullptr) {
        return nullptr;
    }
    Vec<ASR::call_arg_t> args;
    args.from_pointer_n(call.m_args, call.n_args);
    return find_first_array_arg_if_elemental(function, args);
}

ASR::ttype_t* elemental_operation_type(Allocator& al, const ASR::Function_t* f,
        ASR::ttype_t* type, ASR::expr_t* left, ASR::expr_t* right) {
    Vec<ASR::call_arg_t> operands;
    operands.reserve(al, 2);
    operands.push_back(al, ASR::call_arg_t{ left->base.loc, left });
    operands.push_back(al, ASR::call_arg_t{ right->base.loc, right });
    ASR::expr_t* first_array_arg = find_first_array_arg_if_elemental(f, operands);
    if (first_array_arg == nullptr) {
        return nullptr;
    }
    ASR::dimension_t* array_dims = nullptr;
    size_t array_n_dims = extract_dimensions_from_ttype(
        expr_type(first_array_arg), array_dims);
    Vec<ASR::dimension_t> new_dims;
    new_dims.from_pointer_n_copy(al, array_dims, array_n_dims);
    return duplicate_type(al, type, &new_dims);
}

ASR::asr_t* make_StringFormat_t_util(Allocator &al, const Location &a_loc,
        ASR::expr_t* a_fmt, ASR::expr_t** a_args, size_t n_args, ASR::string_format_kindType a_kind,
        ASR::dtio_binding_t* a_dtio_bindings, size_t n_dtio_bindings, ASR::expr_t* a_dtio_unit,
        ASR::ttype_t* a_type, ASR::expr_t* a_value) {
    if (a_fmt && ASR::is_a<ASR::Var_t>(*a_fmt)) {
        ASR::Variable_t* fmt_str = ASR::down_cast<ASR::Variable_t>(ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(a_fmt)->m_v));
        if (ASR::is_a<ASR::String_t>(
                *ASRUtils::extract_type(fmt_str->m_type))) {
            ASR::String_t* str_type = ASR::down_cast<ASR::String_t>(
                ASRUtils::extract_type(fmt_str->m_type));
            if (str_type->m_physical_type != ASR::string_physical_typeType::DescriptorString) {
                a_fmt = ASRUtils::EXPR(ASR::make_StringPhysicalCast_t(
                    al,
                    a_fmt->base.loc,
                    a_fmt,
                    str_type->m_physical_type,
                    ASR::string_physical_typeType::DescriptorString,
                    a_type,
                    nullptr));
            }
        }
    }
    return ASR::make_StringFormat_t(al, a_loc, a_fmt, a_args, n_args, a_kind,
        a_dtio_bindings, n_dtio_bindings, a_dtio_unit, a_type, a_value);
}

ASR::expr_t* cast_to_descriptor(Allocator& al, ASR::expr_t* arg) {
    ASR::ttype_t* arg_type = ASRUtils::expr_type(arg);
    ASR::Array_t* arg_array_t = ASR::down_cast<ASR::Array_t>(
        ASRUtils::type_get_past_pointer(
            ASRUtils::type_get_past_allocatable(arg_type)));
    if( arg_array_t->m_physical_type != ASR::array_physical_typeType::DescriptorArray ) {
        return ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
            al, arg->base.loc, arg, arg_array_t->m_physical_type,
            ASR::array_physical_typeType::DescriptorArray,
            ASRUtils::duplicate_type(al, ASRUtils::expr_type(arg),
                nullptr, ASR::array_physical_typeType::DescriptorArray, true),
            nullptr));
    }
    return arg;
}

ASR::asr_t* make_IntrinsicElementalFunction_t_util(
    Allocator &al, const Location &a_loc, int64_t a_intrinsic_id,
    ASR::expr_t** a_args, size_t n_args, int64_t a_overload_id,
    ASR::ttype_t* a_type, ASR::expr_t* a_value) {

    for( size_t i = 0; i < n_args; i++ ) {
        if( a_args[i] == nullptr ) {
            continue;
        }
        ASR::expr_t* arg = a_args[i];
        ASR::ttype_t* arg_type = ASRUtils::type_get_past_allocatable(
            ASRUtils::type_get_past_pointer(ASRUtils::expr_type(arg)));

        if( ASRUtils::is_array(arg_type) ) {
            a_args[i] = cast_to_descriptor(al, arg);
            if( !ASRUtils::is_array(a_type) ) {
                ASR::Array_t* e = ASR::down_cast<ASR::Array_t>(
                    ASRUtils::type_get_past_allocatable(
                        ASRUtils::type_get_past_pointer(arg_type)));
                a_type = TYPE(ASR::make_Array_t(al, a_type->base.loc, a_type,
                                    e->m_dims, e->n_dims, e->m_physical_type, e->m_memory_space));
            }
        }
    }

    return ASR::make_IntrinsicElementalFunction_t(al, a_loc, a_intrinsic_id,
        a_args, n_args, a_overload_id, a_type, a_value);
}

ASR::asr_t* make_IntrinsicArrayFunction_t_util(
    Allocator &al, const Location &a_loc, int64_t arr_intrinsic_id,
    ASR::expr_t** a_args, size_t n_args, int64_t a_overload_id,
    ASR::ttype_t* a_type, ASR::expr_t* a_value) {

    for( size_t i = 0; i < n_args; i++ ) {
        if( a_args[i] == nullptr ) {
            continue;
        }
        ASR::expr_t* arg = a_args[i];
        ASR::ttype_t* arg_type = ASRUtils::type_get_past_allocatable(
            ASRUtils::type_get_past_pointer(ASRUtils::expr_type(arg)));

        if( ASRUtils::is_array(arg_type) ) {
            a_args[i] = cast_to_descriptor(al, arg);
        }
    }

    return ASR::make_IntrinsicArrayFunction_t(al, a_loc, arr_intrinsic_id,
        a_args, n_args, a_overload_id, a_type, a_value);
}

ASR::asr_t* make_ThisImageCoarray_t_util(
    Allocator &al, const Location &a_loc, ASR::expr_t** a_args,
    size_t n_args, ASR::ttype_t* a_type) {
    return make_IntrinsicArrayFunction_t_util(al, a_loc,
        static_cast<int64_t>(IntrinsicArrayFunctions::ThisImageCoarray),
        a_args, n_args, 0, a_type, nullptr);
}

ASR::Variable_t* rightmost_part_variable(ASR::expr_t* x) {
    while (ASR::is_a<ASR::ArrayPhysicalCast_t>(*x)) {
        x = ASR::down_cast<ASR::ArrayPhysicalCast_t>(x)->m_arg;
    }
    ASR::symbol_t* sym = nullptr;
    if (ASR::is_a<ASR::Var_t>(*x)) {
        sym = ASR::down_cast<ASR::Var_t>(x)->m_v;
    } else if (ASR::is_a<ASR::StructInstanceMember_t>(*x)) {
        sym = ASR::down_cast<ASR::StructInstanceMember_t>(x)->m_m;
    } else {
        return nullptr;
    }
    sym = symbol_get_past_external(sym);
    if (!ASR::is_a<ASR::Variable_t>(*sym)) {
        return nullptr;
    }
    return ASR::down_cast<ASR::Variable_t>(sym);
}

bool is_simply_contiguous(ASR::expr_t* x) {
    switch (x->type) {
        case ASR::exprType::ArrayPhysicalCast:
            return is_simply_contiguous(ASR::down_cast<ASR::ArrayPhysicalCast_t>(x)->m_arg);
        case ASR::exprType::BufferCast:
            return is_simply_contiguous(ASR::down_cast<ASR::BufferCast_t>(x)->m_arg);
        case ASR::exprType::FunctionCall: {
            // A function, a type-bound procedure, a dummy procedure or a
            // procedure pointer
            ASR::symbol_t* fn = symbol_get_past_external(
                ASR::down_cast<ASR::FunctionCall_t>(x)->m_name);
            if (!ASR::is_a<ASR::Function_t>(*fn) &&
                    !ASR::is_a<ASR::StructMethodDeclaration_t>(*fn) &&
                    !(ASR::is_a<ASR::Variable_t>(*fn) &&
                        ASR::down_cast<ASR::Variable_t>(fn)->m_type_declaration != nullptr &&
                        ASR::is_a<ASR::Function_t>(*symbol_get_past_external(
                            ASR::down_cast<ASR::Variable_t>(fn)->m_type_declaration)))) {
                return false;
            }
            ASR::Function_t* function = get_function(fn);
            ASR::expr_t* result = function != nullptr ? function->m_return_var : nullptr;
            if (result == nullptr || !ASR::is_a<ASR::Var_t>(*result)) {
                return false;
            }
            ASR::symbol_t* result_sym = symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(result)->m_v);
            return ASR::is_a<ASR::Variable_t>(*result_sym) &&
                ASR::down_cast<ASR::Variable_t>(result_sym)->m_contiguous_attr;
        }
        case ASR::exprType::Var:
        case ASR::exprType::StructInstanceMember:
            return is_contiguous_array_designator(x);
        case ASR::exprType::ArraySection: {
            ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(x);
            ASR::Variable_t* v = rightmost_part_variable(section->m_v);
            if (v == nullptr || !is_array(v->m_type) ||
                    is_possibly_discontiguous_part(v)) {
                return false;
            }
            // Only the last subscript triplet may be other than `:`, it has
            // no stride and no subscript precedes a triplet.
            bool after_subscript = false;
            bool after_partial_triplet = false;
            for (size_t i = 0; i < section->n_args; i++) {
                ASR::array_index_t& idx = section->m_args[i];
                if (idx.m_left == nullptr && idx.m_step == nullptr) {
                    if (idx.m_right != nullptr && is_array(expr_type(idx.m_right))) {
                        return false;
                    }
                    after_subscript = true;
                    continue;
                }
                if (after_subscript || after_partial_triplet) {
                    return false;
                }
                int64_t step_val = 0;
                if (idx.m_step != nullptr && !(ASRUtils::extract_int64_from_constant(
                        idx.m_step, step_val) && step_val == 1)) {
                    return false;
                }
                auto is_bound = [&](ASR::expr_t* e, ASR::arrayboundType kind) {
                    if (e == nullptr) {
                        return true;
                    }
                    if (!ASR::is_a<ASR::ArrayBound_t>(*e)) {
                        // A bound of an explicit-shape array, as a constant
                        ASR::dimension_t* dims = nullptr;
                        size_t n_dims = extract_dimensions_from_ttype(v->m_type, dims);
                        int64_t value, start = 1, length;
                        return i < n_dims && dims[i].m_length != nullptr &&
                            extract_value(expr_value(e), value) &&
                            (dims[i].m_start == nullptr ||
                                extract_value(expr_value(dims[i].m_start), start)) &&
                            extract_value(expr_value(dims[i].m_length), length) &&
                            value == (kind == ASR::arrayboundType::LBound ?
                                start : start + length - 1);
                    }
                    ASR::ArrayBound_t* bound = ASR::down_cast<ASR::ArrayBound_t>(e);
                    int64_t bound_dim_val = 0;
                    return bound->m_bound == kind && rightmost_part_variable(bound->m_v) == v &&
                        bound->m_dim != nullptr &&
                        ASRUtils::extract_int64_from_constant(bound->m_dim, bound_dim_val) &&
                        bound_dim_val == static_cast<int64_t>(i + 1);
                };
                if (!is_bound(idx.m_left, ASR::arrayboundType::LBound) ||
                        !is_bound(idx.m_right, ASR::arrayboundType::UBound)) {
                    after_partial_triplet = true;
                }
            }
            return true;
        }
        default:
            return false;
    }
}

ASR::asr_t* make_Associate_t_util(
    Allocator &al, const Location &a_loc,
    ASR::expr_t* a_target, ASR::expr_t* a_value,
    ASR::pointer_bounds_formType a_form) {
    ASR::ttype_t* target_type = ASRUtils::expr_type(a_target);
    ASR::ttype_t* value_type = ASRUtils::expr_type(a_value);
    if( ASRUtils::is_array(target_type) && ASRUtils::is_array(value_type) ) {
        ASR::array_physical_typeType target_ptype = ASRUtils::extract_physical_type(target_type);
        ASR::array_physical_typeType value_ptype = ASRUtils::extract_physical_type(value_type);
        if( target_ptype != value_ptype ) {
            ASR::dimension_t *target_m_dims = nullptr, *value_m_dims = nullptr;
            size_t target_n_dims = ASRUtils::extract_dimensions_from_ttype(target_type, target_m_dims);
            size_t value_n_dims = ASRUtils::extract_dimensions_from_ttype(value_type, value_m_dims);
            Vec<ASR::dimension_t> dim_vec;
            Vec<ASR::dimension_t>* dim_vec_ptr = nullptr;
            if( (!ASRUtils::is_dimension_empty(target_m_dims, target_n_dims) ||
                !ASRUtils::is_dimension_empty(value_m_dims, value_n_dims)) &&
                target_ptype == ASR::array_physical_typeType::FixedSizeArray ) {
                if( !ASRUtils::is_dimension_empty(target_m_dims, target_n_dims) ) {
                    dim_vec.from_pointer_n(target_m_dims, target_n_dims);
                } else {
                    dim_vec.from_pointer_n(value_m_dims, value_n_dims);
                }
                dim_vec_ptr = &dim_vec;
            }
            a_value = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(al, a_loc, a_value,
                        value_ptype, target_ptype, ASRUtils::duplicate_type(al,
                        value_type, dim_vec_ptr, target_ptype, true), nullptr));
        }
    }
    return ASR::make_Associate_t(al, a_loc, a_target, a_value, a_form);
}

void extract_array_indices(ASR::expr_t* x, Allocator &al,
    Vec<ASR::array_index_t>& m_args, int& n_args) {
    if( x->type == ASR::exprType::ArrayItem ) {
        ASR::ArrayItem_t* arr = ASR::down_cast<ASR::ArrayItem_t>(x);
        for(size_t i = 0; i < arr->n_args; i++){
            if((arr->m_args[i].m_left && arr->m_args[i].m_right && arr->m_args[i].m_step) ||
                  (arr->m_args[i].m_right && ASRUtils::is_array(ASRUtils::expr_type(arr->m_args[i].m_right)))){
                m_args.push_back(al, arr->m_args[i]);
                n_args++;
            }
        }
        return ;
    } else if( x->type == ASR::exprType::ArraySection ) {
        ASR::ArraySection_t* arr = ASR::down_cast<ASR::ArraySection_t>(x);
        for(size_t i = 0; i < arr->n_args; i++){
            if((arr->m_args[i].m_left && arr->m_args[i].m_right && arr->m_args[i].m_step) ||
                  (arr->m_args[i].m_right && ASRUtils::is_array(ASRUtils::expr_type(arr->m_args[i].m_right)))){
                m_args.push_back(al, arr->m_args[i]);
                n_args++;
            }
        }
    }
}

void extract_indices(ASR::expr_t* x,
    ASR::array_index_t*& m_args, size_t& n_args) {
    if( x->type == ASR::exprType::ArrayItem ) {
        m_args = ASR::down_cast<ASR::ArrayItem_t>(x)->m_args;
        n_args = ASR::down_cast<ASR::ArrayItem_t>(x)->n_args;
        return ;
    } else if( x->type == ASR::exprType::ArraySection ) {
        m_args = ASR::down_cast<ASR::ArraySection_t>(x)->m_args;
        n_args = ASR::down_cast<ASR::ArraySection_t>(x)->n_args;
        return ;
    }

    m_args = nullptr;
    n_args = 0;
}

bool is_array_indexed_with_array_indices(ASR::array_index_t* m_args, size_t n_args) {
    for( size_t i = 0; i < n_args; i++ ) {
        if( m_args[i].m_left == nullptr &&
            m_args[i].m_right != nullptr &&
            m_args[i].m_step == nullptr &&
            ASRUtils::is_array(
                ASRUtils::expr_type(m_args[i].m_right)) ) {
            return true;
        }
    }

    return false;
}

ASR::expr_t* struct_base_lending_shape(ASR::ArrayItem_t* x) {
    if( is_array_indexed_with_array_indices(x->m_args, x->n_args) ||
        x->m_v == nullptr ||
        !ASR::is_a<ASR::StructInstanceMember_t>(*x->m_v) ) {
        return nullptr;
    }
    ASR::expr_t* base = ASR::down_cast<ASR::StructInstanceMember_t>(x->m_v)->m_v;
    if( base == nullptr || !ASRUtils::is_array(ASRUtils::expr_type(base)) ) {
        return nullptr;
    }
    // Every component between the base array and the one being indexed must
    // hold its value inline, or the reference denotes an array of
    // indirections, which this type representation cannot express. The part
    // of nonzero rank itself, such as the component `w` of a scalar in
    // `s%w%u(1)`, may be of any kind.
    ASR::expr_t* root = get_struct_member_chain_array_part(base);
    for( ASR::expr_t* e = base; e != root;
            e = ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_v ) {
        ASR::StructInstanceMember_t* member =
            ASR::down_cast<ASR::StructInstanceMember_t>(e);
        if( ASRUtils::is_allocatable(member->m_type) ||
            ASR::is_a<ASR::Pointer_t>(*member->m_type) ) {
            return nullptr;
        }
    }
    // The chain has to bottom out in an array variable or an array component
    // of a scalar, or in a section of one, as in `w(2:4)%u(1)`: a section is
    // an array in its own right, whose shape the reference takes. So is a
    // selection with a vector subscript, as in `w(idx)%u(1)` or
    // `w(idx, 2:3)%u(1)`. An element underneath is a scalar.
    if( is_vector_subscripted_selection(root) ) {
        return base;
    }
    if( ASR::is_a<ASR::ArraySection_t>(*root) ) {
        root = ASR::down_cast<ASR::ArraySection_t>(root)->m_v;
    }
    if( ASR::is_a<ASR::ArrayItem_t>(*root) ) {
        // The chain bottoms out in an element selection of its own, as in
        // `a%x(2)%u(2)`: `a%x(2)` reads one element of the component `x`
        // out of every element of `a`, and the subscripts of the whole
        // reference then select out of that array. The reference carries
        // the shape only if that inner selection itself lends the shape
        // of its base.
        ASR::ArrayItem_t* root_item = ASR::down_cast<ASR::ArrayItem_t>(root);
        if( !ASRUtils::is_array(root_item->m_type) ||
            struct_base_lending_shape(root_item) == nullptr ) {
            return nullptr;
        }
        return base;
    }
    if( !ASR::is_a<ASR::Var_t>(*root) &&
        !ASR::is_a<ASR::StructInstanceMember_t>(*root) ) {
        return nullptr;
    }
    ASR::ttype_t* root_type = ASRUtils::expr_type(root);
    if( root_type == nullptr || !ASRUtils::is_array(root_type) ) {
        return nullptr;
    }
    return base;
}

ASR::expr_t** vector_subscripted_struct_base(ASR::expr_t** expr_address) {
    ASR::expr_t** address = expr_address;
    while( true ) {
        ASR::expr_t* expr = *address;
        if( ASR::is_a<ASR::StructInstanceMember_t>(*expr) ) {
            address = &ASR::down_cast<ASR::StructInstanceMember_t>(expr)->m_v;
            continue;
        }
        if( address != expr_address && is_vector_subscripted_selection(expr) ) {
            return address;
        }
        // Past the element selection of `w(idx)%u(2)`, which is shaped
        // like the array below it.
        if( !ASR::is_a<ASR::ArrayItem_t>(*expr) ||
            struct_base_lending_shape(
                ASR::down_cast<ASR::ArrayItem_t>(expr)) == nullptr ) {
            return nullptr;
        }
        address = &ASR::down_cast<ASR::ArrayItem_t>(expr)->m_v;
    }
}

ASR::ttype_t* create_array_type_with_empty_dims(Allocator& al,
    size_t value_n_dims, ASR::ttype_t* value_type) {
    Vec<ASR::dimension_t> empty_dims; empty_dims.reserve(al, value_n_dims);
    for( size_t i = 0; i < value_n_dims; i++ ) {
        ASR::dimension_t empty_dim;
        Location loc; loc.first = 1, loc.last = 1;
        empty_dim.loc = loc;
        empty_dim.m_length = nullptr;
        empty_dim.m_start = nullptr;
        empty_dims.push_back(al, empty_dim);
    }
    return ASRUtils::make_Array_t_util(al, value_type->base.loc,
        ASRUtils::extract_type(value_type), empty_dims.p, empty_dims.size());
}

ASR::asr_t* make_ArrayItem_t_util(Allocator &al, const Location &a_loc,
    ASR::expr_t* a_v, ASR::array_index_t* a_args, size_t n_args, ASR::ttype_t* a_type,
    ASR::arraystorageType a_storage_format, ASR::expr_t* a_value,
    bool a_in_bounds) {
    if( ASR::is_a<ASR::ArrayPhysicalCast_t>(*a_v) && !(ASR::down_cast<ASR::ArrayPhysicalCast_t>(a_v)->m_old == ASR::array_physical_typeType::AssumedRankArray)) {
        a_v = ASR::down_cast<ASR::ArrayPhysicalCast_t>(a_v)->m_arg;
    }

    if( !ASRUtils::is_array_indexed_with_array_indices(a_args, n_args) ) {
        a_type = ASRUtils::extract_type(a_type);
    }

    if( ASRUtils::is_allocatable(a_type) ) {
        ASR::dimension_t* m_dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(a_type, m_dims);
        if( !ASRUtils::is_dimension_empty(m_dims, n_dims) ) {
            a_type = ASRUtils::create_array_type_with_empty_dims(
                al, n_dims, ASRUtils::extract_type(a_type));
            a_type = ASRUtils::TYPE(ASR::make_Allocatable_t(al, a_loc, a_type));
        }
    }

    ASRUtils::ExprStmtDuplicator type_duplicator(al);
    a_type = type_duplicator.duplicate_ttype(a_type);
    return ASR::make_ArrayItem_t(al, a_loc, a_v, a_args,
        n_args, a_type, a_storage_format, a_value, a_in_bounds);
}

ASR::ttype_t* make_Pointer_t_util(Allocator& al, const Location& loc, ASR::ttype_t* type) {
    if( ASRUtils::is_array(type) && !ASRUtils::is_assumed_rank_array(type) ) {
        ASR::dimension_t* m_dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, m_dims);
        // A pointer to an array must be a descriptor with deferred shape,
        // so drop the dimensions if any of them still carries a length or
        // if the array is not a descriptor. Checking only whether some
        // dimension is empty is not enough: an assumed-size array such as
        // `a(1, *)` has an empty last dimension but an explicit first one,
        // and `a(*)` has no length at all but is not a descriptor.
        bool needs_descriptor = !ASRUtils::is_array_physically_descriptor(type);
        for( size_t i = 0; i < n_dims && !needs_descriptor; i++ ) {
            needs_descriptor = m_dims[i].m_length != nullptr;
        }
        if( needs_descriptor ) {
            type = ASRUtils::duplicate_type_with_empty_dims(al, type);
        }
    }

    return ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, type));
}

bool is_argument_of_type_CPtr(ASR::expr_t *var) {
    bool is_argument = false;
    if (ASR::is_a<ASR::CPtr_t>(*expr_type(var))) {
        if (ASR::is_a<ASR::Var_t>(*var)) {
            ASR::symbol_t *var_sym = ASR::down_cast<ASR::Var_t>(var)->m_v;
            if (ASR::is_a<ASR::Variable_t>(*var_sym)) {
                ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(var_sym);
                if (v->m_intent == intent_local ||
                    v->m_intent == intent_return_var ||
                    !v->m_intent) {
                    is_argument = false;
                } else {
                    is_argument = true;
                }
            }
        }
    }
    return is_argument;
}

void promote_arguments_kinds(Allocator &al, const Location &loc,
        Vec<ASR::expr_t*> &args, diag::Diagnostics &diag,
        bool use_first_array_kind) {
    int target_kind = -1;
    for (size_t i = 0; i < args.size(); i++) {
        ASR::ttype_t *arg_type = ASRUtils::expr_type(args[i]);
        int kind = ASRUtils::extract_kind_from_ttype_t(arg_type);
        if (use_first_array_kind && is_array(arg_type)){
            target_kind = kind;
            break;
        }
        if (kind > target_kind) {
            target_kind = kind;
        }
    }

    for (size_t i = 0; i < args.size(); i++) {
        ASR::ttype_t *arg_type = ASRUtils::expr_type(args[i]);
        int kind = ASRUtils::extract_kind_from_ttype_t(arg_type);
        if (kind==target_kind) {
            continue;
        }
        ASR::ttype_t *arg_elem_type = ASRUtils::extract_type(arg_type);
        ASR::ttype_t *target_type = nullptr;
        ASR::cast_kindType cast_kind;
        if (ASR::is_a<ASR::Real_t>(*arg_elem_type)) {
            target_type = ASRUtils::TYPE(ASR::make_Real_t(al, loc, target_kind));
            cast_kind = ASR::cast_kindType::RealToReal;
        } else if (ASR::is_a<ASR::Integer_t>(*arg_elem_type)) {
            target_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, target_kind));
            cast_kind = ASR::cast_kindType::IntegerToInteger;
        } else {
            diag.semantic_error_label("Unsupported argument type for kind adjustment", {loc},
                "help: ensure all arguments are of a convertible type");
            continue;
        }
        if (is_array(arg_type)) {
            ASR::dimension_t *m_dims = nullptr;
            size_t n_dims = ASRUtils::extract_dimensions_from_ttype(arg_type, m_dims);
            target_type = ASRUtils::make_Array_t_util(al, loc, target_type, m_dims, n_dims);
            args.p[i] = EXPR(ASRUtils::make_Cast_t_value(
                al, loc, args[i], cast_kind, target_type));
        } else if (ASR::is_a<ASR::RealConstant_t>(*args[i]) &&
                (kind == 4 || kind == 8)) {
            // The m_r payload of a kind 10 or 16 constant is a pointer, so
            // only kind 4 and 8 constants hold a double that can be widened
            args.p[i] = ASRUtils::make_RealConstant_util(al, loc,
                ASR::down_cast<ASR::RealConstant_t>(args[i])->m_r,
                target_type);
        } else if (ASR::is_a<ASR::RealConstant_t>(*args[i])) {
            // A real(10) constant widened to real(16) exactly
            ASR::expr_t* cast = EXPR(ASRUtils::make_Cast_t_value(
                al, loc, args[i], cast_kind, target_type));
            if (ASRUtils::expr_value(cast)) {
                args.p[i] = ASRUtils::expr_value(cast);
            } else {
                args.p[i] = cast;
            }
        } else if (ASR::is_a<ASR::IntegerConstant_t>(*args[i])) {
            if (ASRUtils::extract_kind_from_ttype_t(target_type) == 16) {
                args.p[i] = ASRUtils::make_IntegerConstant_i16(
                    al, loc, ASRUtils::extract_int128_value(args[i]),
                    target_type);
            } else {
                args.p[i] = ASRUtils::make_IntegerConstant_util(
                    al, loc, lf_i128_to_i64(ASRUtils::extract_int128_value(args[i])),
                    target_type);
            }
        } else {
            args.p[i] = EXPR(ASR::make_Cast_t(
                al, loc, args.p[i], cast_kind, target_type, nullptr, nullptr));
        }
    }
}

std::set<ASR::Function_t*> get_called_functions(ASR::stmt_t **body,
        size_t n_body, bool procedure_values) {
    struct Collector : BlockBodyWalkVisitor<Collector> {
        std::set<ASR::Function_t*> callees;
        bool procedure_values;
        explicit Collector(bool values) : procedure_values(values) {}
        void add(ASR::symbol_t *symbol) {
            symbol = symbol_get_past_external(symbol);
            if (!symbol) return;
            symbol = symbol_get_past_StructMethodDeclaration(symbol);
            if (symbol && ASR::is_a<ASR::Function_t>(*symbol)) {
                callees.insert(ASR::down_cast<ASR::Function_t>(symbol));
            }
        }
        void visit_FunctionCall(const ASR::FunctionCall_t &x) {
            add(x.m_name);
            ASR::BaseWalkVisitor<Collector>::visit_FunctionCall(x);
        }
        void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
            add(x.m_name);
            ASR::BaseWalkVisitor<Collector>::visit_SubroutineCall(x);
        }
        void visit_Var(const ASR::Var_t &x) {
            if (procedure_values) add(x.m_v);
        }
    };
    Collector collector(procedure_values);
    for (size_t i = 0; i < n_body; i++) collector.visit_stmt(*body[i]);
    return collector.callees;
}

bool is_side_effect_free_function(ASR::Function_t &fn,
        std::set<ASR::Function_t*> &visiting) {
    ASR::FunctionType_t *type = get_FunctionType(fn);
    if (type->m_pure) return true;
    if (type->m_deftype != ASR::deftypeType::Implementation ||
            fn.m_return_var == nullptr || !visiting.insert(&fn).second) {
        return false;
    }
    for (size_t i = 0; i < fn.n_args; i++) {
        if (!ASR::is_a<ASR::Var_t>(*fn.m_args[i])) return false;
        ASR::symbol_t *arg = ASR::down_cast<ASR::Var_t>(fn.m_args[i])->m_v;
        if (!ASR::is_a<ASR::Variable_t>(*arg) ||
                ASR::down_cast<ASR::Variable_t>(arg)->m_intent !=
                    ASR::intentType::In) {
            return false;
        }
    }
    struct Effects : BlockBodyWalkVisitor<Effects> {
        ASR::Function_t &fn;
        std::set<ASR::Function_t*> &visiting;
        bool free = true;
        Effects(ASR::Function_t &fn, std::set<ASR::Function_t*> &visiting)
            : fn(fn), visiting(visiting) {}
        void visit_stmt(const ASR::stmt_t &x) {
            switch (x.type) {
                case ASR::stmtType::Assignment:
                case ASR::stmtType::DoLoop:
                case ASR::stmtType::WhileLoop:
                case ASR::stmtType::If:
                case ASR::stmtType::Select:
                case ASR::stmtType::Exit:
                case ASR::stmtType::Cycle:
                case ASR::stmtType::Return:
                case ASR::stmtType::BlockCall:
                case ASR::stmtType::AssociateBlockCall:
                    BlockBodyWalkVisitor<Effects>::visit_stmt(x);
                    break;
                default:
                    free = false;
            }
        }
        void visit_Assignment(const ASR::Assignment_t &x) {
            ASR::expr_t *target = x.m_target;
            while (true) {
                if (ASR::is_a<ASR::ArrayItem_t>(*target)) {
                    target = ASR::down_cast<ASR::ArrayItem_t>(target)->m_v;
                } else if (ASR::is_a<ASR::ArraySection_t>(*target)) {
                    target = ASR::down_cast<ASR::ArraySection_t>(target)->m_v;
                } else if (ASR::is_a<ASR::StructInstanceMember_t>(*target)) {
                    target = ASR::down_cast<ASR::StructInstanceMember_t>(
                        target)->m_v;
                } else {
                    break;
                }
            }
            if (!ASR::is_a<ASR::Var_t>(*target)) {
                free = false;
            } else {
                ASR::symbol_t *s = ASR::down_cast<ASR::Var_t>(target)->m_v;
                if (!ASR::is_a<ASR::Variable_t>(*s)) {
                    free = false;
                } else {
                    ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(s);
                    SymbolTable *scope = v->m_parent_symtab;
                    while (scope != nullptr && scope != fn.m_symtab) {
                        scope = scope->parent;
                    }
                    if (scope == nullptr || (v->m_intent !=
                            ASR::intentType::Local && v->m_intent !=
                            ASR::intentType::ReturnVar) ||
                            v->m_storage == ASR::storage_typeType::Save ||
                            v->m_storage == ASR::storage_typeType::Threadprivate) {
                        free = false;
                    }
                }
            }
            BlockBodyWalkVisitor<Effects>::visit_Assignment(x);
        }
        void visit_FunctionCall(const ASR::FunctionCall_t &x) {
            ASR::symbol_t *callee = symbol_get_past_external(x.m_name);
            if (callee == nullptr || !ASR::is_a<ASR::Function_t>(*callee) ||
                    !is_side_effect_free_function(
                        *ASR::down_cast<ASR::Function_t>(callee), visiting)) {
                free = false;
            }
            BlockBodyWalkVisitor<Effects>::visit_FunctionCall(x);
        }
    };
    Effects effects(fn, visiting);
    for (size_t i = 0; i < fn.n_body && effects.free; i++) {
        effects.visit_stmt(*fn.m_body[i]);
    }
    visiting.erase(&fn);
    return effects.free;
}

bool struct_needs_member_init(ASR::Struct_t* s,
        std::set<ASR::Struct_t*>& visited) {
    if (!visited.insert(s).second) {
        return false;
    }
    for (ASR::Struct_t* c = s; c != nullptr;
            c = c->m_parent == nullptr ? nullptr
                : ASR::down_cast<ASR::Struct_t>(
                    symbol_get_past_external(c->m_parent))) {
        for (size_t i = 0; i < c->n_members; i++) {
            ASR::symbol_t* sym = symbol_get_past_external(
                c->m_symtab->get_symbol(c->m_members[i]));
            if (!ASR::is_a<ASR::Variable_t>(*sym)) {
                continue;
            }
            ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
            if (is_array(v->m_type)) {
                return true;
            }
            if (is_character(*v->m_type)
                    && !is_inline_character_struct_member(c, v->m_type)) {
                return true;
            }
            ASR::ttype_t* member_type = extract_type(v->m_type);
            if (is_class_type(member_type)) {
                return true;
            }
            // A pointer or allocatable member holds the address of another
            // object, whose members are not set up from here.
            if (ASR::is_a<ASR::StructType_t>(*member_type)
                    && !is_pointer(v->m_type) && !is_allocatable(v->m_type)) {
                ASR::symbol_t* member_struct = symbol_get_past_external(
                    v->m_type_declaration);
                if (member_struct != nullptr
                        && ASR::is_a<ASR::Struct_t>(*member_struct)
                        && struct_needs_member_init(
                            ASR::down_cast<ASR::Struct_t>(member_struct), visited)) {
                    return true;
                }
            }
        }
    }
    return false;
}

bool needs_struct_array_member_init(ASR::symbol_t* type_declaration,
        ASR::ttype_t* type) {
    if (!is_array(type)) {
        return false;
    }
    ASR::ttype_t* el_type = type_get_past_array(type);
    if (!ASR::is_a<ASR::StructType_t>(*el_type) || is_class_type(el_type)) {
        return false;
    }
    ASR::symbol_t* struct_sym = symbol_get_past_external(type_declaration);
    if (struct_sym == nullptr || !ASR::is_a<ASR::Struct_t>(*struct_sym)) {
        return false;
    }
    std::set<ASR::Struct_t*> visited;
    return struct_needs_member_init(
        ASR::down_cast<ASR::Struct_t>(struct_sym), visited);
}

int64_t constant_array_item_offset(ASR::ArrayItem_t* x) {
    ASR::dimension_t* dims = nullptr;
    size_t n_dims = extract_dimensions_from_ttype(expr_type(x->m_v), dims);
    if (n_dims == 0 || n_dims != x->n_args) {
        return -1;
    }
    int64_t offset = 0, stride = 1;
    for (size_t i = 0; i < n_dims; i++) {
        if (x->m_args[i].m_right == nullptr || dims[i].m_start == nullptr
                || dims[i].m_length == nullptr) {
            return -1;
        }
        int64_t index, start, length;
        if (!extract_value(expr_value(x->m_args[i].m_right), index)
                || !extract_value(expr_value(dims[i].m_start), start)
                || !extract_value(expr_value(dims[i].m_length), length)) {
            return -1;
        }
        if (index < start || index >= start + length) {
            return -1;
        }
        offset += (index - start) * stride;
        stride *= length;
    }
    return offset;
}

bool has_link_time_address(ASR::expr_t* d) {
    switch (d->type) {
        case ASR::exprType::Var: {
            ASR::symbol_t* sym = symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(d)->m_v);
            if (!ASR::is_a<ASR::Variable_t>(*sym)) {
                return false;
            }
            ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
            // A coarray's storage comes from `prif_allocate_coarray` at run
            // time, and an allocatable's from the allocation: the global that
            // names one holds an address the run time writes, rather than
            // being the storage itself.
            if (v->n_codims > 0 || is_allocatable_or_pointer(v->m_type)) {
                return false;
            }
            return is_module_variable(*v);
        }
        case ASR::exprType::ArrayItem: {
            ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(d);
            return constant_array_item_offset(item) >= 0
                && has_link_time_address(item->m_v);
        }
        case ASR::exprType::StructInstanceMember: {
            ASR::StructInstanceMember_t* member =
                ASR::down_cast<ASR::StructInstanceMember_t>(d);
            // A pointer or allocatable component holds an address that is
            // read at run time rather than storage of its own.
            if (is_allocatable_or_pointer(expr_type(member->m_v))) {
                return false;
            }
            return has_link_time_address(member->m_v);
        }
        default: {
            return false;
        }
    }
}

bool has_only_static_component_targets(ASR::symbol_t* struct_sym) {
    ASR::Struct_t* s = ASR::down_cast<ASR::Struct_t>(
        symbol_get_past_external(struct_sym));
    if (s->m_parent != nullptr
            && !has_only_static_component_targets(s->m_parent)) {
        return false;
    }
    for (size_t i = 0; i < s->n_members; i++) {
        ASR::symbol_t* sym = s->m_symtab->get_symbol(s->m_members[i]);
        if (sym == nullptr || !ASR::is_a<ASR::Variable_t>(*sym)) {
            continue;
        }
        ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
        if (is_pointer(var->m_type)
                && is_pointer_association_initializer(var->m_symbolic_value)
                && !has_static_pointer_target(*var)) {
            return false;
        }
        if (ASR::is_a<ASR::StructType_t>(*var->m_type)
                && !is_class_type(var->m_type)
                && var->m_type_declaration != nullptr
                && !has_only_static_component_targets(var->m_type_declaration)) {
            return false;
        }
    }
    return true;
}

bool ExprDependentOnlyOnArguments::returns_non_primitive_type(ASR::ttype_t* t) {
    if (!t) return false;
    if (ASR::is_a<ASR::Allocatable_t>(*t) ||
        ASR::is_a<ASR::Array_t>(*t)) return true;
    ASR::ttype_t* base = t;
    while (ASR::is_a<ASR::Allocatable_t>(*base))
        base = ASR::down_cast<ASR::Allocatable_t>(base)->m_type;
    while (ASR::is_a<ASR::Pointer_t>(*base))
        base = ASR::down_cast<ASR::Pointer_t>(base)->m_type;
    if (ASR::is_a<ASR::StructType_t>(*base) ||
        ASR::is_a<ASR::SymbolicExpression_t>(*base) ||
        ASR::is_a<ASR::List_t>(*base) ||
        ASR::is_a<ASR::Dict_t>(*base) ||
        ASR::is_a<ASR::Set_t>(*base) ||
        ASR::is_a<ASR::Tuple_t>(*base)) return true;
    if (ASR::is_a<ASR::String_t>(*base)) {
        ASR::String_t* str = ASR::down_cast<ASR::String_t>(base);
        return str->m_physical_type != ASR::string_physical_typeType::CChar;
    }
    return false;
}

void ReplaceFunctionParamWithArg::replace_ArrayPhysicalCast(ASR::ArrayPhysicalCast_t *x) {
    ASR::BaseExprReplacer<ReplaceFunctionParamWithArg>::replace_ArrayPhysicalCast(x);
    if (current_expr && ASRUtils::is_array(ASRUtils::expr_type(x->m_arg))) {
        ASR::array_physical_typeType actual_old =
            ASRUtils::extract_physical_type(ASRUtils::expr_type(x->m_arg));
        if (actual_old != x->m_old ||
                ASR::is_a<ASR::ArrayPhysicalCast_t>(*x->m_arg)) {
            replacements.push_back({current_expr, *current_expr});
            *current_expr = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                al, x->base.base.loc, x->m_arg, actual_old, x->m_new,
                x->m_type, x->m_value));
        }
    }
}

ASR::expr_t* ReplaceFunctionParamWithArg::replace_FunctionParam_with_arg(ASR::expr_t* t) {
    

    LCOMPILERS_ASSERT(replacements.empty()) 
    ASR::expr_t** current_copy = current_expr;
    current_expr = &t;
    
    replace_expr(t);
    current_expr = current_copy;

    ASRUtils::ExprStmtDuplicator duplicator(al);
    duplicator.allow_procedure_calls = true;
    duplicator.success = true;

    ASR::expr_t* tc = duplicator.duplicate_expr(t);
    LCOMPILERS_ASSERT(duplicator.success);

    for (auto it = replacements.rbegin(); it != replacements.rend(); ++it) {
        *(it->first) = it->second;
    }
    replacements.clear();
    for (auto &[arg, by_reference] : replaced_flags) {
        arg->m_by_reference = by_reference;
    }
    replaced_flags.clear();

    return tc;
}

ASR::ttype_t* ReplaceFunctionParamWithArg::replace_type(ASR::ttype_t* t) {
    if (!t) return t;
    const Location &loc = t->base.loc;
    switch (t->type) {
        case ASR::ttypeType::Pointer:
            return ASRUtils::TYPE(ASR::make_Pointer_t(al, loc,
                replace_type(ASR::down_cast<ASR::Pointer_t>(t)->m_type)));
        case ASR::ttypeType::Allocatable:
            return ASRUtils::TYPE(ASR::make_Allocatable_t(al, loc,
                replace_type(ASR::down_cast<ASR::Allocatable_t>(t)->m_type)));
        case ASR::ttypeType::String: {
            ASR::String_t* s = ASR::down_cast<ASR::String_t>(t);
            if (!s->m_len) return t;
            return ASRUtils::TYPE(ASR::make_String_t(al, loc, s->m_kind,
                replace_FunctionParam_with_arg(s->m_len), s->m_len_kind,
                s->m_physical_type));
        }
        case ASR::ttypeType::Array: {
            ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(t);
            Vec<ASR::dimension_t> dims;
            dims.reserve(al, arr->n_dims);
            for (size_t i = 0; i < arr->n_dims; i++) {
                ASR::dimension_t dim = arr->m_dims[i];
                if (dim.m_start) {
                    dim.m_start = replace_FunctionParam_with_arg(dim.m_start);
                }
                if (dim.m_length) {
                    dim.m_length = replace_FunctionParam_with_arg(dim.m_length);
                }
                dims.push_back(al, dim);
            }
            return ASRUtils::TYPE(ASR::make_Array_t(al, loc,
                replace_type(arr->m_type), dims.p, dims.size(),
                arr->m_physical_type, arr->m_memory_space));
        }
        default:
            return t;
    }
}

bool has_unbounded_pointer_array_item(ASR::expr_t* expr) {
    if (!expr) return false;
    class Visitor : public ASR::BaseWalkVisitor<Visitor> {
    public:
        bool found = false;
        void visit_ArrayItem(const ASR::ArrayItem_t& x) {
            if (found) return;
            ASR::ttype_t* v_type = ASRUtils::type_get_past_allocatable_pointer(
                ASRUtils::expr_type(x.m_v));
            if (ASR::is_a<ASR::Array_t>(*v_type)) {
                ASR::Array_t* arr_t = ASR::down_cast<ASR::Array_t>(v_type);
                if (arr_t->m_physical_type == ASR::array_physical_typeType::PointerArray ||
                    arr_t->m_physical_type == ASR::array_physical_typeType::UnboundedPointerArray) {
                    if (arr_t->n_dims < x.n_args) {
                        found = true;
                        return;
                    }
                    for (size_t r = 0; r + 1 < x.n_args; r++) {
                        if (arr_t->m_dims[r].m_length == nullptr) {
                            found = true;
                            return;
                        }
                    }
                    if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*x.m_v) &&
                        x.n_args > 0 &&
                        arr_t->m_dims[x.n_args - 1].m_start == nullptr &&
                        arr_t->m_dims[x.n_args - 1].m_length == nullptr) {
                        found = true;
                        return;
                    }
                }
            }
            ASR::BaseWalkVisitor<Visitor>::visit_ArrayItem(x);
        }
    };
    Visitor v;
    v.visit_expr(*expr);
    return v.found;
}

void ReplaceArgVisitor::replace_FunctionCall(ASR::FunctionCall_t* x) {
    ASR::BaseExprReplacer<ReplaceArgVisitor>::replace_FunctionCall(x);
    ASR::symbol_t* f = ASRUtils::symbol_get_past_external(x->m_name);
    ASR::symbol_t* owner = f ? ASRUtils::get_asr_owner(f) : nullptr;
    if (f && ASR::is_a<ASR::Function_t>(*f)) {
        if (owner && ASR::is_a<ASR::Module_t>(*owner)) {
            // Import a module function as external only if necessary
            ASR::symbol_t* new_es = import_symbol(al, x->m_name, current_scope);
            if (ASRUtils::symbol_parent_symtab(new_es)->get_counter() != current_scope->get_counter()) {
                ADD_ASR_DEPENDENCIES(current_scope, new_es, current_function_dependencies);
            }
            ASRUtils::insert_module_dependency(new_es, al, current_module_dependencies);
            x->m_name = new_es;
            if( x->m_original_name ) {
                // The original_name (e.g. a GenericProcedure) has to be
                // visible for modfile serialisation to find its table. A
                // generic is imported as `<generic>@<specific>`: its own
                // name would hide an entity the program names, such as the
                // intrinsic `len` for `len` of a module.
                ASR::symbol_t* original = ASRUtils::symbol_get_past_external(
                    x->m_original_name);
                std::string suffix = ASR::is_a<ASR::GenericProcedure_t>(*original) ||
                    ASR::is_a<ASR::CustomOperator_t>(*original)
                    ? "@" + std::string(ASRUtils::symbol_name(f)) : "";
                x->m_original_name = import_symbol(al,
                    x->m_original_name, current_scope,
                    ASR::accessType::Private, "", suffix);
                ASRUtils::insert_module_dependency(x->m_original_name,
                    al, current_module_dependencies);
            }
        } else {
            // A function of a program or procedure, or of the translation
            // unit (such as the getter through which a bound reads a
            // use-associated variable): nothing to import
            ADD_ASR_DEPENDENCIES(current_scope, x->m_name, current_function_dependencies);
        }
    } else if (f && owner && ASR::is_a<ASR::Struct_t>(*owner)) {
        // Type-bound procedure (StructMethodDeclaration) or procedure-pointer
        // component owned by a derived type: when substituting a polymorphic
        // dummy with a more specific derived type, re-resolve any overriding
        // binding on the substituted receiver, then import the member into the
        // calling scope (or its enclosing module) so it does not point into
        // the callee's symbol table.
        if (ASR::symbol_t* resolved = resolve_overridden_struct_method(x)) {
            f = resolved;
            x->m_name = f;
        }
        if (ASRUtils::symbol_parent_symtab(x->m_name)->get_counter() != current_scope->get_counter()) {
            ASR::symbol_t* new_es = import_struct_instance_member(al, x->m_name, current_scope);
            if (new_es) {
                x->m_name = new_es;
            }
        }
        if (ASRUtils::symbol_parent_symtab(x->m_name)->get_counter() != current_scope->get_counter()) {
            ADD_ASR_DEPENDENCIES(current_scope, x->m_name, current_function_dependencies);
        }
        ASRUtils::insert_module_dependency(x->m_name, al, current_module_dependencies);
        if (x->m_original_name) {
            ASR::symbol_t* original = ASRUtils::symbol_get_past_external(x->m_original_name);
            ASR::symbol_t* orig_owner = original ? ASRUtils::get_asr_owner(original) : nullptr;
            if (orig_owner && ASR::is_a<ASR::Struct_t>(*orig_owner)) {
                if (ASRUtils::symbol_parent_symtab(x->m_original_name)->get_counter() != current_scope->get_counter()) {
                    ASR::symbol_t* orig_es = import_struct_instance_member(al, x->m_original_name, current_scope);
                    if (orig_es) {
                        x->m_original_name = orig_es;
                    }
                }
            } else {
                std::string suffix = original && (ASR::is_a<ASR::GenericProcedure_t>(*original) ||
                    ASR::is_a<ASR::CustomOperator_t>(*original))
                    ? "@" + std::string(ASRUtils::symbol_name(f)) : "";
                x->m_original_name = import_symbol(al, x->m_original_name, current_scope,
                    ASR::accessType::Private, "", suffix);
            }
            ASRUtils::insert_module_dependency(x->m_original_name, al, current_module_dependencies);
        }
    }
}

static ASR::expr_t* expr_value_with_declared_bounds(
        Allocator &al, ASR::Var_t* x, ASR::expr_t* val) {
    if (!ASR::is_a<ASR::ArrayConstant_t>(*val)) {
        return val;
    }
    ASR::ttype_t* var_type = ASRUtils::symbol_type(x->m_v);
    if (!ASRUtils::is_array(var_type)) {
        return val;
    }
    ASR::ArrayConstant_t* arr_const = ASR::down_cast<ASR::ArrayConstant_t>(val);
    ASR::dimension_t *var_dims = nullptr, *val_dims = nullptr;
    size_t var_rank = ASRUtils::extract_dimensions_from_ttype(var_type, var_dims);
    size_t val_rank = ASRUtils::extract_dimensions_from_ttype(arr_const->m_type, val_dims);
    if (var_rank != val_rank) {
        return val;
    }
    ASRUtils::ExprStmtDuplicator duplicator(al);
    Vec<ASR::dimension_t> new_dims;
    new_dims.reserve(al, val_rank);
    bool has_non_default_lbound = false;
    for (size_t i = 0; i < val_rank; i++) {
        ASR::dimension_t d = val_dims[i];
        if (var_dims[i].m_start != nullptr) {
            int64_t lb_val = 0;
            bool is_one = ASRUtils::extract_int64_from_constant(
                ASRUtils::expr_value(var_dims[i].m_start), lb_val) && lb_val == 1;
            if (!is_one) {
                d.m_start = duplicator.duplicate_expr(var_dims[i].m_start);
                has_non_default_lbound = true;
            }
        }
        new_dims.push_back(al, d);
    }
    if (!has_non_default_lbound) {
        return val;
    }
    ASR::ttype_t* new_type = ASRUtils::duplicate_type(al, arr_const->m_type, &new_dims);
    return ASRUtils::EXPR(ASR::make_ArrayConstant_t(
        al, arr_const->base.base.loc, arr_const->m_n_data, arr_const->m_data,
        new_type, arr_const->m_storage_format));
}

void ReplaceArgVisitor::replace_Var(ASR::Var_t* x) {
    size_t arg_idx = 0;
    bool idx_found = false;
    // Finds the index of the argument to be used for substitution
    // Basically if we are calling maybe(string, ret_type=character(len=len(s)))
    // where string is a variable in current scope and s is one of the arguments
    // accepted by maybe i.e., maybe has a signature maybe(s). Then, we will
    // replace s with string. So, the call would become,
    // maybe(string, ret_type=character(len=len(string)))
    for( size_t j = 0; j < orig_func->n_args && !idx_found; j++ ) {
        if( ASR::is_a<ASR::Var_t>(*(orig_func->m_args[j])) ) {
            arg_idx = j;
            idx_found = ASR::down_cast<ASR::Var_t>(orig_func->m_args[j])->m_v == x->m_v;
        }
    }
    if( idx_found ) {
        LCOMPILERS_ASSERT(current_expr);
        *current_expr = orig_args[arg_idx].m_value;
    } else if (ASR::expr_t* val = ASRUtils::expr_value((ASR::expr_t*)x)) { // Replace Constant args
        *current_expr = expr_value_with_declared_bounds(al, x, val);
        if (*current_expr != val) {
            replace_expr(*current_expr);
        }
    } else if (x->m_v != nullptr && current_scope != nullptr &&
            !ASRUtils::is_named_from(x->m_v, current_scope)) {
        ASR::symbol_t* new_es = import_symbol(al, x->m_v, current_scope);
        if (new_es != x->m_v) {
            if (ASRUtils::symbol_parent_symtab(new_es)->get_counter() != current_scope->get_counter()) {
                ADD_ASR_DEPENDENCIES(current_scope, new_es, current_function_dependencies);
            }
            ASRUtils::insert_module_dependency(new_es, al, current_module_dependencies);
            x->m_v = new_es;
        }
    }
}

void ReplaceArgVisitor::replace_ArrayPhysicalCast(ASR::ArrayPhysicalCast_t* x) {
    ASR::BaseExprReplacer<ReplaceArgVisitor>::replace_ArrayPhysicalCast(x);
    if (current_expr && ASRUtils::is_array(ASRUtils::expr_type(x->m_arg))) {
        ASR::array_physical_typeType actual_old =
            ASRUtils::extract_physical_type(ASRUtils::expr_type(x->m_arg));
        if (actual_old != x->m_old ||
                ASR::is_a<ASR::ArrayPhysicalCast_t>(*x->m_arg)) {
            *current_expr = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                al, x->base.base.loc, x->m_arg, actual_old, x->m_new,
                x->m_type, x->m_value));
        }
    }
}

ASR::asr_t* ExprStmtWithScopeDuplicator::duplicate_FunctionPointerCast(ASR::FunctionPointerCast_t* x) {
    ASR::expr_t* m_arg = duplicate_expr(x->m_arg);
    ASR::symbol_t* m_to = x->m_to;
    if (m_to != nullptr) {
        std::string name = ASRUtils::symbol_name(m_to);
        ASR::symbol_t* resolved = use_resolve_symbol
            ? current_scope->resolve_symbol(name)
            : current_scope->get_symbol(name);
        if (resolved != nullptr) {
            m_to = resolved;
        }
    }
    ASR::ttype_t* m_type = duplicate_ttype(x->m_type);
    ASR::expr_t* m_value = duplicate_expr(x->m_value);
    return ASR::make_FunctionPointerCast_t(al, x->base.base.loc, m_arg, m_to,
        m_type, m_value);
}

ASR::asr_t* ExprStmtWithScopeDuplicator::duplicate_StructInstanceMember(ASR::StructInstanceMember_t* x) {
    ASR::expr_t* m_v = duplicate_expr(x->m_v);
    std::string member_name = ASRUtils::symbol_name(x->m_m);
    ASR::symbol_t* m_m = current_scope->resolve_symbol(member_name);
    if (m_m == nullptr) m_m = x->m_m;
    ASR::ttype_t* m_type = duplicate_ttype(x->m_type);
    ASR::expr_t* m_value = duplicate_expr(x->m_value);
    return ASR::make_StructInstanceMember_t(al, x->base.base.loc,
        m_v, m_m, m_type, m_value);
}

ASR::asr_t* ExprStmtWithScopeDuplicator::duplicate_FunctionCall(ASR::FunctionCall_t* x) {
    ASR::symbol_t* m_name = x->m_name;
    ASR::symbol_t* m_original_name = x->m_original_name;
    std::string name = ASRUtils::symbol_name(m_name);
    ASR::symbol_t* resolved = use_resolve_symbol
        ? current_scope->resolve_symbol(name)
        : current_scope->get_symbol(name);
    if (resolved) m_name = resolved;
    if (m_original_name) {
        std::string orig_name = ASRUtils::symbol_name(m_original_name);
        ASR::symbol_t* resolved_orig = use_resolve_symbol
            ? current_scope->resolve_symbol(orig_name)
            : current_scope->get_symbol(orig_name);
        if (resolved_orig) m_original_name = resolved_orig;
    }
    Vec<ASR::call_arg_t> m_args;
    m_args.reserve(al, x->n_args);
    for (size_t i = 0; i < x->n_args; i++) {
        ASR::call_arg_t call_arg_copy;
        call_arg_copy.loc = x->m_args[i].loc;
        call_arg_copy.m_value = duplicate_expr(x->m_args[i].m_value);
        call_arg_copy.m_by_reference = x->m_args[i].m_by_reference;
        m_args.push_back(al, call_arg_copy);
    }
    ASR::ttype_t* m_type = duplicate_ttype(x->m_type);
    ASR::expr_t* m_value = duplicate_expr(x->m_value);
    ASR::expr_t* m_dt = duplicate_expr(x->m_dt);
    return ASR::make_FunctionCall_t(al, x->base.base.loc, m_name,
        m_original_name, m_args.p, x->n_args, m_type, m_value, m_dt);
}

ASR::asr_t* ExprStmtWithScopeDuplicator::duplicate_SubroutineCall(ASR::SubroutineCall_t* x) {
    ASR::symbol_t* m_name = x->m_name;
    ASR::symbol_t* m_original_name = x->m_original_name;
    std::string name = ASRUtils::symbol_name(m_name);
    ASR::symbol_t* resolved = use_resolve_symbol
        ? current_scope->resolve_symbol(name)
        : current_scope->get_symbol(name);
    if (resolved) m_name = resolved;
    if (m_original_name) {
        std::string orig_name = ASRUtils::symbol_name(m_original_name);
        ASR::symbol_t* resolved_orig = use_resolve_symbol
            ? current_scope->resolve_symbol(orig_name)
            : current_scope->get_symbol(orig_name);
        if (resolved_orig) m_original_name = resolved_orig;
    }
    Vec<ASR::call_arg_t> m_args;
    m_args.reserve(al, x->n_args);
    for (size_t i = 0; i < x->n_args; i++) {
        ASR::call_arg_t call_arg_copy;
        call_arg_copy.loc = x->m_args[i].loc;
        call_arg_copy.m_value = duplicate_expr(x->m_args[i].m_value);
        call_arg_copy.m_by_reference = x->m_args[i].m_by_reference;
        m_args.push_back(al, call_arg_copy);
    }
    ASR::expr_t* m_dt = duplicate_expr(x->m_dt);
    return ASR::make_SubroutineCall_t(al, x->base.base.loc, m_name,
        m_original_name, m_args.p, x->n_args, m_dt,
        x->m_strict_bounds_checking);
}

void ReplaceWithFunctionParamVisitor::replace_Var(ASR::Var_t* x) {
    size_t arg_idx = 0;
    bool idx_found = false;
    std::string arg_name = ASRUtils::symbol_name(x->m_v);
    for( size_t j = 0; j < n_args && !idx_found; j++ ) {
        if( ASR::is_a<ASR::Var_t>(*(m_args[j])) ) {
            std::string arg_name_2 = std::string(ASRUtils::symbol_name(
                ASR::down_cast<ASR::Var_t>(m_args[j])->m_v));
            arg_idx = j;
            idx_found = arg_name_2 == arg_name;
        }
    }

    if( idx_found ) {
        LCOMPILERS_ASSERT(current_expr);
        ASR::ttype_t* t_ = replace_args_with_FunctionParam(
                            ASRUtils::symbol_type(x->m_v), current_scope);
        *current_expr = ASRUtils::EXPR(ASR::make_FunctionParam_t(
                            al, m_args[arg_idx]->base.loc, arg_idx,
                            t_, nullptr));
    } else if (ASR::is_a<ASR::Variable_t>(*x->m_v) &&
            is_entry_initialized_local(*ASR::down_cast<ASR::Variable_t>(x->m_v))) {
        // A local initialized on entry (e.g. the extent of an
        // explicit-shape dummy) stands for its initializer, which is
        // given in terms of the arguments.
        ASRUtils::ExprStmtDuplicator duplicator(al);
        *current_expr = duplicator.duplicate_expr(
            ASR::down_cast<ASR::Variable_t>(x->m_v)->m_symbolic_value);
        replace_expr(*current_expr);
    } else if (ASR::expr_t* val = ASRUtils::expr_value((ASR::expr_t*)x)) { // Replace Constant args
        *current_expr = expr_value_with_declared_bounds(al, x, val);
        if (*current_expr != val) {
            replace_expr(*current_expr);
        }
    }
}

// Copies a procedure argument's type so dimension and length expressions can
// mention FunctionParam, but keeps a derived type as the one node stored for
// its definition. A deep copy of StructType is the expanded component tree.
class ShareStructTypeDuplicator
    : public ASR::BaseExprStmtDuplicator<ShareStructTypeDuplicator> {
public:
    ShareStructTypeDuplicator(Allocator &al_)
        : ASR::BaseExprStmtDuplicator<ShareStructTypeDuplicator>(al_) {}

    ASR::asr_t* duplicate_StructType(ASR::StructType_t* x) {
        return (ASR::asr_t*) x;
    }
};

ASR::ttype_t* ReplaceWithFunctionParamVisitor::replace_args_with_FunctionParam(ASR::ttype_t* t, SymbolTable* current_scope) {
    this->current_scope = current_scope;

    ShareStructTypeDuplicator duplicator(al);
    duplicator.allow_procedure_calls = true;

    // We need to substitute all direct argument variable references with
    // FunctionParam.
    duplicator.success = true;
    t = duplicator.duplicate_ttype(t);
    LCOMPILERS_ASSERT(duplicator.success);
    replace_ttype(t);
    return t;
}

void SymbolDuplicator::duplicate_SymbolTable(SymbolTable* symbol_table,
    SymbolTable* destination_symtab) {
    for( auto& item: symbol_table->get_scope() ) {
        if (ASR::is_a<ASR::Variable_t>(*item.second)) {
            if (destination_symtab->get_symbol(item.first)) continue;
            // Keep declaration references intact until the complete scope
            // has been copied, including declarations that sort later.
            ExprStmtDuplicator node_duplicator(al);
            ASR::symbol_t *copy = duplicate_Variable(
                ASR::down_cast<ASR::Variable_t>(item.second),
                destination_symtab, node_duplicator);
            if (copy) destination_symtab->add_symbol(item.first, copy);
        } else {
            duplicate_symbol(item.second, destination_symtab);
        }
    }
    fixup_local_declarations(destination_symtab, symbol_table);
}

void SymbolDuplicator::remap_local_references(
        const std::vector<std::pair<ASR::Variable_t*, ASR::Variable_t*>> &variables,
        SymbolTable* destination_symtab) {
    for (auto &pair : variables) {
        ASR::Variable_t* orig = pair.first;
        ASR::Variable_t* copy = pair.second;
        ExprStmtWithScopeDuplicator node_duplicator(al, destination_symtab);
        node_duplicator.success = true;
        ASR::ttype_t* m_type = node_duplicator.duplicate_ttype(orig->m_type);
        ASR::expr_t* m_symbolic_value = node_duplicator.duplicate_expr(
            orig->m_symbolic_value);
        ASR::expr_t* m_value = node_duplicator.duplicate_expr(orig->m_value);
        if (!node_duplicator.success) {
            continue;
        }
        copy->m_type = m_type;
        copy->m_symbolic_value = m_symbolic_value;
        copy->m_value = m_value;
    }
}

void SymbolDuplicator::duplicate_symbol(ASR::symbol_t* symbol,
    SymbolTable* destination_symtab) {
    ASR::symbol_t* new_symbol = nullptr;
    std::string new_symbol_name = "";
    std::string symbol_name = ASRUtils::symbol_name(symbol);
    if (destination_symtab->get_symbol(symbol_name)) {
        return;
    }
    switch( symbol->type ) {
        case ASR::symbolType::ScopedVariableAttribute: {
            auto *attribute = ASR::down_cast<ASR::ScopedVariableAttribute_t>(symbol);
            new_symbol = ASR::down_cast<ASR::symbol_t>(
                ASR::make_ScopedVariableAttribute_t(al, symbol->base.loc,
                    destination_symtab, attribute->m_name,
                    attribute->m_variable,
                    attribute->m_is_volatile, attribute->m_is_asynchronous));
            new_symbol_name = attribute->m_name;
            break;
        }
        case ASR::symbolType::Variable: {
            ASR::Variable_t* variable = ASR::down_cast<ASR::Variable_t>(symbol);
            new_symbol = duplicate_Variable(variable, destination_symtab);
            new_symbol_name = variable->m_name;
            break;
        }
        case ASR::symbolType::Module: {
            ASR::Module_t* module = ASR::down_cast<ASR::Module_t>(symbol);
            new_symbol = duplicate_Module(module, destination_symtab);
            new_symbol_name = module->m_name;
            break;
        }
        case ASR::symbolType::ExternalSymbol: {
            ASR::ExternalSymbol_t* external_symbol = ASR::down_cast<ASR::ExternalSymbol_t>(symbol);
            new_symbol = duplicate_ExternalSymbol(external_symbol, destination_symtab);
            new_symbol_name = external_symbol->m_name;
            break;
        }
        case ASR::symbolType::AssociateBlock: {
            ASR::AssociateBlock_t* associate_block = ASR::down_cast<ASR::AssociateBlock_t>(symbol);
            new_symbol = duplicate_AssociateBlock(associate_block, destination_symtab);
            new_symbol_name = associate_block->m_name;
            break;
        }
        case ASR::symbolType::Function: {
            ASR::Function_t* function = ASR::down_cast<ASR::Function_t>(symbol);
            new_symbol = duplicate_Function(function, destination_symtab);
            new_symbol_name = function->m_name;
            break;
        }
        case ASR::symbolType::Block: {
            ASR::Block_t* block = ASR::down_cast<ASR::Block_t>(symbol);
            new_symbol = duplicate_Block(block, destination_symtab);
            new_symbol_name = block->m_name;
            break;
        }
        case ASR::symbolType::Struct: {
            ASR::Struct_t* struct_type = ASR::down_cast<ASR::Struct_t>(symbol);
            new_symbol = duplicate_Struct(struct_type, destination_symtab);
            new_symbol_name = struct_type->m_name;
            break;
        }
        case ASR::symbolType::Enum: {
            ASR::Enum_t* enum_t = ASR::down_cast<ASR::Enum_t>(symbol);
            new_symbol = duplicate_Enum(enum_t, destination_symtab);
            new_symbol_name = enum_t->m_name;
            break;
        }
        case ASR::symbolType::Union: {
            ASR::Union_t* union_t = ASR::down_cast<ASR::Union_t>(symbol);
            new_symbol = duplicate_Union(union_t, destination_symtab);
            new_symbol_name = union_t->m_name;
            break;
        }
        case ASR::symbolType::GenericProcedure: {
            ASR::GenericProcedure_t* generic_procedure = ASR::down_cast<ASR::GenericProcedure_t>(symbol);
            new_symbol = duplicate_GenericProcedure(generic_procedure, destination_symtab);
            new_symbol_name = generic_procedure->m_name;
            break;
        }
        case ASR::symbolType::CustomOperator: {
            ASR::CustomOperator_t* custom_operator = ASR::down_cast<ASR::CustomOperator_t>(symbol);
            new_symbol = duplicate_CustomOperator(custom_operator, destination_symtab);
            new_symbol_name = custom_operator->m_name;
            break;
        }
        case ASR::symbolType::StructMethodDeclaration: {
            ASR::StructMethodDeclaration_t* struct_method = ASR::down_cast<ASR::StructMethodDeclaration_t>(symbol);
            new_symbol = duplicate_StructMethodDeclaration(struct_method, destination_symtab);
            new_symbol_name = struct_method->m_name;
            break;
        }
        case ASR::symbolType::Namelist: {
            ASR::Namelist_t* namelist = ASR::down_cast<ASR::Namelist_t>(symbol);
            new_symbol = duplicate_Namelist(namelist, destination_symtab);
            new_symbol_name = namelist->m_group_name;
            break;
        }
        case ASR::symbolType::Requirement: {
            ASR::Requirement_t* requirement = ASR::down_cast<ASR::Requirement_t>(symbol);
            new_symbol = duplicate_Requirement(requirement, destination_symtab);
            new_symbol_name = requirement->m_name;
            break;
        }
        case ASR::symbolType::Template: {
            ASR::Template_t* template_sym = ASR::down_cast<ASR::Template_t>(symbol);
            new_symbol = duplicate_Template(template_sym, destination_symtab);
            new_symbol_name = template_sym->m_name;
            break;
        }
        case ASR::symbolType::CommonBlock: {
            ASR::CommonBlock_t* common_block = ASR::down_cast<ASR::CommonBlock_t>(symbol);
            new_symbol = duplicate_CommonBlock(common_block, destination_symtab);
            new_symbol_name = common_block->m_name;
            break;
        }
        default: {
            throw LCompilersException("Duplicating ASR::symbolType::" +
                    std::to_string(symbol->type) + " is not supported yet.");
        }
    }
    if( new_symbol ) {
        destination_symtab->add_symbol(new_symbol_name, new_symbol);
    }
}

ASR::symbol_t* SymbolDuplicator::duplicate_Variable(ASR::Variable_t* variable,
    SymbolTable* destination_symtab) {
    ExprStmtWithScopeDuplicator node_duplicator(al, destination_symtab);
    return duplicate_Variable(variable, destination_symtab, node_duplicator);
}

ASR::symbol_t* SymbolDuplicator::duplicate_AssociateBlock(ASR::AssociateBlock_t* associate_block,
    SymbolTable* destination_symtab) {
    SymbolTable* associate_block_symtab = al.make_new<SymbolTable>(destination_symtab);
    duplicate_SymbolTable(associate_block->m_symtab, associate_block_symtab);
    Vec<ASR::stmt_t*> new_body;
    new_body.reserve(al, associate_block->n_body);
    ASRUtils::ExprStmtDuplicator node_duplicator(al);
    node_duplicator.allow_procedure_calls = true;
    node_duplicator.allow_reshape = true;
    for( size_t i = 0; i < associate_block->n_body; i++ ) {
        node_duplicator.success = true;
        ASR::stmt_t* new_stmt = node_duplicator.duplicate_stmt(associate_block->m_body[i]);
        if( !node_duplicator.success ) {
            return nullptr;
        }
        new_body.push_back(al, new_stmt);
    }

    // node_duplicator_.allow_procedure_calls = true;

    return ASR::down_cast<ASR::symbol_t>(ASR::make_AssociateBlock_t(al,
                    associate_block->base.base.loc, associate_block_symtab,
                    associate_block->m_name, new_body.p, new_body.size()));
}

bool SymbolDuplicator::reduplicate_body_in_scope(SymbolTable *new_symtab,
        SymbolTable *orig_symtab,
        ASR::stmt_t **orig_body, size_t orig_n_body,
        Vec<ASR::stmt_t*> &new_body) {
    new_body.reserve(al, orig_n_body);
    ASRUtils::ExprStmtWithScopeDuplicator body_dup(al, new_symtab);
    body_dup.original_scope = orig_symtab;
    body_dup.use_resolve_symbol = true;
    body_dup.allow_procedure_calls = true;
    body_dup.allow_reshape = true;
    for (size_t i = 0; i < orig_n_body; i++) {
        body_dup.success = true;
        ASR::stmt_t* s = body_dup.duplicate_stmt(orig_body[i]);
        if (!body_dup.success) return false;
        new_body.push_back(al, s);
    }
    return true;
}

void SymbolDuplicator::fixup_declarations_in_scope(SymbolTable *new_scope,
        SymbolTable *orig_scope,
        std::vector<std::pair<SymbolTable*, SymbolTable*>> &copied_scopes) {
    copied_scopes.push_back({orig_scope, new_scope});
    DeclarationSymbolRemapper remapper(copied_scopes);
    for (auto &item : new_scope->get_scope()) {
        // The name in the scope of a component of a derived type of the
        // scope, or of an enclosing copied scope, refers to the component
        // of the copy of the type
        if (ASR::is_a<ASR::ExternalSymbol_t>(*item.second)) {
            ASR::ExternalSymbol_t *e = ASR::down_cast<ASR::ExternalSymbol_t>(
                item.second);
            ASR::asr_t *owner = ASRUtils::symbol_parent_symtab(
                e->m_external)->asr_owner;
            if (owner == nullptr || !ASR::is_a<ASR::symbol_t>(*owner) ||
                    !ASR::is_a<ASR::Struct_t>(*ASR::down_cast<ASR::symbol_t>(owner))) {
                continue;
            }
            ASR::symbol_t *type_sym = ASR::down_cast<ASR::symbol_t>(owner);
            SymbolTable *declared_in = ASRUtils::symbol_parent_symtab(type_sym);
            for (auto &scopes : copied_scopes) {
                if (declared_in != scopes.first) continue;
                ASR::symbol_t *type_copy = scopes.second->get_symbol(
                    ASRUtils::symbol_name(type_sym));
                if (type_copy != nullptr && ASR::is_a<ASR::Struct_t>(*type_copy)) {
                    ASR::symbol_t *member = ASR::down_cast<ASR::Struct_t>(
                        type_copy)->m_symtab->get_symbol(ASRUtils::symbol_name(
                            e->m_external));
                    if (member != nullptr) {
                        e->m_external = member;
                    }
                }
                break;
            }
            continue;
        }
        ASR::symbol_t *orig_sym = orig_scope->get_symbol(item.first);
        if (!orig_sym || orig_sym->type != item.second->type) continue;
        if (ASR::is_a<ASR::ScopedVariableAttribute_t>(*item.second) ||
                ASR::is_a<ASR::GenericProcedure_t>(*item.second) ||
                ASR::is_a<ASR::CustomOperator_t>(*item.second) ||
                ASR::is_a<ASR::StructMethodDeclaration_t>(*item.second)) {
            remapper.visit_symbol(*item.second);
            continue;
        }
        if (ASR::is_a<ASR::Variable_t>(*item.second)) {
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(item.second);
            v->m_type_declaration = remapper.remap(v->m_type_declaration);
            remapper.visit_Variable(*v);
            continue;
        }
        if (ASR::is_a<ASR::Struct_t>(*item.second)) {
            ASR::Struct_t *s = ASR::down_cast<ASR::Struct_t>(item.second);
            s->m_parent = remapper.remap(s->m_parent);
            s->m_kind_template = remapper.remap(s->m_kind_template);
        } else if (ASR::is_a<ASR::Enum_t>(*item.second)) {
            ASR::Enum_t *e = ASR::down_cast<ASR::Enum_t>(item.second);
            e->m_parent = remapper.remap(e->m_parent);
        } else if (ASR::is_a<ASR::Union_t>(*item.second)) {
            ASR::Union_t *u = ASR::down_cast<ASR::Union_t>(item.second);
            u->m_parent = remapper.remap(u->m_parent);
        }
        SymbolTable *new_nested = nullptr;
        // A derived type of the scope can declare a component with
        // another derived type of the scope
        if (ASR::is_a<ASR::Block_t>(*item.second) ||
                ASR::is_a<ASR::AssociateBlock_t>(*item.second) ||
                ASR::is_a<ASR::Function_t>(*item.second) ||
                ASR::is_a<ASR::Struct_t>(*item.second)) {
            new_nested = ASRUtils::symbol_symtab(item.second);
        }
        if (new_nested == nullptr) continue;
        SymbolTable *orig_nested = ASRUtils::symbol_symtab(orig_sym);
        if (orig_nested != nullptr && orig_nested != new_nested) {
            fixup_declarations_in_scope(new_nested, orig_nested,
                copied_scopes);
            if (ASR::is_a<ASR::Function_t>(*item.second)) {
                remapper.visit_ttype(
                    *ASR::down_cast<ASR::Function_t>(item.second)->m_function_signature);
            }
        }
    }
    copied_scopes.pop_back();
}

void SymbolDuplicator::fixup_nested_block_bodies(SymbolTable *new_scope,
        SymbolTable *orig_scope) {
    for (auto &item : new_scope->get_scope()) {
        ASR::symbol_t *orig_sym = orig_scope->get_symbol(
            item.first);
        if (!orig_sym) continue;
        if (ASR::is_a<ASR::AssociateBlock_t>(*item.second) &&
                ASR::is_a<ASR::AssociateBlock_t>(*orig_sym)) {
            ASR::AssociateBlock_t *new_ab =
                ASR::down_cast<ASR::AssociateBlock_t>(item.second);
            ASR::AssociateBlock_t *orig_ab =
                ASR::down_cast<ASR::AssociateBlock_t>(orig_sym);
            // Recurse into nested blocks first so their bodies are
            // fixed before we re-duplicate this level.
            fixup_nested_block_bodies(new_ab->m_symtab,
                orig_ab->m_symtab);
            Vec<ASR::stmt_t*> ab_body;
            if (reduplicate_body_in_scope(new_ab->m_symtab,
                    orig_ab->m_symtab,
                    orig_ab->m_body, orig_ab->n_body, ab_body)) {
                new_ab->m_body = ab_body.p;
                new_ab->n_body = ab_body.n;
            }
        } else if (ASR::is_a<ASR::Block_t>(*item.second) &&
                ASR::is_a<ASR::Block_t>(*orig_sym)) {
            ASR::Block_t *new_block =
                ASR::down_cast<ASR::Block_t>(item.second);
            ASR::Block_t *orig_block =
                ASR::down_cast<ASR::Block_t>(orig_sym);
            fixup_nested_block_bodies(new_block->m_symtab,
                orig_block->m_symtab);
            Vec<ASR::stmt_t*> block_body;
            if (reduplicate_body_in_scope(new_block->m_symtab,
                    orig_block->m_symtab,
                    orig_block->m_body, orig_block->n_body,
                    block_body)) {
                new_block->m_body = block_body.p;
                new_block->n_body = block_body.n;
            }
        }
    }
}

ASR::symbol_t* SymbolDuplicator::duplicate_Function(ASR::Function_t* function,
    SymbolTable* destination_symtab) {
    SymbolTable* function_symtab = al.make_new<SymbolTable>(destination_symtab);
    duplicate_SymbolTable(function->m_symtab, function_symtab);

    fixup_nested_block_bodies(function_symtab, function->m_symtab);

    Vec<ASR::stmt_t*> new_body;
    new_body.reserve(al, function->n_body);

    ASRUtils::ExprStmtWithScopeDuplicator scoped_node_duplicator(al, function_symtab);
    scoped_node_duplicator.allow_procedure_calls = true;
    scoped_node_duplicator.allow_reshape = true;

    for( size_t i = 0; i < function->n_body; i++ ) {
        scoped_node_duplicator.success = true;
        ASR::stmt_t* new_stmt = scoped_node_duplicator.duplicate_stmt(function->m_body[i]);
        if (!scoped_node_duplicator.success) {
            return nullptr;
        }
        new_body.push_back(al, new_stmt);
    }

    Vec<ASR::expr_t*> new_args;
    new_args.reserve(al, function->n_args);
    for( size_t i = 0; i < function->n_args; i++ ) {
        scoped_node_duplicator.success = true;
        ASR::expr_t* new_arg = scoped_node_duplicator.duplicate_expr(function->m_args[i]);
        if (!scoped_node_duplicator.success) {
            return nullptr;
        }
        new_args.push_back(al, new_arg);
    }

    ASR::expr_t* new_return_var = function->m_return_var;
    if( new_return_var ) {
        scoped_node_duplicator.success = true;
        new_return_var = scoped_node_duplicator.duplicate_expr(function->m_return_var);
        if (!scoped_node_duplicator.success) {
            return nullptr;
        }
    }

    ASR::FunctionType_t* function_type = ASRUtils::get_FunctionType(function);

    return ASR::down_cast<ASR::symbol_t>(make_Function_t_util(al,
        function->base.base.loc, function_symtab, function->m_name,
        function->m_dependencies, function->n_dependencies, new_args.p,
        new_args.size(), new_body.p, new_body.size(), new_return_var,
        function_type->m_abi, function->m_access, function_type->m_deftype,
        function_type->m_bindc_name, function_type->m_elemental, function_type->m_pure,
        function_type->m_module, function_type->m_inline, function_type->m_static,
        function_type->m_restrictions, function_type->n_restrictions,
        function_type->m_is_restriction, function->m_deterministic,
        function->m_side_effect_free, nullptr, nullptr, nullptr,
        function_type->m_exec_space));
}

ASR::symbol_t* SymbolDuplicator::duplicate_Module(ASR::Module_t* module_t,
    SymbolTable* destination_symtab) {
    SymbolTable* module_symtab = al.make_new<SymbolTable>(destination_symtab);
    duplicate_SymbolTable(module_t->m_symtab, module_symtab);

    return ASR::down_cast<ASR::symbol_t>(ASR::make_Module_t(
        al, module_t->base.base.loc, module_symtab,
        module_t->m_name, module_t->m_parent_module, module_t->m_dependencies,
        module_t->n_dependencies, module_t->m_loaded_from_mod, module_t->m_intrinsic,
        module_t->m_has_submodules, module_t->m_host_only_object,
        module_t->m_global_init, module_t->m_start_name, module_t->m_end_name
    ));
}

ASR::symbol_t* SymbolDuplicator::duplicate_Requirement(ASR::Requirement_t* requirement_t,
    SymbolTable* destination_symtab) {
    SymbolTable* requirement_symtab = al.make_new<SymbolTable>(destination_symtab);
    duplicate_SymbolTable(requirement_t->m_symtab, requirement_symtab);

    return ASR::down_cast<ASR::symbol_t>(ASR::make_Requirement_t(
        al, requirement_t->base.base.loc, requirement_symtab,
        requirement_t->m_name, requirement_t->m_args, requirement_t->n_args,
        requirement_t->m_requires, requirement_t->n_requires
    ));
}

ASR::symbol_t* SymbolDuplicator::duplicate_Template(ASR::Template_t* template_t,
    SymbolTable* destination_symtab) {
    SymbolTable* template_symtab = al.make_new<SymbolTable>(destination_symtab);
    duplicate_SymbolTable(template_t->m_symtab, template_symtab);

    return ASR::down_cast<ASR::symbol_t>(ASR::make_Template_t(
        al, template_t->base.base.loc, template_symtab,
        template_t->m_name, template_t->m_args, template_t->n_args,
        template_t->m_requires, template_t->n_requires
    ));
}

ASR::symbol_t* SymbolDuplicator::duplicate_Block(ASR::Block_t* block_t,
    SymbolTable* destination_symtab) {
    SymbolTable* block_symtab = al.make_new<SymbolTable>(destination_symtab);
    duplicate_SymbolTable(block_t->m_symtab, block_symtab);

    Vec<ASR::stmt_t*> new_body;
    new_body.reserve(al, block_t->n_body);
    ASRUtils::ExprStmtDuplicator node_duplicator(al);
    node_duplicator.allow_procedure_calls = true;
    node_duplicator.allow_reshape = true;
    for( size_t i = 0; i < block_t->n_body; i++ ) {
        node_duplicator.success = true;
        ASR::stmt_t* new_stmt = node_duplicator.duplicate_stmt(block_t->m_body[i]);
        if( !node_duplicator.success ) {
            return nullptr;
        }
        new_body.push_back(al, new_stmt);
    }

    return ASR::down_cast<ASR::symbol_t>(ASR::make_Block_t(al,
            block_t->base.base.loc, block_symtab, block_t->m_name,
            new_body.p, new_body.size()));
}

ASR::symbol_t* SymbolDuplicator::duplicate_Struct(ASR::Struct_t* struct_type_t,
    SymbolTable* destination_symtab) {
    SymbolTable* struct_type_symtab = al.make_new<SymbolTable>(destination_symtab);
    duplicate_SymbolTable(struct_type_t->m_symtab, struct_type_symtab);
    // The scope of a type has no procedures. The copy of an interface that
    // import_type_declaration made for a procedure pointer component belongs
    // to the scope that declares the type.
    std::vector<std::pair<std::string, ASR::Function_t*>> interfaces;
    for (auto &item : struct_type_symtab->get_scope()) {
        if (ASR::is_a<ASR::Function_t>(*item.second)) {
            interfaces.push_back({item.first,
                ASR::down_cast<ASR::Function_t>(item.second)});
        }
    }
    for (auto &item : interfaces) {
        struct_type_symtab->erase_symbol(item.first);
        item.second->m_symtab->parent = destination_symtab;
        destination_symtab->add_symbol(item.first, &item.second->base);
    }
    // Component duplication may import type declarations under fresh
    // `ExternalSymbol` names (e.g. `1_<type>`), so rebuild `m_dependencies`
    // from the duplicated members rather than copying stale names.
    SetChar deps;
    deps.reserve(al, struct_type_t->n_dependencies);
    for (auto &item : struct_type_symtab->get_scope()) {
        if (ASR::is_a<ASR::Variable_t>(*item.second)) {
            ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(item.second);
            if (var->m_type_declaration &&
                    std::string(ASRUtils::symbol_name(var->m_type_declaration)) !=
                    std::string(struct_type_t->m_name)) {
                deps.push_back(al, ASRUtils::symbol_name(var->m_type_declaration));
            }
            ASR::ttype_t *var_type = ASRUtils::type_get_past_pointer(var->m_type);
            if (ASR::is_a<ASR::EnumType_t>(*var_type)) {
                ASR::symbol_t *sym = ASR::down_cast<ASR::EnumType_t>(var_type)->m_enum_type;
                if (ASRUtils::symbol_parent_symtab(sym) != struct_type_symtab) {
                    deps.push_back(al, ASRUtils::symbol_name(sym));
                }
            }
        }
    }
    return ASR::down_cast<ASR::symbol_t>(ASR::make_Struct_t(
        al, struct_type_t->base.base.loc, struct_type_symtab,
        struct_type_t->m_name, struct_type_t->m_struct_signature, deps.p, deps.size(),
        struct_type_t->m_members, struct_type_t->n_members,
        struct_type_t->m_member_functions, struct_type_t->n_member_functions, struct_type_t->m_abi,
        struct_type_t->m_access, struct_type_t->m_is_packed, struct_type_t->m_is_abstract,
        struct_type_t->m_is_sequence,
        struct_type_t->m_initializers, struct_type_t->n_initializers, struct_type_t->m_alignment,
        struct_type_t->m_parent,
        struct_type_t->m_kind_params, struct_type_t->n_kind_params,
        struct_type_t->m_kind_template));
}

ASR::symbol_t* SymbolDuplicator::duplicate_Enum(ASR::Enum_t* enum_t,
    SymbolTable* destination_symtab) {
    SymbolTable* enum_symtab = al.make_new<SymbolTable>(destination_symtab);
    duplicate_SymbolTable(enum_t->m_symtab, enum_symtab);
    return ASR::down_cast<ASR::symbol_t>(ASR::make_Enum_t(
        al, enum_t->base.base.loc, enum_symtab, enum_t->m_name,
        enum_t->m_dependencies, enum_t->n_dependencies,
        enum_t->m_members, enum_t->n_members, enum_t->m_abi,
        enum_t->m_access, enum_t->m_enum_value_type, enum_t->m_type,
        enum_t->m_parent));
}

ASR::symbol_t* SymbolDuplicator::duplicate_Union(ASR::Union_t* union_t,
    SymbolTable* destination_symtab) {
    SymbolTable* union_symtab = al.make_new<SymbolTable>(destination_symtab);
    duplicate_SymbolTable(union_t->m_symtab, union_symtab);
    return ASR::down_cast<ASR::symbol_t>(ASR::make_Union_t(
        al, union_t->base.base.loc, union_symtab, union_t->m_name,
        union_t->m_dependencies, union_t->n_dependencies,
        union_t->m_members, union_t->n_members, union_t->m_abi,
        union_t->m_access, union_t->m_initializers, union_t->n_initializers,
        union_t->m_parent));
}

ASR::symbol_t* SymbolDuplicator::duplicate_StructMethodDeclaration(
    ASR::StructMethodDeclaration_t* structMethod,
    SymbolTable* destination_symtab) {
    return ASR::down_cast<ASR::symbol_t>(ASR::make_StructMethodDeclaration_t(
        al, structMethod->base.base.loc, destination_symtab,
        structMethod->m_name, structMethod->m_self_argument,
        structMethod->m_proc_name, structMethod->m_proc,
        structMethod->m_abi, structMethod->m_is_deferred,
        structMethod->m_is_nopass, structMethod->m_access));
}

ASR::symbol_t* SymbolDuplicator::duplicate_Namelist(ASR::Namelist_t* namelist,
    SymbolTable* destination_symtab) {
    Vec<ASR::symbol_t*> var_list;
    var_list.reserve(al, namelist->n_var_list);
    for (size_t i = 0; i < namelist->n_var_list; i++) {
        ASR::symbol_t* var = namelist->m_var_list[i];
        if (ASRUtils::symbol_parent_symtab(var) != namelist->m_parent_symtab) {
            var_list.push_back(al, var);
            continue;
        }
        std::string var_name = ASRUtils::symbol_name(var);
        ASR::symbol_t* new_var = destination_symtab->get_symbol(var_name);
        if (!new_var) {
            duplicate_symbol(var, destination_symtab);
            new_var = destination_symtab->get_symbol(var_name);
        }
        LCOMPILERS_ASSERT(new_var);
        var_list.push_back(al, new_var);
    }
    return ASR::down_cast<ASR::symbol_t>(ASR::make_Namelist_t(
        al, namelist->base.base.loc, destination_symtab,
        namelist->m_group_name, var_list.p, var_list.size(),
        namelist->m_access));
}

ASR::symbol_t* SymbolDuplicator::duplicate_CommonBlock(ASR::CommonBlock_t* common_block,
    SymbolTable* destination_symtab) {
    std::vector<ASR::Variable_t*> placed;
    auto copy_of = [&](ASR::symbol_t* variable) {
        std::string name = ASRUtils::symbol_name(variable);
        if (destination_symtab->get_symbol(name) == nullptr) {
            duplicate_symbol(variable, destination_symtab);
        }
        ASR::symbol_t* copy = destination_symtab->get_symbol(name);
        LCOMPILERS_ASSERT(copy != nullptr && ASR::is_a<ASR::Variable_t>(*copy));
        placed.push_back(ASR::down_cast<ASR::Variable_t>(copy));
        return copy;
    };
    Vec<ASR::symbol_t*> members;
    members.reserve(al, common_block->n_members);
    for (size_t i = 0; i < common_block->n_members; i++) {
        members.push_back(al, copy_of(common_block->m_members[i]));
    }
    Vec<ASR::common_association_t> associations;
    associations.reserve(al, common_block->n_associations);
    ExprStmtWithScopeDuplicator node_duplicator(al, destination_symtab);
    for (size_t i = 0; i < common_block->n_associations; i++) {
        ASR::common_association_t association = common_block->m_associations[i];
        association.m_variable = copy_of(association.m_variable);
        node_duplicator.success = true;
        association.m_designator = node_duplicator.duplicate_expr(
            association.m_designator);
        association.m_anchor = node_duplicator.duplicate_expr(
            association.m_anchor);
        LCOMPILERS_ASSERT(node_duplicator.success);
        associations.push_back(al, association);
    }
    ASR::symbol_t* copy = ASR::down_cast<ASR::symbol_t>(
        ASR::make_CommonBlock_t(al, common_block->base.base.loc,
            destination_symtab, common_block->m_name,
            common_block->m_block_name, common_block->m_link_name,
            members.p, members.size(), associations.p, associations.size(),
            common_block->m_abi, common_block->m_storage,
            common_block->m_role));
    for (ASR::Variable_t* variable : placed) {
        variable->m_common_block = copy;
    }
    return copy;
}

ASR::symbol_t* CheckSymbolReplacer::handle_symbol(ASR::symbol_t* x) {
    if (result) {
        ASR::symbol_t* y = current_scope->resolve_symbol(ASRUtils::symbol_name((x)));
        if (y == nullptr) {
            result = false;
        }
        if (y && ASR::is_a<ASR::ExternalSymbol_t>(*y)) {
            ASR::ExternalSymbol_t* ext = ASR::down_cast<ASR::ExternalSymbol_t>(y);
            if (ext->m_external == x) {
                return y;
            }
        }
        if (x != y) {
            result = false;
        }
    }
    return x;
}

void CheckSymbolReplacer::replace_StructInstanceMember(ASR::StructInstanceMember_t* x) {
    ASR::BaseExprReplacer<CheckSymbolReplacer>::replace_StructInstanceMember(x);
    if (!result) return;
    ASR::symbol_t* m_m = x->m_m;
    SymbolTable* m_m_scope = ASRUtils::symbol_parent_symtab(m_m);
    if (m_m_scope->get_counter() != current_scope->get_counter()) {
        ASR::symbol_t* imported = import_struct_instance_member(al, m_m, current_scope);
        if (imported) {
            x->m_m = imported;
        } else {
            result = false;
        }
    }
}

void RemoveArrayProcessingNodeReplacer::replace_ArrayBroadcast(ASR::ArrayBroadcast_t* x) {
    if (preserve_static_array_broadcast
            || (preserve_struct_array_broadcast
                && ASRUtils::is_array(x->m_type)
                && ASR::is_a<ASR::StructType_t>(
                    *ASRUtils::type_get_past_array(x->m_type)))) {
        ASR::BaseExprReplacer<RemoveArrayProcessingNodeReplacer>::
            replace_ArrayBroadcast(x);
        return;
    }
    *current_expr = x->m_array;
}

void RemoveArrayProcessingNodeVisitor::visit_Variable(const ASR::Variable_t& x) {
    ASR::Variable_t& xx = const_cast<ASR::Variable_t&>(x);
    bool preserve_copy = replacer.preserve_struct_array_broadcast;
    bool preserve_static_copy = replacer.preserve_static_array_broadcast;
    replacer.preserve_struct_array_broadcast = true;
    replacer.preserve_static_array_broadcast =
        (x.m_common_block != nullptr || x.m_abi == ASR::abiType::BindC
            || x.m_storage == ASR::storage_typeType::Threadprivate);
    if (xx.m_symbolic_value != nullptr) {
        ASR::expr_t** current_expr_copy = current_expr;
        current_expr = &(xx.m_symbolic_value);
        call_replacer();
        current_expr = current_expr_copy;
    }
    if (xx.m_value != nullptr) {
        ASR::expr_t** current_expr_copy = current_expr;
        current_expr = &(xx.m_value);
        call_replacer();
        current_expr = current_expr_copy;
    }
    replacer.preserve_struct_array_broadcast = preserve_copy;
    replacer.preserve_static_array_broadcast = preserve_static_copy;
}

void order_select_type_guards(ASR::type_stmt_t **guards, size_t n) {
    if (n <= 1) return;
    auto specificity = [](ASR::type_stmt_t *guard) {
        if (!ASR::is_a<ASR::ClassStmt_t>(*guard)) {
            return std::numeric_limits<int>::max();
        }
        auto *symbol = symbol_get_past_external(
            ASR::down_cast<ASR::ClassStmt_t>(guard)->m_sym);
        int depth = 0;
        std::set<ASR::symbol_t*> seen;
        while (symbol && ASR::is_a<ASR::Struct_t>(*symbol) &&
                seen.insert(symbol).second) {
            depth++;
            symbol = symbol_get_past_external(
                ASR::down_cast<ASR::Struct_t>(symbol)->m_parent);
        }
        return depth;
    };
    std::stable_sort(guards, guards + n,
        [&](ASR::type_stmt_t *a, ASR::type_stmt_t *b) {
            return specificity(a) > specificity(b);
        });
}

namespace {

bool is_scalar_plain_type_for_avail_ext(ASR::ttype_t *t) {
    if (!t) return false;
    switch (t->type) {
        case ASR::ttypeType::Integer:
        case ASR::ttypeType::UnsignedInteger:
        case ASR::ttypeType::Logical:
            return true;
        case ASR::ttypeType::Real: {
            int kind = ASR::down_cast<ASR::Real_t>(t)->m_kind;
            return kind == 4 || kind == 8;
        }
        default:
            return false;
    }
}

bool is_expr_eligible_for_avail_ext_asr(ASR::expr_t *e, SymbolTable *fn_symtab) {
    if (!e) return true;
    if (ASR::is_a<ASR::Var_t>(*e)) {
        ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(e)->m_v;
        if (!sym) return false;
        if (ASR::is_a<ASR::ExternalSymbol_t>(*sym) &&
                ASR::down_cast<ASR::ExternalSymbol_t>(sym)->m_external == nullptr) {
            return false;
        }
        ASR::symbol_t *s = ASRUtils::symbol_get_past_external(sym);
        if (!s || !ASR::is_a<ASR::Variable_t>(*s)) return false;
        ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(s);
        if (!is_scalar_plain_type_for_avail_ext(v->m_type)) return false;
        if (v->m_storage == ASR::storage_typeType::Parameter) {
            if (v->m_value == nullptr) return false;
            return is_expr_eligible_for_avail_ext_asr(v->m_value, fn_symtab);
        }
        if (v->m_parent_symtab == fn_symtab) return true;
        return v->m_access != ASR::accessType::Private;
    }
    if (!is_scalar_plain_type_for_avail_ext(ASRUtils::expr_type(e))) return false;
    switch (e->type) {
        case ASR::exprType::IntegerConstant:
        case ASR::exprType::UnsignedIntegerConstant:
        case ASR::exprType::RealConstant:
        case ASR::exprType::LogicalConstant:
            return true;
        case ASR::exprType::IntegerBinOp: {
            auto *b = ASR::down_cast<ASR::IntegerBinOp_t>(e);
            return is_expr_eligible_for_avail_ext_asr(b->m_left, fn_symtab) &&
                   is_expr_eligible_for_avail_ext_asr(b->m_right, fn_symtab);
        }
        case ASR::exprType::UnsignedIntegerBinOp: {
            auto *b = ASR::down_cast<ASR::UnsignedIntegerBinOp_t>(e);
            return is_expr_eligible_for_avail_ext_asr(b->m_left, fn_symtab) &&
                   is_expr_eligible_for_avail_ext_asr(b->m_right, fn_symtab);
        }
        case ASR::exprType::RealBinOp: {
            auto *b = ASR::down_cast<ASR::RealBinOp_t>(e);
            return is_expr_eligible_for_avail_ext_asr(b->m_left, fn_symtab) &&
                   is_expr_eligible_for_avail_ext_asr(b->m_right, fn_symtab);
        }
        case ASR::exprType::IntegerUnaryMinus:
            return is_expr_eligible_for_avail_ext_asr(
                ASR::down_cast<ASR::IntegerUnaryMinus_t>(e)->m_arg, fn_symtab);
        case ASR::exprType::RealUnaryMinus:
            return is_expr_eligible_for_avail_ext_asr(
                ASR::down_cast<ASR::RealUnaryMinus_t>(e)->m_arg, fn_symtab);
        case ASR::exprType::LogicalNot:
            return is_expr_eligible_for_avail_ext_asr(
                ASR::down_cast<ASR::LogicalNot_t>(e)->m_arg, fn_symtab);
        case ASR::exprType::LogicalBinOp: {
            auto *b = ASR::down_cast<ASR::LogicalBinOp_t>(e);
            return is_expr_eligible_for_avail_ext_asr(b->m_left, fn_symtab) &&
                   is_expr_eligible_for_avail_ext_asr(b->m_right, fn_symtab);
        }
        case ASR::exprType::IntegerCompare: {
            auto *c = ASR::down_cast<ASR::IntegerCompare_t>(e);
            return is_expr_eligible_for_avail_ext_asr(c->m_left, fn_symtab) &&
                   is_expr_eligible_for_avail_ext_asr(c->m_right, fn_symtab);
        }
        case ASR::exprType::RealCompare: {
            auto *c = ASR::down_cast<ASR::RealCompare_t>(e);
            return is_expr_eligible_for_avail_ext_asr(c->m_left, fn_symtab) &&
                   is_expr_eligible_for_avail_ext_asr(c->m_right, fn_symtab);
        }
        case ASR::exprType::LogicalCompare: {
            auto *c = ASR::down_cast<ASR::LogicalCompare_t>(e);
            return is_expr_eligible_for_avail_ext_asr(c->m_left, fn_symtab) &&
                   is_expr_eligible_for_avail_ext_asr(c->m_right, fn_symtab);
        }
        case ASR::exprType::Cast: {
            auto *c = ASR::down_cast<ASR::Cast_t>(e);
            return is_expr_eligible_for_avail_ext_asr(c->m_arg, fn_symtab);
        }
        case ASR::exprType::IfExp: {
            auto *ie = ASR::down_cast<ASR::IfExp_t>(e);
            return is_expr_eligible_for_avail_ext_asr(ie->m_test, fn_symtab) &&
                   is_expr_eligible_for_avail_ext_asr(ie->m_body, fn_symtab) &&
                   is_expr_eligible_for_avail_ext_asr(ie->m_orelse, fn_symtab);
        }
        case ASR::exprType::IntrinsicElementalFunction: {
            auto *f = ASR::down_cast<ASR::IntrinsicElementalFunction_t>(e);
            auto id = static_cast<ASRUtils::IntrinsicElementalFunctions>(f->m_intrinsic_id);
            switch (id) {
                case ASRUtils::IntrinsicElementalFunctions::Trunc:
                case ASRUtils::IntrinsicElementalFunctions::Abs:
                case ASRUtils::IntrinsicElementalFunctions::Max:
                case ASRUtils::IntrinsicElementalFunctions::Min:
                case ASRUtils::IntrinsicElementalFunctions::Isnan:
                    break;
                default:
                    return false;
            }
            for (size_t i = 0; i < f->n_args; i++) {
                if (!is_expr_eligible_for_avail_ext_asr(f->m_args[i], fn_symtab)) return false;
            }
            return true;
        }
        default:
            return false;
    }
}

bool is_stmt_eligible_for_avail_ext_asr(ASR::stmt_t *s, SymbolTable *fn_symtab, int &stmt_count) {
    if (!s || ++stmt_count > 10) return false;
    switch (s->type) {
        case ASR::stmtType::Assignment: {
            auto *a = ASR::down_cast<ASR::Assignment_t>(s);
            if (a->m_overloaded != nullptr || a->m_move_allocation) return false;
            return is_expr_eligible_for_avail_ext_asr(a->m_target, fn_symtab) &&
                   is_expr_eligible_for_avail_ext_asr(a->m_value, fn_symtab);
        }
        case ASR::stmtType::If: {
            auto *i = ASR::down_cast<ASR::If_t>(s);
            if (!is_expr_eligible_for_avail_ext_asr(i->m_test, fn_symtab)) return false;
            for (size_t k = 0; k < i->n_body; k++) {
                if (!is_stmt_eligible_for_avail_ext_asr(i->m_body[k], fn_symtab, stmt_count)) return false;
            }
            for (size_t k = 0; k < i->n_orelse; k++) {
                if (!is_stmt_eligible_for_avail_ext_asr(i->m_orelse[k], fn_symtab, stmt_count)) return false;
            }
            return true;
        }
        case ASR::stmtType::Return:
            return true;
        default:
            return false;
    }
}

} // namespace

bool is_eligible_for_available_externally_body(const ASR::Function_t &x) {
    ASR::FunctionType_t *ft = ASRUtils::get_FunctionType(x);
    if (ft->m_deftype != ASR::deftypeType::Implementation ||
            ft->m_exec_space != ASR::exec_spaceType::Host ||
            x.m_gpu != nullptr || x.n_body == 0 || x.n_body > 10) {
        return false;
    }
    if (!x.m_symtab || !x.m_symtab->parent || !x.m_symtab->parent->asr_owner ||
            !ASR::is_a<ASR::symbol_t>(*x.m_symtab->parent->asr_owner) ||
            !ASR::is_a<ASR::Module_t>(*ASR::down_cast<ASR::symbol_t>(
                x.m_symtab->parent->asr_owner))) {
        return false;
    }
    const ASR::Module_t *mod = ASR::down_cast<ASR::Module_t>(
        ASR::down_cast<ASR::symbol_t>(x.m_symtab->parent->asr_owner));
    if (mod->m_intrinsic || mod->m_has_submodules || mod->m_parent_module != nullptr) {
        return false;
    }
    for (auto &item : x.m_symtab->get_scope()) {
        if (ASR::is_a<ASR::ExternalSymbol_t>(*item.second)) continue;
        if (!ASR::is_a<ASR::Variable_t>(*item.second)) return false;
        ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(item.second);
        if (v->m_storage == ASR::storage_typeType::Save ||
                v->m_storage == ASR::storage_typeType::Threadprivate ||
                v->m_common_block != nullptr ||
                v->m_ignore_tkr != nullptr ||
                v->m_presence == ASR::presenceType::Optional) {
            return false;
        }
        if (!is_scalar_plain_type_for_avail_ext(v->m_type)) return false;
        if (v->m_storage == ASR::storage_typeType::Parameter) {
            if (!v->m_value || !is_expr_eligible_for_avail_ext_asr(v->m_value, x.m_symtab)) {
                return false;
            }
        } else {
            ASR::expr_t *init = v->m_value ? v->m_value : v->m_symbolic_value;
            if (init && !is_expr_eligible_for_avail_ext_asr(init, x.m_symtab)) {
                return false;
            }
        }
    }
    int stmt_count = 0;
    for (size_t i = 0; i < x.n_body; i++) {
        if (!is_stmt_eligible_for_avail_ext_asr(x.m_body[i], x.m_symtab, stmt_count)) {
            return false;
        }
    }
    return true;
}

ASR::Variable_t *association_variable(ASR::expr_t *expr) {
    if (!expr) return nullptr;
    switch (expr->type) {
        case ASR::exprType::Var: {
            auto *variable = get_variable_from_symbol(symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(expr)->m_v));
            return variable && variable->m_storage == ASR::storage_typeType::Association
                ? variable : nullptr;
        }
        case ASR::exprType::StructInstanceMember:
            return association_variable(ASR::down_cast<ASR::StructInstanceMember_t>(expr)->m_v);
        case ASR::exprType::ArrayItem:
            return association_variable(ASR::down_cast<ASR::ArrayItem_t>(expr)->m_v);
        case ASR::exprType::ArraySection:
            return association_variable(ASR::down_cast<ASR::ArraySection_t>(expr)->m_v);
        case ASR::exprType::StringItem:
            return association_variable(ASR::down_cast<ASR::StringItem_t>(expr)->m_arg);
        case ASR::exprType::StringSection:
            return association_variable(ASR::down_cast<ASR::StringSection_t>(expr)->m_arg);
        case ASR::exprType::ArrayPhysicalCast:
            return association_variable(ASR::down_cast<ASR::ArrayPhysicalCast_t>(expr)->m_arg);
        case ASR::exprType::BufferCast:
            return association_variable(ASR::down_cast<ASR::BufferCast_t>(expr)->m_arg);
        case ASR::exprType::Cast:
            return association_variable(ASR::down_cast<ASR::Cast_t>(expr)->m_arg);
        case ASR::exprType::ComplexRe:
            return association_variable(ASR::down_cast<ASR::ComplexRe_t>(expr)->m_arg);
        case ASR::exprType::ComplexIm:
            return association_variable(ASR::down_cast<ASR::ComplexIm_t>(expr)->m_arg);
        default: return nullptr;
    }
}

ASR::expr_t *association_value(const ASR::Variable_t &variable) {
    auto *owner = variable.m_parent_symtab ? variable.m_parent_symtab->asr_owner : nullptr;
    if (!owner || !ASR::is_a<ASR::symbol_t>(*owner)) return nullptr;
    ASR::stmt_t **body = nullptr;
    size_t n = 0;
    auto *symbol = ASR::down_cast<ASR::symbol_t>(owner);
    if (ASR::is_a<ASR::Block_t>(*symbol)) {
        auto *block = ASR::down_cast<ASR::Block_t>(symbol);
        body = block->m_body; n = block->n_body;
    } else if (ASR::is_a<ASR::AssociateBlock_t>(*symbol)) {
        auto *block = ASR::down_cast<ASR::AssociateBlock_t>(symbol);
        body = block->m_body; n = block->n_body;
    }
    ASR::expr_t *value = nullptr;
    for (size_t i = 0; i < n; i++) {
        if (!ASR::is_a<ASR::Associate_t>(*body[i])) continue;
        auto *binding = ASR::down_cast<ASR::Associate_t>(body[i]);
        if (!binding->m_target || !ASR::is_a<ASR::Var_t>(*binding->m_target) ||
                ASR::down_cast<ASR::Var_t>(binding->m_target)->m_v != &variable.base) continue;
        if (value) return nullptr;
        value = binding->m_value;
    }
    return value;
}

static ASR::expr_t *association_source(ASR::expr_t *value) {
    if (ASR::is_a<ASR::Cast_t>(*value)) {
        return ASR::down_cast<ASR::Cast_t>(value)->m_arg;
    }
    return nullptr;
}

bool association_is_definable(ASR::expr_t *value) {
    if (!value) return false;
    if (auto *source = association_source(value)) return association_is_definable(source);
    if (ASR::is_a<ASR::StructInstanceMember_t>(*value)) {
        auto *member = ASR::down_cast<ASR::StructInstanceMember_t>(value);
        return is_pointer(expr_type(value)) || association_is_definable(member->m_v);
    }
    if (ASR::is_a<ASR::ArrayItem_t>(*value)) {
        return association_is_definable(ASR::down_cast<ASR::ArrayItem_t>(value)->m_v);
    }
    if (ASR::is_a<ASR::ArraySection_t>(*value)) {
        return association_is_definable(ASR::down_cast<ASR::ArraySection_t>(value)->m_v);
    }
    if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*value)) {
        return association_is_definable(ASR::down_cast<ASR::ArrayPhysicalCast_t>(value)->m_arg);
    }
    if (auto *variable = association_variable(value)) {
        return variable->m_intent != ASR::intentType::In;
    }
    if (!ASR::is_a<ASR::Var_t>(*value)) return false;
    auto *variable = get_variable_from_symbol(symbol_get_past_external(
        ASR::down_cast<ASR::Var_t>(value)->m_v));
    return variable && variable->m_storage != ASR::storage_typeType::Parameter &&
        (variable->m_intent != ASR::intentType::In || is_pointer(variable->m_type));
}

bool association_has_target(ASR::expr_t *value) {
    if (!value) return false;
    if (auto *source = association_source(value)) return association_has_target(source);
    if (association_variable(value)) return is_valid_pointer_assignment_target(value);
    if (ASR::is_a<ASR::StructInstanceMember_t>(*value) ||
            ASR::is_a<ASR::ArrayItem_t>(*value)) {
        return is_valid_pointer_assignment_target(value);
    }
    if (!ASR::is_a<ASR::Var_t>(*value)) return false;
    auto *variable = get_variable_from_symbol(symbol_get_past_external(
        ASR::down_cast<ASR::Var_t>(value)->m_v));
    return variable && (variable->m_target_attr || is_pointer(variable->m_type));
}

} // namespace ASRUtils


} // namespace LCompilers
