#include <fstream>
#include <memory>

#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/codegen/asr_to_c.h>
#include <libasr/codegen/asr_to_c_cpp.h>
#include <libasr/codegen/c_utils.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/string_utils.h>
#include <libasr/pass/unused_functions.h>
#include <libasr/pass/replace_class_constructor.h>
#include <libasr/pass/replace_array_op.h>
#include <libasr/pass/create_subroutine_from_function.h>

#include <map>
#include <unordered_set>
#include <utility>

#define CHECK_FAST_C(compiler_options, x)                         \
        if (compiler_options.po.fast && x.m_value != nullptr) {    \
            visit_expr(*x.m_value);                             \
            return;                                             \
        }                                                       \

namespace LCompilers {

class ASRToCVisitor : public BaseCCPPVisitor<ASRToCVisitor>
{
public:

    int counter;
    size_t module_array_counter = 0;
    // The translation-unit key of an intrinsic module need not equal its ASR name.
    std::unordered_set<const ASR::Module_t*> modules_with_variables;

    std::string indent() {
        return std::string(indentation_level * indentation_spaces, ' ');
    }

    ASRToCVisitor(diag::Diagnostics &diag, CompilerOptions &co,
                  int64_t default_lower_bound)
         : BaseCCPPVisitor(diag, co.platform, co, false, false, true, default_lower_bound),
           counter{0} {}

    std::string convert_dims_c(size_t n_dims, ASR::dimension_t *m_dims,
                               ASR::ttype_t* element_type, bool& is_fixed_size,
                               bool convert_to_1d=false)
    {
        std::string dims = "";
        size_t size = 1;
        std::string array_size = "";
        for (size_t i=0; i<n_dims; i++) {
            ASR::expr_t *length = m_dims[i].m_length;
            if (!length) {
                is_fixed_size = false;
                return dims;
            } else {
                visit_expr(*length);
                array_size += "*" + src;
                ASR::expr_t* length_value = ASRUtils::expr_value(length);
                if( length_value ) {
                    int64_t length_int = -1;
                    ASRUtils::extract_value(length_value, length_int);
                    size *= length_int;
                    dims += "[" + std::to_string(length_int) + "]";
                } else {
                    size = 0;
                    dims += "[ /* FIXME symbolic dimensions */ ]";
                }
            }
        }
        if( size == 0 ) {
            std::string element_type_str = CUtils::get_c_type_from_ttype_t(element_type);
            if (ASRUtils::is_character(*element_type)) {
                dims = "(" + element_type_str + "*)" + " calloc(1" + array_size + ", sizeof(" + element_type_str + "))";
            } else {
                dims = "(" + element_type_str + "*)" + " malloc(sizeof(" + element_type_str + ")" + array_size + ")";
            }
            is_fixed_size = false;
            return dims;
        }
        if( convert_to_1d && size != 0 ) {
            dims = "[" + std::to_string(size) + "]";
        }
        return dims;
    }

    void generate_array_decl(std::string& sub, std::string v_m_name,
                             std::string& type_name, std::string& dims,
                             std::string& encoded_type_name,
                             ASR::dimension_t* m_dims, size_t n_dims,
                             bool use_ref, bool dummy,
                             bool declare_value, bool is_fixed_size,
                             bool is_pointer,
                             ASR::abiType m_abi,
                             bool is_simd_array,
                             bool inline_pointer_member = false,
                             const std::string &data_init = "",
                             bool static_data = false,
                             bool is_static = false) {
        std::string indent(indentation_level*indentation_spaces, ' ');
        std::string type_name_copy = type_name;
        std::string original_type_name = type_name;
        type_name = c_ds_api->get_array_type(type_name, encoded_type_name, array_types_decls);
        std::string type_name_without_ptr = c_ds_api->get_array_type(type_name, encoded_type_name, array_types_decls, false);
        if (is_simd_array) {
            int64_t size = ASRUtils::get_fixed_size_of_array(m_dims, n_dims);
            sub = original_type_name + " " + v_m_name + " __attribute__ (( vector_size(sizeof(" + original_type_name + ") * " + std::to_string(size) + ") ))";
            return;
        }
        if (inline_pointer_member) {
            LCOMPILERS_ASSERT(!declare_value && !dummy);
            // The component owns its descriptor inline, not the target data.
            sub = type_name_without_ptr + " " + v_m_name;
        } else if( declare_value ) {
            std::string variable_name = std::string(v_m_name) + "_value";
            std::string storage = is_static ? "static " : "";
            sub = storage + format_type_c("", type_name_without_ptr, variable_name, use_ref, dummy) + " = {0};\n";
            sub += indent + storage + format_type_c("", type_name, v_m_name, use_ref, dummy);
            sub += " = &" + variable_name;
            if( !is_pointer ) {
                sub += ";\n";
                if( !is_fixed_size ) {
                    sub += indent + format_type_c("*", type_name_copy, std::string(v_m_name) + "_data",
                                                use_ref, dummy);
                    if( dims.size() > 0 ) {
                        sub += " = " + dims + ";\n";
                    } else {
                        sub += ";\n";
                    }
                } else {
                    sub += indent + (static_data ? "static " : "")
                        + format_type_c(dims, type_name_copy, std::string(v_m_name) + "_data",
                                                use_ref, dummy) + data_init + ";\n";
                }
                sub += indent + std::string(v_m_name) + "->data = " + std::string(v_m_name) + "_data;\n";
                sub += indent + std::string(v_m_name) + "->n_dims = " + std::to_string(n_dims) + ";\n";
                sub += indent + std::string(v_m_name) + "->offset = " + std::to_string(0) + ";\n";
                std::string stride = "1";
                for (size_t i = n_dims; i-- > 0;) {
                    std::string start = "1", length = "0";
                    if( m_dims[i].m_start ) {
                        this->visit_expr(*m_dims[i].m_start);
                        start = src;
                    }
                    if( m_dims[i].m_length ) {
                        this->visit_expr(*m_dims[i].m_length);
                        length = src;
                    }
                    sub += indent + std::string(v_m_name) +
                        "->dims[" + std::to_string(i) + "].lower_bound = " + start + ";\n";
                    sub += indent + std::string(v_m_name) +
                        "->dims[" + std::to_string(i) + "].length = " + length + ";\n";
                    sub += indent + std::string(v_m_name) +
                        "->dims[" + std::to_string(i) + "].stride = " + stride + ";\n";
                    stride = "(" + stride + "*" + length + ")";
                }
                sub.pop_back();
                sub.pop_back();
            }
        } else {
            if( m_abi == ASR::abiType::BindC ) {
                sub = format_type_c("", type_name_copy, v_m_name + "[]", use_ref, dummy);
            } else {
                sub = format_type_c("", type_name, v_m_name, use_ref, dummy);
            }
        }
    }

    // Whether `type` has an array component that is neither a pointer nor of
    // fixed size.
    static bool has_deferred_shape_member(ASR::Struct_t* type) {
        for (size_t i = 0; i < type->n_members; i++) {
            ASR::ttype_t* member_type = ASRUtils::symbol_type(
                type->m_symtab->get_symbol(type->m_members[i]));
            ASR::dimension_t* m_dims = nullptr;
            size_t n_dims = ASRUtils::extract_dimensions_from_ttype(member_type, m_dims);
            if (ASRUtils::is_array(member_type) && !ASRUtils::is_pointer(member_type)
                    && !ASRUtils::is_fixed_size_array(m_dims, n_dims)) {
                return true;
            }
        }
        return false;
    }

    void allocate_array_members_of_struct(ASR::Struct_t* der_type_t, std::string& sub,
        std::string indent, std::string name) {
        for (size_t i = 0; i < der_type_t->n_members; i++) {
            std::string member_name = der_type_t->m_members[i];
            ASR::symbol_t* member = der_type_t->m_symtab->get_symbol(
                member_name);
            LCOMPILERS_ASSERT(member && ASR::is_a<ASR::Variable_t>(*member));
            ASR::Variable_t* mem_var = ASR::down_cast<ASR::Variable_t>(member);
            ASR::ttype_t* mem_type = mem_var->m_type;
            if( ASRUtils::is_character(*mem_type) ) {
                sub += indent + name + "->" + member_name + " = NULL;\n";
            } else if( ASRUtils::is_array(mem_type) ) {
                ASR::dimension_t* m_dims = nullptr;
                size_t n_dims = ASRUtils::extract_dimensions_from_ttype(mem_type, m_dims);
                if (ASRUtils::is_pointer(mem_type)) {
                    continue;
                }
                std::string mem_var_name = current_scope->get_unique_name(
                    member_name + std::to_string(counter));
                counter += 1;
                CDeclarationOptions c_decl_options_;
                c_decl_options_.pre_initialise_derived_type = true;
                c_decl_options_.use_ptr_for_derived_type = true;
                c_decl_options_.use_static = true;
                c_decl_options_.force_declare = true;
                c_decl_options_.force_declare_name = mem_var_name;
                c_decl_options_.do_not_initialize = true;
                sub += indent + convert_variable_decl(*mem_var, &c_decl_options_) + ";\n";
                if( !ASRUtils::is_fixed_size_array(m_dims, n_dims) ) {
                    sub += indent + name + "->" + member_name + " = " + mem_var_name + ";\n";
                }
            }
        }
    }

    // Appends to `stmts` the assignments that give the structure `target` the
    // values of the structure constant `value`, one per element of intrinsic
    // type.
    void assign_struct_constant(Allocator& al, ASR::expr_t* target,
            const ASR::StructConstant_t& value, Vec<ASR::stmt_t*>& stmts) {
        const Location& loc = value.base.base.loc;
        std::vector<ASR::Struct_t*> types;
        for (ASR::symbol_t* s = value.m_dt_sym; s != nullptr; s = types.back()->m_parent) {
            types.push_back(ASR::down_cast<ASR::Struct_t>(
                ASRUtils::symbol_get_past_external(s)));
        }
        size_t i = 0;
        for (auto type = types.rbegin(); type != types.rend(); ++type) {
            for (size_t j = 0; j < (*type)->n_members; j++, i++) {
                ASR::expr_t* arg = value.m_args[i].m_value;
                if (arg == nullptr || ASR::is_a<ASR::PointerNullConstant_t>(*arg)) {
                    continue;
                }
                ASR::symbol_t* member = (*type)->m_symtab->get_symbol((*type)->m_members[j]);
                ASR::ttype_t* member_type = ASRUtils::symbol_type(member);
                ASR::expr_t* component = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(
                    al, loc, target, member, member_type, nullptr));
                assign_constant(al, component, arg, stmts);
            }
        }
    }

    // Appends to `stmts` the assignments that give the array `target` of type
    // `type` the values of `elements`.
    void assign_array_constant(Allocator& al, ASR::expr_t* target, ASR::ttype_t* type,
            const ASR::ArrayConstant_t& elements, Vec<ASR::stmt_t*>& stmts) {
        const Location& loc = elements.base.base.loc;
        ASR::dimension_t* dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, dims);
        int64_t n_elements = ASRUtils::get_fixed_size_of_array(elements.m_type);
        ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        for (int64_t k = 0; k < n_elements; k++) {
            Vec<ASR::array_index_t> subscripts;
            subscripts.reserve(al, n_dims);
            int64_t position = k;
            for (size_t d = 0; d < n_dims; d++) {
                int64_t start = 1, length = 1;
                ASRUtils::extract_value(ASRUtils::expr_value(dims[d].m_start), start);
                ASRUtils::extract_value(ASRUtils::expr_value(dims[d].m_length), length);
                ASR::array_index_t subscript;
                subscript.loc = loc;
                subscript.m_left = nullptr;
                subscript.m_right = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                    al, loc, start + position % length, int_type));
                subscript.m_step = nullptr;
                subscripts.push_back(al, subscript);
                position /= length;
            }
            assign_constant(al, ASRUtils::EXPR(ASR::make_ArrayItem_t(al, loc,
                target, subscripts.p, subscripts.size(),
                ASRUtils::type_get_past_array(type),
                ASR::arraystorageType::ColMajor, nullptr, false)),
                ASRUtils::fetch_ArrayConstant_value(al, elements, k), stmts);
        }
    }

    void assign_constant(Allocator& al, ASR::expr_t* target, ASR::expr_t* value,
            Vec<ASR::stmt_t*>& stmts) {
        if (ASR::is_a<ASR::StructConstant_t>(*value)) {
            assign_struct_constant(al, target,
                *ASR::down_cast<ASR::StructConstant_t>(value), stmts);
        } else if (ASR::is_a<ASR::ArrayConstant_t>(*value)) {
            assign_array_constant(al, target, ASRUtils::expr_type(target),
                *ASR::down_cast<ASR::ArrayConstant_t>(value), stmts);
        } else {
            stmts.push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(al,
                value->base.loc, target, value, nullptr, false, false)));
        }
    }

    // The structure constant that `value` gives to every element of an array,
    // or nullptr if it is not of this form.
    static ASR::expr_t* broadcast_struct_constant(ASR::expr_t* value) {
        if (!ASR::is_a<ASR::ArrayBroadcast_t>(*value)) {
            return nullptr;
        }
        ASR::expr_t* element = ASRUtils::expr_value(
            ASR::down_cast<ASR::ArrayBroadcast_t>(value)->m_array);
        return element && ASR::is_a<ASR::StructConstant_t>(*element)
            ? element : nullptr;
    }

    // The loops that give each element of the array `target` of fixed size,
    // declared in `scope`, the value `element`.
    std::string struct_broadcast_loops(ASR::expr_t* target, ASR::expr_t* element,
            SymbolTable* scope) {
        Allocator al(1024);
        const Location& loc = element->base.loc;
        ASR::ttype_t* type = ASRUtils::expr_type(target);
        ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
        ASR::dimension_t* dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, dims);
        Vec<ASR::array_index_t> subscripts;
        subscripts.reserve(al, n_dims);
        std::string out;
        for (size_t d = 0; d < n_dims; d++) {
            int64_t start = 1, length = 1;
            ASRUtils::extract_value(ASRUtils::expr_value(dims[d].m_start), start);
            ASRUtils::extract_value(ASRUtils::expr_value(dims[d].m_length), length);
            std::string name = scope->get_unique_name("__i" + std::to_string(d + 1));
            ASR::symbol_t* index = ASR::down_cast<ASR::symbol_t>(
                ASRUtils::make_Variable_t_util(al, loc, scope, s2c(al, name),
                    nullptr, 0, ASR::intentType::Local, nullptr, nullptr,
                    ASR::storage_typeType::Default, int_type, nullptr,
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::presenceType::Required, false));
            out += std::string(indentation_level*indentation_spaces, ' ')
                + "for (int64_t " + name + " = " + std::to_string(start) + "; "
                + name + " < " + std::to_string(start + length) + "; "
                + name + "++) {\n";
            indentation_level += 1;
            ASR::array_index_t subscript;
            subscript.loc = loc;
            subscript.m_left = nullptr;
            subscript.m_right = ASRUtils::EXPR(ASR::make_Var_t(al, loc, index));
            subscript.m_step = nullptr;
            subscripts.push_back(al, subscript);
        }
        out += struct_constant_assignments(ASRUtils::EXPR(ASR::make_ArrayItem_t(
            al, loc, target, subscripts.p, subscripts.size(),
            ASRUtils::type_get_past_array(type),
            ASR::arraystorageType::ColMajor, nullptr, false)), element);
        for (size_t d = 0; d < n_dims; d++) {
            indentation_level -= 1;
            out += std::string(indentation_level*indentation_spaces, ' ') + "}\n";
        }
        return out;
    }

    // The statements that give `target` the value `value`, a structure constant
    // or an array of them.
    std::string struct_constant_assignments(ASR::expr_t* target, ASR::expr_t* value) {
        Allocator al(1024);
        Vec<ASR::stmt_t*> stmts;
        stmts.reserve(al, 1);
        assign_constant(al, target, value, stmts);
        std::string out;
        for (size_t i = 0; i < stmts.size(); i++) {
            this->visit_stmt(*stmts[i]);
            out += src;
        }
        return out;
    }

    // Appends to the declaration `sub` the setup of the local variable `v` of
    // derived type: the array members of `type`, if it is given, and the
    // initial value `value`, if there is one. A saved variable is set up on
    // the first execution only.
    void append_struct_setup(const ASR::Variable_t& v, ASR::Struct_t* type,
            ASR::expr_t* value, bool saved, std::string& sub) {
        std::string indent(indentation_level*indentation_spaces, ' ');
        if (saved) {
            std::string flag = v.m_parent_symtab->get_unique_name(
                std::string(v.m_name) + "_is_set");
            sub += indent + "static bool " + flag + " = false;\n";
            sub += indent + "if (!" + flag + ") {\n";
            indentation_level += 1;
            indent = std::string(indentation_level*indentation_spaces, ' ');
            sub += indent + flag + " = true;\n";
        }
        if (type) {
            allocate_array_members_of_struct(type, sub, indent, std::string(v.m_name));
        }
        if (value) {
            Allocator al(1024);
            ASR::expr_t* target = ASRUtils::EXPR(ASR::make_Var_t(
                al, v.base.base.loc, const_cast<ASR::symbol_t*>(&v.base)));
            ASR::expr_t* element = broadcast_struct_constant(value);
            sub += element
                ? struct_broadcast_loops(target, element, v.m_parent_symtab)
                : struct_constant_assignments(target, value);
            // The caller ends the declaration
            if (!saved && element) sub += ";\n";
        }
        if (saved) {
            indentation_level -= 1;
            sub += std::string(indentation_level*indentation_spaces, ' ') + "};\n";
        }
        sub.pop_back();
        sub.pop_back();
    }

    void visit_Assignment(const ASR::Assignment_t &x) {
        if (ASR::is_a<ASR::StructConstant_t>(*x.m_value)) {
            src = struct_constant_assignments(x.m_target, x.m_value);
            return;
        }
        BaseCCPPVisitor<ASRToCVisitor>::visit_Assignment(x);
    }

    void convert_variable_decl_util(const ASR::Variable_t &v,
        bool is_array, bool declare_as_constant, bool use_ref, bool dummy,
        bool force_declare, std::string &force_declare_name,
        size_t n_dims, ASR::dimension_t* m_dims, ASR::ttype_t* v_m_type,
        std::string &dims, std::string &sub) {
        std::string type_name = CUtils::get_c_type_from_ttype_t(v_m_type);
        if( is_array ) {
            bool is_fixed_size = true;
            dims = convert_dims_c(n_dims, m_dims, v_m_type, is_fixed_size, true);
            bool is_struct_type_member = ASR::is_a<ASR::Struct_t>(
                    *ASR::down_cast<ASR::symbol_t>(v.m_parent_symtab->asr_owner));
            if( is_fixed_size && is_struct_type_member ) {
                if( !force_declare ) {
                    force_declare_name = std::string(v.m_name);
                }
                sub = type_name + " " + force_declare_name + dims;
            } else {
                std::string encoded_type_name = CUtils::get_c_array_type_code(v_m_type);
                if( !force_declare ) {
                    force_declare_name = std::string(v.m_name);
                }
                bool is_module_var = ASR::is_a<ASR::Module_t>(
                    *ASR::down_cast<ASR::symbol_t>(v.m_parent_symtab->asr_owner));
                bool is_simd_array = (ASR::is_a<ASR::Array_t>(*v.m_type) &&
                    ASR::down_cast<ASR::Array_t>(v.m_type)->m_physical_type
                        == ASR::array_physical_typeType::SIMDArray);
                // The elements of a named constant are its initial value.
                std::string data_init;
                if (v.m_storage == ASR::storage_typeType::Parameter && n_dims == 1 &&
                        v.m_value && ASR::is_a<ASR::ArrayConstant_t>(*v.m_value)) {
                    data_init = " = " + array_constant_initializer(
                        ASR::down_cast<ASR::ArrayConstant_t>(v.m_value));
                } else if (ASRUtils::is_character(*v_m_type)) {
                    data_init = " = {0}";
                }
                generate_array_decl(sub, force_declare_name, type_name, dims,
                                    encoded_type_name, m_dims, n_dims,
                                    use_ref, dummy,
                                    (v.m_intent != ASRUtils::intent_in &&
                                    v.m_intent != ASRUtils::intent_inout &&
                                    v.m_intent != ASRUtils::intent_out &&
                                    v.m_intent != ASRUtils::intent_unspecified &&
                                    !is_struct_type_member && !is_module_var) || force_declare,
                                    is_fixed_size, false, ASR::abiType::Source, is_simd_array,
                                    false, data_init);
            }
        } else {
            bool is_fixed_size = true;
            std::string v_m_name = v.m_name;
            if (c_scalar_allocatable(v.m_type)) {
                type_name += "*";
            }
            if( declare_as_constant ) {
                type_name = "const " + type_name;
                v_m_name = const_name;
            }
            dims = convert_dims_c(n_dims, m_dims, v_m_type, is_fixed_size);
            sub = format_type_c(dims, type_name, v_m_name, use_ref, dummy);
        }
    }

    // The C type of a Var of the variable that the frame member `member`
    // refers to: the descriptor pointer of an array, the owner pointer of a
    // scalar allocatable, the pointer to a derived type, or the value type.
    std::string designator_type(const ASR::Variable_t &member) {
        ASR::ttype_t* t = ASR::down_cast<ASR::Reference_t>(member.m_type)->m_type;
        ASR::ttype_t* elem = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable_pointer(t));
        if (ASR::is_a<ASR::FunctionType_t>(*elem) || ASR::is_a<ASR::UnionType_t>(*elem) ||
                ASRUtils::is_character(*elem)) {
            throw unsupported_reference_member(member);
        }
        std::string elem_type, encoded_type_name;
        if (ASR::is_a<ASR::StructType_t>(*elem)) {
            std::string der_type_name = ASRUtils::symbol_name(
                ASRUtils::symbol_get_past_external(member.m_type_declaration));
            elem_type = "struct " + der_type_name;
            encoded_type_name = "x" + der_type_name;
        } else if (ASRUtils::is_array(t) || !ASRUtils::is_pointer(t)) {
            elem_type = CUtils::get_c_type_from_ttype_t(elem);
            encoded_type_name = CUtils::get_c_array_type_code(elem);
        } else {
            // A pointer to a scalar of intrinsic type is its address.
            return CUtils::get_c_type_from_ttype_t(
                ASRUtils::type_get_past_allocatable(t));
        }
        if (ASRUtils::is_array(t)) {
            return c_ds_api->get_array_type(elem_type, encoded_type_name,
                array_types_decls);
        }
        if (ASR::is_a<ASR::StructType_t>(*elem)) {
            return elem_type + "*";
        }
        if (c_scalar_allocatable(t)) {
            return elem_type + "*";
        }
        return elem_type;
    }

    std::string convert_variable_decl(const ASR::Variable_t &v,
        DeclarationOptions* decl_options=nullptr)
    {
        if (v.m_storage == ASR::storage_typeType::Threadprivate) {
            throw CodeGenError("threadprivate variables are not supported by the c backend",
                v.base.base.loc);
        }
        LCOMPILERS_ASSERT(!ASRUtils::is_host_associated(v));
        if (ASRUtils::is_reference(v.m_type)) {
            // A member of Reference type holds the address of the variable
            // that it designates (see visit_StructInstanceMember).
            return designator_type(v) + " *" + std::string(v.m_name);
        }
        bool pre_initialise_derived_type;
        bool use_ptr_for_derived_type;
        bool use_static;
        bool force_declare;
        std::string force_declare_name;
        bool declare_as_constant;
        std::string const_name;
        bool do_not_initialize;

        if( decl_options ) {
            CDeclarationOptions* c_decl_options = reinterpret_cast<CDeclarationOptions*>(decl_options);
            pre_initialise_derived_type = c_decl_options->pre_initialise_derived_type;
            use_ptr_for_derived_type = c_decl_options->use_ptr_for_derived_type;
            use_static = c_decl_options->use_static;
            force_declare = c_decl_options->force_declare;
            force_declare_name = c_decl_options->force_declare_name;
            declare_as_constant = c_decl_options->declare_as_constant;
            const_name = c_decl_options->const_name;
            do_not_initialize = c_decl_options->do_not_initialize;
        } else {
            pre_initialise_derived_type = true;
            use_ptr_for_derived_type = true;
            use_static = true;
            force_declare = false;
            force_declare_name = "";
            declare_as_constant = false;
            const_name = "";
            do_not_initialize = false;
        }
        std::string sub;
        bool is_array = ASRUtils::is_array(v.m_type);
        // A pointer-array dummy borrows its actual's writable descriptor,
        // whether that descriptor is local or stored inline in a component.
        bool use_ref = (v.m_intent == ASRUtils::intent_out ||
                        v.m_intent == ASRUtils::intent_inout ||
                        (c_scalar_allocatable(v.m_type) &&
                         v.m_intent == ASRUtils::intent_unspecified))
                    && !(is_array && ASRUtils::is_pointer(v.m_type));
        bool dummy = ASRUtils::is_arg_dummy(v.m_intent);
        ASR::dimension_t* m_dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(v.m_type, m_dims);
        ASR::ttype_t* v_m_type = v.m_type;
        v_m_type = ASRUtils::type_get_past_array(ASRUtils::type_get_past_allocatable(v_m_type));
        if (ASR::is_a<ASR::FunctionType_t>(*v_m_type)) {
            ASR::Function_t* iface = nullptr;
            if (v.m_type_declaration) {
                ASR::symbol_t* td = ASRUtils::symbol_get_past_external(v.m_type_declaration);
                if (td && ASR::is_a<ASR::Function_t>(*td)) {
                    iface = ASR::down_cast<ASR::Function_t>(td);
                }
            }
            if (!iface) {
                diag.codegen_error_label("Procedure variable '"
                    + std::string(v.m_name)
                    + "' has no interface. Add explicit interface.",
                    {v.base.base.loc}, "");
                throw Abort();
            }
            std::string ret = "void ";
            if (iface->m_return_var) {
                ASR::Variable_t* rv = ASRUtils::EXPR2VAR(iface->m_return_var);
                ret = get_return_var_type(rv);
            }
            std::string params;
            for (size_t i=0; i<iface->n_args; i++) {
                ASR::Variable_t* arg = ASRUtils::EXPR2VAR(iface->m_args[i]);
                CDeclarationOptions inner_opts;
                inner_opts.pre_initialise_derived_type = false;
                params += convert_variable_decl(*arg, &inner_opts);
                if (i < iface->n_args-1) params += ", ";
            }
            sub = ret + "(*" + std::string(v.m_name) + ")(" + params + ")";
            return sub;
        }
        if (ASRUtils::is_pointer(v_m_type)) {
            bool is_struct_member = ASR::is_a<ASR::Struct_t>(
                *ASR::down_cast<ASR::symbol_t>(
                    v.m_parent_symtab->asr_owner));
            // A saved pointer of a procedure, a block or a program keeps its
            // association between calls. Zero storage is a disassociated
            // pointer.
            bool is_saved_local = use_static && !do_not_initialize &&
                v.m_storage == ASR::storage_typeType::Save &&
                v.m_intent == ASRUtils::intent_local &&
                !is_struct_member && !ASRUtils::is_module_variable(v);
            ASR::ttype_t *t2 = ASR::down_cast<ASR::Pointer_t>(v_m_type)->m_type;
            t2 = ASRUtils::type_get_past_array(t2);
            if (ASRUtils::is_integer(*t2)) {
                ASR::Integer_t *t = ASR::down_cast<ASR::Integer_t>(ASRUtils::type_get_past_array(t2));
                std::string type_name = "int" + std::to_string(t->m_kind * 8) + "_t";
                if( !ASRUtils::is_array(v_m_type) ) {
                    type_name.append(" *");
                }
                if( is_array ) {
                    bool is_fixed_size = true;
                    std::string dims = convert_dims_c(n_dims, m_dims, v_m_type, is_fixed_size, true);
                    std::string encoded_type_name = "i" + std::to_string(t->m_kind * 8);
                    generate_array_decl(sub, std::string(v.m_name), type_name, dims,
                                        encoded_type_name, m_dims, n_dims,
                                        use_ref, dummy,
                                        v.m_intent != ASRUtils::intent_in &&
                                        v.m_intent != ASRUtils::intent_inout &&
                                        v.m_intent != ASRUtils::intent_out &&
                                        v.m_intent != ASRUtils::intent_unspecified &&
                                        !is_struct_member, is_fixed_size, true,
                                        ASR::abiType::Source, false, is_struct_member, "", false,
                                        is_saved_local);
                } else {
                    bool is_fixed_size = true;
                    std::string dims = convert_dims_c(n_dims, m_dims, v_m_type, is_fixed_size);
                    sub = format_type_c(dims, type_name, v.m_name, use_ref, dummy);
                }
            } else if (ASRUtils::is_unsigned_integer(*t2)) {
                ASR::UnsignedInteger_t *t = ASR::down_cast<ASR::UnsignedInteger_t>(ASRUtils::type_get_past_array(t2));
                std::string type_name = "uint" + std::to_string(t->m_kind * 8) + "_t";
                if( !ASRUtils::is_array(v_m_type) ) {
                    type_name.append(" *");
                }
                if( is_array ) {
                    bool is_fixed_size = true;
                    std::string dims = convert_dims_c(n_dims, m_dims, v_m_type, is_fixed_size, true);
                    std::string encoded_type_name = "u" + std::to_string(t->m_kind * 8);
                    generate_array_decl(sub, std::string(v.m_name), type_name, dims,
                                        encoded_type_name, m_dims, n_dims,
                                        use_ref, dummy,
                                        v.m_intent != ASRUtils::intent_in &&
                                        v.m_intent != ASRUtils::intent_inout &&
                                        v.m_intent != ASRUtils::intent_out &&
                                        v.m_intent != ASRUtils::intent_unspecified &&
                                        !is_struct_member,
                                        is_fixed_size, true, ASR::abiType::Source, false,
                                        is_struct_member, "", false,
                                        is_saved_local);
                } else {
                    bool is_fixed_size = true;
                    std::string dims = convert_dims_c(n_dims, m_dims, v_m_type, is_fixed_size);
                    sub = format_type_c(dims, type_name, v.m_name, use_ref, dummy);
                }
            } else if (ASRUtils::is_real(*t2)) {
                ASR::Real_t *t = ASR::down_cast<ASR::Real_t>(t2);
                std::string type_name;
                if (t->m_kind == 4) {
                    type_name = "float";
                } else if (t->m_kind == 8) {
                    type_name = "double";
                } else {
                    diag.codegen_error_label("Real kind '"
                        + std::to_string(t->m_kind)
                        + "' not supported", {v.base.base.loc}, "");
                    throw Abort();
                }
                if( !ASRUtils::is_array(v_m_type) ) {
                    type_name.append(" *");
                }
                if( is_array ) {
                    bool is_fixed_size = true;
                    std::string dims = convert_dims_c(n_dims, m_dims, v_m_type, is_fixed_size, true);
                    std::string encoded_type_name = CUtils::get_c_array_type_code(t2);
                    bool is_simd_array = (ASR::is_a<ASR::Array_t>(*v_m_type) &&
                        ASR::down_cast<ASR::Array_t>(v_m_type)->m_physical_type
                            == ASR::array_physical_typeType::SIMDArray);
                    generate_array_decl(sub, std::string(v.m_name), type_name, dims,
                                        encoded_type_name, m_dims, n_dims,
                                        use_ref, dummy,
                                        v.m_intent != ASRUtils::intent_in &&
                                        v.m_intent != ASRUtils::intent_inout &&
                                        v.m_intent != ASRUtils::intent_out &&
                                        v.m_intent != ASRUtils::intent_unspecified &&
                                        !is_struct_member,
                                        is_fixed_size, true, ASR::abiType::Source, is_simd_array,
                                        is_struct_member, "", false,
                                        is_saved_local);
                } else {
                    bool is_fixed_size = true;
                    std::string dims = convert_dims_c(n_dims, m_dims, v_m_type, is_fixed_size);
                    sub = format_type_c(dims, type_name, v.m_name, use_ref, dummy);
                }
            } else if(ASR::is_a<ASR::StructType_t>(*t2)) {
                std::string der_type_name = ASRUtils::symbol_name(
                    ASRUtils::symbol_get_past_external(v.m_type_declaration));
                if( is_array ) {
                    bool is_fixed_size = true;
                    std::string dims = convert_dims_c(n_dims, m_dims, v_m_type, is_fixed_size, true);
                    std::string encoded_type_name = "x" + der_type_name;
                    std::string type_name = std::string("struct ") + der_type_name;
                    generate_array_decl(sub, std::string(v.m_name), type_name, dims,
                                        encoded_type_name, m_dims, n_dims,
                                        use_ref, dummy,
                                        v.m_intent != ASRUtils::intent_in &&
                                        v.m_intent != ASRUtils::intent_inout &&
                                        v.m_intent != ASRUtils::intent_out &&
                                        v.m_intent != ASRUtils::intent_unspecified &&
                                        !is_struct_member,
                                        is_fixed_size, is_saved_local, ASR::abiType::Source, false,
                                        is_struct_member, "", false,
                                        is_saved_local);
                 } else {
                    std::string ptr_char = "*";
                    if( !use_ptr_for_derived_type ) {
                        ptr_char.clear();
                    }
                    sub = format_type_c("", "struct " + der_type_name + ptr_char,
                                        v.m_name, use_ref, dummy);
                }
            } else if(ASR::is_a<ASR::CPtr_t>(*t2)) {
                if( is_array ) {
                    bool is_fixed_size = true;
                    std::string dims = convert_dims_c(n_dims, m_dims, v_m_type, is_fixed_size, true);
                    std::string type_name = "void*";
                    std::string encoded_type_name = CUtils::get_c_array_type_code(t2);
                    generate_array_decl(sub, std::string(v.m_name), type_name, dims,
                                        encoded_type_name, m_dims, n_dims,
                                        use_ref, dummy,
                                        v.m_intent != ASRUtils::intent_in &&
                                        v.m_intent != ASRUtils::intent_inout &&
                                        v.m_intent != ASRUtils::intent_out &&
                                        v.m_intent != ASRUtils::intent_unspecified &&
                                        !is_struct_member,
                                        is_fixed_size, true, ASR::abiType::Source, false,
                                        is_struct_member, "", false,
                                        is_saved_local);
                } else {
                    sub = format_type_c("", "void**", v.m_name, false, false);
                }
            } else {
                diag.codegen_error_label("Type '"
                    + ASRUtils::type_to_str_python_symbol(t2, v.m_type_declaration)
                    + "' not supported", {v.base.base.loc}, "");
                throw Abort();
            }
            if (!is_array && is_saved_local) {
                sub = "static " + sub;
            }
            if (!is_array && !do_not_initialize && !is_struct_member &&
                    v.m_intent == ASRUtils::intent_local &&
                    v.m_symbolic_value &&
                    ASR::is_a<ASR::PointerNullConstant_t>(*v.m_symbolic_value)) {
                sub += " = NULL";
            }
            if (ASRUtils::is_static_pointer_association(v) && !do_not_initialize) {
                // `p => tgt` in a declaration associates the pointer with the
                // target rather than giving it the target's value, so what
                // initializes it is the address of the target. That address
                // is a link time constant, which is why the initializer is
                // still on the declaration rather than being a statement.
                if (!ASR::is_a<ASR::Var_t>(*v.m_symbolic_value)) {
                    diag.codegen_error_label("A pointer initialized with an "
                        "array element or a component is not supported yet",
                        {v.base.base.loc}, "");
                    throw Abort();
                }
                this->visit_expr(*v.m_symbolic_value);
                sub += " = &" + src;
            }
        } else {
            std::string dims;
            use_ref = use_ref && !is_array;
            if (v.m_storage == ASR::storage_typeType::Parameter
                    && !ASR::is_a<ASR::StructType_t>(*v_m_type)) {
                convert_variable_decl_util(v, is_array, declare_as_constant, use_ref, dummy,
                    force_declare, force_declare_name, n_dims, m_dims, v_m_type, dims, sub);
                if (v.m_intent != ASR::intentType::ReturnVar) {
                    sub = "const " + sub;
                }
            } else if (ASRUtils::is_integer(*v_m_type)) {
                headers.insert("inttypes.h");
                convert_variable_decl_util(v, is_array, declare_as_constant, use_ref, dummy,
                    force_declare, force_declare_name, n_dims, m_dims, v_m_type, dims, sub);
            } else if (ASRUtils::is_unsigned_integer(*v_m_type)) {
                headers.insert("inttypes.h");
                convert_variable_decl_util(v, is_array, declare_as_constant, use_ref, dummy,
                    force_declare, force_declare_name, n_dims, m_dims, v_m_type, dims, sub);
            } else if (ASRUtils::is_real(*v_m_type)) {
                convert_variable_decl_util(v, is_array, declare_as_constant, use_ref, dummy,
                    force_declare, force_declare_name, n_dims, m_dims, v_m_type, dims, sub);
            } else if (ASRUtils::is_complex(*v_m_type)) {
                headers.insert("complex.h");
                convert_variable_decl_util(v, is_array, declare_as_constant, use_ref, dummy,
                    force_declare, force_declare_name, n_dims, m_dims, v_m_type, dims, sub);
            } else if (ASRUtils::is_logical(*v_m_type)) {
                convert_variable_decl_util(v, is_array, declare_as_constant, use_ref, dummy,
                    force_declare, force_declare_name, n_dims, m_dims, v_m_type, dims, sub);
            } else if (ASRUtils::is_character(*v_m_type)) {
                // The C backend represents a character value as a byte string,
                // so it can only carry kind 1. A kind 4 value is four byte code
                // units, which `char *`, `strlen` and `strcmp` would all read
                // as bytes.
                int64_t char_kind = ASRUtils::extract_kind_from_ttype_t(v_m_type);
                if (char_kind != 1) {
                    throw CodeGenError("character(kind=" + std::to_string(char_kind) +
                        ") is not supported by the C backend, only kind 1 is",
                        v.base.base.loc);
                }
                if (is_array) {
                    convert_variable_decl_util(v, is_array, declare_as_constant, use_ref, dummy,
                        force_declare, force_declare_name, n_dims, m_dims, v_m_type, dims, sub);
                } else {
                    bool is_fixed_size = true;
                    dims = convert_dims_c(n_dims, m_dims, v_m_type, is_fixed_size);
                    sub = format_type_c(dims, "char *", v.m_name, use_ref, dummy);
                }
            } else if (ASR::is_a<ASR::StructType_t>(*v_m_type)) {
                std::string indent(indentation_level*indentation_spaces, ' ');
                std::string der_type_name = ASRUtils::symbol_name(
                    ASRUtils::symbol_get_past_external(v.m_type_declaration));
                 if( is_array ) {
                    bool is_fixed_size = true;
                    dims = convert_dims_c(n_dims, m_dims, v_m_type, is_fixed_size, true);
                    std::string encoded_type_name = "x" + der_type_name;
                    std::string type_name = std::string("struct ") + der_type_name;
                    bool declare_value = v.m_intent != ASRUtils::intent_in &&
                        v.m_intent != ASRUtils::intent_inout &&
                        v.m_intent != ASRUtils::intent_out &&
                        v.m_intent != ASRUtils::intent_unspecified;
                    bool initialize = declare_value && is_fixed_size && !do_not_initialize
                        && !ASRUtils::is_module_variable(v) && v.m_symbolic_value;
                    ASR::expr_t* value = v.m_value ? v.m_value : v.m_symbolic_value;
                    bool constant = initialize
                        && (ASR::is_a<ASR::ArrayConstant_t>(*value)
                            || broadcast_struct_constant(value));
                    if (initialize && !constant) {
                        throw CodeGenError("this initial value of an array of a derived "
                            "type is not supported by the C backend yet", v.base.base.loc);
                    }
                    bool saved = constant && v.m_storage == ASR::storage_typeType::Save;
                    generate_array_decl(sub, std::string(v.m_name), type_name, dims,
                                        encoded_type_name, m_dims, n_dims,
                                        use_ref, dummy, declare_value,
                                        is_fixed_size, false, ASR::abiType::Source, false,
                                        false, constant && !saved ? " = {0}" : "", saved);
                    if (constant) {
                        sub += ";\n";
                        append_struct_setup(v, nullptr, value, saved, sub);
                    }
                } else if( v.m_intent == ASRUtils::intent_local &&
                        pre_initialise_derived_type &&
                        !ASRUtils::is_allocatable(v.m_type)) {
                    bool is_fixed_size = true;
                    dims = convert_dims_c(n_dims, m_dims, v_m_type, is_fixed_size);
                    std::string value_var_name = v.m_parent_symtab->get_unique_name(std::string(v.m_name) + "_value");
                    sub = format_type_c(dims, "struct " + der_type_name,
                                        value_var_name, use_ref, dummy);
                    bool constant = v.m_symbolic_value && !do_not_initialize
                        && n_dims == 0 && !ASRUtils::is_module_variable(v)
                        && ASR::is_a<ASR::StructConstant_t>(*v.m_symbolic_value);
                    ASR::Struct_t* der_type_t = ASR::down_cast<ASR::Struct_t>(
                        ASRUtils::symbol_get_past_external(v.m_type_declaration));
                    // Set up on the first execution only. The storage of an
                    // array component of deferred shape is not static.
                    bool saved = constant
                        && v.m_storage == ASR::storage_typeType::Save
                        && !has_deferred_shape_member(der_type_t);
                    if (saved) {
                        sub = "static " + sub;
                    }
                    if (v.m_symbolic_value && !do_not_initialize && !constant) {
                        this->visit_expr(*v.m_symbolic_value);
                        std::string init = src;
                        sub += "=" + init;
                    } else {
                        sub += " = {0}";
                    }
                    sub += ";\n";
                    std::string ptr_char = "*";
                    if( !use_ptr_for_derived_type ) {
                        ptr_char.clear();
                    }
                    sub += indent + format_type_c("", "struct " + der_type_name + ptr_char, v.m_name, use_ref, dummy);
                    if( n_dims != 0 ) {
                        sub += " = " + value_var_name;
                    } else {
                        sub += " = &" + value_var_name + ";\n";
                        append_struct_setup(v, der_type_t,
                            constant ? v.m_symbolic_value : nullptr, saved, sub);
                    }
                    return sub;
                } else {
                    bool is_fixed_size = true;
                    dims = convert_dims_c(n_dims, m_dims, v_m_type, is_fixed_size);
                    if( v.m_intent == ASRUtils::intent_in ||
                        v.m_intent == ASRUtils::intent_inout ||
                        v.m_intent == ASRUtils::intent_out ) {
                        use_ref = c_scalar_allocatable(v.m_type) &&
                            v.m_intent != ASRUtils::intent_in;
                        dims = "";
                    }
                    std::string ptr_char = "*";
                    if( !use_ptr_for_derived_type &&
                            !ASRUtils::is_allocatable(v.m_type)) {
                        ptr_char.clear();
                    }
                    sub = format_type_c(dims, "struct " + der_type_name + ptr_char,
                                        v.m_name, use_ref, dummy);
                }
            } else if (ASR::is_a<ASR::UnionType_t>(*v_m_type)) {
                std::string indent(indentation_level*indentation_spaces, ' ');
                std::string der_type_name = ASRUtils::symbol_name(
                    ASRUtils::symbol_get_past_external(v.m_type_declaration));
                if( is_array ) {
                    bool is_fixed_size = true;
                    dims = convert_dims_c(n_dims, m_dims, v_m_type, is_fixed_size, true);
                    std::string encoded_type_name = "x" + der_type_name;
                    std::string type_name = std::string("union ") + der_type_name;
                    generate_array_decl(sub, std::string(v.m_name), type_name, dims,
                                        encoded_type_name, m_dims, n_dims,
                                        use_ref, dummy,
                                        v.m_intent != ASRUtils::intent_in &&
                                        v.m_intent != ASRUtils::intent_inout &&
                                        v.m_intent != ASRUtils::intent_out &&
                                        v.m_intent != ASRUtils::intent_unspecified, is_fixed_size,
                                        false,
                                        ASR::abiType::Source, false);
                } else {
                    bool is_fixed_size = true;
                    dims = convert_dims_c(n_dims, m_dims, v_m_type, is_fixed_size);
                    if( v.m_intent == ASRUtils::intent_in ||
                        v.m_intent == ASRUtils::intent_inout ) {
                        use_ref = false;
                        dims = "";
                    }
                    sub = format_type_c(dims, "union " + der_type_name,
                                        v.m_name, use_ref, dummy);
                }
            } else if (ASR::is_a<ASR::List_t>(*v_m_type)) {
                ASR::List_t* t = ASR::down_cast<ASR::List_t>(v_m_type);
                std::string list_type_c = c_ds_api->get_list_type(t);
                std::string name = v.m_name;
                if (v.m_intent == ASRUtils::intent_out) {
                    name = "*" + name;
                }
                sub = format_type_c("", list_type_c, name,
                                    false, false);
            } else if (ASR::is_a<ASR::Tuple_t>(*v_m_type)) {
                ASR::Tuple_t* t = ASR::down_cast<ASR::Tuple_t>(v_m_type);
                std::string tuple_type_c = c_ds_api->get_tuple_type(t);
                std::string name = v.m_name;
                if (v.m_intent == ASRUtils::intent_out) {
                    name = "*" + name;
                }
                sub = format_type_c("", tuple_type_c, name,
                                    false, false);
            } else if (ASR::is_a<ASR::Dict_t>(*v_m_type)) {
                ASR::Dict_t* t = ASR::down_cast<ASR::Dict_t>(v_m_type);
                std::string dict_type_c = c_ds_api->get_dict_type(t);
                std::string name = v.m_name;
                if (v.m_intent == ASRUtils::intent_out) {
                    name = "*" + name;
                }
                sub = format_type_c("", dict_type_c, name,
                                    false, false);
            } else if (ASR::is_a<ASR::CPtr_t>(*v_m_type)) {
                convert_variable_decl_util(v, is_array, declare_as_constant, use_ref, dummy,
                    force_declare, force_declare_name, n_dims, m_dims, v_m_type, dims, sub);
            } else if (ASR::is_a<ASR::EnumType_t>(*v_m_type)) {
                ASR::EnumType_t* enum_ = ASR::down_cast<ASR::EnumType_t>(v_m_type);
                ASR::Enum_t* enum_type = ASR::down_cast<ASR::Enum_t>(enum_->m_enum_type);
                sub = format_type_c("", "enum " + std::string(enum_type->m_name), v.m_name, false, false);
            } else if (ASR::is_a<ASR::TypeParameter_t>(*v_m_type)) {
                // Ignore type variables
                return "";
            } else {
                diag.codegen_error_label("Type '"
                    + ASRUtils::type_to_str_python_symbol(v_m_type, v.m_type_declaration)
                    + "' not supported", {v.base.base.loc}, "");
                throw Abort();
            }
            if (dims.size() == 0 && v.m_storage == ASR::storage_typeType::Save && use_static) {
                sub = "static " + sub;
            }
            if (dims.size() == 0 && v.m_symbolic_value && !do_not_initialize) {
                ASR::expr_t* init_expr = v.m_symbolic_value;
                if( v.m_storage != ASR::storage_typeType::Parameter &&
                        !ASRUtils::is_entry_initialized_local(v) ) {
                    for( size_t i = 0; i < v.n_dependencies; i++ ) {
                        std::string variable_name = v.m_dependencies[i];
                        ASR::symbol_t* dep_sym = current_scope->resolve_symbol(variable_name);
                        if( (dep_sym && ASR::is_a<ASR::Variable_t>(*dep_sym) &&
                            !ASR::down_cast<ASR::Variable_t>(dep_sym)->m_symbolic_value) )  {
                            init_expr = nullptr;
                            break;
                        }
                    }
                }
                if( init_expr ) {
                    bool emitted = false;
                    if (!is_array && ASRUtils::is_character(*v_m_type)) {
                        ASR::String_t* str_type = ASR::down_cast<ASR::String_t>(v_m_type);
                        int64_t target_len = 0;
                        if (str_type->m_len_kind == ASR::string_length_kindType::ExpressionLength &&
                                str_type->m_len != nullptr &&
                                ASRUtils::extract_value(ASRUtils::expr_value(str_type->m_len), target_len)) {
                            ASR::expr_t* const_val = ASRUtils::expr_value(
                                v.m_value ? v.m_value : init_expr);
                            if (const_val && ASR::is_a<ASR::StringConstant_t>(*const_val)) {
                                ASR::StringConstant_t* sc = ASR::down_cast<ASR::StringConstant_t>(const_val);
                                ASR::String_t* sc_type = ASRUtils::get_string_type(sc->m_type);
                                int64_t val_len = 0;
                                std::string padded;
                                if (sc_type && sc_type->m_len &&
                                        ASRUtils::extract_value(ASRUtils::expr_value(sc_type->m_len), val_len) &&
                                        val_len >= 0) {
                                    padded.assign(sc->m_s, static_cast<size_t>(val_len));
                                } else {
                                    padded.assign(sc->m_s);
                                }
                                size_t desired_len = target_len > 0 ? static_cast<size_t>(target_len) : 0;
                                if (padded.size() > desired_len) {
                                    padded.resize(desired_len);
                                } else if (padded.size() < desired_len) {
                                    padded.append(desired_len - padded.size(), ' ');
                                }
                                sub += " = \"" + str_escape_c(padded) + "\"";
                                emitted = true;
                            }
                        }
                    }
                    if (!emitted) {
                        if (is_c && ASR::is_a<ASR::StringChr_t>(*init_expr)) {
                            // TODO: Not supported yet
                        } else {
                            this->visit_expr(*init_expr);
                            std::string init = src;
                            sub += " = " + init;
                        }
                    }
                }
            }
            bool is_struct_member = ASR::is_a<ASR::symbol_t>(*v.m_parent_symtab->asr_owner) &&
                ASR::is_a<ASR::Struct_t>(
                    *ASR::down_cast<ASR::symbol_t>(
                        v.m_parent_symtab->asr_owner));
            if (dims.empty() && !is_array &&
                    (ASRUtils::is_allocatable(v.m_type) ||
                     ASRUtils::is_character(*v_m_type)) &&
                    v.m_intent == ASRUtils::intent_local &&
                    !v.m_symbolic_value && !do_not_initialize &&
                    !is_struct_member) {
                sub += " = NULL";
            }
        }
        return sub;
    }

    std::string declare_module_fixed_array(const ASR::Variable_t &v,
            ASR::dimension_t* dims, size_t rank) {
        ASR::ttype_t* elem = ASRUtils::type_get_past_array(v.m_type);
        std::string element_type = CUtils::get_c_type_from_ttype_t(elem);
        std::string encoded_type = CUtils::get_c_array_type_code(elem);
        if (ASR::is_a<ASR::StructType_t>(*elem)) {
            ASR::symbol_t* derived = ASRUtils::symbol_get_past_external(
                v.m_type_declaration);
            LCOMPILERS_ASSERT(derived &&
                ASR::is_a<ASR::Struct_t>(*derived));
            std::string derived_name = ASRUtils::symbol_name(derived);
            element_type = "struct " + derived_name;
            encoded_type = "x" + derived_name;
        }
        c_ds_api->get_array_type(element_type, encoded_type,
            array_types_decls);
        std::string descriptor_type = c_ds_api->get_array_type(element_type,
            encoded_type, array_types_decls, false);
        std::string name = v.m_name;
        int64_t count = ASRUtils::get_fixed_size_of_array(dims, rank);
        std::vector<std::string> dimensions(rank);
        std::vector<int64_t> lengths(rank);
        int64_t stride = 1;
        for (size_t i = rank; i-- > 0;) {
            int64_t lower_bound = 1, length = 0;
            if ((dims[i].m_start &&
                    !ASRUtils::extract_value(dims[i].m_start, lower_bound)) ||
                    !dims[i].m_length ||
                    !ASRUtils::extract_value(dims[i].m_length, length)) {
                throw CodeGenError("the module array '" + name +
                    "' needs constant dimensions in the c backend",
                    v.base.base.loc);
            }
            dimensions[i] = "{" + std::to_string(lower_bound) + ", " +
                std::to_string(length) + ", " + std::to_string(stride) + "}";
            lengths[i] = length;
            stride *= length;
        }
        std::string init = "{0}";
        ASR::expr_t* initializer = v.m_value ?
            v.m_value : v.m_symbolic_value;
        if (initializer) {
            ASR::expr_t* value = ASRUtils::expr_value(initializer);
            if (value == nullptr && ASR::is_a<ASR::ArrayBroadcast_t>(*initializer)) {
                ASR::ArrayBroadcast_t* b = ASR::down_cast<ASR::ArrayBroadcast_t>(initializer);
                ASR::expr_t* elem = ASRUtils::expr_value(b->m_array);
                if (elem == nullptr) elem = b->m_array;
                if (ASRUtils::get_fixed_size_of_array(b->m_type) != count
                        || !ASRUtils::is_value_constant(elem)) {
                    throw CodeGenError("the module array '" + name +
                        "' needs a constant initializer in the c backend",
                        v.base.base.loc);
                }
                init = array_broadcast_initializer(b, count);
            } else if (!value || !ASR::is_a<ASR::ArrayConstant_t>(*value)) {
                throw CodeGenError("the module array '" + name +
                    "' needs a constant initializer in the c backend",
                    v.base.base.loc);
            } else {
                ASR::ArrayConstant_t* a = ASR::down_cast<ASR::ArrayConstant_t>(
                    value);
                if (ASRUtils::get_fixed_size_of_array(a->m_type) != count ||
                        (rank > 1 &&
                         a->m_storage_format != ASR::arraystorageType::ColMajor)) {
                    throw CodeGenError("the module array '" + name +
                        "' has an unsupported initializer layout in the c "
                        "backend", v.base.base.loc);
                }
                init = array_constant_initializer(a, lengths);
            }
        }
        std::string dims_init = "{";
        for (size_t i = 0; i < rank; i++) {
            if (i > 0) dims_init += ", ";
            dims_init += dimensions[i];
        }
        dims_init += "}";
        if (ASRUtils::is_integer(*elem) ||
                ASRUtils::is_unsigned_integer(*elem)) {
            headers.insert("inttypes.h");
        }
        if (ASRUtils::is_complex(*elem)) {
            headers.insert("complex.h");
        }
        std::string prefix = "_lfortran_module_array_" +
            std::to_string(module_array_counter++);
        std::string data = prefix + "_data";
        std::string descriptor = prefix + "_value";
        return "static " + element_type + " " + data + "[" +
            std::to_string(std::max<int64_t>(count, 1)) + "] = " + init +
            ";\nstatic " + descriptor_type + " " + descriptor +
            " = {.data = " + data + ", .dims = " + dims_init +
            ", .n_dims = " + std::to_string(rank) +
            ", .offset = 0, .is_allocated = false};\n" +
            descriptor_type + "* " + name + " = &" + descriptor + ";\n";
    }

    std::string declare_module_variables(const ASR::Module_t &x) {
        SymbolTable* current_scope_copy = current_scope;
        current_scope = x.m_symtab;
        std::string declarations;
        for (auto &name : ASRUtils::determine_variable_declaration_order(
                x.m_symtab)) {
            ASR::symbol_t *sym = x.m_symtab->get_symbol(name);
            if (sym == nullptr || !ASR::is_a<ASR::Variable_t>(*sym)) {
                continue;
            }
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
            if (ASRUtils::get_common_block(v) != nullptr) {
                continue;
            }
            ASR::dimension_t* dims = nullptr;
            size_t rank = ASRUtils::extract_dimensions_from_ttype(
                v->m_type, dims);
            if ((v->m_storage == ASR::storage_typeType::Default ||
                    v->m_storage == ASR::storage_typeType::Save ||
                    v->m_storage == ASR::storage_typeType::Parameter) &&
                    rank > 0 && !ASRUtils::is_allocatable(v->m_type) &&
                    !ASRUtils::is_pointer(v->m_type) &&
                    ASRUtils::is_fixed_size_array(dims, rank)) {
                declarations += declare_module_fixed_array(*v, dims, rank);
                continue;
            }
            std::string decl = convert_variable_decl(*v);
            declarations += decl;
            if (!decl.empty()) {
                declarations += ";\n";
            }
        }
        current_scope = current_scope_copy;
        return declarations;
    }


    void visit_TranslationUnit(const ASR::TranslationUnit_t &x) {
        is_string_concat_present = false;
        global_scope = x.m_symtab;
        current_scope = global_scope;
        // All loose statements must be converted to a function, so the items
        // must be empty:
        LCOMPILERS_ASSERT(x.n_items == 0);
        std::string unit_src = "";
        indentation_level = 0;
        indentation_spaces = 4;
        c_ds_api->set_indentation(indentation_level, indentation_spaces);
        c_ds_api->set_global_scope(global_scope);
        c_utils_functions->set_indentation(indentation_level, indentation_spaces);
        c_utils_functions->set_global_scope(global_scope);
        c_ds_api->set_c_utils_functions(c_utils_functions.get());
        bind_py_utils_functions->set_indentation(indentation_level, indentation_spaces);
        bind_py_utils_functions->set_global_scope(global_scope);
        std::string head =
R"(
#include <stdlib.h>
#include <stdbool.h>
#include <stdio.h>
#include <string.h>
#include <lfortran_intrinsics.h>

)";

        std::string indent(indentation_level * indentation_spaces, ' ');
        std::string tab(indentation_spaces, ' ');

        layout_common_blocks(x);
        unit_src += declare_common_storage();

        std::string unit_src_tmp;
        for (auto &item : x.m_symtab->get_scope()) {
            if (ASR::is_a<ASR::Variable_t>(*item.second)) {
                ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(item.second);
                unit_src_tmp = convert_variable_decl(*v);
                unit_src += unit_src_tmp;
                if(unit_src_tmp.size() > 0) {
                    unit_src += ";\n";
                }
            }
        }


        std::map<std::string, std::vector<std::string>> struct_dep_graph;
        for (auto &item : x.m_symtab->get_scope()) {
            if (ASR::is_a<ASR::Struct_t>(*item.second) ||
                ASR::is_a<ASR::Enum_t>(*item.second) ||
                ASR::is_a<ASR::Union_t>(*item.second)) {
                std::vector<std::string> struct_deps_vec;
                std::pair<char**, size_t> struct_deps_ptr = ASRUtils::symbol_dependencies(item.second);
                for( size_t i = 0; i < struct_deps_ptr.second; i++ ) {
                    struct_deps_vec.push_back(std::string(struct_deps_ptr.first[i]));
                }
                struct_dep_graph[item.first] = struct_deps_vec;
            }
        }

        std::vector<std::string> struct_deps = ASRUtils::order_deps(struct_dep_graph);

        for (auto &item : struct_deps) {
            ASR::symbol_t* struct_sym = x.m_symtab->get_symbol(item);
            visit_symbol(*struct_sym);
            array_types_decls += src;
        }

        // Topologically sort all global functions
        // and then define them in the right order
        std::vector<std::string> global_func_order = ASRUtils::determine_function_definition_order(x.m_symtab);

        unit_src += "\n";
        unit_src += "// Implementations\n";

        {
            // Process intrinsic modules in the right order
            std::vector<std::string> build_order
                = ASRUtils::determine_module_dependencies(x);
            for (auto &item : build_order) {
                LCOMPILERS_ASSERT(x.m_symtab->get_scope().find(item)
                    != x.m_symtab->get_scope().end());
                if (startswith(item, "lfortran_intrinsic")) {
                    ASR::symbol_t *mod = x.m_symtab->get_symbol(item);
                    if( ASRUtils::get_body_size(mod) != 0 ) {
                        visit_symbol(*mod);
                        unit_src += src;
                    }
                }
            }
        }

        // Generated reset procedures live in the unit scope and can refer to
        // saved targets declared in modules; their C declarations must precede
        // those procedure definitions.
        std::vector<std::string> build_order =
            ASRUtils::determine_module_dependencies(x);
        for (auto &name : build_order) {
            ASR::symbol_t* sym = x.m_symtab->get_symbol(name);
            LCOMPILERS_ASSERT(sym && ASR::is_a<ASR::Module_t>(*sym));
            ASR::Module_t* module = ASR::down_cast<ASR::Module_t>(sym);
            if (startswith(name, "lfortran_intrinsic")
                    || (module->m_intrinsic && to_lower(name) == "iso_c_binding")
                    || ASRUtils::is_runtime_omp_lib_module(*module)) {
                continue;
            }
            if (modules_with_variables.insert(module).second) {
                unit_src += declare_module_variables(*module);
            }
        }

        // Process global functions
        size_t i;
        for (i = 0; i < global_func_order.size(); i++) {
            ASR::symbol_t* sym = x.m_symtab->get_symbol(global_func_order[i]);
            // Ignore external symbols because they are already defined by the loop above.
            if( !sym || ASR::is_a<ASR::ExternalSymbol_t>(*sym) ) {
                continue ;
            }
            visit_symbol(*sym);
            unit_src += src;
        }

        // Process modules in the right order
        for (auto &item : build_order) {
            LCOMPILERS_ASSERT(x.m_symtab->get_scope().find(item)
                != x.m_symtab->get_scope().end());
            if (!startswith(item, "lfortran_intrinsic")) {
                ASR::symbol_t *mod = x.m_symtab->get_symbol(item);
                visit_symbol(*mod);
                unit_src += src;
            }
        }

        // Then the main program:
        for (auto &item : x.m_symtab->get_scope()) {
            if (ASR::is_a<ASR::Program_t>(*item.second)) {
                visit_symbol(*item.second);
                unit_src += src;
            }
        }

        forward_decl_functions += "\n\n";
        src = get_final_combined_src(head, unit_src);

        if (!emit_headers.empty()) {
            std::string to_includes_1 = "";
            for (auto &s: headers) {
                to_includes_1 += "#include <" + s + ">\n";
            }
            for (auto &f_name: emit_headers) {
                std::ofstream out_file;
                std::string out_src = to_includes_1 + head + f_name.second;
                std::string ifdefs = f_name.first.substr(0, f_name.first.length() - 2);
                std::transform(ifdefs.begin(), ifdefs.end(), ifdefs.begin(), ::toupper);
                ifdefs += "_H";
                out_src = "#ifndef " + ifdefs + "\n#define " + ifdefs + "\n\n" + out_src;
                out_src += "\n\n#endif\n";
                out_file.open(f_name.first);
                out_file << out_src;
                out_file.close();
            }
        }
    }

    void visit_Module(const ASR::Module_t &x) {
        src.clear();
        if (x.m_intrinsic) {
            intrinsic_module = true;
        } else {
            intrinsic_module = false;
        }

        if (ASRUtils::is_runtime_omp_lib_module(x)) {
            headers.insert("omp.h");
            return;
        } else if (x.m_intrinsic && (to_lower(x.m_name) == "iso_c_binding"
                || to_lower(x.m_name) == "lfortran_intrinsic_iso_c_binding")) {
            return;
        }

        std::string unit_src = modules_with_variables.insert(&x).second
            ? declare_module_variables(x) : "";
        std::map<std::string, std::vector<std::string>> struct_dep_graph;
        for (auto &item : x.m_symtab->get_scope()) {
            if (ASR::is_a<ASR::Struct_t>(*item.second) ||
                    ASR::is_a<ASR::Enum_t>(*item.second) ||
                    ASR::is_a<ASR::Union_t>(*item.second)) {
                std::vector<std::string> struct_deps_vec;
                std::pair<char**, size_t> struct_deps_ptr = ASRUtils::symbol_dependencies(item.second);
                for( size_t i = 0; i < struct_deps_ptr.second; i++ ) {
                    struct_deps_vec.push_back(std::string(struct_deps_ptr.first[i]));
                }
                struct_dep_graph[item.first] = struct_deps_vec;
            }
        }

        std::vector<std::string> struct_deps = ASRUtils::order_deps(struct_dep_graph);
        for (auto &item : struct_deps) {
            ASR::symbol_t* struct_sym = x.m_symtab->get_symbol(item);
            visit_symbol(*struct_sym);
        }

        // Topologically sort all module functions
        // and then define them in the right order
        std::vector<std::string> func_order = ASRUtils::determine_function_definition_order(x.m_symtab);
        for (auto &item : func_order) {
            ASR::symbol_t* sym = x.m_symtab->get_symbol(item);
            ASR::Function_t *s = ASR::down_cast<ASR::Function_t>(sym);
            visit_Function(*s);
            unit_src += src;
        }
        src = unit_src;
        intrinsic_module = false;
    }

    // Declares at file scope the frame types (see nested_vars) that `scope`
    // declares.
    void declare_frame_types(SymbolTable &scope) {
        for (auto &item : scope.get_scope()) {
            if (ASRUtils::is_frame_type(item.second)) {
                visit_symbol(*item.second);
            }
        }
    }

    // Defines at file scope the structs, enums and unions that `scope`
    // declares, except the frame types (see declare_frame_types).
    void define_types_in_scope(SymbolTable* scope) {
        std::map<std::string, std::vector<std::string>> struct_dep_graph;
        for (auto &item : scope->get_scope()) {
            if ((ASR::is_a<ASR::Struct_t>(*item.second) ||
                    ASR::is_a<ASR::Enum_t>(*item.second) ||
                    ASR::is_a<ASR::Union_t>(*item.second)) &&
                    !ASRUtils::is_frame_type(item.second)) {
                std::vector<std::string> struct_deps_vec;
                std::pair<char**, size_t> struct_deps_ptr = ASRUtils::symbol_dependencies(item.second);
                for( size_t i = 0; i < struct_deps_ptr.second; i++ ) {
                    struct_deps_vec.push_back(std::string(struct_deps_ptr.first[i]));
                }
                struct_dep_graph[item.first] = struct_deps_vec;
            }
        }
        std::vector<std::string> struct_deps = ASRUtils::order_deps(struct_dep_graph);
        for (auto &item : struct_deps) {
            ASR::symbol_t* struct_sym = scope->get_symbol(item);
            visit_symbol(*struct_sym);
        }
    }

    void visit_Program(const ASR::Program_t &x) {
        SymbolTable* current_scope_copy = current_scope;
        current_scope = x.m_symtab;
        define_types_in_scope(x.m_symtab);
        declare_frame_types(*x.m_symtab);
        // Topologically sort all program functions
        // and then define them in the right order
        std::vector<std::string> func_order = ASRUtils::determine_function_definition_order(x.m_symtab);

        // Generate code for nested subroutines and functions first:
        std::string contains;
        for (auto &item : func_order) {
            ASR::symbol_t* sym = x.m_symtab->get_symbol(item);
            ASR::Function_t *s = ASR::down_cast<ASR::Function_t>(sym);
            visit_Function(*s);
            contains += src;
        }

        // Generate code for the main program
        indentation_level += 1;
        std::string indent1(indentation_level*indentation_spaces, ' ');
        std::string decl;
        // Topologically sort all program functions
        // and then define them in the right order
        std::vector<std::string> var_order = ASRUtils::determine_variable_declaration_order(x.m_symtab);
        std::string decl_tmp;
        for (auto &item : var_order) {
            ASR::symbol_t* var_sym = x.m_symtab->get_symbol(item);
            if (ASR::is_a<ASR::Variable_t>(*var_sym)) {
                ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(var_sym);
                if (ASRUtils::get_common_block(v) != nullptr) {
                    continue;
                }
                decl += indent1;
                decl_tmp = convert_variable_decl(*v);
                decl += decl_tmp;
                if(decl_tmp.size() > 0) {
                    decl += ";\n";
                }
            }
        }

        std::string body;
        if (compiler_options.enable_cpython) {
            headers.insert("Python.h");
            body += R"(
    Py_Initialize();
    wchar_t* argv1 = Py_DecodeLocale("", NULL);
    wchar_t** argv_ = {&argv1};
    PySys_SetArgv(1, argv_);
)";
            body += "\n";
        }

        if (compiler_options.link_numpy) {
            user_defines.insert("NPY_NO_DEPRECATED_API NPY_1_7_API_VERSION");
            headers.insert("numpy/arrayobject.h");
            body +=
R"(    // Initialise Numpy
    if (_import_array() < 0) {
        PyErr_Print();
        PyErr_SetString(PyExc_ImportError, "numpy.core.multiarray failed to import");
        fprintf(stderr, "Failed to import numpy Python module(s)\n");
        return -1;
    }
)";
            body += "\n";
        }

        for (size_t i=0; i<x.n_body; i++) {
            this->visit_stmt(*x.m_body[i]);
            body += src;
        }

        if (compiler_options.enable_cpython) {
            body += R"(
    if (Py_FinalizeEx() < 0) {
        fprintf(stderr,"BindPython: Unknown Error\n");
        exit(1);
    }
)";
            body += "\n";
        }

        src = contains
                + "int main(int argc, char* argv[])\n{\n"
                + indent1 + "_lpython_set_argv(argc, argv);\n"
                + decl + body
                + indent1 + "return 0;\n}\n";
        indentation_level -= 2;
        current_scope = current_scope_copy;
    }

    template <typename T>
    void visit_AggregateTypeUtil(const T& x, std::string c_type_name,
        std::string& src_dest, ASR::symbol_t* parent = nullptr) {
        std::string body = "";
        int indendation_level_copy = indentation_level;
        for( auto itr: x.m_symtab->get_scope() ) {
            if( ASR::is_a<ASR::Union_t>(*itr.second) ) {
                visit_AggregateTypeUtil(*ASR::down_cast<ASR::Union_t>(itr.second),
                                        "union", src_dest);
            } else if( ASR::is_a<ASR::Struct_t>(*itr.second) ) {
                ASR::Struct_t* st = ASR::down_cast<ASR::Struct_t>(itr.second);
                std::string struct_c_type_name = get_StructTypeCTypeName(*st);
                visit_AggregateTypeUtil(*st, struct_c_type_name, src_dest,
                                        st->m_parent);
            }
        }
        indentation_level = indendation_level_copy;
        std::string indent(indentation_level*indentation_spaces, ' ');
        indentation_level += 1;
        std::string open_struct = indent + c_type_name + " " + std::string(x.m_name) + " {\n";
        indent.push_back(' ');
        CDeclarationOptions c_decl_options_;
        c_decl_options_.pre_initialise_derived_type = false;
        c_decl_options_.use_ptr_for_derived_type = false;
        c_decl_options_.do_not_initialize = true;
        if (parent) {
            ASR::symbol_t* parent_type =
                ASRUtils::symbol_get_past_external(parent);
            LCOMPILERS_ASSERT(ASR::is_a<ASR::Struct_t>(*parent_type));
            body += indent + "struct " + ASRUtils::symbol_name(parent_type) +
                " " + c_parent_component + ";\n";
        }
        for( size_t i = 0; i < x.n_members; i++ ) {
            ASR::symbol_t* member = x.m_symtab->get_symbol(x.m_members[i]);
            LCOMPILERS_ASSERT(ASR::is_a<ASR::Variable_t>(*member));
            body += indent + convert_variable_decl(
                        *ASR::down_cast<ASR::Variable_t>(member),
                        &c_decl_options_);
            body += ";\n";
        }
        indentation_level -= 1;
        std::string end_struct = "};\n\n";
        src_dest += open_struct + body + end_struct;
    }

    std::string get_StructTypeCTypeName(const ASR::Struct_t& x) {
        std::string c_type_name = "struct";
        if( x.m_is_packed ) {
            std::string attr_args = "(packed";
            if( x.m_alignment ) {
                LCOMPILERS_ASSERT(ASRUtils::expr_value(x.m_alignment));
                ASR::expr_t* alignment_value = ASRUtils::expr_value(x.m_alignment);
                int64_t alignment_int = -1;
                if( !ASRUtils::extract_value(alignment_value, alignment_int) ) {
                    LCOMPILERS_ASSERT(false);
                }
                attr_args += ", aligned(" + std::to_string(alignment_int) + ")";
            }
            attr_args += ")";
            c_type_name += " __attribute__(" + attr_args + ")";
        }
        return c_type_name;
    }

    void visit_Struct(const ASR::Struct_t& x) {
        src = "";
        std::string c_type_name = get_StructTypeCTypeName(x);
        visit_AggregateTypeUtil(x, c_type_name, array_types_decls, x.m_parent);
        src = "";
    }

    void visit_Union(const ASR::Union_t& x) {
        visit_AggregateTypeUtil(x, "union", array_types_decls);
    }

    void visit_Enum(const ASR::Enum_t& x) {
        if( x.m_enum_value_type == ASR::enumtypeType::NonInteger ) {
            throw CodeGenError("C backend only supports integer valued EnumType. " +
                std::string(x.m_name) + " is not integer valued.");
        }
        if( x.m_enum_value_type == ASR::enumtypeType::IntegerNotUnique ) {
            throw CodeGenError("C backend only supports uniquely valued integer EnumType. " +
                std::string(x.m_name) + " EnumType is having duplicate values for its members.");
        }
        if( x.m_enum_value_type == ASR::enumtypeType::IntegerUnique &&
            x.m_abi == ASR::abiType::BindC ) {
            throw CodeGenError("C-interoperation support for non-consecutive but uniquely "
                               "valued integer enums isn't available yet.");
        }
        std::string indent(indentation_level*indentation_spaces, ' ');
        std::string tab(indentation_spaces, ' ');
        std::string meta_data = " = {";
        std::string open_struct = indent + "enum " + std::string(x.m_name) + " {\n";
        std::string body = "";
        int64_t min_value = INT64_MAX;
        int64_t max_value = INT64_MIN;
        size_t max_name_len = 0;
        for( size_t i = 0; i < x.n_members; i++ ) {
            ASR::symbol_t* member = x.m_symtab->get_symbol(x.m_members[i]);
            LCOMPILERS_ASSERT(ASR::is_a<ASR::Variable_t>(*member));
            ASR::Variable_t* member_var = ASR::down_cast<ASR::Variable_t>(member);
            ASR::expr_t* value = ASRUtils::expr_value(member_var->m_symbolic_value);
            int64_t value_int64 = -1;
            ASRUtils::extract_value(value, value_int64);
            min_value = std::min(value_int64, min_value);
            max_value = std::max(value_int64, max_value);
            max_name_len = std::max(max_name_len, std::string(x.m_members[i]).size());
            this->visit_expr(*member_var->m_symbolic_value);
            body += indent + tab + std::string(member_var->m_name) + " = " + src + ",\n";
        }
        size_t max_names = max_value - min_value + 1;
        std::vector<std::string> enum_names(max_names, "\"\"");
        for( size_t i = 0; i < x.n_members; i++ ) {
            ASR::symbol_t* member = x.m_symtab->get_symbol(x.m_members[i]);
            LCOMPILERS_ASSERT(ASR::is_a<ASR::Variable_t>(*member));
            ASR::Variable_t* member_var = ASR::down_cast<ASR::Variable_t>(member);
            ASR::expr_t* value = ASRUtils::expr_value(member_var->m_symbolic_value);
            int64_t value_int64 = -1;
            ASRUtils::extract_value(value, value_int64);
            min_value = std::min(value_int64, min_value);
            enum_names[value_int64 - min_value] = "\"" + std::string(member_var->m_name) + "\"";
        }
        for( auto enum_name: enum_names ) {
            meta_data += enum_name + ", ";
        }
        meta_data.pop_back();
        meta_data.pop_back();
        meta_data += "};\n";
        std::string end_struct = "};\n\n";
        std::string enum_names_type = "char " + global_scope->get_unique_name("enum_names_" + std::string(x.m_name)) +
         + "[" + std::to_string(max_names) + "][" + std::to_string(max_name_len + 1) + "] ";
        array_types_decls += enum_names_type + meta_data + open_struct + body + end_struct;
        src = "";
    }

    void visit_EnumConstructor(const ASR::EnumConstructor_t& x) {
        LCOMPILERS_ASSERT(x.n_args == 1);
        ASR::expr_t* m_arg = x.m_args[0];
        this->visit_expr(*m_arg);
        ASR::Enum_t* enum_type = ASR::down_cast<ASR::Enum_t>(x.m_dt_sym);
        src = "(enum " + std::string(enum_type->m_name) + ") (" + src + ")";
    }

    void visit_UnionConstructor(const ASR::UnionConstructor_t& /*x*/) {

    }

    void visit_EnumStaticMember(const ASR::EnumStaticMember_t& x) {
        CHECK_FAST_C(compiler_options, x)
        ASR::Variable_t* enum_var = ASR::down_cast<ASR::Variable_t>(x.m_m);
        src = std::string(enum_var->m_name);
    }

    void visit_EnumValue(const ASR::EnumValue_t& x) {
        CHECK_FAST_C(compiler_options, x)
        visit_expr(*x.m_v);
    }

    void visit_EnumName(const ASR::EnumName_t& x) {
        CHECK_FAST_C(compiler_options, x)
        int64_t min_value = INT64_MAX;
        ASR::EnumType_t* enum_t = ASR::down_cast<ASR::EnumType_t>(x.m_enum_type);
        ASR::Enum_t* enum_type = ASR::down_cast<ASR::Enum_t>(enum_t->m_enum_type);
        for( auto itr: enum_type->m_symtab->get_scope() ) {
            ASR::Variable_t* itr_var = ASR::down_cast<ASR::Variable_t>(itr.second);
            ASR::expr_t* value = ASRUtils::expr_value(itr_var->m_symbolic_value);
            int64_t value_int64 = -1;
            ASRUtils::extract_value(value, value_int64);
            min_value = std::min(value_int64, min_value);
        }
        visit_expr(*x.m_v);
        std::string enum_var_name = src;
        src = global_scope->get_unique_name("enum_names_" + std::string(enum_type->m_name)) +
                "[" + std::string(enum_var_name) + " - " + std::to_string(min_value) + "]";
    }

    void visit_ComplexConstant(const ASR::ComplexConstant_t &x) {
        headers.insert("complex.h");
        std::string re = std::to_string(x.m_re);
        std::string im = std::to_string(x.m_im);
        src = "CMPLX(" + re + ", " + im + ")";

        last_expr_precedence = 2;
    }

    void visit_LogicalConstant(const ASR::LogicalConstant_t &x) {
        if (x.m_value == true) {
            src = "true";
        } else {
            src = "false";
        }
        last_expr_precedence = 2;
    }

    void visit_Assert(const ASR::Assert_t &x) {
        std::string indent(indentation_level*indentation_spaces, ' ');
        std::string out = indent;
        bracket_open++;
        visit_expr(*x.m_test);
        std::string test_condition = src;
        if (x.m_msg) {
            this->visit_expr(*x.m_msg);
            std::string tmp_gen = "";
            ASR::ttype_t* value_type = ASRUtils::expr_type(x.m_msg);
            if( ASR::is_a<ASR::List_t>(*value_type) ||
                ASR::is_a<ASR::Tuple_t>(*value_type)) {
                std::string p_func = c_ds_api->get_print_func(value_type);
                tmp_gen += indent + p_func + "(" + src + ");\n";
            } else {
                tmp_gen += "\"";
                tmp_gen += c_ds_api->get_print_type(value_type, ASR::is_a<ASR::ArrayItem_t>(*x.m_msg));
                tmp_gen += "\", ";
                if( ASRUtils::is_array(value_type) ) {
                    src += "->data";
                }
                if (ASR::is_a<ASR::Complex_t>(*value_type)) {
                    tmp_gen += "creal(" + src + ")";
                    tmp_gen += ", ";
                    tmp_gen += "cimag(" + src + ")";
                } else {
                    tmp_gen += src;
                }
            }
            out += "ASSERT_MSG(";
            out += test_condition + ", ";
            out += tmp_gen + ");\n";
        } else {
            out += "ASSERT(";
            out += test_condition + ");\n";
        }
        bracket_open--;
        src = check_tmp_buffer() + out;
    }

    void visit_CPtrToPointer(const ASR::CPtrToPointer_t& x) {
        visit_expr(*x.m_cptr);
        std::string source_src = std::move(src);
        visit_expr(*x.m_ptr);
        std::string dest_src = std::move(src);
        src = "";
        std::string indent(indentation_level*indentation_spaces, ' ');
        ASR::ArrayConstant_t* lower_bounds = nullptr;
        if( x.m_lower_bounds ) {
            LCOMPILERS_ASSERT(ASR::is_a<ASR::ArrayConstant_t>(*x.m_lower_bounds));
            lower_bounds = ASR::down_cast<ASR::ArrayConstant_t>(x.m_lower_bounds);
        }
        if( ASRUtils::is_array(ASRUtils::expr_type(x.m_ptr)) ) {
            std::string dim_set_code = "";
            ASR::dimension_t* m_dims = nullptr;
            int n_dims = checked_integer_cast<int>(ASRUtils::extract_dimensions_from_ttype(ASRUtils::expr_type(x.m_ptr), m_dims));
            dim_set_code = indent + dest_src + "->n_dims = " + std::to_string(n_dims) + ";\n";
            dim_set_code = indent + dest_src + "->offset = 0;\n";
            std::string stride = "1";
            for (int i = n_dims - 1; i >= 0; i--) {
                std::string start = "0", length = "0";
                if( lower_bounds ) {
                    start = ASRUtils::fetch_ArrayConstant_value(lower_bounds, i);
                }
                if( m_dims[i].m_length ) {
                    this->visit_expr(*m_dims[i].m_length);
                    length = src;
                }
                dim_set_code += indent + dest_src +
                    "->dims[" + std::to_string(i) + "].lower_bound = " + start + ";\n";
                dim_set_code += indent + dest_src +
                    "->dims[" + std::to_string(i) + "].length = " + length + ";\n";
                dim_set_code += indent + dest_src +
                    "->dims[" + std::to_string(i) + "].stride = " + stride + ";\n";
                stride = "(" + stride + "*" + length + ")";
            }
            src.clear();
            src += dim_set_code;
            dest_src += "->data";
        }
        std::string type_src = CUtils::get_c_type_from_ttype_t(ASRUtils::expr_type(x.m_ptr));
        src += indent + dest_src + " = (" + type_src + ") " + source_src + ";\n";
    }

    /*
        Checks that `target`, the internal file of a write or a character
        specifier of inquire (named by `subject` in the messages), is a
        character variable whose storage this backend owns, and returns its
        type. The shared visitor of INQUIRE calls it through `self()`.

        The C backend keeps a fixed-length character variable as a `char *`
        that starts out NULL and carries no length, so the statement takes
        the length from the declaration and writes into the variable's own
        buffer, allocating a NUL-terminated buffer of that length the first
        time (so once per variable, not once per statement). That is only
        valid for a variable nothing else gives storage to:
        a dummy argument may be bound to any of the caller's buffers, of a
        length the callee does not know, a variable with an initial value
        starts out pointing at a read-only string literal, and a `save`
        variable of a procedure is declared without `static`, so its buffer
        does not outlive the call.
    */
    ASR::String_t* check_character_target(ASR::expr_t* target,
            const std::string &subject) {
        const Location &loc = target->base.loc;
        if (ASRUtils::is_array(ASRUtils::expr_type(target))) {
            throw CodeGenError("a character array as " + subject + " is not "
                "supported by the C backend yet", loc);
        }
        ASR::Variable_t* var = nullptr;
        if (ASR::is_a<ASR::Var_t>(*target)) {
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(target)->m_v);
            if (ASR::is_a<ASR::Variable_t>(*sym)) {
                var = ASR::down_cast<ASR::Variable_t>(sym);
            }
        }
        if (var == nullptr) {
            throw CodeGenError("only a character variable is supported as "
                + subject + " by the C backend yet", loc);
        }
        ASR::String_t* str_type = ASRUtils::get_string_type(target);
        if (str_type->m_len_kind != ASR::string_length_kindType::ExpressionLength
                || str_type->m_len == nullptr) {
            throw CodeGenError(subject + " of assumed or deferred length "
                "is not supported by the C backend yet", loc);
        }
        if (ASRUtils::is_arg_dummy(var->m_intent)) {
            throw CodeGenError(subject + " that is a dummy argument is not "
                "supported by the C backend yet", loc);
        }
        if (var->m_symbolic_value != nullptr) {
            throw CodeGenError(subject + " with an initial value is not "
                "supported by the C backend yet", loc);
        }
        if (var->m_intent != ASRUtils::intent_local ||
                ASRUtils::is_allocatable_or_pointer(var->m_type)) {
            throw CodeGenError(subject + " that is allocatable, a pointer "
                "or a function result is not supported by the C backend yet", loc);
        }
        // A character variable is declared without `static`, so a `save`
        // variable of a procedure or a block would lose its buffer, and its
        // value, between activations.
        ASR::asr_t* owner = var->m_parent_symtab->asr_owner;
        if (var->m_storage == ASR::storage_typeType::Save &&
                !(ASR::is_a<ASR::symbol_t>(*owner) &&
                  (ASR::is_a<ASR::Program_t>(*ASR::down_cast<ASR::symbol_t>(owner)) ||
                   ASR::is_a<ASR::Module_t>(*ASR::down_cast<ASR::symbol_t>(owner))))) {
            throw CodeGenError(subject + " with the save attribute in a "
                "procedure or a block is not supported by the C backend yet", loc);
        }
        return str_type;
    }

    void visit_FileWrite(const ASR::FileWrite_t &x) {
        const Location &loc = x.base.base.loc;
        if (x.m_overloaded) {
            throw CodeGenError("user-defined derived-type output is not supported "
                "by the C backend yet", loc);
        }
        if (x.m_nml) {
            throw CodeGenError("namelist output is not supported by the C backend yet", loc);
        }
        if (!x.m_is_formatted) {
            throw CodeGenError("unformatted write is not supported by the C backend yet", loc);
        }
        if (x.m_rec || x.m_pos || x.m_decimal || x.m_id || x.m_asynchronous) {
            throw CodeGenError("rec=, pos=, decimal=, id= and asynchronous= in write "
                "are not supported by the C backend yet", loc);
        }
        if (x.n_values > 1) {
            throw CodeGenError("write with more than one formatted value is not "
                "supported by the C backend yet", loc);
        }
        std::string indent(indentation_level*indentation_spaces, ' ');
        std::string inner_indent = indent + std::string(indentation_spaces, ' ');
        bool is_internal = x.m_unit &&
            ASRUtils::is_character(*ASRUtils::expr_type(x.m_unit));
        ASR::String_t* internal_type = is_internal
            ? check_character_target(x.m_unit, "an internal file") : nullptr;
        std::string out = indent + "{\n";
        std::string unit = "__lfortran_unit";
        std::string decimal_mode = "0", sign_mode = "0", round_mode = "0";
        if (!is_internal) {
            std::string unit_value = "6";
            if (x.m_unit) {
                if (!ASRUtils::is_integer(*ASRUtils::expr_type(x.m_unit))) {
                    throw CodeGenError("unsupported type for unit in write", x.m_unit->base.loc);
                }
                visit_expr(*x.m_unit);
                unit_value = src;
            }
            out += inner_indent + "int32_t " + unit + " = " + unit_value + ";\n";
            decimal_mode = "_lfortran_get_decimal_mode(" + unit + ")";
            sign_mode = "_lfortran_get_sign_mode(" + unit + ")";
            round_mode = "_lfortran_get_round_mode(" + unit + ")";
        }

        // The runtime reports the status through an `int32_t *`, so a variable
        // of another kind receives it through an `int32_t` local.
        std::string iostat = "NULL", iostat_copy_back;
        if (x.m_iostat) {
            ASR::ttype_t* iostat_type = ASRUtils::expr_type(x.m_iostat);
            visit_expr(*x.m_iostat);
            if (ASRUtils::extract_kind_from_ttype_t(iostat_type) == 4) {
                iostat = "&" + src;
            } else {
                out += inner_indent + "int32_t __lfortran_iostat = 0;\n";
                iostat = "&__lfortran_iostat";
                iostat_copy_back = inner_indent + src + " = ("
                    + CUtils::get_c_type_from_ttype_t(iostat_type)
                    + ") __lfortran_iostat;\n";
            }
        }

        // The record to transfer, as data and length.
        std::string data = "\"\"", len = "0";
        bool free_data = false;
        if (x.n_values == 1) {
            ASR::expr_t* value = x.m_values[0];
            if (ASR::is_a<ASR::StringFormat_t>(*value)) {
                out += emit_string_format(*ASR::down_cast<ASR::StringFormat_t>(value),
                    inner_indent, "__lfortran_record", "__lfortran_record_len",
                    decimal_mode, sign_mode, round_mode);
                data = "__lfortran_record";
                len = "__lfortran_record_len";
                free_data = true;
            } else if (ASRUtils::is_character(*ASRUtils::expr_type(value)) &&
                    !ASRUtils::is_array(ASRUtils::expr_type(value))) {
                check_character_item_kind(ASRUtils::expr_type(value), value->base.loc);
                visit_expr(*value);
                out += inner_indent + "const char *__lfortran_record = " + src + ";\n";
                data = "__lfortran_record";
                len = "strlen(__lfortran_record)";
            } else {
                throw CodeGenError("this write value is not supported by the C backend yet",
                    value->base.loc);
            }
        }

        // Every length passed through `...` is read by the runtime as an
        // `int64_t` and every string as a `char *`, so both are cast.
        if (is_internal) {
            visit_expr(*x.m_unit);
            std::string target = src;
            std::string target_len;
            int64_t const_len;
            if (ASRUtils::extract_value(internal_type->m_len, const_len)) {
                target_len = std::to_string(const_len);
            } else {
                visit_expr(*internal_type->m_len);
                target_len = src;
            }
            std::string char_kind = std::to_string(internal_type->m_kind);
            out += inner_indent + "int64_t __lfortran_target_len = " + target_len + ";\n";
            out += inner_indent + "if (" + target + " == NULL) {\n";
            out += inner_indent + std::string(indentation_spaces, ' ') + target
                + " = (char *) calloc(__lfortran_target_len + 1, " + char_kind + ");\n";
            out += inner_indent + "}\n";
            out += inner_indent + "_lfortran_string_write(_lfortran_get_default_allocator(), "
                "&" + target + ", false, false, false, " + char_kind
                + ", 1, &__lfortran_target_len, " + iostat + ", \"%s\", 2, (char *) "
                + data + ", (int64_t) " + len + ");\n";
        } else {
            std::string end_data = "\"\\n\"", end_len = "1";
            if (x.m_end) {
                visit_expr(*x.m_end);
                out += inner_indent + "const char *__lfortran_end = " + src + ";\n";
                end_data = "__lfortran_end";
                end_len = "strlen(__lfortran_end)";
            }
            out += inner_indent + "_lfortran_file_write(" + unit + ", " + iostat
                + ", \"%s%s\", 4, (char *) " + data + ", (int64_t) " + len
                + ", (char *) " + end_data + ", (int64_t) " + end_len + ");\n";
        }
        out += iostat_copy_back;
        if (free_data) {
            out += inner_indent + "ALLOCATOR_DEALLOC(_lfortran_get_default_allocator(), "
                + data + ");\n";
        }
        out += indent + "}\n";
        src = check_tmp_buffer() + out;
    }

    void visit_Print(const ASR::Print_t &x) {
        std::string indent(indentation_level*indentation_spaces, ' ');
        if (ASR::is_a<ASR::StringFormat_t>(*x.m_text)) {
            ASR::StringFormat_t* str_fmt = ASR::down_cast<ASR::StringFormat_t>(x.m_text);
            if (str_fmt->m_fmt != nullptr) {
                std::string out = emit_formatted_print(*str_fmt, indent);
                src = this->check_tmp_buffer() + out;
                return;
            }
        }
        std::string tmp_gen = indent + "printf(\"", out = "";
        bracket_open++;
        std::vector<std::string> v;
        std::string separator;
        separator = "\" \"";
        //HACKISH way to handle print refactoring (always using stringformat).
        // TODO : Implement stringformat visitor.
        ASR::StringFormat_t* str_fmt;
        size_t n_values = 0;
        if(ASR::is_a<ASR::StringFormat_t>(*x.m_text)){
            str_fmt = ASR::down_cast<ASR::StringFormat_t>(x.m_text);
            n_values = str_fmt->n_args;
            if (str_fmt->m_kind == ASR::string_format_kindType::FormatFortranLeadingBlank
                    && n_values > 0) {
                tmp_gen += " ";
            }
        } else if (ASR::is_a<ASR::String_t>(
                *ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(x.m_text)))) {
            this->visit_expr(*x.m_text);
            bracket_open--;
            src = this->check_tmp_buffer() + indent + "printf(\"%s\\n\"," + src + ");\n";
            return;
        } else {
            throw CodeGenError("print statment supported for stringformat and single character argument",
            x.base.base.loc);
        }

        for (size_t i=0; i<n_values; i++) {
            this->visit_expr(*(str_fmt->m_args[i]));
            ASR::ttype_t* value_type = ASRUtils::expr_type(str_fmt->m_args[i]);
            ASR::ttype_t* unwrapped_type = ASRUtils::type_get_past_allocatable(value_type);
            if( ASRUtils::is_array(value_type) ) {
                src += "->data";
            }
            if( ASR::is_a<ASR::List_t>(*value_type) ||
                ASR::is_a<ASR::Tuple_t>(*value_type)) {
                tmp_gen += "\"";
                if (!v.empty()) {
                    for (auto &s: v) {
                        tmp_gen += ", " + s;
                    }
                }
                tmp_gen += ");\n";
                out += tmp_gen;
                tmp_gen = indent + "printf(\"";
                v.clear();
                std::string p_func = c_ds_api->get_print_func(value_type);
                out += indent + p_func + "(" + src + ");\n";
                continue;
            }
            if (ASR::is_a<ASR::Logical_t>(*unwrapped_type) && !ASRUtils::is_array(value_type)) {
                // Fortran list-directed output prints a logical as T or F
                tmp_gen += "%s";
                v.push_back("(" + src + ") ? \"T\" : \"F\"");
            } else {
                tmp_gen +=c_ds_api->get_print_type(value_type, ASR::is_a<ASR::ArrayItem_t>(*(str_fmt->m_args[i])));
                v.push_back(src);
            }
            if (ASR::is_a<ASR::Complex_t>(*unwrapped_type)) {
                v.pop_back();
                v.push_back("creal(" + src + ")");
                v.push_back("cimag(" + src + ")");
            }
            if (i+1!=n_values) {
                tmp_gen += "%s";
                v.push_back(separator);
            }
        }
        tmp_gen += "\\n\"";
        if (!v.empty()) {
            for (auto &s: v) {
                tmp_gen += ", " + s;
            }
        }
        tmp_gen += ");\n";
        bracket_open--;
        out += tmp_gen;
        src = this->check_tmp_buffer() + out;
    }

    void visit_ArrayBroadcast(const ASR::ArrayBroadcast_t &x) {
        /*
            !LF$ attributes simd :: A
            real :: A(8)
            A = 1
            We need to generate:
            a = {1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0, 1.0};
        */
        size_t size = ASRUtils::get_fixed_size_of_array(x.m_type);
        std::string array_const_str = "{";
        for( size_t i = 0; i < size; i++ ) {
            this->visit_expr(*x.m_array);
            array_const_str += src;
            if (i < size - 1) array_const_str += ", ";
        }
        array_const_str += "}";
        src = array_const_str;
    }

    void visit_ArraySize(const ASR::ArraySize_t& x) {
        CHECK_FAST_C(compiler_options, x)
        visit_expr(*x.m_v);
        std::string var_name = src;
        std::string args = "";
        std::string result_type = CUtils::get_c_type_from_ttype_t(x.m_type);
        if (x.m_dim == nullptr) {
            std::string array_size_func = c_utils_functions->get_array_size();
            ASR::dimension_t* m_dims = nullptr;
            int n_dims = checked_integer_cast<int>(ASRUtils::extract_dimensions_from_ttype(ASRUtils::expr_type(x.m_v), m_dims));
            src = "((" + result_type + ") " + array_size_func + "(" + var_name + "->dims, " + std::to_string(n_dims) + "))";
        } else {
            visit_expr(*x.m_dim);
            std::string idx = src;
            src = "((" + result_type + ")" + var_name + "->dims[" + idx + "-1].length)";
        }
    }

    void visit_ArrayReshape(const ASR::ArrayReshape_t& x) {
        CHECK_FAST_C(compiler_options, x)
        visit_expr(*x.m_array);
        std::string array = src;
        visit_expr(*x.m_shape);
        std::string shape = src;

        ASR::ttype_t* array_type_asr = ASRUtils::expr_type(x.m_array);
        std::string array_type_name = CUtils::get_c_type_from_ttype_t(array_type_asr);
        std::string array_encoded_type_name = CUtils::get_c_array_type_code(array_type_asr);
        std::string array_type = c_ds_api->get_array_type(array_type_name, array_encoded_type_name, array_types_decls, true);
        std::string return_type = c_ds_api->get_array_type(array_type_name, array_encoded_type_name, array_types_decls, false);

        ASR::ttype_t* shape_type_asr = ASRUtils::expr_type(x.m_shape);
        std::string shape_type_name = CUtils::get_c_type_from_ttype_t(shape_type_asr);
        std::string shape_encoded_type_name = CUtils::get_c_array_type_code(shape_type_asr);
        std::string shape_type = c_ds_api->get_array_type(shape_type_name, shape_encoded_type_name, array_types_decls, true);

        std::string array_reshape_func = c_utils_functions->get_array_reshape(array_type, shape_type,
            return_type, array_type_name, array_encoded_type_name);
        src = array_reshape_func + "(" + array + ", " + shape + ")";
    }

    void visit_ArrayBound(const ASR::ArrayBound_t& x) {
        CHECK_FAST_C(compiler_options, x)
        visit_expr(*x.m_v);
        std::string var_name = src;
        std::string args = "";
        std::string result_type = CUtils::get_c_type_from_ttype_t(x.m_type);
        visit_expr(*x.m_dim);
        std::string idx = src;
        if( x.m_bound == ASR::arrayboundType::LBound ) {
            if (ASRUtils::is_simd_array(x.m_v)) {
                src = "0";
            } else {
                src = "((" + result_type + ")" + var_name + "->dims[" + idx + "-1].lower_bound)";
            }
        } else if( x.m_bound == ASR::arrayboundType::UBound ) {
            if (ASRUtils::is_simd_array(x.m_v)) {
                int64_t size = ASRUtils::get_fixed_size_of_array(ASRUtils::expr_type(x.m_v));
                src = std::to_string(size - 1);
            } else {
                std::string lower_bound = var_name + "->dims[" + idx + "-1].lower_bound";
                std::string length = var_name + "->dims[" + idx + "-1].length";
                std::string upper_bound = length + " + " + lower_bound + " - 1";
                src = "((" + result_type + ") " + upper_bound + ")";
            }
        }
    }

    void visit_ArrayConstant(const ASR::ArrayConstant_t& x) {
        // TODO: Support and test for multi-dimensional array constants
        headers.insert("stdarg.h");
        Allocator al(1024);
        std::string array_const = "";
        size_t n = (size_t) ASRUtils::get_fixed_size_of_array(x.m_type);
        ASR::ttype_t* elem_type = ASRUtils::type_get_past_array(x.m_type);
        for( size_t i = 0; i < n; i++ ) {
            if (i > 0) array_const += ", ";
            visit_expr(*ASRUtils::fetch_ArrayConstant_value(al, x, i));
            if (ASR::is_a<ASR::CPtr_t>(*elem_type)) {
                array_const += "(void*)(" + src + ")";
            } else {
                array_const += src;
            }
        }

        ASR::ttype_t* array_type_asr = x.m_type;
        std::string array_type_name = CUtils::get_c_type_from_ttype_t(array_type_asr);
        std::string array_encoded_type_name = CUtils::get_c_array_type_code(array_type_asr);
        std::string return_type = c_ds_api->get_array_type(array_type_name, array_encoded_type_name, array_types_decls, false);

        src = c_utils_functions->get_array_constant(return_type, array_type_name, array_encoded_type_name) +
                "(" + std::to_string(n) + (n > 0 ? ", " + array_const : "") + ")";
    }

    void visit_ArrayItem(const ASR::ArrayItem_t &x) {
        CHECK_FAST_C(compiler_options, x)
        ASR::expr_t *array_base = x.m_v;
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*array_base)) {
            array_base = ASR::down_cast<ASR::ArrayPhysicalCast_t>(array_base)->m_arg;
        }
        if (const CommonPlacement *placement = common_placement_of(array_base)) {
            // An element of an array in a common block is accessed in the
            // storage of the block, as its other views are, where the array
            // is in array element order: the first subscript varies fastest.
            ASR::Variable_t *v = ASRUtils::EXPR2VAR(array_base);
            ASR::dimension_t* m_dims = nullptr;
            ASRUtils::extract_dimensions_from_ttype(v->m_type, m_dims);
            std::string index = "0", stride = "1";
            for (size_t i = 0; i < x.n_args; i++) {
                this->visit_expr(*x.m_args[i].m_right);
                std::string subscript = src;
                std::string lower = "1";
                if (m_dims[i].m_start) {
                    this->visit_expr(*m_dims[i].m_start);
                    lower = src;
                }
                index = "(" + index + " + " + stride + " * (" + subscript + " - "
                    + lower + "))";
                this->visit_expr(*m_dims[i].m_length);
                stride = "(" + stride + " * " + src + ")";
            }
            int64_t size, alignment;
            src = "((" + common_access_type_name(common_element_type(*v, size, alignment))
                + "*)(" + common_address(*placement) + "))[" + index + "]";
            last_expr_precedence = 2;
            return;
        }
        this->visit_expr(*x.m_v);
        std::string array = src;
        ASR::ttype_t* x_mv_type = ASRUtils::expr_type(x.m_v);
        ASR::dimension_t* m_dims;
        int n_dims = checked_integer_cast<int>(ASRUtils::extract_dimensions_from_ttype(x_mv_type, m_dims));
        bool is_data_only_array = ASRUtils::is_fixed_size_array(m_dims, n_dims) &&
                                  ASR::is_a<ASR::Struct_t>(*ASRUtils::get_asr_owner(x.m_v));
        if( is_data_only_array || ASRUtils::is_simd_array(x.m_v)) {
            std::string index = "";
            std::string out = array;
            out += "[";
            for (size_t i=0; i<x.n_args; i++) {
                if (x.m_args[i].m_right) {
                    this->visit_expr(*x.m_args[i].m_right);
                } else {
                    src = "/* FIXME right index */";
                }

                if (ASRUtils::is_simd_array(x.m_v)) {
                    index += src;
                } else {
                    std::string current_index = "(" + src;
                    if (m_dims[i].m_start) {
                        this->visit_expr(*m_dims[i].m_start);
                        current_index += " - (" + src + ")";
                    }
                    current_index += ")";
                    for( size_t j = 0; j < i; j++ ) {
                        int64_t dim_size = 0;
                        ASRUtils::extract_value(m_dims[j].m_length, dim_size);
                        std::string length = std::to_string(dim_size);
                        current_index += " * " + length;
                    }
                    index += current_index;
                }
                if (i < x.n_args - 1) {
                    index += " + ";
                }
            }
            out += index + "]";
            last_expr_precedence = 2;
            src = out;
            return;
        }

        std::vector<std::string> indices;
        for( size_t r = 0; r < x.n_args; r++ ) {
            ASR::array_index_t curr_idx = x.m_args[r];
            this->visit_expr(*curr_idx.m_right);
            indices.push_back(src);
        }

        ASR::ttype_t* x_mv_type_ = ASRUtils::type_get_past_allocatable(
                ASRUtils::type_get_past_pointer(x_mv_type));
        LCOMPILERS_ASSERT(ASR::is_a<ASR::Array_t>(*x_mv_type_));
        ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(x_mv_type_);
        std::vector<std::string> diminfo;
        if( array_t->m_physical_type == ASR::array_physical_typeType::PointerArray ||
                array_t->m_physical_type == ASR::array_physical_typeType::FixedSizeArray ) {
            for( size_t idim = 0; idim < x.n_args; idim++ ) {
                this->visit_expr(*m_dims[idim].m_start);
                diminfo.push_back(src);
                this->visit_expr(*m_dims[idim].m_length);
                diminfo.push_back(src);
            }
        } else if( array_t->m_physical_type == ASR::array_physical_typeType::UnboundedPointerArray ) {
            for( size_t idim = 0; idim < x.n_args; idim++ ) {
                if (m_dims[idim].m_start == nullptr) {
                    throw CodeGenError("an array element of an array without "
                        "declared lower bounds is not supported by the c backend yet",
                        x.base.base.loc);
                }
                this->visit_expr(*m_dims[idim].m_start);
                diminfo.push_back(src);
            }
        }

        LCOMPILERS_ASSERT(ASRUtils::extract_n_dims_from_ttype(x_mv_type) > 0);
        if (array_t->m_physical_type == ASR::array_physical_typeType::UnboundedPointerArray) {
            src = arr_get_single_element(array, indices, checked_integer_cast<int>(x.n_args),
                                                true,
                                                false,
                                                diminfo,
                                                true);
        } else {
            src = arr_get_single_element(array, indices, checked_integer_cast<int>(x.n_args),
                                                array_t->m_physical_type == ASR::array_physical_typeType::PointerArray,
                                                array_t->m_physical_type == ASR::array_physical_typeType::FixedSizeArray,
                                                diminfo, false);
        }
        last_expr_precedence = 2;
    }

    void visit_StringItem(const ASR::StringItem_t& x) {
        CHECK_FAST_C(compiler_options, x)
        this->visit_expr(*x.m_idx);
        std::string idx = std::move(src);
        this->visit_expr(*x.m_arg);
        std::string str = std::move(src);
        src = "_lfortran_str_item_c_alloc(_lfortran_get_default_allocator(), "
            + str + ", " + idx + ")";
    }

    std::string generate_map_clauses(ASR::OMPMap_t* m) {
        std::string result = " map(";
        
        std::string map_type;
        if (m->m_type == ASR::map_typeType::To) {
            map_type = "to";
        } else if (m->m_type == ASR::map_typeType::From) {
            map_type = "from";
        } else if (m->m_type == ASR::map_typeType::ToFrom) {
            map_type = "tofrom";
        } else if (m->m_type == ASR::map_typeType::Alloc) {
            map_type = "alloc";
        } else if (m->m_type == ASR::map_typeType::Release) {
            map_type = "release";
        } else if (m->m_type == ASR::map_typeType::Delete) {
            map_type = "delete";
        }
        
        std::vector<std::string> all_mappings;
        
        for (size_t j = 0; j < m->n_vars; j++) {
            if (m->m_vars[j]->type == ASR::exprType::Var) {
                ASR::Variable_t* var = ASRUtils::EXPR2VAR(m->m_vars[j]);
                std::string var_name;
                visit_expr(*m->m_vars[j]);
                var_name = src;
                
                if (is_allocatable_array(var)) {
                    std::vector<std::string> struct_mappings = generate_struct_mappings(var_name, var, map_type);
                    all_mappings.insert(all_mappings.end(), struct_mappings.begin(), struct_mappings.end());
                } else if (ASRUtils::is_array(var->m_type)) {
                    all_mappings.push_back(generate_array_mapping(var_name, var, map_type));
                } else {
                    all_mappings.push_back(map_type + ": " + var_name);
                }
            } else {
                throw CodeGenError("Unsupported OpenMP map variable type: " +
                    std::to_string((int)m->m_vars[j]->type));
            }
        }
        
        if (all_mappings.size() == 1) {
            result += all_mappings[0] + ")";
        } else {
            result = "";
            for (size_t i = 0; i < all_mappings.size(); i++) {
                result += " map(" + all_mappings[i] + ")";
            }
        }
        
        return result;
    }

    bool is_allocatable_array(ASR::Variable_t* var) {
        return ASR::is_a<ASR::Allocatable_t>(*var->m_type) || 
            (ASRUtils::is_array(var->m_type) && 
                ASR::down_cast<ASR::Array_t>(ASRUtils::type_get_past_allocatable(var->m_type))->m_physical_type == ASR::array_physical_typeType::DescriptorArray);
    }

    std::vector<std::string> generate_struct_mappings(const std::string& var_name, ASR::Variable_t* var, const std::string& base_map_type) {
        std::vector<std::string> mappings;
        
        ASR::ttype_t* type = ASRUtils::type_get_past_allocatable(var->m_type);
        if (ASRUtils::is_array(type)) {
            ASR::Array_t* arr_type = ASR::down_cast<ASR::Array_t>(type);
            
            // 1. Map the data array with proper slice notation
            std::string data_mapping;
            if (base_map_type == "to") {
                data_mapping = "to: " + var_name + "->data[0:";
            } else if (base_map_type == "from") {
                data_mapping = "from: " + var_name + "->data[0:";
            } else {
                data_mapping = "tofrom: " + var_name + "->data[0:";
            }
            
            if (arr_type->n_dims == 1) {
                // For 1D arrays, we need to determine the size at runtime
                data_mapping += var_name + "->dims[0].length-1]";
            } else {
                // Multi-dimensional arrays need more complex slice calculation
                std::string total_size = var_name + "->dims[0].length";
                for (size_t i = 1; i < arr_type->n_dims; i++) {
                    total_size += "*" + var_name + "->dims[" + std::to_string(i) + "].length";
                }
                data_mapping += total_size + "-1]";
            }
            mappings.push_back(data_mapping);
            
            // 2. Map dimension descriptors (usually 'to' since they're metadata)
            for (size_t i = 0; i < arr_type->n_dims; i++) {
                std::string dim_mapping = "to: " + var_name + "->dims[" + std::to_string(i) + "].lower_bound, " +
                                        var_name + "->dims[" + std::to_string(i) + "].length, " +
                                        var_name + "->dims[" + std::to_string(i) + "].stride";
                mappings.push_back(dim_mapping);
            }
            
            // 3. Map other struct members as needed
            mappings.push_back("to: " + var_name + "->n_dims");
            
            // Map offset - use 'from' if base is 'from' or 'tofrom', otherwise 'to'
            if (base_map_type == "from" || base_map_type == "tofrom") {
                mappings.push_back("from: " + var_name + "->offset");
            } else {
                mappings.push_back("to: " + var_name + "->offset");
            }
        }
        
        return mappings;
    }

    std::string generate_array_mapping(const std::string& var_name, ASR::Variable_t* var, const std::string& map_type) {
        ASR::Array_t* arr_type = ASR::down_cast<ASR::Array_t>(var->m_type);
        
        std::string mapping = map_type + ": " + var_name+ "->data";
        
        if (arr_type->n_dims == 1 && arr_type->m_dims[0].m_start && arr_type->m_dims[0].m_length) {
            mapping += "[";
            visit_expr(*arr_type->m_dims[0].m_start);
            std::string start = src;
            visit_expr(*arr_type->m_dims[0].m_length);
            std::string length = src;
            mapping += start + ":" + length + "]";
        }
        
        return mapping;
    }
    // The element length of the character array `x` of type `type`, whose C
    // expression is `arg`, for a length that is not in the type.
    std::string string_array_len(ASR::expr_t* x, ASR::ttype_t* type,
            const std::string& arg) {
        ASR::dimension_t* dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, dims);
        if (ASRUtils::extract_physical_type(type) ==
                ASR::array_physical_typeType::UnboundedPointerArray) {
            // An assumed-size array is a pointer to its elements, and its
            // size is not known
            return "_lfortran_str_array_len(" + arg + ", 1)";
        }
        if (ASRUtils::is_fixed_size_array(dims, n_dims) &&
                ASR::is_a<ASR::StructInstanceMember_t>(*x)) {
            // Such a component holds its elements without a descriptor
            return "_lfortran_str_array_len(" + arg + ", " + std::to_string(
                ASRUtils::get_fixed_size_of_array(type)) + ")";
        }
        std::string len = "_lfortran_str_array_len(" + arg + "->data, "
            + c_utils_functions->get_array_size() + "(" + arg + "->dims, "
            + std::to_string(n_dims) + "))";
        if (ASRUtils::is_allocatable(type) || ASRUtils::is_pointer(type)) {
            // The descriptor can be NULL before the first allocation
            len = "(" + arg + " == NULL ? 0 : " + len + ")";
        }
        return len;
    }

    void visit_StringLen(const ASR::StringLen_t &x) {
        headers.insert("inttypes.h");
        std::string ret_type = CUtils::get_c_type_from_ttype_t(x.m_type);
        if (x.m_value != nullptr) {
            this->visit_expr(*x.m_value);
            src = "((" + ret_type + ")(" + src + "))";
            last_expr_precedence = 2;
            return;
        }
        if (ASR::is_a<ASR::StringSection_t>(*x.m_arg)) {
            ASR::StringSection_t *sec = ASR::down_cast<ASR::StringSection_t>(x.m_arg);
            bool is_step_one = !sec->m_step ||
                (ASR::is_a<ASR::IntegerConstant_t>(*sec->m_step) &&
                 ASR::down_cast<ASR::IntegerConstant_t>(sec->m_step)->m_n == 1);
            if (sec->m_start != nullptr && sec->m_end != nullptr && is_step_one) {
                this->visit_expr(*sec->m_start);
                std::string left = std::move(src);
                this->visit_expr(*sec->m_end);
                std::string right = std::move(src);
                src = "((" + ret_type + ")_lfortran_str_len_clamp((int64_t)("
                    + right + ") - (int64_t)(" + left + ") + 1))";
                last_expr_precedence = 2;
                return;
            }
        }
        ASR::ttype_t *arg_type = ASRUtils::extract_type(
            ASRUtils::expr_type(x.m_arg));
        if (ASR::is_a<ASR::String_t>(*arg_type)) {
            ASR::String_t *str_type = ASR::down_cast<ASR::String_t>(arg_type);
            if (str_type->m_len_kind == ASR::string_length_kindType::ExpressionLength
                    && str_type->m_len != nullptr) {
                int64_t const_len = 0;
                if (ASRUtils::extract_value(str_type->m_len, const_len)) {
                    int64_t clamped = const_len > 0 ? const_len : 0;
                    src = "((" + ret_type + ")" + std::to_string(clamped) + ")";
                    last_expr_precedence = 2;
                    return;
                }
                this->visit_expr(*str_type->m_len);
                std::string len_expr = std::move(src);
                src = "((" + ret_type + ")_lfortran_str_len_clamp((int64_t)("
                    + len_expr + ")))";
                last_expr_precedence = 2;
                return;
            }
        }
        this->visit_expr(*x.m_arg);
        std::string arg = std::move(src);
        ASR::ttype_t* type = ASRUtils::expr_type(x.m_arg);
        if (ASRUtils::is_array(type)) {
            src = "((" + ret_type + ")" + string_array_len(x.m_arg, type, arg) + ")";
            last_expr_precedence = 2;
            return;
        }
        src = "((" + ret_type + ")strlen(" + arg + "))";
        last_expr_precedence = 2;
    }

    void visit_Ichar(const ASR::Ichar_t &x) {
        if (x.m_value != nullptr) {
            this->visit_expr(*x.m_value);
            return;
        }
        this->visit_expr(*x.m_arg);
        std::string arg = std::move(src);
        headers.insert("inttypes.h");
        std::string ret_type = CUtils::get_c_type_from_ttype_t(x.m_type);
        src = "((" + ret_type + ")(unsigned char)((" + arg + ")[0]))";
        last_expr_precedence = 2;
    }

    void visit_OMPRegion(const ASR::OMPRegion_t &x) {
        std::string opening_pragma;
        if (x.m_region == ASR::omp_region_typeType::Parallel) {
            opening_pragma = "#pragma omp parallel ";
        } else if (x.m_region == ASR::omp_region_typeType::Do) {
            opening_pragma = "#pragma omp for ";
        } else if (x.m_region == ASR::omp_region_typeType::Sections) {
            opening_pragma = "#pragma omp sections ";
        } else if (x.m_region == ASR::omp_region_typeType::Single) {
            opening_pragma = "#pragma omp single ";
        } else if (x.m_region == ASR::omp_region_typeType::Critical) {
            opening_pragma = "#pragma omp critical ";
            for (size_t i = 0; i < x.n_clauses; i++) {
                if (ASR::is_a<ASR::OMPCriticalName_t>(*x.m_clauses[i])) {
                    opening_pragma = "#pragma omp critical("
                        + std::string(ASR::down_cast<ASR::OMPCriticalName_t>(
                            x.m_clauses[i])->m_name) + ") ";
                }
            }
        } else if (x.m_region == ASR::omp_region_typeType::Ordered) {
            opening_pragma = "#pragma omp ordered ";
        } else if (x.m_region == ASR::omp_region_typeType::Atomic) {
            opening_pragma = "#pragma omp atomic ";
        } else if (x.m_region == ASR::omp_region_typeType::Barrier) {
            opening_pragma = "#pragma omp barrier ";
        } else if (x.m_region == ASR::omp_region_typeType::Task) {
            opening_pragma = "#pragma omp task ";
        } else if (x.m_region == ASR::omp_region_typeType::Taskwait) {
            opening_pragma = "#pragma omp taskwait ";
        } else if (x.m_region == ASR::omp_region_typeType::OMPFlush) {
            opening_pragma = "#pragma omp flush ";
        } else if (x.m_region == ASR::omp_region_typeType::Master) {
            opening_pragma = "#pragma omp master ";
        } else if (x.m_region == ASR::omp_region_typeType::ParallelDo) {
            opening_pragma = "#pragma omp parallel for ";
        } else if (x.m_region == ASR::omp_region_typeType::ParallelSections) {
            opening_pragma = "#pragma omp parallel sections ";
        } else if (x.m_region == ASR::omp_region_typeType::Taskloop) {
            opening_pragma = "#pragma omp taskloop ";
        } else if (x.m_region == ASR::omp_region_typeType::Target) {
            opening_pragma = "#pragma omp target ";
        } else if (x.m_region == ASR::omp_region_typeType::Teams) {
            opening_pragma = "#pragma omp teams ";
        } else if (x.m_region == ASR::omp_region_typeType::DistributeParallelDo) {
            opening_pragma = "#pragma omp distribute parallel for ";
        } else if (x.m_region == ASR::omp_region_typeType::Distribute) {
            opening_pragma = "#pragma omp distribute ";
        } else {
            throw CodeGenError("Unsupported OpenMP region type: " + std::to_string((int)x.m_region));
        }

        std::string clauses;
        for(size_t i=0;i<x.n_clauses;i++) {
            ASR::omp_clause_t* clause = x.m_clauses[i];
            if (ASR::is_a<ASR::OMPPrivate_t>(*clause)) {
                ASR::OMPPrivate_t* c = ASR::down_cast<ASR::OMPPrivate_t>(clause);
                clauses += " private(";
                std::string vars;
                for (size_t j=0; j<c->n_vars; j++) {
                    visit_expr(*c->m_vars[j]);
                    vars += src;
                    if (j < c->n_vars - 1) {
                        vars += ", ";
                    }
                }
                clauses += vars + ")";
            } else if (ASR::is_a<ASR::OMPShared_t>(*clause)) {
                ASR::OMPShared_t* c = ASR::down_cast<ASR::OMPShared_t>(clause);
                clauses += " shared(";
                std::string vars;
                for (size_t j=0; j<c->n_vars; j++) {
                    visit_expr(*c->m_vars[j]);
                    vars += src;
                    if (j < c->n_vars - 1) {
                        vars += ", ";
                    }
                }
                clauses += vars + ")";
            } else if (ASR::is_a<ASR::OMPNumTeams_t>(*clause)) {
                ASR::OMPNumTeams_t* c = ASR::down_cast<ASR::OMPNumTeams_t>(clause);
                clauses += " num_teams(";
                visit_expr(*c->m_num_teams);
                clauses += src + ")";
            } else if (ASR::is_a<ASR::OMPNumThreads_t>(*clause)) {
                ASR::OMPNumThreads_t* c = ASR::down_cast<ASR::OMPNumThreads_t>(clause);
                clauses += " num_threads(";
                visit_expr(*c->m_num_threads);
                clauses += src + ")";
            } else if (ASR::is_a<ASR::OMPProcBind_t>(*clause)) {
                ASR::OMPProcBind_t* c = ASR::down_cast<ASR::OMPProcBind_t>(clause);
                if (c->m_kind == ASR::proc_bind_kindType::ProcBindPrimary) {
                    clauses += " proc_bind(master)";
                } else if (c->m_kind == ASR::proc_bind_kindType::ProcBindClose) {
                    clauses += " proc_bind(close)";
                } else {
                    clauses += " proc_bind(spread)";
                }
            } else if (ASR::is_a<ASR::OMPThreadLimit_t>(*clause)) {
                ASR::OMPThreadLimit_t* c = ASR::down_cast<ASR::OMPThreadLimit_t>(clause);
                clauses += " thread_limit(";
                visit_expr(*c->m_thread_limit);
                clauses += src + ")";
            } else if (ASR::is_a<ASR::OMPSchedule_t>(*clause)) {
                ASR::OMPSchedule_t* c = ASR::down_cast<ASR::OMPSchedule_t>(clause);
                clauses += " schedule(";
                if (c->m_kind == ASR::schedule_typeType::Static) {
                    clauses += "static";
                } else if (c->m_kind == ASR::schedule_typeType::Dynamic) {
                    clauses += "dynamic";
                } else if (c->m_kind == ASR::schedule_typeType::Guided) {
                    clauses += "guided";
                } else if (c->m_kind == ASR::schedule_typeType::Auto) {
                    clauses += "auto";
                } else if (c->m_kind == ASR::schedule_typeType::Runtime) {
                    clauses += "runtime";
                }
                if (c->m_chunk_size) {
                    clauses += ", ";
                    visit_expr(*c->m_chunk_size);
                    clauses += src;
                }
                clauses += ")";
            } else if (ASR::is_a<ASR::OMPReduction_t>(*clause)) {
                ASR::OMPReduction_t* c = ASR::down_cast<ASR::OMPReduction_t>(clause);
                clauses += " reduction(";
                std::string op;
                if(c->m_operator == ASR::reduction_opType::ReduceAdd) {
                    op += "+";
                } else if(c->m_operator == ASR::reduction_opType::ReduceMul) {
                    op += "*";
                } else if(c->m_operator == ASR::reduction_opType::ReduceSub) {
                    op += "-";
                } else if(c->m_operator == ASR::reduction_opType::ReduceMAX) {
                    op += "max";
                } else if(c->m_operator == ASR::reduction_opType::ReduceMIN) {
                    op += "min";
                } else if(c->m_operator == ASR::reduction_opType::ReduceAND) {
                    op += "&&";
                } else if(c->m_operator == ASR::reduction_opType::ReduceOR) {
                    op += "||";
                } else if(c->m_operator == ASR::reduction_opType::ReduceIAND) {
                    op += "&";
                } else if(c->m_operator == ASR::reduction_opType::ReduceIOR) {
                    op += "|";
                } else if(c->m_operator == ASR::reduction_opType::ReduceIEOR) {
                    op += "^";
                } else {
                    throw CodeGenError("Unsupported OpenMP reduction operator: " +
                        std::to_string((int)c->m_operator));
                }
                clauses += op + ": ";
                std::string vars;
                for (size_t j=0; j<c->n_vars; j++) {
                    visit_expr(*c->m_vars[j]);
                    vars += src;
                    if (j < c->n_vars - 1) {
                        vars += ", ";
                    }
                }
                clauses += vars + ")";
            } else if (ASR::is_a<ASR::OMPDevice_t>(*clause)) {
                ASR::OMPDevice_t* c = ASR::down_cast<ASR::OMPDevice_t>(clause);
                clauses += " device(";
                visit_expr(*c->m_device);
                clauses += src + ")";
            } else if (ASR::is_a<ASR::OMPMap_t>(*clause)) {
                ASR::OMPMap_t* m = ASR::down_cast<ASR::OMPMap_t>(clause);
                std::string map_clauses = generate_map_clauses(m);
                clauses += map_clauses;
            } else if (ASR::is_a<ASR::OMPNowait_t>(*clause)) {
                clauses += " nowait";
            } else if (ASR::is_a<ASR::OMPOrdered_t>(*clause)) {
                clauses += " ordered";
            }
        }
        
        opening_pragma += clauses;
        
        if (x.m_region == ASR::omp_region_typeType::Barrier || 
            x.m_region == ASR::omp_region_typeType::Taskwait ||
            x.m_region == ASR::omp_region_typeType::OMPFlush) {
            // These are standalone directives
            src = opening_pragma + "\n";
            return;
        }
        

        std::string body;
        for(size_t i=0;i<x.n_body;i++) {
            this->visit_stmt(*x.m_body[i]);
            body += src;
        }
        if(x.m_region != ASR::omp_region_typeType::Target && x.m_region != ASR::omp_region_typeType::Teams &&
           x.m_region != ASR::omp_region_typeType::DistributeParallelDo &&
           x.m_region != ASR::omp_region_typeType::Distribute) {
            src = opening_pragma + "{\n" + body + "}\n";
        } else {
            src =  opening_pragma + "\n" + body + "\n";
        }
    }

};

Result<std::string> asr_to_c(Allocator & /*al*/, ASR::TranslationUnit_t &asr,
    diag::Diagnostics &diagnostics, CompilerOptions &co,
    int64_t default_lower_bound)
{
    ASRToCVisitor v(diagnostics, co, default_lower_bound);
    try {
        v.visit_asr((ASR::asr_t &)asr);
    } catch (const CodeGenError &e) {
        diagnostics.diagnostics.push_back(e.d);
        return Error();
    } catch (const Abort &) {
        return Error();
    }
    return v.src;
}

} // namespace LCompilers
