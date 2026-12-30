#include <memory>

#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/codegen/asr_to_cpp.h>
#include <libasr/codegen/asr_to_c_cpp.h>
#include <libasr/codegen/c_utils.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/string_utils.h>
#include <libasr/pass/replace_init_expr.h>
#include <libasr/pass/global_init.h>
#include <libasr/pass/replace_for_all.h>
#include <libasr/pass/unused_functions.h>
#include <libasr/pass/nested_vars.h>
#include <libasr/pass/intrinsic_array_function_registry.h>


namespace LCompilers {

std::string format_type(const std::string &dims, const std::string &type,
        const std::string &name, bool use_ref, bool dummy, bool use_kokko=true,
        std::string kokko_ref="&", bool use_name=false, const std::string &size="")
{
    std::string fmt;
    if (dims.size() == 0) {
        std::string ref;
        if (use_ref) ref = "&";
        fmt = type + " " + ref + name;
    } else {
        if (dummy) {
            std::string c;
            if (!use_ref) c = "const ";
            if( use_kokko ) {
                fmt = "const Kokkos::View<" + c + type + dims + "> &" + name;
            } else {
                fmt = c + type + dims + " " + name;
            }
        } else {
            if( use_kokko ) {
                fmt = "Kokkos::View<" + type + dims + ">" + kokko_ref + " " + name;
                if( use_name ) {
                   fmt += "(\"" + name + "\"";
                   if( !size.empty() ) {
                    fmt += ", " + size;
                   }
                   fmt += ")";
                }
            } else {
                fmt = type + dims + " " + name;
            }
        }
    }
    return fmt;
}

std::string trim_dims(const std::string &dims) {
    std::string trimmed;
    bool last_is_digit = true;
    size_t i = 0;
    while (i < dims.size() && !isdigit(dims[i])) i++;
    for (; i < dims.size(); i++) {
        if (isdigit(dims[i])) {
            if (!last_is_digit) {
                trimmed += "_";
                last_is_digit = true;
            }
            trimmed.push_back(dims[i]);
        } else {
            last_is_digit = false;
        }
    }
    return trimmed;
}

class ASRToCPPVisitor : public BaseCCPPVisitor<ASRToCPPVisitor>
{
public:

    std::map<std::string, std::map<std::string,
             std::map<size_t, std::string>>> eltypedims2arraytype;
    // Whether the generated code compares character strings (see
    // visit_StringCompare)
    bool is_string_compare_present = false;
    // Whether the generated code clamps dynamic character lengths to >= 0
    bool is_string_len_clamp_present = false;

    struct LoweredSectionDim {
        bool is_slice;
        std::string start;
        std::string step;
        std::string extent;
    };

    struct LoweredArraySection {
        std::string base_array;
        std::vector<LoweredSectionDim> dims;
        std::vector<std::string> extents;
    };

    // While an elemental array expression is lowered one element at a
    // time, the C++ expressions of the 0-based loop indices for each
    // dimension (column-major, dimension 0 first); empty otherwise.
    std::vector<std::string> array_element_indices;
    // The temporary arrays and hoisted bounds that the statement being
    // visited needs before it, and any copy-back loops needed after it.
    std::string array_temporaries;
    std::string array_post_temporaries;
    std::map<const ASR::ArraySection_t*, LoweredArraySection> lowered_sections;
    bool in_subroutine_call = false;
    int64_t array_name_count = 0;

    ASRToCPPVisitor(diag::Diagnostics &diag, CompilerOptions &co,
                    int64_t default_lower_bound)
        : BaseCCPPVisitor(diag, co.platform, co, true, true, false,
                          default_lower_bound) {}

    std::string convert_dims(size_t n_dims, ASR::dimension_t *m_dims, size_t& size)
    {
        std::string dims;
        size = 1;
        for (size_t i=0; i<n_dims; i++) {
            ASR::expr_t *length = m_dims[i].m_length;
            if (!length) {
                dims += "*";
            } else if (length) {
                ASR::expr_t* length_value = ASRUtils::expr_value(length);
                if( length_value ) {
                    int64_t length_int = -1;
                    ASRUtils::extract_value(length_value, length_int);
                    size *= (length_int);
                    dims += "[" + std::to_string(length_int) + "]";
                } else {
                    size = 0;
                    dims += "[ /* FIXME symbolic dimensions */ ]";
                }
            } else {
                throw CodeGenError("Dimension type not supported");
            }
        }
        return dims;
    }

    bool is_array_type_available(const std::string& encoded_type_name,
                                 const std::string& dims,
                                 size_t n_dims) {
        std::string dims_copy = trim_dims(dims);
        return eltypedims2arraytype.find(encoded_type_name) != eltypedims2arraytype.end() &&
               eltypedims2arraytype[encoded_type_name].find(dims_copy) !=
               eltypedims2arraytype[encoded_type_name].end() &&
               eltypedims2arraytype[encoded_type_name][dims_copy].find(n_dims) !=
               eltypedims2arraytype[encoded_type_name][dims_copy].end();
    }

    std::string get_array_type(std::string type_name, std::string encoded_type_name,
                               std::string& dims,
                               size_t n_dims, bool make_ptr=true) {
        std::string dims_copy = trim_dims(dims);
        if( is_array_type_available(encoded_type_name, dims_copy, n_dims) ) {
            if( make_ptr ) {
                return eltypedims2arraytype[encoded_type_name][dims_copy][n_dims] + "*";
            } else {
                return eltypedims2arraytype[encoded_type_name][dims_copy][n_dims];
            }
        }

        std::string struct_name;
        std::string new_array_type;
        std::string name = encoded_type_name + "_" + dims_copy + "_" + std::to_string(n_dims);
        struct_name = "struct " + name;
        std::string array_data = format_type("*", type_name, "data", false, false, true, "*");
        new_array_type = struct_name + "\n{\n    " + array_data +
                            ";\n    dimension_descriptor dims[" +
                            std::to_string(n_dims) + "];\n    bool is_allocated;\n\n";
        std::string constructor = "    " + name + "(" + array_data + "_): data{data_} {};\n};\n";
        new_array_type += constructor;
        eltypedims2arraytype[encoded_type_name][dims_copy][n_dims] = name;
        array_types_decls += "\n" + new_array_type + "\n";
        return make_ptr ? name + "*" : name;
    }

    // The number of elements to allocate for a local array. `size` is their
    // number if it is constant and 0 otherwise.
    std::string array_size(ASR::dimension_t* m_dims, size_t n_dims, size_t size) {
        if (size > 0) return std::to_string(size);
        std::string result;
        for (size_t i = 0; i < n_dims; i++) {
            if (!m_dims[i].m_length) return "";
            this->visit_expr(*m_dims[i].m_length);
            if (i > 0) result += "*";
            result += "std::max<int64_t>(" + src + ", 0)";
        }
        return result;
    }

    void generate_array_decl(std::string& sub, std::string v_m_name,
                             std::string& type_name, std::string& dims,
                             std::string& encoded_type_name,
                             ASR::dimension_t* m_dims, size_t n_dims, size_t size,
                             bool use_ref, bool dummy,
                             bool declare_value, bool /*is_fixed_size*/,
                             bool is_pointer=false) {
        std::string indent(indentation_level*indentation_spaces, ' ');
        std::string type_name_copy = type_name;
        type_name = get_array_type(type_name, encoded_type_name, dims, n_dims);
        std::string type_name_without_ptr = get_array_type(type_name, encoded_type_name, dims,
                                                           n_dims, false);
        if( declare_value ) {
            std::string variable_name = std::string(v_m_name) + "_value";
            if( !is_pointer ) {
                sub = format_type("*", type_name_copy, std::string(v_m_name) + "_data",
                                  use_ref, dummy, true, "", true,
                                  array_size(m_dims, n_dims, size)) + ";\n" + indent;
            } else {
                sub = indent;
            }
            sub += format_type("", type_name_without_ptr, variable_name, use_ref, dummy, false);
            if( !is_pointer ) {
                sub += "(&" + std::string(v_m_name) + "_data);\n";
            } else {
                sub += ";\n";
            }
            sub += indent + format_type("", type_name, v_m_name, use_ref, dummy, false);
            sub += " = &" + variable_name + ";\n";
            if( !is_pointer ) {
                for (size_t i = 0; i < n_dims; i++) {
                    if( m_dims[i].m_start ) {
                        this->visit_expr(*m_dims[i].m_start);
                        sub += indent + std::string(v_m_name) +
                            "->dims[" + std::to_string(i) + "].lower_bound = " + src + ";\n";
                    } else {
                        sub += indent + std::string(v_m_name) +
                            "->dims[" + std::to_string(i) + "].lower_bound = 0" + ";\n";
                    }
                    if( m_dims[i].m_length ) {
                        this->visit_expr(*m_dims[i].m_length);
                        sub += indent + std::string(v_m_name) +
                            "->dims[" + std::to_string(i) + "].length = " + src + ";\n";
                    } else {
                        sub += indent + std::string(v_m_name) +
                            "->dims[" + std::to_string(i) + "].length = 0" + ";\n";
                    }
                }
                sub.pop_back();
                sub.pop_back();
            }
        } else {
            sub = format_type("", type_name, v_m_name, use_ref, dummy, false);
        }
    }

    std::string generate_template_parameter(std::string v_name, bool is_array=false) {
        std::string typename_T = "T" + std::to_string(template_number);
        template_for_Kokkos += "typename " + typename_T + ", ";
        template_number += 1;
        return typename_T + (is_array ? "* " : " ") + v_name;
    }

    std::string convert_procedure_actual(ASR::expr_t* actual, ASR::expr_t* dummy,
                                        const std::string& value) {
        if (ASR::is_a<ASR::Var_t>(*actual)
                && ASR::is_a<ASR::Function_t>(
                    *ASRUtils::symbol_get_past_external(
                        ASR::down_cast<ASR::Var_t>(actual)->m_v))
                && ASR::is_a<ASR::Var_t>(*dummy)) {
            ASR::symbol_t* symbol = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(dummy)->m_v);
            if (ASR::is_a<ASR::Variable_t>(*symbol)) {
                ASR::Function_t* iface = get_dummy_procedure_interface(
                    ASR::down_cast<ASR::Variable_t>(symbol));
                if (iface && ASRUtils::get_FunctionType(*iface)->m_abi == ASR::abiType::Source) {
                    std::string args = current_scope->get_unique_name("args");
                    // The actual's emitted name may come from an enclosing scope.
                    if (args == value) {
                        args = current_scope->get_unique_name(args + "_");
                    }
                    // Delay specialization of array templates until the callback is invoked.
                    return "[](auto&&... " + args + ") -> decltype(auto) { return "
                        + value + "(" + args + "...); }";
                }
            }
            return value;
        }
        ASR::expr_t *unwrapped = unwrap_array_physical_cast(actual);
        if (ASR::is_a<ASR::ArraySection_t>(*unwrapped) && ASR::is_a<ASR::Var_t>(*dummy)) {
            ASR::symbol_t *symbol = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(dummy)->m_v);
            if (ASR::is_a<ASR::Variable_t>(*symbol)) {
                ASR::Variable_t *param = ASR::down_cast<ASR::Variable_t>(symbol);
                if (param->m_intent != ASRUtils::intent_in) {
                    if (!in_subroutine_call) {
                        throw CodeGenError("passing an array section to a non-INTENT(IN) "
                            "argument of a function is not supported by the C++ backend yet",
                            actual->base.loc);
                    }
                    if (!is_assignable_array_section(unwrapped)) {
                        throw CodeGenError("passing this array section to a non-INTENT(IN) "
                            "argument is not supported by the C++ backend yet",
                            actual->base.loc);
                    }
                    ASR::ArraySection_t *sec = ASR::down_cast<ASR::ArraySection_t>(unwrapped);
                    LoweredArraySection lowered = get_lowered_section(sec);
                    std::string indent(indentation_level*indentation_spaces, ' ');
                    array_post_temporaries += copy_descriptor_to_section(lowered, value, indent);
                }
            }
        }
        return value;
    }

    // The C++ type of a Var of the variable that the frame member `member`
    // refers to: only scalars of intrinsic numeric or logical type are
    // supported so far.
    std::string designator_type(const ASR::Variable_t &member) {
        ASR::ttype_t* t = ASR::down_cast<ASR::Reference_t>(member.m_type)->m_type;
        if (ASRUtils::is_allocatable_or_pointer(t) || ASRUtils::is_array(t) ||
                !(ASRUtils::is_integer(*t) || ASRUtils::is_real(*t) ||
                ASRUtils::is_complex(*t) || ASRUtils::is_logical(*t))) {
            throw unsupported_reference_member(member);
        }
        if (ASRUtils::is_logical(*t)) {
            return "bool";
        }
        return CUtils::get_c_type_from_ttype_t(t, false);
    }

    std::string convert_variable_decl(const ASR::Variable_t &v, DeclarationOptions* decl_options=nullptr)
    {
        if (v.m_storage == ASR::storage_typeType::Threadprivate) {
            throw CodeGenError("threadprivate variables are not supported by the cpp backend",
                v.base.base.loc);
        }
        LCOMPILERS_ASSERT(!ASRUtils::is_host_associated(v));
        if (ASRUtils::is_reference(v.m_type)) {
            // A member of Reference type holds the address of the variable
            // that it designates (see visit_StructInstanceMember).
            return designator_type(v) + " *" + std::string(v.m_name);
        }
        if (ASR::is_a<ASR::StructType_t>(*v.m_type) &&
                ASRUtils::is_frame_type(v.m_type_declaration)) {
            return convert_frame_decl(v);
        }
        if (ASRUtils::is_frame_type(v.m_type_declaration) ||
                ASRUtils::is_frame_slot_type(v.m_type_declaration)) {
            // A frame slot (see nested_vars): the slots of a thunk pool, or
            // the current-frame slot, which the thunks of procedure values
            // in a main program, of defined input/output and of interfaces
            // that depend on host variables read
            throw CodeGenError("host association through a procedure value "
                "(an internal procedure used as an actual argument, as a "
                "procedure pointer target or for defined input/output) or in "
                "an interface that refers to host variables is not supported "
                "by the cpp backend yet", v.base.base.loc);
        }
        bool use_static;
        bool use_templates_for_arrays;

        if( decl_options ) {
            CPPDeclarationOptions* cpp_decl_options = reinterpret_cast<CPPDeclarationOptions*>(decl_options);
            use_static = cpp_decl_options->use_static;
            use_templates_for_arrays = cpp_decl_options->use_templates_for_arrays;
        } else {
            use_static = true;
            use_templates_for_arrays = false;
        }

        std::string sub;
        bool use_ref = (v.m_intent == ASRUtils::intent_out ||
                        v.m_intent == ASRUtils::intent_inout ||
                        v.m_intent == ASRUtils::intent_unspecified
                        );
        ASR::ttype_t* v_m_type = ASRUtils::type_get_past_array(v.m_type);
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
            if (use_templates_for_arrays && ASRUtils::is_arg_dummy(v.m_intent)
                    && ASRUtils::get_FunctionType(*iface)->m_abi == ASR::abiType::Source) {
                return generate_template_parameter(v.m_name);
            }
            std::string ret = "void ";
            if (iface->m_return_var) {
                ASR::Variable_t* rv = ASRUtils::EXPR2VAR(iface->m_return_var);
                ret = get_return_var_type(rv);
            }
            std::string params;
            for (size_t i=0; i<iface->n_args; i++) {
                ASR::Variable_t* arg = ASRUtils::EXPR2VAR(iface->m_args[i]);
                CPPDeclarationOptions inner_opts;
                inner_opts.use_static = false;
                inner_opts.use_templates_for_arrays = true;
                params += convert_variable_decl(*arg, &inner_opts);
                if (i < iface->n_args-1) params += ", ";
            }
            sub = ret + "(*" + std::string(v.m_name) + ")(" + params + ")";
            return sub;
        }
        bool is_array = ASRUtils::is_array(v.m_type);
        bool dummy = ASRUtils::is_arg_dummy(v.m_intent);

        #define extract_dimensions(t_) ASR::dimension_t* m_dims = nullptr; \
            size_t n_dims = ASRUtils::extract_dimensions_from_ttype(t_, m_dims); \

        #define handle_array(t_, type_name_, is_pointer_) size_t size; \
            extract_dimensions(t_) \
            std::string dims = convert_dims(n_dims, m_dims, size); \
            if( is_array ) { \
                if( use_templates_for_arrays ) { \
                    sub += generate_template_parameter(std::string(v.m_name), true); \
                } else { \
                    generate_array_decl(sub, std::string(v.m_name), type_name, dims, \
                                        encoded_type_name, m_dims, n_dims, size, \
                                        use_ref, dummy, \
                                        v.m_intent != ASRUtils::intent_in && \
                                        v.m_intent != ASRUtils::intent_inout && \
                                        v.m_intent != ASRUtils::intent_out, true, is_pointer_); \
                } \
            } else { \
                sub = format_type(dims, type_name_, v.m_name, use_ref, dummy); \
            } \

        if (ASRUtils::is_pointer(v_m_type)) {
            ASR::ttype_t *t2 = ASR::down_cast<ASR::Pointer_t>(v_m_type)->m_type;
            if (ASRUtils::is_integer(*t2)) {
                ASR::Integer_t *t = ASR::down_cast<ASR::Integer_t>(
                    ASRUtils::type_get_past_array(t2));
                std::string type_name = "int" + std::to_string(t->m_kind * 8) + "_t";
                std::string encoded_type_name = "i" + std::to_string(t->m_kind * 8);
                handle_array(t2, type_name, true)
            } else {
                diag.codegen_error_label("Type '"
                    + ASRUtils::type_to_str_python_symbol(v.m_type, v.m_type_declaration)
                    + "' not supported", {v.base.base.loc}, "");
                throw Abort();
            }
        } else {
            std::string dims;
            use_ref = use_ref && !is_array;
            std::string type_name, encoded_type_name;
            if (cpp_numeric_element_type(v_m_type, type_name, encoded_type_name)) {
                handle_array(v.m_type, type_name, false)
            } else if (ASRUtils::is_logical(*v.m_type)) {
                type_name = "bool";
                encoded_type_name = "b8";
                handle_array(v.m_type, type_name, false)
            } else if (ASRUtils::is_character(*v.m_type)) {
                // std::string is a byte string, so it can only carry kind 1.
                int64_t char_kind = ASRUtils::extract_kind_from_ttype_t(v.m_type);
                if (char_kind != 1) {
                    throw CodeGenError("character(kind=" + std::to_string(char_kind) +
                        ") is not supported by the C++ backend, only kind 1 is",
                        v.base.base.loc);
                }
                size_t size;
                extract_dimensions(v.m_type)
                dims = convert_dims(n_dims, m_dims, size);
                sub = format_type(dims, "std::string", v.m_name, use_ref, dummy);
                ASR::String_t *str_type = ASR::is_a<ASR::String_t>(*v.m_type)
                    ? ASR::down_cast<ASR::String_t>(v.m_type) : nullptr;
                ASR::symbol_t *owner = (v.m_parent_symtab && v.m_parent_symtab->asr_owner &&
                    ASR::is_a<ASR::symbol_t>(*v.m_parent_symtab->asr_owner))
                    ? ASR::down_cast<ASR::symbol_t>(v.m_parent_symtab->asr_owner)
                    : nullptr;
                if (str_type && str_type->m_len && !dummy &&
                        !v.m_symbolic_value && !v.m_value &&
                        str_type->m_len_kind == ASR::string_length_kindType::ExpressionLength &&
                        owner &&
                        (ASR::is_a<ASR::Function_t>(*owner) ||
                         ASR::is_a<ASR::Program_t>(*owner) ||
                         ASR::is_a<ASR::Block_t>(*owner) ||
                         ASR::is_a<ASR::Module_t>(*owner))) {
                    // A fixed-length variable has its length (blanks) before
                    // its first assignment, e.g. as a len=* actual argument
                    sub += " = std::string(" + format_string_length(str_type->m_len) + ", ' ')";
                }
            } else if (ASR::is_a<ASR::StructType_t>(*v.m_type)) {
                std::string der_type_name = ASRUtils::symbol_name(v.m_type_declaration);
                std::string encoded_type_name = "x" + der_type_name;
                std::string type_name = std::string("struct ") + der_type_name;
                handle_array(v.m_type, "struct", false)
            } else if (ASR::is_a<ASR::List_t>(*v.m_type)) {
                ASR::List_t* t = ASR::down_cast<ASR::List_t>(v_m_type);
                std::string list_type_c = c_ds_api->get_list_type(t);
                sub = format_type_c("", list_type_c, v.m_name,
                                    false, false);
            } else {
                diag.codegen_error_label("Type '"
                    + ASRUtils::type_to_str_python_symbol(v.m_type, v.m_type_declaration)
                    + "' not supported", {v.base.base.loc}, "");
                throw Abort();
            }
            if (!is_array && dims.size() == 0 && v.m_storage == ASR::storage_typeType::Save && use_static) {
                sub = "static " + sub;
            }
            if (!is_array && dims.size() == 0 && v.m_symbolic_value) {
                this->visit_expr(*v.m_symbolic_value);
                std::string init = src;
                int64_t fixed_len;
                if (ASR::is_a<ASR::String_t>(*v.m_type) &&
                        ASRUtils::extract_value(ASR::down_cast<ASR::String_t>(
                            v.m_type)->m_len, fixed_len)) {
                    if (fixed_len < 0) fixed_len = 0;
                    // Blank-pad or truncate the initial value to the length
                    ASR::expr_t *init_value = ASRUtils::expr_value(v.m_symbolic_value);
                    if (init_value && ASR::is_a<ASR::StringConstant_t>(*init_value)) {
                        std::string padded = ASR::down_cast<ASR::StringConstant_t>(
                            init_value)->m_s;
                        padded.resize(fixed_len, ' ');
                        init = "\"" + str_escape_c(padded) + "\"";
                    } else {
                        std::string len = std::to_string(fixed_len);
                        init = "(std::string(" + init + ") + std::string(" + len
                            + ", ' ')).substr(0, " + len + ")";
                    }
                }
                sub += "=" + init;
            }
        }
        return sub;
    }


    void visit_TranslationUnit(const ASR::TranslationUnit_t &x) {
        require_no_startup_initializer(x);
        global_scope = x.m_symtab;
        is_string_compare_present = false;
        is_string_len_clamp_present = false;
        // All loose statements must be converted to a function, so the items
        // must be empty:
        LCOMPILERS_ASSERT(x.n_items == 0);
        // The storage of a common block is shared with the other objects that
        // name it through a common symbol, which C++ cannot define.
        std::vector<const ASR::CommonBlock_t*> common_blocks;
        collect_common_blocks(x.m_symtab, common_blocks);
        if (!common_blocks.empty()) {
            throw CodeGenError("COMMON blocks are not supported by the C++ backend",
                common_blocks.front()->base.base.loc);
        }
        indentation_level = 0;
        indentation_spaces = 4;

        SymbolTable* current_scope_copy = current_scope;
        current_scope = global_scope;
        c_ds_api->set_indentation(indentation_level, indentation_spaces);
        c_ds_api->set_global_scope(global_scope);
        c_utils_functions->set_indentation(indentation_level, indentation_spaces);
        c_utils_functions->set_global_scope(global_scope);
        c_ds_api->set_c_utils_functions(c_utils_functions.get());

        std::string head =
R"(#include <iostream>
#include <string>
#include <vector>
#include <cassert>
#include <cmath>
#include <complex>
#include <Kokkos_Core.hpp>
#include <lfortran_intrinsics.h>

template <typename T>
Kokkos::View<T*> from_std_vector(const std::vector<T> &v)
{
    Kokkos::View<T*> r("r", v.size());
    for (size_t i=0; i < v.size(); i++) {
        r(i) = v[i];
    }
    return r;
}

)";


        // Pre-declare all functions first, then generate code
        // Otherwise some function might not be found.
        std::string unit_src = "// Forward declarations\n";
        unit_src += declare_all_functions(*x.m_symtab);
        // Now pre-declare all functions from modules and programs
        for (auto &item : x.m_symtab->get_scope()) {
            if (ASR::is_a<ASR::Module_t>(*item.second)) {
                ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(item.second);
                unit_src += declare_all_functions(*m->m_symtab);
            } else if (ASR::is_a<ASR::Program_t>(*item.second)) {
                ASR::Program_t *p = ASR::down_cast<ASR::Program_t>(item.second);
                unit_src += "namespace {\n"
                            + declare_all_functions(*p->m_symtab)
                            + "}\n";
            }
        }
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
                    visit_symbol(*mod);
                    unit_src += src;
                }
            }
        }

        // Process procedures first:
        for (auto &item : x.m_symtab->get_scope()) {
            if (ASR::is_a<ASR::Function_t>(*item.second)) {
                visit_symbol(*item.second);
                unit_src += src;
            }
        }

        // Then do all the modules in the right order
        std::vector<std::string> build_order
            = ASRUtils::determine_module_dependencies(x);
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

        if (is_string_compare_present) {
            head +=
R"(// Fortran character comparison: the shorter operand is blank-padded
static inline int _lfortran_cpp_str_compare(const std::string &a,
                                            const std::string &b)
{
    const std::string::size_type n = a.size() < b.size() ? a.size() : b.size();
    int cmp = a.compare(0, n, b, 0, n);
    if (cmp != 0) {
        return cmp;
    }
    for (std::string::size_type i = n; i < a.size(); i++) {
        if (a[i] != ' ') {
            return static_cast<unsigned char>(a[i]) - static_cast<unsigned char>(' ');
        }
    }
    for (std::string::size_type i = n; i < b.size(); i++) {
        if (b[i] != ' ') {
            return static_cast<unsigned char>(' ') - static_cast<unsigned char>(b[i]);
        }
    }
    return 0;
}

)";
        }
        if (is_string_len_clamp_present) {
            head +=
R"(// Fortran treats a negative character length as 0 (F2018 7.4.4.1)
static inline std::string::size_type _lfortran_cpp_str_len(int64_t n)
{
    return n > 0 ? static_cast<std::string::size_type>(n) : 0;
}

)";
        }
        src = get_final_combined_src(head, unit_src);
        current_scope = current_scope_copy;
    }

    // Declares at file scope the frame types (see nested_vars) that `scope`
    // declares.
    void declare_frame_types(SymbolTable &scope) {
        for (auto &item : scope.get_scope()) {
            if (!ASRUtils::is_frame_type(item.second)) {
                continue;
            }
            ASR::Struct_t* frame_type = ASR::down_cast<ASR::Struct_t>(item.second);
            std::string body;
            CPPDeclarationOptions decl_options;
            decl_options.use_static = false;
            decl_options.use_templates_for_arrays = false;
            for (size_t i = 0; i < frame_type->n_members; i++) {
                ASR::symbol_t* member = frame_type->m_symtab->get_symbol(
                    frame_type->m_members[i]);
                body += "    " + convert_variable_decl(
                    *ASR::down_cast<ASR::Variable_t>(member), &decl_options) + ";\n";
            }
            array_types_decls += "\nstruct " + std::string(frame_type->m_name)
                + " {\n" + body + "};\n";
        }
    }

    // The declaration of the frame `v` (see nested_vars), which a Var of it
    // designates by its address, as in the C backend.
    std::string convert_frame_decl(const ASR::Variable_t &v) {
        std::string type_name = "struct " + std::string(ASRUtils::symbol_name(
            ASRUtils::symbol_get_past_external(v.m_type_declaration)));
        if (ASRUtils::is_arg_dummy(v.m_intent)) {
            return type_name + "* " + std::string(v.m_name);
        }
        std::string indent(indentation_level*indentation_spaces, ' ');
        std::string value_name = std::string(v.m_name) + "_value";
        return type_name + " " + value_name + ";\n" + indent + type_name + "* "
            + std::string(v.m_name) + " = &" + value_name;
    }

    void visit_Program(const ASR::Program_t &x) {
        declare_frame_types(*x.m_symtab);
        // Generate code for nested subroutines and functions first:
        std::string contains;
        for (auto &item : x.m_symtab->get_scope()) {
            if (ASR::is_a<ASR::Function_t>(*item.second)) {
                ASR::Function_t *s = ASR::down_cast<ASR::Function_t>(item.second);
                visit_Function(*s);
                contains += src;
            }
        }

        // Generate code for the main program
        indentation_level += 1;
        std::string indent1(indentation_level*indentation_spaces, ' ');
        std::string decl;
        for (auto &item : x.m_symtab->get_scope()) {
            if (ASR::is_a<ASR::Variable_t>(*item.second)) {
                ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(item.second);
                decl += indent1;
                decl += convert_variable_decl(*v) + ";\n";
            }
        }

        std::string body;
        for (size_t i=0; i<x.n_body; i++) {
            this->visit_stmt(*x.m_body[i]);
            body += src;
        }

        src = "namespace {\n"
                + contains
                + "\nvoid main2() {\n"
                + decl + body
                + "}\n\n"
                + "}\n"
                + "int main(int argc, char* argv[])\n{\n"
                + indent1 + "Kokkos::initialize(argc, argv);\n"
                + indent1 + "main2();\n"
                + indent1 + "Kokkos::finalize();\n"
                + indent1 + "return 0;\n}\n";
        indentation_level -= 2;
    }

    void visit_ComplexConstructor(const ASR::ComplexConstructor_t &x) {
        this->visit_expr(*x.m_re);
        std::string re = src;
        this->visit_expr(*x.m_im);
        std::string im = src;
        src = "std::complex<float>(" + re + ", " + im + ")";
        if (ASRUtils::extract_kind_from_ttype_t(x.m_type) == 8) {
            src = "std::complex<double>(" + re + ", " + im + ")";
        }
        last_expr_precedence = 2;
    }

    void visit_ComplexConstant(const ASR::ComplexConstant_t &x) {
        std::string re = std::to_string(x.m_re);
        std::string im = std::to_string(x.m_im);
        src = "std::complex<float>(" + re + ", " + im + ")";
        if (ASRUtils::extract_kind_from_ttype_t(x.m_type) == 8) {
            src = "std::complex<double>(" + re + ", " + im + ")";
        }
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

    void visit_SetConstant(const ASR::SetConstant_t &x) {
        std::string out = "{";
        for (size_t i=0; i<x.n_elements; i++) {
            visit_expr(*x.m_elements[i]);
            out += src;
            if (i != x.n_elements - 1)
                out += ", ";
        }
        out += "}";
        src = out;
        last_expr_precedence = 2;
    }

    void visit_DictConstant(const ASR::DictConstant_t &x) {
        LCOMPILERS_ASSERT(x.n_keys == x.n_values);
        std::string out = "{";
        for(size_t i=0; i<x.n_keys; i++) {
            out += "{";
            visit_expr(*x.m_keys[i]);
            out += src + ", ";
            visit_expr(*x.m_values[i]);
            out += src + "}";
            if (i!=x.n_keys-1) out += ", ";
        }
        out += "}";
        src = out;
        last_expr_precedence = 2;
    }

    // A name for a generated variable; no Fortran name starts with `_`.
    std::string new_array_name(const std::string &kind) {
        return "_lcompilers_" + kind + std::to_string(array_name_count++);
    }

    // Maps a numeric ASR element type (or array of one) to its C++ element
    // type name and descriptor type code. Returns false for other types.
    static bool cpp_numeric_element_type(ASR::ttype_t *type,
            std::string &type_name, std::string &encoded_type_name) {
        ASR::ttype_t *t = ASRUtils::type_get_past_array(type);
        if (ASR::is_a<ASR::Integer_t>(*t)) {
            std::string bits = std::to_string(ASRUtils::extract_kind_from_ttype_t(t) * 8);
            type_name = "int" + bits + "_t";
            encoded_type_name = "i" + bits;
            return true;
        } else if (ASR::is_a<ASR::Real_t>(*t)) {
            std::string bits = std::to_string(ASRUtils::extract_kind_from_ttype_t(t) * 8);
            type_name = bits == "64" ? "double" : "float";
            encoded_type_name = "f" + bits;
            return true;
        } else if (ASR::is_a<ASR::Complex_t>(*t)) {
            std::string bits = std::to_string(ASRUtils::extract_kind_from_ttype_t(t) * 8);
            type_name = bits == "64" ? "std::complex<double>" : "std::complex<float>";
            encoded_type_name = "c" + bits;
            return true;
        }
        return false;
    }

    // Whether the C++ backend stores an array of type `t` in a descriptor
    // with a `Kokkos::View` of its elements, which it can then access one
    // element at a time.
    bool is_descriptor_array(ASR::ttype_t *t) {
        if (!ASRUtils::is_array(t) || ASRUtils::is_allocatable_or_pointer(t)) {
            return false;
        }
        ASR::ttype_t *element = ASRUtils::type_get_past_array(t);
        return ASRUtils::is_integer(*element) || ASRUtils::is_real(*element)
            || ASRUtils::is_complex(*element) || ASRUtils::is_logical(*element);
    }

    // Unwrap non-SIMD ArrayPhysicalCast nodes, which are no-ops in the
    // C++ descriptor representation.
    static ASR::expr_t *unwrap_array_physical_cast(ASR::expr_t *x) {
        while (ASR::is_a<ASR::ArrayPhysicalCast_t>(*x)) {
            ASR::ArrayPhysicalCast_t *cast = ASR::down_cast<ASR::ArrayPhysicalCast_t>(x);
            if (cast->m_new == ASR::array_physical_typeType::SIMDArray) {
                break;
            }
            x = cast->m_arg;
        }
        return x;
    }

    static bool is_whole_array_var(ASR::expr_t *x) {
        return ASR::is_a<ASR::Var_t>(*unwrap_array_physical_cast(x));
    }

    static bool is_array_value(ASR::expr_t *x) {
        ASR::expr_t *u = unwrap_array_physical_cast(x);
        return ASR::is_a<ASR::ArrayConstant_t>(*u)
            || ASR::is_a<ASR::ArrayConstructor_t>(*u);
    }

    static bool is_scalar_integer(ASR::expr_t *x) {
        ASR::ttype_t *t = ASRUtils::expr_type(x);
        return !ASRUtils::is_array(t) && ASRUtils::is_integer(*t);
    }

    bool is_supported_array_section(ASR::ArraySection_t *sec) {
        if (!is_descriptor_array(sec->m_type)
                || !is_elemental_array_expr(sec->m_v)) {
            return false;
        }
        size_t slice_dims = 0;
        for (size_t i = 0; i < sec->n_args; i++) {
            const ASR::array_index_t &idx = sec->m_args[i];
            if (idx.m_left == nullptr && idx.m_step == nullptr) {
                if (idx.m_right == nullptr || !is_scalar_integer(idx.m_right)) {
                    return false;
                }
            } else {
                if ((idx.m_left && !is_scalar_integer(idx.m_left))
                        || (idx.m_right && !is_scalar_integer(idx.m_right))
                        || (idx.m_step && !is_scalar_integer(idx.m_step))) {
                    return false;
                }
                slice_dims++;
            }
        }
        size_t expected_rank = ASRUtils::extract_n_dims_from_ttype(sec->m_type);
        return slice_dims > 0 && slice_dims == expected_rank;
    }

    bool is_assignable_array_section(ASR::expr_t *x) {
        x = unwrap_array_physical_cast(x);
        if (!ASR::is_a<ASR::ArraySection_t>(*x)) {
            return false;
        }
        ASR::ArraySection_t *sec = ASR::down_cast<ASR::ArraySection_t>(x);
        return is_whole_array_var(sec->m_v) && is_supported_array_section(sec);
    }

    // Whether `x` is an array expression whose elements can be computed one
    // at a time from the elements of whole arrays, array sections, and
    // broadcast scalars.
    bool is_elemental_array_expr(ASR::expr_t *x) {
        if (!is_descriptor_array(ASRUtils::expr_type(x))) {
            return false;
        }
        if (compiler_options.po.fast && !ASR::is_a<ASR::ArrayBroadcast_t>(*x)
                && !ASR::is_a<ASR::ArrayPhysicalCast_t>(*x)
                && !ASR::is_a<ASR::ArrayConstant_t>(*x)
                && !ASR::is_a<ASR::ArrayConstructor_t>(*x)
                && !ASR::is_a<ASR::ArraySection_t>(*x)
                && ASRUtils::expr_value(x)) {
            // --fast lowers the compile-time value instead.
            return is_elemental_array_expr(ASRUtils::expr_value(x));
        }
        switch (x->type) {
            case ASR::exprType::Var:
                return ASR::is_a<ASR::Variable_t>(*ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(x)->m_v));
            case ASR::exprType::ArrayConstant:
            case ASR::exprType::ArrayConstructor:
                return ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(x)) == 1;
            case ASR::exprType::ArraySection:
                return is_supported_array_section(ASR::down_cast<ASR::ArraySection_t>(x));
            case ASR::exprType::ArrayPhysicalCast: {
                ASR::ArrayPhysicalCast_t *cast = ASR::down_cast<ASR::ArrayPhysicalCast_t>(x);
                return cast->m_new != ASR::array_physical_typeType::SIMDArray
                    && is_elemental_array_expr(cast->m_arg);
            }
            case ASR::exprType::ArrayBroadcast:
                return !ASRUtils::is_array(ASRUtils::expr_type(
                    ASR::down_cast<ASR::ArrayBroadcast_t>(x)->m_array));
            case ASR::exprType::IntegerBinOp: {
                ASR::IntegerBinOp_t *op = ASR::down_cast<ASR::IntegerBinOp_t>(x);
                return is_elemental_operand(op->m_left)
                    && is_elemental_operand(op->m_right);
            }
            case ASR::exprType::RealBinOp: {
                ASR::RealBinOp_t *op = ASR::down_cast<ASR::RealBinOp_t>(x);
                return is_elemental_operand(op->m_left)
                    && is_elemental_operand(op->m_right);
            }
            case ASR::exprType::ComplexBinOp: {
                ASR::ComplexBinOp_t *op = ASR::down_cast<ASR::ComplexBinOp_t>(x);
                return is_elemental_operand(op->m_left)
                    && is_elemental_operand(op->m_right);
            }
            case ASR::exprType::IntegerUnaryMinus:
                return is_elemental_operand(
                    ASR::down_cast<ASR::IntegerUnaryMinus_t>(x)->m_arg);
            case ASR::exprType::RealUnaryMinus:
                return is_elemental_operand(
                    ASR::down_cast<ASR::RealUnaryMinus_t>(x)->m_arg);
            case ASR::exprType::ComplexUnaryMinus:
                return is_elemental_operand(
                    ASR::down_cast<ASR::ComplexUnaryMinus_t>(x)->m_arg);
            case ASR::exprType::Cast:
                return is_elemental_operand(ASR::down_cast<ASR::Cast_t>(x)->m_arg);
            default:
                return false;
        }
    }

    // A scalar operand is evaluated as it is for every element.
    bool is_elemental_operand(ASR::expr_t *x) {
        return !ASRUtils::is_array(ASRUtils::expr_type(x))
            || is_elemental_array_expr(x);
    }

    // Whether the scalar `x` has the same value however often it is
    // evaluated while the elements of an array are assigned: a constant or
    // a scalar variable, which no element of the array can be.
    bool is_element_invariant(ASR::expr_t *x) {
        if (ASRUtils::expr_value(x)) {
            return true;
        }
        return ASR::is_a<ASR::Var_t>(*x) && ASR::is_a<ASR::Variable_t>(
            *ASRUtils::symbol_get_past_external(ASR::down_cast<ASR::Var_t>(x)->m_v));
    }

    // Linearizes 0-based column-major indices into the flat Kokkos::View of
    // descriptor `array`.
    static std::string linear_array_index(const std::string &array,
            const std::vector<std::string> &indices) {
        LCOMPILERS_ASSERT(!indices.empty());
        std::string linear = indices.back();
        for (size_t i = indices.size() - 1; i > 0; i--) {
            linear = "(" + indices[i - 1] + ") + " + array + "->dims["
                + std::to_string(i - 1) + "].length * (" + linear + ")";
        }
        return linear;
    }

    // Builds nested column-major loops (outermost dimension first, dimension 0
    // innermost) over `extents`, invoking `emit_body(loop_vars, body_indent)`
    // at the innermost level.
    template <typename BodyFn>
    std::string emit_elemental_loops(const std::vector<std::string> &extents,
            const std::string &indent, BodyFn emit_body) {
        size_t rank = extents.size();
        LCOMPILERS_ASSERT(rank > 0);
        std::vector<std::string> loop_vars(rank);
        for (size_t d = 0; d < rank; d++) {
            loop_vars[d] = new_array_name("i");
        }
        std::string out;
        std::string cur_indent = indent;
        for (size_t d = rank; d > 0; d--) {
            const std::string &v = loop_vars[d - 1];
            out += cur_indent + "for (int64_t " + v + " = 0; " + v + " < "
                + extents[d - 1] + "; " + v + "++) {\n";
            cur_indent += std::string(indentation_spaces, ' ');
        }
        out += emit_body(loop_vars, cur_indent);
        for (size_t d = 0; d < rank; d++) {
            cur_indent.erase(cur_indent.size() - indentation_spaces);
            out += cur_indent + "}\n";
        }
        return out;
    }

    // Evaluates a scalar integer section bound/stride/subscript outside any
    // elemental loop. Literal integer constants are returned directly; all
    // other expressions are hoisted into a `const int64_t` temporary in
    // `array_temporaries` so they are evaluated once before the loop.
    std::string hoist_section_index(ASR::expr_t *e, const std::string &kind,
            bool &is_const, int64_t &const_val) {
        is_const = false;
        const_val = 0;
        if (ASR::is_a<ASR::IntegerConstant_t>(*e)) {
            const_val = ASR::down_cast<ASR::IntegerConstant_t>(e)->m_n;
            is_const = true;
            return std::to_string(const_val);
        }
        if (ASR::is_a<ASR::IntegerUnaryMinus_t>(*e)) {
            ASR::IntegerUnaryMinus_t *u = ASR::down_cast<ASR::IntegerUnaryMinus_t>(e);
            if (ASR::is_a<ASR::IntegerConstant_t>(*u->m_arg)) {
                const_val = -ASR::down_cast<ASR::IntegerConstant_t>(u->m_arg)->m_n;
                is_const = true;
                return std::to_string(const_val);
            }
        }
        visit_expr(*e);
        std::string expr_src = src;
        std::string indent(indentation_level*indentation_spaces, ' ');
        std::string name = new_array_name(kind);
        array_temporaries += indent + "const int64_t " + name + " = " + expr_src + ";\n";
        return name;
    }

    // Lowers `sec`'s base array and all subscript bounds/strides/scalar
    // indices once per statement, caching the result in `lowered_sections`.
    LoweredArraySection get_lowered_section(const ASR::ArraySection_t *sec) {
        auto it = lowered_sections.find(sec);
        if (it != lowered_sections.end()) {
            return it->second;
        }
        std::vector<std::string> saved_indices = std::move(array_element_indices);
        array_element_indices.clear();

        LoweredArraySection lowered;
        visit_expr(*sec->m_v);
        lowered.base_array = src;
        std::string indent(indentation_level*indentation_spaces, ' ');

        for (size_t d = 0; d < sec->n_args; d++) {
            const ASR::array_index_t &idx = sec->m_args[d];
            LoweredSectionDim dim;
            if (idx.m_left == nullptr && idx.m_step == nullptr) {
                dim.is_slice = false;
                bool is_c = false;
                int64_t c_val = 0;
                dim.start = hoist_section_index(idx.m_right, "idx", is_c, c_val);
                lowered.dims.push_back(dim);
                continue;
            }
            dim.is_slice = true;
            bool start_const = false, end_const = false, step_const = false;
            int64_t start_val = 0, end_val = 0, step_val = 1;
            std::string dim_desc = lowered.base_array + "->dims[" + std::to_string(d) + "]";

            if (idx.m_left) {
                dim.start = hoist_section_index(idx.m_left, "start", start_const, start_val);
            } else {
                std::string name = new_array_name("start");
                array_temporaries += indent + "const int64_t " + name + " = "
                    + dim_desc + ".lower_bound;\n";
                dim.start = name;
            }

            std::string end_str;
            if (idx.m_right) {
                end_str = hoist_section_index(idx.m_right, "end", end_const, end_val);
            } else {
                std::string name = new_array_name("end");
                array_temporaries += indent + "const int64_t " + name + " = "
                    + dim_desc + ".lower_bound + " + dim_desc + ".length - 1;\n";
                end_str = name;
            }

            if (idx.m_step) {
                dim.step = hoist_section_index(idx.m_step, "step", step_const, step_val);
            } else {
                step_const = true;
                step_val = 1;
                dim.step = "1";
            }

            if (start_const && end_const && step_const && step_val != 0) {
                int64_t ext = 0;
                if (step_val > 0) {
                    ext = end_val >= start_val ? (end_val - start_val) / step_val + 1 : 0;
                } else {
                    ext = start_val >= end_val ? (start_val - end_val) / (-step_val) + 1 : 0;
                }
                dim.extent = std::to_string(ext);
            } else {
                std::string ext_name = new_array_name("ext");
                std::string ext_expr;
                if (step_const && step_val == 1) {
                    ext_expr = "(" + end_str + " >= " + dim.start
                        + " ? (" + end_str + ") - (" + dim.start + ") + 1 : 0)";
                } else if (step_const && step_val == -1) {
                    ext_expr = "(" + dim.start + " >= " + end_str
                        + " ? (" + dim.start + ") - (" + end_str + ") + 1 : 0)";
                } else if (step_const && step_val > 1) {
                    ext_expr = "(" + end_str + " >= " + dim.start
                        + " ? ((" + end_str + ") - (" + dim.start + ")) / "
                        + std::to_string(step_val) + " + 1 : 0)";
                } else if (step_const && step_val < -1) {
                    ext_expr = "(" + dim.start + " >= " + end_str
                        + " ? ((" + dim.start + ") - (" + end_str + ")) / "
                        + std::to_string(-step_val) + " + 1 : 0)";
                } else {
                    ext_expr = "((" + dim.step + ") > 0 ? ((" + end_str + ") >= (" + dim.start
                        + ") ? ((" + end_str + ") - (" + dim.start + ")) / (" + dim.step
                        + ") + 1 : 0) : ((" + dim.start + ") >= (" + end_str
                        + ") ? ((" + dim.start + ") - (" + end_str + ")) / (-(" + dim.step
                        + ")) + 1 : 0))";
                }
                array_temporaries += indent + "const int64_t " + ext_name
                    + " = " + ext_expr + ";\n";
                dim.extent = ext_name;
            }
            lowered.extents.push_back(dim.extent);
            lowered.dims.push_back(dim);
        }

        array_element_indices = std::move(saved_indices);
        lowered_sections[sec] = lowered;
        return lowered;
    }

    // C++ lvalue expression for the element of `sec` at 0-based section loop
    // indices `sec_indices`.
    static std::string section_element_expr(const LoweredArraySection &sec,
            const std::vector<std::string> &sec_indices) {
        std::vector<std::string> base_zero_indices;
        base_zero_indices.reserve(sec.dims.size());
        size_t k = 0;
        for (size_t d = 0; d < sec.dims.size(); d++) {
            const LoweredSectionDim &dim = sec.dims[d];
            std::string lb = sec.base_array + "->dims[" + std::to_string(d) + "].lower_bound";
            std::string f_idx;
            if (!dim.is_slice) {
                f_idx = dim.start;
            } else {
                const std::string &loop_i = sec_indices[k++];
                if (dim.step == "1") {
                    f_idx = "(" + dim.start + ") + " + loop_i;
                } else if (dim.step == "-1") {
                    f_idx = "(" + dim.start + ") - " + loop_i;
                } else {
                    f_idx = "(" + dim.start + ") + " + loop_i + " * (" + dim.step + ")";
                }
            }
            base_zero_indices.push_back("(" + f_idx + ") - " + lb);
        }
        LCOMPILERS_ASSERT(k == sec_indices.size());
        return sec.base_array + "->data->operator[]("
            + linear_array_index(sec.base_array, base_zero_indices) + ")";
    }

    // Finds a Var or ArraySection inside `x` that has the same shape as `x`.
    // When `allow_broadcast_shape` is false, skips ArrayBroadcast::m_shape so
    // direct array operands are preferred over Shape(...) arguments.
    ASR::expr_t *find_array_shape_source(ASR::expr_t *x,
            bool allow_broadcast_shape = false) {
        if (!ASRUtils::is_array(ASRUtils::expr_type(x))) {
            return nullptr;
        }
        switch (x->type) {
            case ASR::exprType::Var:
            case ASR::exprType::ArraySection:
                return x;
            case ASR::exprType::ArrayPhysicalCast: {
                ASR::ArrayPhysicalCast_t *cast = ASR::down_cast<ASR::ArrayPhysicalCast_t>(x);
                return cast->m_new != ASR::array_physical_typeType::SIMDArray
                    ? find_array_shape_source(cast->m_arg, allow_broadcast_shape) : nullptr;
            }
            case ASR::exprType::ArrayBroadcast: {
                if (!allow_broadcast_shape) {
                    return nullptr;
                }
                ASR::ArrayBroadcast_t *bcast = ASR::down_cast<ASR::ArrayBroadcast_t>(x);
                if (bcast->m_shape
                        && ASR::is_a<ASR::IntrinsicArrayFunction_t>(*bcast->m_shape)) {
                    ASR::IntrinsicArrayFunction_t *fn =
                        ASR::down_cast<ASR::IntrinsicArrayFunction_t>(bcast->m_shape);
                    if (fn->m_arr_intrinsic_id ==
                            static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Shape)
                            && fn->n_args == 1) {
                        return find_array_shape_source(fn->m_args[0], true);
                    }
                }
                return nullptr;
            }
            case ASR::exprType::IntegerBinOp: {
                ASR::IntegerBinOp_t *op = ASR::down_cast<ASR::IntegerBinOp_t>(x);
                ASR::expr_t *left = find_array_shape_source(op->m_left, allow_broadcast_shape);
                return left ? left : find_array_shape_source(op->m_right, allow_broadcast_shape);
            }
            case ASR::exprType::RealBinOp: {
                ASR::RealBinOp_t *op = ASR::down_cast<ASR::RealBinOp_t>(x);
                ASR::expr_t *left = find_array_shape_source(op->m_left, allow_broadcast_shape);
                return left ? left : find_array_shape_source(op->m_right, allow_broadcast_shape);
            }
            case ASR::exprType::ComplexBinOp: {
                ASR::ComplexBinOp_t *op = ASR::down_cast<ASR::ComplexBinOp_t>(x);
                ASR::expr_t *left = find_array_shape_source(op->m_left, allow_broadcast_shape);
                return left ? left : find_array_shape_source(op->m_right, allow_broadcast_shape);
            }
            case ASR::exprType::IntegerUnaryMinus:
                return find_array_shape_source(
                    ASR::down_cast<ASR::IntegerUnaryMinus_t>(x)->m_arg, allow_broadcast_shape);
            case ASR::exprType::RealUnaryMinus:
                return find_array_shape_source(
                    ASR::down_cast<ASR::RealUnaryMinus_t>(x)->m_arg, allow_broadcast_shape);
            case ASR::exprType::ComplexUnaryMinus:
                return find_array_shape_source(
                    ASR::down_cast<ASR::ComplexUnaryMinus_t>(x)->m_arg, allow_broadcast_shape);
            case ASR::exprType::Cast:
                return find_array_shape_source(
                    ASR::down_cast<ASR::Cast_t>(x)->m_arg, allow_broadcast_shape);
            default:
                return nullptr;
        }
    }

    // Whether writing elements of `target_sym` in a loop could corrupt reads
    // of `x` (self-overlap / aliasing).
    static bool rhs_aliases_array_target(ASR::symbol_t *target_sym, ASR::expr_t *x,
            bool target_is_section) {
        if (!target_sym || !ASRUtils::is_array(ASRUtils::expr_type(x))) {
            return false;
        }
        switch (x->type) {
            case ASR::exprType::Var: {
                if (!target_is_section) {
                    return false;
                }
                ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(x)->m_v);
                return sym == target_sym;
            }
            case ASR::exprType::ArraySection: {
                ASR::ArraySection_t *sec = ASR::down_cast<ASR::ArraySection_t>(x);
                ASR::expr_t *base = unwrap_array_physical_cast(sec->m_v);
                if (ASR::is_a<ASR::Var_t>(*base)) {
                    ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(
                        ASR::down_cast<ASR::Var_t>(base)->m_v);
                    return sym == target_sym;
                }
                return rhs_aliases_array_target(target_sym, base, true);
            }
            case ASR::exprType::ArrayPhysicalCast:
                return rhs_aliases_array_target(target_sym,
                    ASR::down_cast<ASR::ArrayPhysicalCast_t>(x)->m_arg, target_is_section);
            case ASR::exprType::ArrayBroadcast:
                return false;
            case ASR::exprType::IntegerBinOp: {
                ASR::IntegerBinOp_t *op = ASR::down_cast<ASR::IntegerBinOp_t>(x);
                return rhs_aliases_array_target(target_sym, op->m_left, target_is_section)
                    || rhs_aliases_array_target(target_sym, op->m_right, target_is_section);
            }
            case ASR::exprType::RealBinOp: {
                ASR::RealBinOp_t *op = ASR::down_cast<ASR::RealBinOp_t>(x);
                return rhs_aliases_array_target(target_sym, op->m_left, target_is_section)
                    || rhs_aliases_array_target(target_sym, op->m_right, target_is_section);
            }
            case ASR::exprType::ComplexBinOp: {
                ASR::ComplexBinOp_t *op = ASR::down_cast<ASR::ComplexBinOp_t>(x);
                return rhs_aliases_array_target(target_sym, op->m_left, target_is_section)
                    || rhs_aliases_array_target(target_sym, op->m_right, target_is_section);
            }
            case ASR::exprType::IntegerUnaryMinus:
                return rhs_aliases_array_target(target_sym,
                    ASR::down_cast<ASR::IntegerUnaryMinus_t>(x)->m_arg, target_is_section);
            case ASR::exprType::RealUnaryMinus:
                return rhs_aliases_array_target(target_sym,
                    ASR::down_cast<ASR::RealUnaryMinus_t>(x)->m_arg, target_is_section);
            case ASR::exprType::ComplexUnaryMinus:
                return rhs_aliases_array_target(target_sym,
                    ASR::down_cast<ASR::ComplexUnaryMinus_t>(x)->m_arg, target_is_section);
            case ASR::exprType::Cast:
                return rhs_aliases_array_target(target_sym,
                    ASR::down_cast<ASR::Cast_t>(x)->m_arg, target_is_section);
            default:
                return false;
        }
    }

    // The extents of the elemental array expression `x`: the constant ones
    // of its type, otherwise those of a whole array or array section it
    // refers to.
    std::vector<std::string> elemental_extents(ASR::expr_t *x) {
        ASR::dimension_t *m_dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(
            ASRUtils::expr_type(x), m_dims);
        bool needs_source = false;
        for (size_t i = 0; i < n_dims; i++) {
            int64_t length = 0;
            if (!(m_dims[i].m_length && ASRUtils::extract_value(
                    ASRUtils::expr_value(m_dims[i].m_length), length))) {
                needs_source = true;
                break;
            }
        }
        ASR::expr_t *source = nullptr;
        std::string array_name;
        std::vector<std::string> section_extents;
        if (needs_source) {
            source = find_array_shape_source(x, false);
            if (!source) {
                source = find_array_shape_source(x, true);
            }
            if (source && ASR::is_a<ASR::ArraySection_t>(*source)) {
                LoweredArraySection lowered = get_lowered_section(
                    ASR::down_cast<ASR::ArraySection_t>(source));
                section_extents = std::move(lowered.extents);
            } else if (source) {
                visit_expr(*source);
                array_name = src;
            }
        }
        std::vector<std::string> extents;
        for (size_t i = 0; i < n_dims; i++) {
            int64_t length = 0;
            if (m_dims[i].m_length && ASRUtils::extract_value(
                    ASRUtils::expr_value(m_dims[i].m_length), length)) {
                extents.push_back(std::to_string(length));
            } else if (i < section_extents.size()) {
                extents.push_back(section_extents[i]);
            } else if (!array_name.empty()) {
                extents.push_back(array_name + "->dims[" + std::to_string(i)
                    + "].length");
            } else if (m_dims[i].m_length) {
                visit_expr(*m_dims[i].m_length);
                extents.push_back("(" + src + ")");
            } else {
                throw CodeGenError("the shape of this array expression is not "
                    "supported by the C++ backend yet", x->base.loc);
            }
        }
        return extents;
    }

    static std::string product(const std::vector<std::string> &factors) {
        if (factors.empty()) return "1";
        std::string out;
        for (size_t i = 0; i < factors.size(); i++) {
            if (i > 0) out += "*";
            out += factors[i];
        }
        return out;
    }

    // The C++ expression of the element of the elemental array expression
    // `x` at the 0-based multi-dimensional indices `indices`.
    std::string array_element(ASR::expr_t *x,
            const std::vector<std::string> &indices) {
        std::vector<std::string> saved_indices = std::move(array_element_indices);
        array_element_indices = indices;
        visit_expr(*x);
        array_element_indices = std::move(saved_indices);
        return src;
    }

    // Lowers the elemental array expression `x` to a temporary array that
    // the current statement declares and fills before it, and returns it.
    std::string array_temporary(ASR::expr_t *x) {
        std::string indent(indentation_level*indentation_spaces, ' ');
        ASR::ttype_t *type = ASRUtils::expr_type(x);
        std::string type_name, encoded_type_name;
        if (!cpp_numeric_element_type(type, type_name, encoded_type_name)) {
            LCOMPILERS_ASSERT(false);
            throw CodeGenError("this array expression is not supported "
                "by the C++ backend yet", x->base.loc);
        }
        ASR::dimension_t *m_dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, m_dims);
        size_t size;
        std::string dims = convert_dims(n_dims, m_dims, size);
        std::string array_type = get_array_type(type_name, encoded_type_name,
            dims, n_dims, false);
        std::vector<std::string> extents = elemental_extents(x);
        std::string name = new_array_name("array_tmp");
        std::string out = indent + "Kokkos::View<" + type_name + "*> " + name
            + "_data(\"" + name + "_data\", " + product(extents) + ");\n";
        out += indent + array_type + " " + name + "_value(&" + name + "_data);\n";
        out += indent + array_type + "* " + name + " = &" + name + "_value;\n";
        for (size_t i = 0; i < n_dims; i++) {
            std::string dim = name + "->dims[" + std::to_string(i) + "]";
            out += indent + dim + ".lower_bound = 1;\n";
            out += indent + dim + ".length = " + extents[i] + ";\n";
        }
        out += assign_array_elements(name, x, extents, indent);
        array_temporaries += out;
        return name;
    }

    // Loops that assign the elements of the elemental array expression `x`
    // to those of the array descriptor `target`.
    std::string assign_array_elements(const std::string &target, ASR::expr_t *x,
            const std::vector<std::string> &extents, const std::string &indent) {
        return emit_elemental_loops(extents, indent,
            [&](const std::vector<std::string> &vars, const std::string &body_indent) {
                return body_indent + target + "->data->operator[]("
                    + linear_array_index(target, vars) + ") = "
                    + array_element(x, vars) + ";\n";
            });
    }

    // Loops that assign the elements of the elemental array expression `x`
    // to the lowered array section `target`.
    std::string assign_section_elements(const LoweredArraySection &target,
            ASR::expr_t *x, const std::string &indent) {
        return emit_elemental_loops(target.extents, indent,
            [&](const std::vector<std::string> &vars, const std::string &body_indent) {
                return body_indent + section_element_expr(target, vars) + " = "
                    + array_element(x, vars) + ";\n";
            });
    }

    // Loops that copy the elements of temporary descriptor `source` into
    // whole descriptor `target`.
    std::string copy_descriptor_to_descriptor(const std::string &target,
            const std::string &source, const std::vector<std::string> &extents,
            const std::string &indent) {
        return emit_elemental_loops(extents, indent,
            [&](const std::vector<std::string> &vars, const std::string &body_indent) {
                return body_indent + target + "->data->operator[]("
                    + linear_array_index(target, vars) + ") = "
                    + source + "->data->operator[]("
                    + linear_array_index(source, vars) + ");\n";
            });
    }

    // Loops that copy the elements of temporary descriptor `source` into
    // lowered array section `target`.
    std::string copy_descriptor_to_section(const LoweredArraySection &target,
            const std::string &source, const std::string &indent) {
        return emit_elemental_loops(target.extents, indent,
            [&](const std::vector<std::string> &vars, const std::string &body_indent) {
                return body_indent + section_element_expr(target, vars) + " = "
                    + source + "->data->operator[]("
                    + linear_array_index(source, vars) + ");\n";
            });
    }

    // Loops that print the elements of the elemental array expression `x`
    // in column-major order, separated by `sep`.
    std::string print_array_elements(ASR::expr_t *x, const std::string &sep,
            const std::string &indent) {
        if (is_array_value(x)) {
            visit_expr(*x);
            std::string arr = src;
            std::string size = arr + "->dims[0].length";
            std::string i = new_array_name("i");
            std::string indent1 = indent + std::string(indentation_spaces, ' ');
            return indent + "for (int64_t " + i + " = 0; " + i + " < " + size
                + "; " + i + "++) {\n"
                + indent1 + "std::cout << " + arr + "->data->operator[](" + i + ");\n"
                + indent1 + "if (" + i + " + 1 < " + size + ") std::cout << "
                + sep + ";\n"
                + indent + "}\n";
        }
        std::vector<std::string> extents = elemental_extents(x);
        if (extents.size() == 1) {
            std::string size = extents[0];
            std::string i = new_array_name("i");
            std::string indent1 = indent + std::string(indentation_spaces, ' ');
            return indent + "for (int64_t " + i + " = 0; " + i + " < " + size
                + "; " + i + "++) {\n"
                + indent1 + "std::cout << " + array_element(x, {i}) + ";\n"
                + indent1 + "if (" + i + " + 1 < " + size + ") std::cout << "
                + sep + ";\n"
                + indent + "}\n";
        }
        std::string first = new_array_name("first");
        std::string out = indent + "bool " + first + " = true;\n";
        out += emit_elemental_loops(extents, indent,
            [&](const std::vector<std::string> &vars, const std::string &body_indent) {
                return body_indent + "if (!" + first + ") std::cout << " + sep + ";\n"
                    + body_indent + first + " = false;\n"
                    + body_indent + "std::cout << " + array_element(x, vars) + ";\n";
            });
        return out;
    }

    void visit_expr(const ASR::expr_t &x) {
        ASR::expr_t *e = const_cast<ASR::expr_t*>(&x);
        bool is_array = ASRUtils::is_array(ASRUtils::expr_type(e));
        if (!array_element_indices.empty()) {
            if (!is_array) {
                // A scalar is the same for every element.
                std::vector<std::string> saved_indices = std::move(array_element_indices);
                array_element_indices.clear();
                BaseCCPPVisitor<ASRToCPPVisitor>::visit_expr(x);
                array_element_indices = std::move(saved_indices);
                if (!is_element_invariant(e)) {
                    // The right-hand side is evaluated before any element
                    // is assigned, so the scalar is evaluated once, before
                    // the loop over the elements.
                    std::string indent(indentation_level*indentation_spaces, ' ');
                    std::string name = new_array_name("scalar");
                    array_temporaries += indent + "const auto " + name + " = "
                        + src + ";\n";
                    src = name;
                    last_expr_precedence = 2;
                }
                return;
            }
            if (!is_elemental_array_expr(e)) {
                throw CodeGenError("this array expression is not supported "
                    "by the C++ backend yet", x.base.loc);
            }
            if (ASR::is_a<ASR::Var_t>(x) || ASR::is_a<ASR::ArrayConstant_t>(x)
                    || ASR::is_a<ASR::ArrayConstructor_t>(x)) {
                std::vector<std::string> indices = std::move(array_element_indices);
                array_element_indices.clear();
                BaseCCPPVisitor<ASRToCPPVisitor>::visit_expr(x);
                array_element_indices = std::move(indices);
                src = src + "->data->operator[]("
                    + linear_array_index(src, array_element_indices) + ")";
                last_expr_precedence = 2;
                return;
            }
            BaseCCPPVisitor<ASRToCPPVisitor>::visit_expr(x);
            return;
        }
        if (is_array && !is_whole_array_var(e) && !is_array_value(e)
                && is_elemental_array_expr(e)) {
            src = array_temporary(e);
            last_expr_precedence = 2;
            return;
        }
        if (is_array && is_arithmetic_op(e) && !ASRUtils::expr_value(e)) {
            // Its operands are not whole arrays and scalars.
            throw CodeGenError("this array expression is not supported "
                "by the C++ backend yet", x.base.loc);
        }
        BaseCCPPVisitor<ASRToCPPVisitor>::visit_expr(x);
    }

    static bool is_arithmetic_op(ASR::expr_t *x) {
        switch (x->type) {
            case ASR::exprType::IntegerBinOp:
            case ASR::exprType::RealBinOp:
            case ASR::exprType::ComplexBinOp:
            case ASR::exprType::IntegerUnaryMinus:
            case ASR::exprType::RealUnaryMinus:
            case ASR::exprType::ComplexUnaryMinus:
                return true;
            default:
                return false;
        }
    }

    void visit_ArrayBroadcast(const ASR::ArrayBroadcast_t &x) {
        if (array_element_indices.empty()) {
            throw CodeGenError("using a scalar as an array here is not "
                "supported by the C++ backend yet", x.base.base.loc);
        }
        // The broadcast scalar is every element.
        visit_expr(*x.m_array);
    }

    void visit_WhileLoop(const ASR::WhileLoop_t &x) {
        std::string indent(indentation_level*indentation_spaces, ' ');
        std::string saved_temporaries = std::move(array_temporaries);
        array_temporaries.clear();
        auto saved_sections = std::move(lowered_sections);
        lowered_sections.clear();
        bracket_open++;
        indentation_level += 1;
        visit_expr(*x.m_test);
        indentation_level -= 1;
        std::string cond = src;
        bracket_open--;
        std::string cond_temporaries = std::move(array_temporaries);
        array_temporaries = std::move(saved_temporaries);
        lowered_sections = std::move(saved_sections);
        std::string out;
        if (cond_temporaries.empty()) {
            out = check_tmp_buffer() + indent + "while (" + cond + ") {\n";
        } else {
            // Re-evaluate the condition's array temporaries on every iteration
            // inside a block scoped to the test.
            std::string inner_indent((indentation_level + 1)*indentation_spaces, ' ');
            out = indent + "while (true) {\n";
            out += inner_indent + "{\n";
            out += cond_temporaries + check_tmp_buffer();
            out += inner_indent + "if (!(" + cond + ")) {\n";
            out += inner_indent + std::string(indentation_spaces, ' ') + "break;\n";
            out += inner_indent + "}\n";
            out += inner_indent + "}\n";
        }
        construct_frames.push_back({x.m_name, true, x.n_orelse > 0, "", ""});
        out += close_loop(x.m_body, x.n_body, x.m_orelse, x.n_orelse);
        src = out;
    }

    void visit_ArraySection(const ASR::ArraySection_t &x) {
        if (array_element_indices.empty()) {
            throw CodeGenError("this array section is not supported by the "
                "C++ backend yet", x.base.base.loc);
        }
        LoweredArraySection sec = get_lowered_section(&x);
        src = section_element_expr(sec, array_element_indices);
        last_expr_precedence = 2;
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
        bool saved_in_sub = in_subroutine_call;
        std::string saved_post = std::move(array_post_temporaries);
        array_post_temporaries.clear();
        in_subroutine_call = true;
        BaseCCPPVisitor<ASRToCPPVisitor>::visit_SubroutineCall(x);
        in_subroutine_call = saved_in_sub;
        if (!array_post_temporaries.empty()) {
            src += array_post_temporaries;
        }
        array_post_temporaries = std::move(saved_post);
    }

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        bool saved_in_sub = in_subroutine_call;
        in_subroutine_call = false;
        BaseCCPPVisitor<ASRToCPPVisitor>::visit_FunctionCall(x);
        in_subroutine_call = saved_in_sub;
    }

    void visit_stmt(const ASR::stmt_t &x) {
        std::string saved_temporaries = std::move(array_temporaries);
        array_temporaries.clear();
        auto saved_sections = std::move(lowered_sections);
        lowered_sections.clear();
        BaseCCPPVisitor<ASRToCPPVisitor>::visit_stmt(x);
        if (!array_temporaries.empty()) {
            // The block scopes the temporaries to the statement.
            std::string indent(indentation_level*indentation_spaces, ' ');
            src = indent + "{\n" + array_temporaries + src + indent + "}\n";
        }
        array_temporaries = std::move(saved_temporaries);
        lowered_sections = std::move(saved_sections);
    }

    void visit_Assignment(const ASR::Assignment_t &x) {
        ASR::expr_t *target_unwrapped = unwrap_array_physical_cast(x.m_target);
        if (is_whole_array_var(x.m_target)
                && is_elemental_array_expr(x.m_target)
                && is_elemental_array_expr(x.m_value)) {
            std::string indent(indentation_level*indentation_spaces, ' ');
            visit_expr(*x.m_target);
            std::string target = src;
            ASR::dimension_t *m_dims = nullptr;
            size_t n_dims = ASRUtils::extract_dimensions_from_ttype(
                ASRUtils::expr_type(x.m_target), m_dims);
            std::vector<std::string> extents;
            for (size_t i = 0; i < n_dims; i++) {
                extents.push_back(target + "->dims[" + std::to_string(i)
                    + "].length");
            }
            ASR::symbol_t *target_sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(target_unwrapped)->m_v);
            if (rhs_aliases_array_target(target_sym, x.m_value, false)) {
                std::string rhs_tmp = array_temporary(x.m_value);
                src = copy_descriptor_to_descriptor(target, rhs_tmp, extents, indent);
            } else {
                src = assign_array_elements(target, x.m_value, extents, indent);
            }
            return;
        }
        if (is_assignable_array_section(x.m_target)
                && is_elemental_array_expr(x.m_value)) {
            std::string indent(indentation_level*indentation_spaces, ' ');
            ASR::ArraySection_t *target_sec =
                ASR::down_cast<ASR::ArraySection_t>(target_unwrapped);
            LoweredArraySection lowered_target = get_lowered_section(target_sec);
            ASR::expr_t *base_var = unwrap_array_physical_cast(target_sec->m_v);
            ASR::symbol_t *target_sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(base_var)->m_v);
            if (rhs_aliases_array_target(target_sym, x.m_value, true)) {
                std::string rhs_tmp = array_temporary(x.m_value);
                src = copy_descriptor_to_section(lowered_target, rhs_tmp, indent);
            } else {
                src = assign_section_elements(lowered_target, x.m_value, indent);
            }
            return;
        }
        if (ASR::is_a<ASR::ArraySection_t>(*target_unwrapped)) {
            throw CodeGenError("assigning to this array section is not "
                "supported by the C++ backend yet", x.base.base.loc);
        }
        if (ASRUtils::is_array(ASRUtils::expr_type(x.m_target))
                && !is_whole_array_var(x.m_value)
                && is_elemental_array_expr(x.m_value)) {
            throw CodeGenError("assigning an array expression to this "
                "array is not supported by the C++ backend yet",
                x.base.base.loc);
        }
        // Fortran blank-pads or truncates a value assigned to a fixed-length
        // character variable to the variable's length; std::string takes the
        // length of the value, so restore the variable's length afterwards.
        ASR::ttype_t *target_type = ASRUtils::expr_type(x.m_target);
        ASR::String_t *str_type = nullptr;
        if (ASR::is_a<ASR::String_t>(*target_type) &&
                (ASR::is_a<ASR::Var_t>(*x.m_target) ||
                 ASR::is_a<ASR::StructInstanceMember_t>(*x.m_target))) {
            str_type = ASR::down_cast<ASR::String_t>(target_type);
        }
        bool expression_length = str_type && str_type->m_len &&
            str_type->m_len_kind == ASR::string_length_kindType::ExpressionLength;
        bool assumed_length = str_type &&
            str_type->m_len_kind == ASR::string_length_kindType::AssumedLength;
        if (!expression_length && !assumed_length) {
            BaseCCPPVisitor<ASRToCPPVisitor>::visit_Assignment(x);
            return;
        }
        std::string indent(indentation_level*indentation_spaces, ' ');
        this->visit_expr(*x.m_target);
        std::string target = std::move(src);
        if (expression_length) {
            std::string len = format_string_length(str_type->m_len);
            BaseCCPPVisitor<ASRToCPPVisitor>::visit_Assignment(x);
            src += indent + target + ".resize(" + len + ", ' ');\n";
        } else {
            // A len=* dummy argument keeps the length of its actual argument
            std::string inner_indent = indent + std::string(indentation_spaces, ' ');
            indentation_level += 1;
            BaseCCPPVisitor<ASRToCPPVisitor>::visit_Assignment(x);
            indentation_level -= 1;
            src = indent + "{\n" + inner_indent + "const std::string::size_type _lfortran_len = "
                + target + ".length();\n" + src + inner_indent + target
                + ".resize(_lfortran_len, ' ');\n" + indent + "}\n";
        }
    }

    // The C++ type of the elements of the array value of type `type`, and
    // the code of that type in the names of array descriptors.
    void array_value_element_type(ASR::ttype_t *type, const Location &loc,
            std::string &type_name, std::string &encoded_type_name) {
        if (!cpp_numeric_element_type(type, type_name, encoded_type_name)) {
            ASR::ttype_t *t = ASRUtils::type_get_past_array(type);
            std::string name = ASRUtils::is_character(*t) ? "character"
                : ASRUtils::type_to_str_fortran_symbol(t, nullptr);
            throw CodeGenError("array constructors of type " + name +
                " are not supported by the C++ backend yet", loc);
        }
        if (ASRUtils::extract_n_dims_from_ttype(type) != 1) {
            throw CodeGenError("array values of rank " +
                std::to_string(ASRUtils::extract_n_dims_from_ttype(type)) +
                " are not supported by the C++ backend yet", loc);
        }
    }

    // Declares, before the statement being written, a rank-1 array of the
    // type `type` that holds the elements `init`, followed by those that the
    // code `fill` appends to the vector `<name>_elements`, and returns its
    // descriptor, as an array variable is used.
    std::string declare_array_value(const std::string &name, ASR::ttype_t *type,
            const std::string &type_name, const std::string &encoded_type_name,
            const std::string &init, const std::string &fill) {
        std::string indent(indentation_level * indentation_spaces, ' ');
        ASR::dimension_t *m_dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, m_dims);
        size_t size;
        std::string dims = convert_dims(n_dims, m_dims, size);
        std::string descriptor = get_array_type(type_name, encoded_type_name,
            dims, 1, false);
        std::string elements = name + "_elements";
        std::string data = name + "_data";
        std::string out = indent + "std::vector<" + type_name + "> " + elements
            + init + ";\n";
        out += fill;
        out += indent + "Kokkos::View<" + type_name + "*> " + data
            + " = from_std_vector<" + type_name + ">(" + elements + ");\n";
        out += indent + descriptor + " " + name + "_value(&" + data + ");\n";
        out += indent + descriptor + "* " + name + " = &" + name + "_value;\n";
        out += indent + name + "->dims[0].lower_bound = 1;\n";
        out += indent + name + "->dims[0].length = " + data + ".extent(0);\n";
        array_temporaries += out;
        return name;
    }

    void visit_ArrayConstant(const ASR::ArrayConstant_t &x) {
        std::string type_name, encoded_type_name;
        array_value_element_type(x.m_type, x.base.base.loc, type_name,
            encoded_type_name);
        std::string name = new_array_name("array_val");
        std::string init = array_constant_initializer(
            const_cast<ASR::ArrayConstant_t*>(&x));
        src = declare_array_value(name, x.m_type, type_name, encoded_type_name,
            init, "");
        last_expr_precedence = 2;
    }

    // Writes the expression `x` and returns it; any array temporaries that it
    // uses are declared in `out`, right where `x` is evaluated.
    std::string visit_expr_declaring_values(ASR::expr_t &x, std::string &out) {
        std::string saved_temporaries = std::move(array_temporaries);
        array_temporaries.clear();
        auto saved_sections = std::move(lowered_sections);
        lowered_sections.clear();
        visit_expr(x);
        out += array_temporaries;
        array_temporaries = std::move(saved_temporaries);
        lowered_sections = std::move(saved_sections);
        return src;
    }

    // The code that appends the elements of the items `args` of an array
    // constructor to the vector `elements`; `n_loops` counts the loops
    // written for the constructor.
    std::string array_constructor_elements(ASR::expr_t **args, size_t n_args,
            const std::string &elements, size_t &n_loops) {
        std::string indent(indentation_level * indentation_spaces, ' ');
        std::string out;
        for (size_t i = 0; i < n_args; i++) {
            ASR::expr_t *arg = args[i];
            if (ASR::is_a<ASR::ImpliedDoLoop_t>(*arg)) {
                ASR::ImpliedDoLoop_t *loop = ASR::down_cast<ASR::ImpliedDoLoop_t>(arg);
                std::string suffix = std::to_string(n_loops++);
                std::string end = elements + "_end" + suffix;
                std::string step = elements + "_step" + suffix;
                std::string type = CUtils::get_c_type_from_ttype_t(
                    ASRUtils::expr_type(loop->m_var));
                std::string var = visit_expr_declaring_values(*loop->m_var, out);
                std::string start = visit_expr_declaring_values(*loop->m_start, out);
                std::string end_expr = visit_expr_declaring_values(*loop->m_end, out);
                out += indent + "const " + type + " " + end + " = " + end_expr + ";\n";
                std::string step_expr = loop->m_increment
                    ? visit_expr_declaring_values(*loop->m_increment, out)
                    : std::string("1");
                out += indent + "const " + type + " " + step + " = " + step_expr + ";\n";
                // Declare a loop-local variable when `var` is a plain
                // identifier so the implied-do variable stays scoped to the
                // loop.
                bool local = ASR::is_a<ASR::Var_t>(*loop->m_var) && var ==
                    ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(loop->m_var)->m_v);
                out += indent + "for (" + (local ? type + " " : "") + var + " = "
                    + start + "; " + step + " > 0 ? " + var + " <= " + end
                    + " : " + var + " >= " + end + "; " + var + " += " + step + ") {\n";
                indentation_level += 1;
                out += array_constructor_elements(loop->m_values, loop->n_values,
                    elements, n_loops);
                indentation_level -= 1;
                out += indent + "}\n";
            } else if (ASRUtils::is_array(ASRUtils::expr_type(arg))) {
                if (ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(arg)) != 1) {
                    throw CodeGenError("an array of rank other than 1 in an array "
                        "constructor is not supported by the C++ backend yet",
                        arg->base.loc);
                }
                if (!is_elemental_array_expr(arg)) {
                    throw CodeGenError("an array expression in an array constructor "
                        "is not supported by the C++ backend yet", arg->base.loc);
                }
                std::string array = visit_expr_declaring_values(*arg, out);
                std::string index = elements + "_index" + std::to_string(n_loops++);
                out += indent + "for (int64_t " + index + " = 0; " + index + " < "
                    + array + "->dims[0].length; " + index + "++) {\n";
                out += indent + "    " + elements + ".push_back(" + array
                    + "->data->operator[](" + index + "));\n";
                out += indent + "}\n";
            } else {
                std::string val = visit_expr_declaring_values(*arg, out);
                out += indent + elements + ".push_back(" + val + ");\n";
            }
        }
        return out;
    }

    void visit_ArrayConstructor(const ASR::ArrayConstructor_t &x) {
        if (x.m_value && ASR::is_a<ASR::ArrayConstant_t>(*x.m_value)) {
            visit_expr(*x.m_value);
            return;
        }
        std::string type_name, encoded_type_name;
        array_value_element_type(x.m_type, x.base.base.loc, type_name,
            encoded_type_name);
        std::string name = new_array_name("array_val");
        size_t n_loops = 0;
        std::string fill = array_constructor_elements(x.m_args, x.n_args,
            name + "_elements", n_loops);
        src = declare_array_value(name, x.m_type, type_name, encoded_type_name,
            "", fill);
        last_expr_precedence = 2;
    }

    void visit_ArraySize(const ASR::ArraySize_t& x) {
        visit_expr(*x.m_v);
        std::string var_name = src;
        std::string args = "";
        if (x.m_dim == nullptr) {
            // TODO: return the product of all dimensions:
            args = "0";
        } else {
            if( x.m_dim ) {
                visit_expr(*x.m_dim);
                args += src + "-1";
                args += ", ";
            }
            args += std::to_string(ASRUtils::extract_kind_from_ttype_t(x.m_type)) + "-1";
        }
        src = var_name + "->data->extent(" + args + ")";
    }

    void visit_ArrayBound(const ASR::ArrayBound_t& x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
            return;
        }
        if (x.m_dim == nullptr) {
            throw CodeGenError("lbound/ubound without a dimension argument is "
                "not supported by the C++ backend yet", x.base.base.loc);
        }
        if (!is_descriptor_array(ASRUtils::expr_type(x.m_v))) {
            throw CodeGenError("lbound/ubound on this array type is not "
                "supported by the C++ backend yet", x.base.base.loc);
        }
        visit_expr(*x.m_v);
        std::string var_name = src;
        visit_expr(*x.m_dim);
        std::string dim_idx = src;
        std::string result_type = CUtils::get_c_type_from_ttype_t(x.m_type);
        std::string dim = var_name + "->dims[(" + dim_idx + ") - 1]";
        // A dimension of zero extent has LBOUND 1 and UBOUND 0, whatever its
        // declared bounds; its stored length may be negative.
        if (x.m_bound == ASR::arrayboundType::LBound) {
            src = "([](const auto &_d) -> " + result_type
                + " { return (" + result_type
                + ")(_d.length <= 0 ? 1 : _d.lower_bound); }(" + dim + "))";
        } else {
            src = "([](const auto &_d) -> " + result_type
                + " { return (" + result_type
                + ")(_d.length <= 0 ? 0 : (int64_t)_d.length + (int64_t)_d.lower_bound - 1); }("
                + dim + "))";
        }
        last_expr_precedence = 2;
    }

    void emit_string_concat(ASR::expr_t *left_expr, ASR::expr_t *right_expr) {
        // Wrapping each operand in std::string(...) both selects the
        // std::string operator+ and parenthesizes operands of any precedence.
        this->visit_expr(*left_expr);
        std::string left = std::move(src);
        this->visit_expr(*right_expr);
        std::string right = std::move(src);
        src = "std::string(" + left + ") + std::string(" + right + ")";
        last_expr_precedence = 6;
    }

    void visit_StringConcat(const ASR::StringConcat_t &x) {
        emit_string_concat(x.m_left, x.m_right);
    }

    void visit_IntrinsicElementalFunction(const ASR::IntrinsicElementalFunction_t &x) {
        if (x.m_intrinsic_id == static_cast<int64_t>(
                ASRUtils::IntrinsicElementalFunctions::StringConcat)) {
            if (compiler_options.po.fast && x.m_value != nullptr) {
                this->visit_expr(*x.m_value);
                return;
            }
            LCOMPILERS_ASSERT(x.n_args == 2);
            emit_string_concat(x.m_args[0], x.m_args[1]);
            return;
        }
        BaseCCPPVisitor<ASRToCPPVisitor>::visit_IntrinsicElementalFunction(x);
    }

    // Fortran compares character strings as if the shorter one were
    // blank-padded to the length of the longer one, which std::string's
    // comparison operators do not do.
    void visit_StringCompare(const ASR::StringCompare_t &x) {
        if (compiler_options.po.fast && x.m_value != nullptr) {
            this->visit_expr(*x.m_value);
            return;
        }
        this->visit_expr(*x.m_left);
        std::string left = std::move(src);
        this->visit_expr(*x.m_right);
        std::string right = std::move(src);
        is_string_compare_present = true;
        src = "_lfortran_cpp_str_compare(" + left + ", " + right + ")"
            + ASRUtils::cmpop_to_str(x.m_op) + "0";
        last_expr_precedence = (x.m_op == ASR::cmpopType::Eq ||
            x.m_op == ASR::cmpopType::NotEq) ? 10 : 9;
    }

    // A character selector is compared like a StringCompare
    std::string select_case_compare(const std::string &lhs, const std::string &op,
            const std::string &rhs, ASR::ttype_t* t) {
        if (ASRUtils::is_character(*t)) {
            is_string_compare_present = true;
            return "_lfortran_cpp_str_compare(" + lhs + ", " + rhs + ") " + op + " 0";
        }
        return BaseCCPPVisitor<ASRToCPPVisitor>::select_case_compare(lhs, op, rhs, t);
    }

    // Format a Fortran character length expression for std::string(n, ' ') /
    // resize(n, ' '). Fortran treats negative lengths as 0 (F2018 7.4.4.1),
    // whereas std::string's unsigned size_type would wrap and throw.
    std::string format_string_length(ASR::expr_t *len_expr) {
        int64_t const_len = 0;
        ASR::expr_t *len_val = ASRUtils::expr_value(len_expr);
        if (len_val && ASRUtils::extract_value(len_val, const_len)) {
            if (const_len < 0) const_len = 0;
            return std::to_string(const_len);
        }
        this->visit_expr(*len_expr);
        is_string_len_clamp_present = true;
        return "_lfortran_cpp_str_len(" + src + ")";
    }
    void visit_StringItem(const ASR::StringItem_t& x) {
        this->visit_expr(*x.m_idx);
        std::string idx = std::move(src);
        this->visit_expr(*x.m_arg);
        std::string str = std::move(src);
        src = str + "[" + idx + " - 1]";
    }

    void visit_StringLen(const ASR::StringLen_t &x) {
        this->visit_expr(*x.m_arg);
        if (ASRUtils::is_array(ASRUtils::expr_type(x.m_arg))) {
            // All elements have the same length
            src += "->data->operator[](0)";
        } else if (ASR::is_a<ASR::StringConstant_t>(*x.m_arg)) {
            src = "std::string(" + src + ")";
        } else if (last_expr_precedence > 2) {
            src = "(" + src + ")";
        }
        src = src + ".length()";
        last_expr_precedence = 2;
    }

    // Lowers an item of list-directed output to an operand of `<<`.
    // Fortran prints a logical as T or F.
    std::string list_directed_item(ASR::expr_t* item) {
        this->visit_expr(*item);
        ASR::ttype_t* type = ASRUtils::expr_type(item);
        if (ASRUtils::is_logical(*type) && !ASRUtils::is_array(type)) {
            return "((" + src + ") ? \"T\" : \"F\")";
        }
        return src;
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
        //HACKISH way to handle print refactoring (always using stringformat).
        // TODO : Implement stringformat visitor.
        ASR::StringFormat_t* str_fmt;
        size_t n_values = 0;
        std::string sep = "\" \"";
        if(ASR::is_a<ASR::StringFormat_t>(*x.m_text)) {
            str_fmt = ASR::down_cast<ASR::StringFormat_t>(x.m_text);
            if (str_fmt->n_dtio_bindings > 0) {
                throw CodeGenError("user-defined derived-type output is not "
                    "supported by the C++ backend yet", x.base.base.loc);
            }
            n_values = str_fmt->n_args;
        } else if(ASR::is_a<ASR::String_t>(*ASRUtils::expr_type(x.m_text))){
            this->visit_expr(*x.m_text);
            src = "std::cout<< " + src + "<<std::endl;\n";
            return;
        } else {
            throw CodeGenError("print statment supported for stringformat and single character argument",
                x.base.base.loc);
        }
        src = list_directed_output(str_fmt->m_args, n_values, sep, indent);
    }

    // Writes the list-directed output items `args` to std::cout, separated
    // by `sep` (if not empty); the elements of an array are written one by
    // one, separated by spaces.
    std::string list_directed_output(ASR::expr_t **args, size_t n_args,
            const std::string &sep, const std::string &indent) {
        std::string out = indent + "std::cout ";
        for (size_t i=0; i<n_args; i++) {
            ASR::expr_t *arg = args[i];
            if (is_elemental_array_expr(arg)) {
                if (out != indent + "std::cout ") {
                    out += ";\n";
                } else {
                    out.clear();
                }
                out += print_array_elements(arg, "\" \"", indent);
                out += indent + "std::cout ";
            } else {
                out += "<< " + list_directed_item(arg) + " ";
            }
            if (i+1 != n_args && !sep.empty()) {
                out += "<< " + sep + " ";
            }
        }
        out += "<< std::endl;\n";
        return out;
    }

    void visit_FileWrite(const ASR::FileWrite_t &x) {
        std::string indent(indentation_level*indentation_spaces, ' ');
        if (x.n_values == 1 && x.m_values[0] && ASR::is_a<ASR::StringFormat_t>(*x.m_values[0])) {
            ASR::StringFormat_t* str_fmt = ASR::down_cast<ASR::StringFormat_t>(x.m_values[0]);
            if (str_fmt->m_fmt != nullptr) {
                bool is_stdout = (x.m_unit == nullptr);
                if (!is_stdout && ASRUtils::is_integer(*ASRUtils::expr_type(x.m_unit))) {
                    int64_t unit_val = 0;
                    if (ASRUtils::extract_value(x.m_unit, unit_val) && unit_val == 6) {
                        is_stdout = true;
                    }
                }
                if (!is_stdout || x.m_end != nullptr || x.m_iostat != nullptr ||
                        x.m_overloaded != nullptr || x.m_nml != nullptr || !x.m_is_formatted ||
                        x.m_rec != nullptr || x.m_pos != nullptr || x.m_decimal != nullptr ||
                        x.m_id != nullptr || x.m_asynchronous != nullptr) {
                    throw CodeGenError("formatted write with non-stdout unit or I/O specifiers is not "
                        "supported by the C++ backend yet", x.base.base.loc);
                }
                std::string out = emit_formatted_print(*str_fmt, indent);
                src = this->check_tmp_buffer() + out;
                return;
            }
        }
        //HACKISH way to handle print refactoring (always using stringformat).
        // TODO : Implement stringformat visitor.
        ASR::expr_t **values = x.m_values;
        size_t n_values = x.n_values;
        if(x.n_values > 0 && x.m_values[0] && ASR::is_a<ASR::StringFormat_t>(*x.m_values[0])) {
            ASR::StringFormat_t* str_fmt = ASR::down_cast<ASR::StringFormat_t>(x.m_values[0]);
            if (str_fmt->n_dtio_bindings > 0) {
                throw CodeGenError("user-defined derived-type output is not "
                    "supported by the C++ backend yet", x.base.base.loc);
            }
            values = str_fmt->m_args;
            n_values = str_fmt->n_args;
        }
        src = list_directed_output(values, n_values, "", indent);
    }

    /*
        Checks that `target`, a character specifier of inquire (named by
        `subject` in the message), is a `std::string` lvalue that the shared
        visitor of INQUIRE can bind a reference to. A substring, for one, is
        lowered to a temporary.
    */
    void check_character_target(ASR::expr_t* target, const std::string &subject) {
        if (!ASR::is_a<ASR::Var_t>(*target) && !ASR::is_a<ASR::ArrayItem_t>(*target)
                && !ASR::is_a<ASR::StructInstanceMember_t>(*target)) {
            throw CodeGenError("only a character variable, array element or "
                "structure component is supported as " + subject
                + " by the C++ backend yet", target->base.loc);
        }
    }

    void visit_FileRead(const ASR::FileRead_t &x) {
        std::string indent(indentation_level*indentation_spaces, ' ');
        std::string out = indent + "// FIXME: READ: std::cout ";
        for (size_t i=0; i<x.n_values; i++) {
            this->visit_expr(*x.m_values[i]);
            out += "<< " + src + " ";
        }
        out += "<< std::endl;\n";
        src = out;
    }

    void visit_DoConcurrentLoop(const ASR::DoConcurrentLoop_t &x) {
        // A RangePolicy runs one index with unit step; any other DO
        // CONCURRENT runs as nested loops.
        int64_t step = 0;
        if (x.n_head != 1 || !ASRUtils::extract_value(
                ASRUtils::expr_value(x.m_head[0].m_increment), step)
                || step != 1) {
            BaseCCPPVisitor<ASRToCPPVisitor>::visit_DoConcurrentLoop(x);
            return;
        }
        std::string indent(indentation_level*indentation_spaces, ' ');
        std::string out = indent + "Kokkos::parallel_for(";
        out += "Kokkos::RangePolicy<Kokkos::DefaultExecutionSpace>(";
        visit_expr(*x.m_head[0].m_start);
        out += src + ", ";
        visit_expr(*x.m_head[0].m_end);
        out += src + "+1)";
        ASR::Variable_t *loop_var = ASRUtils::EXPR2VAR(x.m_head[0].m_v);
        sym_info[get_hash((ASR::asr_t*) loop_var)].needs_declaration = false;
        out += ", KOKKOS_LAMBDA(const long " + std::string(loop_var->m_name)
                + ") {\n";
        indentation_level += 1;
        // A CYCLE ends the call of the lambda for this iteration.
        construct_frames.push_back({nullptr, true, false, "", ""});
        construct_frames.back().is_lambda = true;
        for (size_t i=0; i<x.n_body; i++) {
            this->visit_stmt(*x.m_body[i]);
            out += src;
        }
        construct_frames.pop_back();
        out += indent + "});\n";
        indentation_level -= 1;
        src = out;
    }

    void visit_ArrayItem(const ASR::ArrayItem_t &x) {
        this->visit_expr(*x.m_v);
        std::string array = src;
        std::vector<std::string> zero_indices;
        zero_indices.reserve(x.n_args);
        for (size_t i = 0; i < x.n_args; i++) {
            if (x.m_args[i].m_right) {
                this->visit_expr(*x.m_args[i].m_right);
                if (last_expr_precedence > 6) {
                    src = "(" + src + ")";
                }
            } else {
                src = "/* FIXME right index */";
            }
            zero_indices.push_back(src + " - " + array + "->dims["
                + std::to_string(i) + "].lower_bound");
        }
        src = array + "->data->operator[]("
            + linear_array_index(array, zero_indices) + ")";
        last_expr_precedence = 2;
    }

};

Result<std::string> asr_to_cpp(Allocator &al, ASR::TranslationUnit_t &asr,
    diag::Diagnostics &diagnostics, CompilerOptions &co,
    int64_t default_lower_bound)
{
    co.po.always_run = true;
    pass_replace_init_expr(al, asr, co.po);
    pass_global_init(al, asr, co.po);
    pass_global_init_wire(al, asr, co.po);
    co.po.forall_automatic_arrays = true;
    pass_replace_for_all(al, asr, co.po);
    pass_unused_functions(al, asr, co.po);
    // Internal procedures reach the variables of their host through a
    // frame, which the visitor lowers.
    pass_nested_vars(al, asr, co.po);
    ASRToCPPVisitor v(diagnostics, co, default_lower_bound);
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
