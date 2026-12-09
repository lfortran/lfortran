#include <memory>

#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/codegen/asr_to_cpp.h>
#include <libasr/codegen/asr_to_c_cpp.h>
#include <libasr/codegen/c_utils.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/string_utils.h>
#include <libasr/pass/unused_functions.h>
#include <libasr/pass/nested_vars.h>


namespace LCompilers {

std::string format_type(const std::string &dims, const std::string &type,
        const std::string &name, bool use_ref, bool dummy, bool use_kokko=true,
        std::string kokko_ref="&", bool use_name=false, size_t size=0)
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
                   if( size > 0 ) {
                    fmt += ", " + std::to_string(size);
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

    // While an elemental array expression is lowered one element at a
    // time, the C++ expression of the linear (column-major) index of that
    // element; empty otherwise.
    std::string array_element_index;
    // The temporary arrays that the statement being visited needs before it.
    std::string array_temporaries;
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
                                  use_ref, dummy, true, "", true, size) + ";\n" + indent;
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
        if (!ASR::is_a<ASR::Var_t>(*actual)
                || !ASR::is_a<ASR::Function_t>(
                    *ASRUtils::symbol_get_past_external(
                        ASR::down_cast<ASR::Var_t>(actual)->m_v))
                || !ASR::is_a<ASR::Var_t>(*dummy)) {
            return value;
        }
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
                size_t size;
                extract_dimensions(v.m_type)
                dims = convert_dims(n_dims, m_dims, size);
                sub = format_type(dims, "bool", v.m_name, use_ref, dummy);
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
            if (dims.size() == 0 && v.m_storage == ASR::storage_typeType::Save && use_static) {
                sub = "static " + sub;
            }
            if (dims.size() == 0 && v.m_symbolic_value) {
                this->visit_expr(*v.m_symbolic_value);
                std::string init = src;
                sub += "=" + init;
            }
        }
        return sub;
    }


    void visit_TranslationUnit(const ASR::TranslationUnit_t &x) {
        global_scope = x.m_symtab;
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
            || ASRUtils::is_complex(*element);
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

    // Whether `x` is an array expression whose elements can be computed one
    // at a time from the elements of whole arrays and broadcast scalars.
    bool is_elemental_array_expr(ASR::expr_t *x) {
        if (!is_descriptor_array(ASRUtils::expr_type(x))) {
            return false;
        }
        if (compiler_options.po.fast && !ASR::is_a<ASR::ArrayBroadcast_t>(*x)
                && !ASR::is_a<ASR::ArrayPhysicalCast_t>(*x)
                && !ASR::is_a<ASR::ArrayConstant_t>(*x)
                && !ASR::is_a<ASR::ArrayConstructor_t>(*x)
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

    // A whole array that the elemental array expression `x` refers to.
    ASR::expr_t *find_array_variable(ASR::expr_t *x) {
        if (!ASRUtils::is_array(ASRUtils::expr_type(x))) {
            return nullptr;
        }
        switch (x->type) {
            case ASR::exprType::Var:
                return x;
            case ASR::exprType::ArrayPhysicalCast: {
                ASR::ArrayPhysicalCast_t *cast = ASR::down_cast<ASR::ArrayPhysicalCast_t>(x);
                return cast->m_new != ASR::array_physical_typeType::SIMDArray
                    ? find_array_variable(cast->m_arg) : nullptr;
            }
            case ASR::exprType::IntegerBinOp: {
                ASR::IntegerBinOp_t *op = ASR::down_cast<ASR::IntegerBinOp_t>(x);
                ASR::expr_t *left = find_array_variable(op->m_left);
                return left ? left : find_array_variable(op->m_right);
            }
            case ASR::exprType::RealBinOp: {
                ASR::RealBinOp_t *op = ASR::down_cast<ASR::RealBinOp_t>(x);
                ASR::expr_t *left = find_array_variable(op->m_left);
                return left ? left : find_array_variable(op->m_right);
            }
            case ASR::exprType::ComplexBinOp: {
                ASR::ComplexBinOp_t *op = ASR::down_cast<ASR::ComplexBinOp_t>(x);
                ASR::expr_t *left = find_array_variable(op->m_left);
                return left ? left : find_array_variable(op->m_right);
            }
            case ASR::exprType::IntegerUnaryMinus:
                return find_array_variable(
                    ASR::down_cast<ASR::IntegerUnaryMinus_t>(x)->m_arg);
            case ASR::exprType::RealUnaryMinus:
                return find_array_variable(
                    ASR::down_cast<ASR::RealUnaryMinus_t>(x)->m_arg);
            case ASR::exprType::ComplexUnaryMinus:
                return find_array_variable(
                    ASR::down_cast<ASR::ComplexUnaryMinus_t>(x)->m_arg);
            case ASR::exprType::Cast:
                return find_array_variable(ASR::down_cast<ASR::Cast_t>(x)->m_arg);
            default:
                return nullptr;
        }
    }

    // The extents of the elemental array expression `x`: the constant ones
    // of its type, otherwise those of a whole array that it refers to.
    std::vector<std::string> elemental_extents(ASR::expr_t *x) {
        ASR::dimension_t *m_dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(
            ASRUtils::expr_type(x), m_dims);
        ASR::expr_t *array = find_array_variable(x);
        std::string array_name;
        if (array) {
            visit_expr(*array);
            array_name = src;
        }
        std::vector<std::string> extents;
        for (size_t i = 0; i < n_dims; i++) {
            int64_t length = 0;
            if (m_dims[i].m_length && ASRUtils::extract_value(
                    ASRUtils::expr_value(m_dims[i].m_length), length)) {
                extents.push_back(std::to_string(length));
            } else if (array) {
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
        std::string out;
        for (size_t i = 0; i < factors.size(); i++) {
            if (i > 0) out += "*";
            out += factors[i];
        }
        return out;
    }

    // The C++ expression of the element of the elemental array expression
    // `x` at the linear index `index`.
    std::string array_element(ASR::expr_t *x, const std::string &index) {
        std::string saved_index = array_element_index;
        array_element_index = index;
        visit_expr(*x);
        array_element_index = saved_index;
        return src;
    }

    // Lowers the elemental array expression `x` to a temporary array that
    // the current statement declares and fills before it, and returns it.
    std::string array_temporary(ASR::expr_t *x) {
        std::string indent(indentation_level*indentation_spaces, ' ');
        ASR::ttype_t *type = ASRUtils::expr_type(x);
        std::string type_name, encoded_type_name;
        bool ok = cpp_numeric_element_type(type, type_name, encoded_type_name);
        LCOMPILERS_ASSERT(ok);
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

    // A loop that assigns the elements of the elemental array expression `x`
    // to those of the array descriptor `target`.
    std::string assign_array_elements(const std::string &target, ASR::expr_t *x,
            const std::vector<std::string> &extents, const std::string &indent) {
        std::string i = new_array_name("i");
        return indent + "for (int64_t " + i + " = 0; " + i + " < "
            + product(extents) + "; " + i + "++) {\n"
            + indent + std::string(indentation_spaces, ' ') + target
            + "->data->operator[](" + i + ") = " + array_element(x, i) + ";\n"
            + indent + "}\n";
    }

    // A loop that prints the elements of the elemental array expression `x`,
    // separated by `sep`.
    std::string print_array_elements(ASR::expr_t *x, const std::string &sep,
            const std::string &indent) {
        std::string i = new_array_name("i");
        std::string size;
        std::string elem;
        if (is_array_value(x)) {
            visit_expr(*x);
            std::string arr = src;
            size = arr + "->dims[0].length";
            elem = arr + "->data->operator[](" + i + ")";
        } else {
            size = product(elemental_extents(x));
            elem = array_element(x, i);
        }
        std::string indent1 = indent + std::string(indentation_spaces, ' ');
        return indent + "for (int64_t " + i + " = 0; " + i + " < " + size
            + "; " + i + "++) {\n"
            + indent1 + "std::cout << " + elem + ";\n"
            + indent1 + "if (" + i + " + 1 < " + size + ") std::cout << "
            + sep + ";\n"
            + indent + "}\n";
    }

    void visit_expr(const ASR::expr_t &x) {
        ASR::expr_t *e = const_cast<ASR::expr_t*>(&x);
        bool is_array = ASRUtils::is_array(ASRUtils::expr_type(e));
        if (!array_element_index.empty()) {
            if (!is_array) {
                // A scalar is the same for every element.
                std::string saved_index = std::move(array_element_index);
                array_element_index.clear();
                BaseCCPPVisitor<ASRToCPPVisitor>::visit_expr(x);
                array_element_index = std::move(saved_index);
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
                std::string index = std::move(array_element_index);
                array_element_index.clear();
                BaseCCPPVisitor<ASRToCPPVisitor>::visit_expr(x);
                array_element_index = std::move(index);
                src = src + "->data->operator[](" + array_element_index + ")";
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
        if (array_element_index.empty()) {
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
        bracket_open++;
        indentation_level += 1;
        visit_expr(*x.m_test);
        indentation_level -= 1;
        std::string cond = src;
        bracket_open--;
        std::string cond_temporaries = std::move(array_temporaries);
        array_temporaries = std::move(saved_temporaries);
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

    void visit_stmt(const ASR::stmt_t &x) {
        std::string saved_temporaries = std::move(array_temporaries);
        array_temporaries.clear();
        BaseCCPPVisitor<ASRToCPPVisitor>::visit_stmt(x);
        if (!array_temporaries.empty()) {
            if (ASR::is_a<ASR::WhileLoop_t>(x)) {
                throw CodeGenError("an array expression in a DO WHILE "
                    "condition is not supported by the C++ backend yet",
                    x.base.loc);
            }
            // The block scopes the temporaries to the statement.
            std::string indent(indentation_level*indentation_spaces, ' ');
            src = indent + "{\n" + array_temporaries + src + indent + "}\n";
        }
        array_temporaries = std::move(saved_temporaries);
    }

    void visit_Assignment(const ASR::Assignment_t &x) {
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
            src = assign_array_elements(target, x.m_value, extents, indent);
            return;
        }
        if (ASRUtils::is_array(ASRUtils::expr_type(x.m_target))
                && !is_whole_array_var(x.m_value)
                && is_elemental_array_expr(x.m_value)) {
            throw CodeGenError("assigning an array expression to this "
                "array is not supported by the C++ backend yet",
                x.base.base.loc);
        }
        BaseCCPPVisitor<ASRToCPPVisitor>::visit_Assignment(x);
    }

    // The C++ type of the elements of the array value of type `type`, and
    // the code of that type in the names of array descriptors.
    void array_value_element_type(ASR::ttype_t *type, const Location &loc,
            std::string &type_name, std::string &encoded_type_name) {
        if (!cpp_numeric_element_type(type, type_name, encoded_type_name)) {
            ASR::ttype_t *t = ASRUtils::type_get_past_array(type);
            std::string name = ASRUtils::is_character(*t) ? "character"
                : ASRUtils::type_to_str_fortran_expr(t, nullptr);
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
            const Location &loc, const std::string &init, const std::string &fill) {
        std::string indent(indentation_level * indentation_spaces, ' ');
        std::string type_name, encoded_type_name;
        array_value_element_type(type, loc, type_name, encoded_type_name);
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
        std::string name = new_array_name("array_val");
        std::string init = array_constant_initializer(
            const_cast<ASR::ArrayConstant_t*>(&x));
        src = declare_array_value(name, x.m_type, x.base.base.loc, init, "");
        last_expr_precedence = 2;
    }

    // Writes the expression `x` and returns it; any array temporaries that it
    // uses are declared in `out`, right where `x` is evaluated.
    std::string visit_expr_declaring_values(ASR::expr_t &x, std::string &out) {
        std::string saved_temporaries = std::move(array_temporaries);
        array_temporaries.clear();
        visit_expr(x);
        out += array_temporaries;
        array_temporaries = std::move(saved_temporaries);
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
                out += indent + "for (size_t " + index + " = 0; " + index + " < "
                    + array + "->data->extent(0); " + index + "++) {\n";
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
        src = declare_array_value(name, x.m_type, x.base.base.loc, "", fill);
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
        visit_expr(*x.m_v);
        std::string var_name = src;
        std::string result_type = CUtils::get_c_type_from_ttype_t(x.m_type);
        visit_expr(*x.m_dim);
        std::string dim = var_name + "->dims[" + src + "-1]";
        // A dimension of zero extent has LBOUND 1 and UBOUND 0, whatever its
        // declared bounds; its stored length may be negative.
        std::string empty = "(" + dim + ".length <= 0)";
        if (x.m_bound == ASR::arrayboundType::LBound) {
            src = "((" + result_type + ") (" + empty + " ? 1 : "
                + dim + ".lower_bound))";
        } else {
            src = "((" + result_type + ") (" + empty + " ? 0 : "
                + dim + ".length + " + dim + ".lower_bound - 1))";
        }
        last_expr_precedence = 2;
    }

    void visit_StringConcat(const ASR::StringConcat_t &x) {
        this->visit_expr(*x.m_left);
        std::string left = std::move(src);
        int left_precedence = last_expr_precedence;
        this->visit_expr(*x.m_right);
        std::string right = std::move(src);
        int right_precedence = last_expr_precedence;
        last_expr_precedence = 6;
        if (left_precedence <= last_expr_precedence) {
            src += "std::string(" + left + ")";
        } else {
            src += left;
        }
        src += " + "; // handle only concatenation for now
        if (right_precedence <= last_expr_precedence) {
            src += "std::string(" + right + ")";
        } else {
            src += right;
        }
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
        if (ASR::is_a<ASR::StringConstant_t>(*x.m_arg)) {
            src = "std::string(" + src + ")";
        }
        src = src + ".length()";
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
        std::string out = array;
        ASR::dimension_t* m_dims;
        ASRUtils::extract_dimensions_from_ttype(ASRUtils::expr_type(x.m_v), m_dims);
        out += "->data->operator[](";
        std::string index = "";
        for (size_t i=0; i<x.n_args; i++) {
            std::string current_index = "";
            if (x.m_args[i].m_right) {
                this->visit_expr(*x.m_args[i].m_right);
            } else {
                src = "/* FIXME right index */";
            }
            out += src;
            out += " - " + array + "->dims[" + std::to_string(i) + "].lower_bound";
            if (i < x.n_args - 1) {
                out += ", ";
            }
        }
        out += ")";
        last_expr_precedence = 2;
        src = out;
    }

};

Result<std::string> asr_to_cpp(Allocator &al, ASR::TranslationUnit_t &asr,
    diag::Diagnostics &diagnostics, CompilerOptions &co,
    int64_t default_lower_bound)
{
    co.po.always_run = true;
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
