#include <libasr/asr.h>
#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/replace_print_arr.h>


namespace LCompilers {

using ASR::down_cast;
using ASR::is_a;

/*
This ASR pass replaces array slice with do loops and array expression assignments.
The function `pass_replace_print_arr` transforms the ASR tree in-place.

Converts:

    print*, y(1:3)

to:

    do i = 1, 3
        print *, y(i)
    end do


Converts:
    a: not_array
    b: array
    c: not_array
    d: not_array
    print *, a, b(1:10), c, d

to:
    print *, a
    do i = 1, 10
        print *, b(i)
    end do
    print *, c, d
*/

class PrintArrVisitor : public PassUtils::PassVisitor<PrintArrVisitor>
{
private:
    std::string rl_path;
    const LCompilers::PassOptions& pass_options;
public:
    int get_index_kind() const {
        return pass_options.descriptor_index_64 ? 8 : 4;
    }

    PrintArrVisitor(Allocator &al, const std::string &rl_path_,
                    const LCompilers::PassOptions& pass_options_) : PassVisitor(al, nullptr),
    rl_path(rl_path_), pass_options(pass_options_) {
        pass_result.reserve(al, 1);

    }

    ASR::stmt_t* print_array_using_doloop(ASR::expr_t *arr_expr, ASR::StringFormat_t* format, const Location &loc) {
        int n_dims = PassUtils::get_rank(arr_expr);
        Vec<ASR::expr_t*> idx_vars;
        PassUtils::create_idx_vars(idx_vars, n_dims, loc, al, current_scope);
        ASR::stmt_t* doloop = nullptr;
        ASR::ttype_t *str_type_len_2 = ASRUtils::TYPE(ASR::make_String_t(
            al, loc, 1, 
            ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0,
                ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
            ASR::string_length_kindType::ExpressionLength,
            ASR::string_physical_typeType::DescriptorString));
        ASR::expr_t *empty_space = ASRUtils::EXPR(ASR::make_StringConstant_t(
            al, loc, s2c(al, ""), str_type_len_2));
        ASR::stmt_t* empty_print_endl = ASRUtils::STMT(ASR::make_Print_t(al, loc, empty_space));
        for( int i = n_dims - 1; i >= 0; i-- ) {
            ASR::do_loop_head_t head;
            head.m_v = idx_vars[i];
            head.m_start = PassUtils::get_bound(arr_expr, i + 1, "lbound", al, get_index_kind());
            head.m_end = PassUtils::get_bound(arr_expr, i + 1, "ubound", al, get_index_kind());
            head.m_increment = nullptr;
            head.loc = head.m_v->base.loc;
            Vec<ASR::stmt_t*> doloop_body;
            doloop_body.reserve(al, 1);
            if( doloop == nullptr ) {
                ASR::expr_t* ref = PassUtils::create_array_ref(arr_expr, idx_vars, al, current_scope);
                Vec<ASR::expr_t*> print_args;
                print_args.reserve(al, 1);
                print_args.push_back(al, ref);
                ASR::stmt_t* print_stmt = nullptr;
                if (format != nullptr) {
                    ASR::expr_t* string_format = ASRUtils::EXPR(ASRUtils::make_StringFormat_t_util(al, format->base.base.loc,
                    format->m_fmt, print_args.p, print_args.size(), format->m_kind,
                    format->m_dtio_bindings, format->n_dtio_bindings, format->m_dtio_unit,
                    format->m_type, format->m_value));
                    Vec<ASR::expr_t*> format_args;
                    format_args.reserve(al, 1);
                    format_args.push_back(al, string_format);
                    print_stmt = ASRUtils::STMT(ASRUtils::make_print_t_util(al, loc,
                        format_args.p, format_args.size()));
                } else if (ASR::is_a<ASR::String_t>(*ASRUtils::type_get_past_allocatable(ASRUtils::type_get_past_array(ASRUtils::expr_type(print_args[0]))))) {
                    print_stmt = ASRUtils::STMT(ASRUtils::make_print_t_util(al, loc,
                        print_args.p, print_args.size()));
                } else {
                    print_stmt = ASRUtils::STMT(ASRUtils::make_print_t_util(al, loc,
                        print_args.p, print_args.size()));
                }
                doloop_body.push_back(al, print_stmt);
            } else {
                doloop_body.push_back(al, doloop);
                doloop_body.push_back(al, empty_print_endl);
            }
            doloop = ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, loc, nullptr, head, doloop_body.p, doloop_body.size(), nullptr, 0));
        }
        return doloop;
    }

    void print_fixed_sized_array_helper(ASR::expr_t *arr_expr, std::vector<ASR::expr_t*> &print_body,
                                        const Location &loc, std::vector<ASR::expr_t*> &current_indices,
                                        int dim_index, int n_dims, ASR::dimension_t* m_dims,
                                        Allocator &al_, SymbolTable *current_scope_) {
        int index_kind = get_index_kind();
        ASR::ttype_t *index_type = ASRUtils::TYPE(ASR::make_Integer_t(al_, loc, index_kind));
        ASR::expr_t* one = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al_, loc, 1, index_type));

        int64_t m_dim_length = 0;
        if (!ASRUtils::extract_int64_from_constant(m_dims[dim_index].m_length, m_dim_length)) {
            LCOMPILERS_ASSERT(false);
        }

        for (int i = 0; i < m_dim_length; i++) {
            if (dim_index == 0) {
                Vec<ASR::expr_t*> indices;
                indices.reserve(al_, n_dims);
                for (int j = 0; j < n_dims; j++) {
                    indices.push_back(al_, current_indices[j]);
                }

                ASR::expr_t* ref = PassUtils::create_array_ref(arr_expr, indices, al_, current_scope_);
                print_body.push_back(ref);
            } else {
                print_fixed_sized_array_helper(arr_expr, print_body, loc, current_indices,
                                                dim_index - 1, n_dims, m_dims, al_, current_scope_);
            }

            current_indices[dim_index] = ASRUtils::EXPR(ASR::make_IntegerBinOp_t(
                al_, loc, current_indices[dim_index], ASR::binopType::Add, one, index_type, nullptr));
        }
        current_indices[dim_index] = PassUtils::get_bound(arr_expr, dim_index + 1, "lbound", al_, index_kind);
    }

    void print_fixed_sized_array(ASR::expr_t *arr_expr, std::vector<ASR::expr_t*> &print_body, const Location &loc) {
        ASR::dimension_t* m_dims;
        int n_dims = checked_integer_cast<int>(ASRUtils::extract_dimensions_from_ttype(ASRUtils::expr_type(arr_expr), m_dims));
        int index_kind = get_index_kind();

        std::vector<ASR::expr_t*> current_indices(n_dims);
        for (int i = 0; i < n_dims; i++) {
            current_indices[i] = PassUtils::get_bound(arr_expr, i + 1, "lbound", al, index_kind);
        }

        print_fixed_sized_array_helper(arr_expr, print_body, loc, current_indices, n_dims - 1, n_dims, m_dims, al, current_scope);
    }

    ASR::stmt_t* create_formatstmt(std::vector<ASR::expr_t*> &print_body, ASR::StringFormat_t* format, const Location &loc, ASR::stmtType _type,
        ASR::expr_t* unit = nullptr, ASR::expr_t* separator = nullptr, ASR::expr_t* end = nullptr, ASR::stmt_t* overloaded = nullptr) {
        Vec<ASR::expr_t*> body;
        body.reserve(al, print_body.size());
        for (size_t j=0; j<print_body.size(); j++) {
            body.push_back(al, print_body[j]);
        }
        ASR::expr_t* string_format = ASRUtils::EXPR(ASRUtils::make_StringFormat_t_util(al, format->base.base.loc,
        format->m_fmt, body.p, body.size(), format->m_kind,
        format->m_dtio_bindings, format->n_dtio_bindings, format->m_dtio_unit,
        format->m_type, nullptr));
        Vec<ASR::expr_t*> print_args;
        print_args.reserve(al, 1);
        print_args.push_back(al, string_format);
        ASR::stmt_t* statement = nullptr;
        if (_type == ASR::stmtType::Print) {
            statement = ASRUtils::STMT(ASRUtils::make_print_t_util(al, loc,
                print_args.p, print_args.size()));
        } else if (_type == ASR::stmtType::FileWrite) {
            statement = ASRUtils::STMT(ASR::make_FileWrite_t(al, loc, 0, unit,
                nullptr, nullptr, nullptr, print_args.p, print_args.size(), separator, end, overloaded, true, nullptr, nullptr, nullptr, nullptr, nullptr, nullptr));
        }
        print_body.clear();
        return statement;
    }

    void expand_implied_do_loop(ASR::ImpliedDoLoop_t* idl, std::vector<ASR::expr_t*>& print_body, const Location& loc) {
        class ReplaceLoopVar : public ASR::BaseExprReplacer<ReplaceLoopVar> {
        public:
            Allocator& al;
            ASR::symbol_t* loop_var_sym;
            ASR::expr_t* current_value;

            ReplaceLoopVar(Allocator& al_, ASR::symbol_t* loop_var_sym_, ASR::expr_t* current_value_)
                : al(al_), loop_var_sym(loop_var_sym_), current_value(current_value_) {}

            void replace_Var(ASR::Var_t* x) {
                if (x->m_v == loop_var_sym) {
                    *current_expr = current_value;
                }
            }
        };
        ASR::Var_t* loop_var = ASR::down_cast<ASR::Var_t>(idl->m_var);
        ASR::symbol_t* loop_var_sym = loop_var->m_v;
        ASR::expr_t* start_value = ASRUtils::expr_value(idl->m_start);
        if (start_value == nullptr) start_value = idl->m_start;
        ASR::expr_t* end_value = ASRUtils::expr_value(idl->m_end);
        if (end_value == nullptr) end_value = idl->m_end;
        bool is_constant_loop = ASR::is_a<ASR::IntegerConstant_t>(*start_value) &&
                                ASR::is_a<ASR::IntegerConstant_t>(*end_value);
        
        if (idl->m_increment != nullptr) {
            ASR::expr_t* inc_value = ASRUtils::expr_value(idl->m_increment);
            if (inc_value == nullptr) inc_value = idl->m_increment;
            is_constant_loop = is_constant_loop && ASR::is_a<ASR::IntegerConstant_t>(*inc_value);
        }
        
        if (!is_constant_loop) {
            print_body.push_back((ASR::expr_t*)idl);
            return;
        }
        
        int64_t start_val = 0, end_val = 0, inc_val = 1;
        if (!ASRUtils::extract_int64_from_constant(start_value, start_val) ||
                !ASRUtils::extract_int64_from_constant(end_value, end_val)) {
            print_body.push_back((ASR::expr_t*)idl);
            return;
        }
        
        if (idl->m_increment != nullptr) {
            ASR::expr_t* inc_value = ASRUtils::expr_value(idl->m_increment);
            if (inc_value == nullptr) inc_value = idl->m_increment;
            if (!ASRUtils::extract_int64_from_constant(inc_value, inc_val)) {
                print_body.push_back((ASR::expr_t*)idl);
                return;
            }
        }

        ASR::ttype_t* int_type = ASRUtils::expr_type(idl->m_start);
        for (int64_t iter_val = start_val; iter_val <= end_val; iter_val += inc_val) {
            ASR::expr_t* iter_const = ASRUtils::make_IntegerConstant_util(
                al, loc, iter_val, int_type);
            
            for (size_t j = 0; j < idl->n_values; j++) {
                ASR::expr_t* value_expr = idl->m_values[j];
                
                if (ASR::is_a<ASR::ImpliedDoLoop_t>(*value_expr)) {
                    ASRUtils::ExprStmtDuplicator duplicator(al);
                    ASR::ImpliedDoLoop_t* nested_idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(
                        duplicator.duplicate_expr(value_expr));
                    
                    ReplaceLoopVar replacer(al, loop_var_sym, iter_const);
                    replacer.current_expr = &nested_idl->m_start;
                    replacer.replace_expr(nested_idl->m_start);
                    replacer.current_expr = &nested_idl->m_end;
                    replacer.replace_expr(nested_idl->m_end);
                    if (nested_idl->m_increment) {
                        replacer.current_expr = &nested_idl->m_increment;
                        replacer.replace_expr(nested_idl->m_increment);
                    }
                    
                    expand_implied_do_loop(nested_idl, print_body, loc);
                } else {
                    ASRUtils::ExprStmtDuplicator duplicator(al);
                    ASR::expr_t* expanded_expr = duplicator.duplicate_expr(value_expr);
                    
                    ReplaceLoopVar replacer(al, loop_var_sym, iter_const);
                    replacer.current_expr = &expanded_expr;
                    replacer.replace_expr(expanded_expr);
                    
                    print_body.push_back(expanded_expr);
                }
            }
        }
    }

    void visit_Print(const ASR::Print_t& x) {
        LCOMPILERS_ASSERT(ASR::is_a<ASR::String_t>(*ASRUtils::extract_type(ASRUtils::expr_type(x.m_text))));
        if (ASR::is_a<ASR::StringFormat_t>(*x.m_text)) {
            std::vector<ASR::expr_t*> print_body;
            ASR::stmt_t* empty_print_endl;
            ASR::stmt_t* print_stmt;
            ASR::ttype_t *str_type_len_2 = ASRUtils::TYPE(ASR::make_String_t(
            al, x.base.base.loc, 1, 
            ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, x.base.base.loc, 0,
                ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc, 4)))),
            ASR::string_length_kindType::ExpressionLength,
            ASR::string_physical_typeType::DescriptorString));
            ASR::expr_t *empty_space = ASRUtils::EXPR(ASR::make_StringConstant_t(
            al, x.base.base.loc, s2c(al, ""), str_type_len_2));
            empty_print_endl = ASRUtils::STMT(ASR::make_Print_t(al, x.base.base.loc, empty_space));
            ASR::StringFormat_t* format = ASR::down_cast<ASR::StringFormat_t>(x.m_text);
            if (format->n_args == 0) {
                remove_original_stmt = false;
                return;
            }
            for (size_t i=0; i<format->n_args; i++) {
                if (ASR::is_a<ASR::ImpliedDoLoop_t>(*format->m_args[i])) {
                    ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(format->m_args[i]);
                    expand_implied_do_loop(idl, print_body, x.base.base.loc);
                } else if (PassUtils::is_array(format->m_args[i])) {
                    if (ASRUtils::is_fixed_size_array(ASRUtils::expr_type(format->m_args[i]))) {
                        print_fixed_sized_array(format->m_args[i], print_body, x.base.base.loc);
                    } else {
                        if (print_body.size() > 0) {
                            print_stmt = create_formatstmt(print_body, format, x.base.base.loc, ASR::stmtType::Print);
                            pass_result.push_back(al, print_stmt);
                        }
                        print_stmt = print_array_using_doloop(format->m_args[i],format, x.base.base.loc);
                        pass_result.push_back(al, print_stmt);
                        pass_result.push_back(al, empty_print_endl);
                    }
                } else {
                    print_body.push_back(format->m_args[i]);
                }
            }
            if (print_body.size() > 0) {
                print_stmt = create_formatstmt(print_body, format, x.base.base.loc, ASR::stmtType::Print);
                pass_result.push_back(al, print_stmt);
            }
            remove_original_stmt = true;
            return;
        } else {
            remove_original_stmt = false;
        }
    }

    ASR::stmt_t* write_array_using_doloop(ASR::expr_t *arr_expr, ASR::StringFormat_t* format, ASR::expr_t* unit, const Location &loc) {
        int n_dims = PassUtils::get_rank(arr_expr);
        Vec<ASR::expr_t*> idx_vars;
        PassUtils::create_idx_vars(idx_vars, n_dims, loc, al, current_scope);
        ASR::stmt_t* doloop = nullptr;
        ASR::ttype_t *str_type_len = ASRUtils::TYPE(ASR::make_String_t(
            al, loc, 1, 
            ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0,
                ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
            ASR::string_length_kindType::ExpressionLength,
            ASR::string_physical_typeType::DescriptorString));
        ASR::expr_t *empty_space = ASRUtils::EXPR(ASR::make_StringConstant_t(
            al, loc, s2c(al, ""), str_type_len));
        ASR::stmt_t* empty_file_write_endl = ASRUtils::STMT(ASR::make_FileWrite_t(al, loc,
                0, unit, nullptr, nullptr, nullptr, nullptr, 0, nullptr, nullptr, nullptr, true, nullptr, nullptr, nullptr, nullptr, nullptr, nullptr));
        for( int i = n_dims - 1; i >= 0; i-- ) {
            ASR::do_loop_head_t head;
            head.m_v = idx_vars[i];
            head.m_start = PassUtils::get_bound(arr_expr, i + 1, "lbound", al, get_index_kind());
            head.m_end = PassUtils::get_bound(arr_expr, i + 1, "ubound", al, get_index_kind());
            head.m_increment = nullptr;
            head.loc = head.m_v->base.loc;
            Vec<ASR::stmt_t*> doloop_body;
            doloop_body.reserve(al, 1);
            if( doloop == nullptr ) {
                ASR::expr_t* ref = PassUtils::create_array_ref(arr_expr, idx_vars, al, current_scope);
                Vec<ASR::expr_t*> print_args;
                print_args.reserve(al, 1);
                print_args.push_back(al, ref);
                ASR::stmt_t* write_stmt = nullptr;
                if (format != nullptr) {
                    ASR::expr_t* string_format = ASRUtils::EXPR(ASRUtils::make_StringFormat_t_util(al, format->base.base.loc,
                    format->m_fmt, print_args.p, print_args.size(), format->m_kind,
                    format->m_dtio_bindings, format->n_dtio_bindings, format->m_dtio_unit,
                    format->m_type, format->m_value));
                    Vec<ASR::expr_t*> format_args;
                    format_args.reserve(al, 1);
                    format_args.push_back(al, string_format);
                    write_stmt = ASRUtils::STMT(ASR::make_FileWrite_t(
                        al, loc, i, unit, nullptr, nullptr, nullptr,
                        format_args.p, format_args.size(), nullptr, empty_space, nullptr, true, nullptr, nullptr, nullptr, nullptr, nullptr, nullptr));
                } else {
                    write_stmt = ASRUtils::STMT(ASR::make_FileWrite_t(
                        al, loc, i, unit, nullptr, nullptr, nullptr,
                        print_args.p, print_args.size(), nullptr, nullptr, nullptr, true, nullptr, nullptr, nullptr, nullptr, nullptr, nullptr));
                }
                doloop_body.push_back(al, write_stmt);
            } else {
                doloop_body.push_back(al, doloop);
                doloop_body.push_back(al, empty_file_write_endl);
            }
            doloop = ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(al, loc, nullptr, head, doloop_body.p, doloop_body.size(), nullptr, 0));
        }
        return doloop;
    }

    void print_args_apart_from_arrays(std::vector<ASR::expr_t*> &write_body, const ASR::FileWrite_t& x) {
        Vec<ASR::expr_t*> body;
        body.from_pointer_n_copy(al, write_body.data(), write_body.size());
        ASR::stmt_t* write_stmt = ASRUtils::STMT(ASR::make_FileWrite_t(
            al, x.base.base.loc, x.m_label, x.m_unit, x.m_iomsg,
            x.m_iostat, x.m_id, body.p, body.size(), x.m_separator, x.m_end, x.m_overloaded, true, nullptr, nullptr, x.m_pos, nullptr, x.m_decimal, x.m_delim));
        pass_result.push_back(al, write_stmt);
        write_body.clear();
    }

    // TODO :: CREATE write visitor to loop on arrays of type `structType` only,
    // otherwise arrays are handled by backend.

    // void visit_FileWrite(const ASR::FileWrite_t& x) {
    //     if (x.m_unit && ASRUtils::is_character(*ASRUtils::expr_type(x.m_unit))) {
    //         // Skip for character write
    //         return;
    //     }
    //     std::vector<ASR::expr_t*> write_body;
    //     ASR::stmt_t* write_stmt;
    //     ASR::stmt_t* empty_file_write_endl = ASRUtils::STMT(ASR::make_FileWrite_t(al, x.base.base.loc,
    //         x.m_label, x.m_unit, nullptr, nullptr, nullptr, nullptr, 0, nullptr, nullptr, nullptr));
    //     if(x.m_values && x.m_values[0] != nullptr && ASR::is_a<ASR::StringFormat_t>(*x.m_values[0])){
    //         ASR::StringFormat_t* format = ASR::down_cast<ASR::StringFormat_t>(x.m_values[0]);
    //         for (size_t i=0; i<format->n_args; i++) {
    //             if (PassUtils::is_array(format->m_args[i])) {
    //                 if (ASRUtils::is_fixed_size_array(ASRUtils::expr_type(format->m_args[i]))) {
    //                     print_fixed_sized_array(format->m_args[i], write_body, x.base.base.loc);
    //                 } else {
    //                     if (write_body.size() > 0) {
    //                         write_stmt = create_formatstmt(write_body, format,
    //                             x.base.base.loc, ASR::stmtType::FileWrite, x.m_unit, x.m_separator,
    //                             x.m_end, x.m_overloaded);
    //                         pass_result.push_back(al, write_stmt);
    //                     }
    //                     write_stmt = write_array_using_doloop(format->m_args[i], format, x.m_unit, x.base.base.loc);
    //                     pass_result.push_back(al, write_stmt);
    //                     pass_result.push_back(al, empty_file_write_endl);
    //                 }
    //             } else {
    //                 write_body.push_back(format->m_args[i]);
    //             }
    //         }
    //         if (write_body.size() > 0) {
    //             write_stmt = create_formatstmt(write_body, format, x.base.base.loc,
    //                 ASR::stmtType::FileWrite, x.m_unit, x.m_separator,
    //                 x.m_end, x.m_overloaded);
    //             pass_result.push_back(al, write_stmt);
    //         }
    //         return;
    //     }
    //     for (size_t i=0; i<x.n_values; i++) {
    //         // DIVERGENCE between LFortran and LPython
    //         // If a pointer array variable is provided
    //         // then it will be printed as a normal array.
    //         if (PassUtils::is_array(x.m_values[i])) {
    //             if (write_body.size() > 0) {
    //                 print_args_apart_from_arrays(write_body, x);
    //                 pass_result.push_back(al, empty_file_write_endl);
    //             }
    //             write_stmt = write_array_using_doloop(x.m_values[i], nullptr, x.m_unit, x.base.base.loc);
    //             pass_result.push_back(al, write_stmt);
    //             pass_result.push_back(al, empty_file_write_endl);
    //         } else {
    //             write_body.push_back(x.m_values[i]);
    //         }
    //     }
    //     if (write_body.size() > 0) {
    //         print_args_apart_from_arrays(write_body, x);
    //     }
    // }

};

void pass_replace_print_arr(Allocator &al, ASR::TranslationUnit_t &unit,
                            const LCompilers::PassOptions& pass_options) {
    std::string rl_path = pass_options.runtime_library_dir;
    PrintArrVisitor v(al, rl_path, pass_options);
    v.visit_TranslationUnit(unit);
}


} // namespace LCompilers
