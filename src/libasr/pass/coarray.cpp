#include <libasr/asr.h>
#include <libasr/asr_builder.h>
#include <libasr/asr_utils.h>
#include <libasr/containers.h>
#include <libasr/pass/replace_coarray.h>
#include <libasr/pass/global_init.h>
#include <libasr/pass/pass_utils.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <libasr/pass/intrinsic_subroutine_registry.h>
#include <libasr/pass/intrinsic_array_function_registry.h>
#include <map>
#include <set>

#ifndef CAF_PRIF_VERSION
#define CAF_PRIF_VERSION 8
#endif

namespace LCompilers {

// PRIFInterface lowers coarray operations into PRIF runtime interface calls.
// It creates the required PRIF function interfaces/wrappers and transforms
// coarray accesses/allocations into runtime calls used by Caffeine.
class PRIFInterface {
    public:
        // Returns a scope-local reference to sym, creating an ExternalSymbol if required.
        ASR::symbol_t* get_symbol_in_scope(SymbolTable *decl_scope, SymbolTable *use_scope,
                                           ASR::symbol_t *sym, const Location &loc) {
            if (decl_scope == use_scope || decl_scope == unit.m_symtab) return sym;
            std::string sym_name = ASRUtils::symbol_name(sym);
            if (ASR::symbol_t *existing = use_scope->resolve_symbol(sym_name)) {
                if (ASRUtils::symbol_get_past_external(existing) ==
                    ASRUtils::symbol_get_past_external(sym)) {
                    return existing;
                }
            }
            std::string mod_name = "";
            if (decl_scope->asr_owner && ASR::is_a<ASR::symbol_t>(*decl_scope->asr_owner) && ASR::is_a<ASR::Module_t>(*ASR::down_cast<ASR::symbol_t>(decl_scope->asr_owner))) {
                mod_name = ASR::down_cast<ASR::Module_t>(ASR::down_cast<ASR::symbol_t>(decl_scope->asr_owner))->m_name;
            } else {
                throw LCompilersException("Coarray companion is in another scope that is not a module");
            }
            std::string local_sym_name = use_scope->get_unique_name(sym_name, false);
            ASR::asr_t *ext = ASR::make_ExternalSymbol_t(
                al, loc, use_scope, s2c(al, local_sym_name), sym,
                s2c(al, mod_name), nullptr, 0, s2c(al, sym_name), ASR::accessType::Private);
            ASR::symbol_t *ext_sym = ASR::down_cast<ASR::symbol_t>(ext);
            use_scope->add_symbol(local_sym_name, ext_sym);
            return ext_sym;
        }
        ASR::symbol_t* declare_variable(SymbolTable *symtab, const Location &loc,
                                        const std::string &name, ASR::ttype_t *type,
                                        ASR::intentType intent, ASR::symbol_t *type_decl,
                                        ASR::abiType abi, ASR::accessType access,
                                        ASR::presenceType presence, bool value_attr) {
            ASRUtils::ASRBuilder b(al, loc);
            // Use a unique name to avoid clashing with user-defined variables
            // that may already exist in `symtab` (e.g. a user variable
            // literally named "stat"); internal compiler-generated names
            // must never collide with source-level identifiers.
            std::string unique_name = symtab->get_unique_name(name, false);
            b.VariableDeclaration(symtab, unique_name, type, intent, type_decl, abi, value_attr);
            ASR::symbol_t *sym = symtab->get_symbol(unique_name);
            LCOMPILERS_ASSERT(sym);
            ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(sym);
            var->m_access = access;
            var->m_presence = presence;
            var->m_abi = abi;
            return sym;
        }

        SymbolTable* get_global_scope() {
            return unit.m_symtab;
        }

    private:
        Allocator &al;
        ASR::TranslationUnit_t &unit;
        bool separate_compilation;

        ASR::symbol_t* get_or_create_dummy_struct(const Location &loc, std::string &struct_name) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string symbol_name = struct_name;
            if (ASR::symbol_t *existing = global_scope->get_symbol(symbol_name)) return existing;
            SymbolTable *struct_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::asr_t *struct_asr = ASR::make_Struct_t(
                al, loc, struct_symtab, s2c(al, symbol_name), nullptr,
                nullptr, 0, nullptr, 0, nullptr, 0,
                ASR::abiType::Source, ASR::accessType::Public,
                false, false, false, nullptr, 0, nullptr, nullptr, nullptr, 0, nullptr);
            ASR::symbol_t *struct_sym = ASR::down_cast<ASR::symbol_t>(struct_asr);
            ASR::Struct_t *struct_t = ASR::down_cast<ASR::Struct_t>(struct_sym);
            ASR::ttype_t *struct_type = ASRUtils::make_StructType_t_util(al, loc, struct_sym, true);
            struct_t->m_struct_signature = struct_type;
            global_scope->add_symbol(symbol_name, struct_sym);
            return struct_sym;
        }
        
        ASR::symbol_t* get_or_create_prif_coarray_handle_struct(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string symbol_name = "prif_coarray_handle";

            if (ASR::symbol_t *existing = global_scope->get_symbol(symbol_name)) {
                return existing;
            }

            SymbolTable *struct_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *cptr_type = b.CPtr();
            declare_variable(
                struct_symtab, loc, "info", cptr_type, ASR::intentType::Local,
                nullptr, ASR::abiType::BindC, ASR::accessType::Private,
                ASR::presenceType::Required, false);

            Vec<char*> members; members.reserve(al, 1);
            members.push_back(al, s2c(al, "info"));

            ASR::asr_t *struct_asr = ASR::make_Struct_t(
                al, loc, struct_symtab, s2c(al, symbol_name), nullptr,
                nullptr, 0, members.p, members.n, nullptr, 0,
                ASR::abiType::BindC, ASR::accessType::Public,
                false, false, false, nullptr, 0, nullptr, nullptr, nullptr, 0, nullptr);
            ASR::symbol_t *struct_sym = ASR::down_cast<ASR::symbol_t>(struct_asr);
            ASR::Struct_t *struct_t = ASR::down_cast<ASR::Struct_t>(struct_sym);

            ASR::ttype_t *struct_type = ASRUtils::make_StructType_t_util(
                al, loc, struct_sym, true);
            struct_t->m_struct_signature = struct_type;

            global_scope->add_symbol(symbol_name, struct_sym);
            return struct_sym;
        }

        ASR::expr_t* make_struct_var(SymbolTable *symtab, const Location &loc,
                                     const std::string &name, ASR::symbol_t *struct_sym,
                                     ASR::intentType intent, ASR::presenceType presence,
                                     bool value_attr) {
            ASR::ttype_t *struct_type = ASRUtils::make_StructType_t_util(al, loc, struct_sym, true);
            ASR::symbol_t *sym = declare_variable(
                symtab, loc, name, struct_type, intent, struct_sym,
                ASR::abiType::Source, ASR::accessType::Public, presence, value_attr);
            return ASRUtils::EXPR(ASR::make_Var_t(al, loc, sym));
        }

        ASR::symbol_t* get_or_create_prif_get_subroutine(const Location &loc, std::string symbol_name = "") {
            SymbolTable *global_scope = unit.m_symtab;

            if (symbol_name.empty()) {
                symbol_name = get_mangled_name("prif", "prif_get");
            }
            else {
                symbol_name = get_mangled_name("prif", symbol_name);
            }

            if (global_scope->get_symbol(symbol_name)) {
                return global_scope->get_symbol(symbol_name);
            }

            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);

            ASR::ttype_t *int32_type = int32;
            ASR::ttype_t *int64_type = int64;
            ASR::ttype_t *cptr_type = b.CPtr();
            ASR::expr_t *image_num = b.Variable(fn_symtab, "image_num", int32_type,
                                               ASR::intentType::In, nullptr,
                                               ASR::abiType::Source, false);
            ASR::symbol_t *handle_sym = get_or_create_prif_coarray_handle_struct(loc);
            ASR::expr_t *coarray_handle = make_struct_var(
                fn_symtab, loc, "coarray_handle", handle_sym,
                ASR::intentType::In, ASR::presenceType::Required, false);
            ASR::expr_t *offset = b.Variable(fn_symtab, "offset", int64_type,
                                             ASR::intentType::In, nullptr,
                                             ASR::abiType::Source, false);
            ASR::expr_t *current_image_buffer = b.Variable(fn_symtab, "current_image_buffer", cptr_type,
                                                           ASR::intentType::In, nullptr,
                                                           ASR::abiType::Source, false);
            ASR::expr_t *size_in_bytes = b.Variable(fn_symtab, "size_in_bytes", int64_type,
                                                    ASR::intentType::In, nullptr,
                                                    ASR::abiType::Source, false);
            Vec<ASR::expr_t*> args;
            args.reserve(al, 8);
            args.push_back(al, image_num);
            args.push_back(al, coarray_handle);
            args.push_back(al, offset);
            args.push_back(al, current_image_buffer);
            args.push_back(al, size_in_bytes);
            declare_prif_status_args(fn_symtab, loc, args);

            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, symbol_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface, s2c(al, symbol_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);

            global_scope->add_symbol(symbol_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        ASR::symbol_t* get_or_create_prif_put_subroutine(const Location &loc) {
            return get_or_create_prif_get_subroutine(loc, "prif_put");
        }

        // subroutine prif_atomic_define_int(image_num, coarray_handle, offset, value, stat)
        // subroutine prif_atomic_ref_int(image_num, coarray_handle, offset, value, stat)
        //     integer(c_int), intent(in) :: image_num
        //     type(prif_coarray_handle), intent(in) :: coarray_handle
        //     integer(c_size_t), intent(in) :: offset
        //     integer(PRIF_ATOMIC_INT_KIND), intent(in) :: value  (intent(out) for ref)
        //     integer(c_int), intent(out), optional :: stat
        ASR::symbol_t* get_or_create_prif_atomic_access_int_sub(const Location &loc, bool is_define) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif",
                is_define ? "prif_atomic_define_int" : "prif_atomic_ref_int");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *i32 = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            ASR::ttype_t *i64 = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            ASR::symbol_t *handle_sym = get_or_create_prif_coarray_handle_struct(loc);

            ASR::symbol_t *image_num_sym = declare_variable(
                fn_symtab, loc, "image_num", i32, ASR::intentType::In, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::expr_t *image_num = ASRUtils::EXPR(ASR::make_Var_t(al, loc, image_num_sym));
            ASR::expr_t *coarray_handle = make_struct_var(
                fn_symtab, loc, "coarray_handle", handle_sym,
                ASR::intentType::In, ASR::presenceType::Required, false);
            ASR::expr_t *offset = b.Variable(fn_symtab, "offset", i64,
                ASR::intentType::In, nullptr, ASR::abiType::Source, false);
            ASR::expr_t *value = b.Variable(fn_symtab, "value", i64,
                is_define ? ASR::intentType::In : ASR::intentType::Out,
                nullptr, ASR::abiType::Source, false);
            ASR::symbol_t *stat_sym = declare_variable(
                fn_symtab, loc, "stat", i32, ASR::intentType::Out, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Optional, false);
            ASR::expr_t *stat = ASRUtils::EXPR(ASR::make_Var_t(al, loc, stat_sym));

            Vec<ASR::expr_t*> args; args.reserve(al, 5);
            args.push_back(al, image_num);
            args.push_back(al, coarray_handle);
            args.push_back(al, offset);
            args.push_back(al, value);
            args.push_back(al, stat);

            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        // Wrapper that computes image_num from the cosubscripts and calls
        // prif_atomic_define_int / prif_atomic_ref_int.
        ASR::symbol_t* get_or_create_prif_atomic_access_wrapper(const Location &loc,
                bool is_define, bool has_stat) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string symbol_name = std::string("lcompilers_prif_atomic_")
                + (is_define ? "define" : "ref") + "_int" + (has_stat ? "_stat" : "");
            if (ASR::symbol_t *existing = global_scope->get_symbol(symbol_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            ASR::symbol_t *handle_sym = get_or_create_prif_coarray_handle_struct(loc);

            ASR::expr_t *coarray_handle = make_struct_var(
                fn_symtab, loc, "coarray_handle", handle_sym,
                ASR::intentType::In, ASR::presenceType::Required, false);
            Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
            ASR::dimension_t d; d.loc = loc; d.m_start = nullptr; d.m_length = nullptr;
            dims.push_back(al, d);
            ASR::ttype_t *i64_arr = ASRUtils::make_Array_t_util(al, loc, int64_type, dims.p, dims.n);
            ASR::expr_t *sub = b.Variable(fn_symtab, "sub", i64_arr,
                ASR::intentType::In, nullptr, ASR::abiType::Source, true);
            ASR::expr_t *offset = b.Variable(fn_symtab, "offset", int64_type,
                ASR::intentType::In, nullptr, ASR::abiType::Source, true);
            ASR::expr_t *value = is_define
                ? b.Variable(fn_symtab, "value", int64_type, ASR::intentType::In,
                    nullptr, ASR::abiType::Source, true)
                : b.Variable(fn_symtab, "value", int64_type, ASR::intentType::Out,
                    nullptr, ASR::abiType::Source, false);
            ASR::expr_t *stat = nullptr;
            if (has_stat) {
                stat = b.Variable(fn_symtab, "stat", int32_type, ASR::intentType::Out,
                    nullptr, ASR::abiType::Source, false);
            }

            Vec<ASR::expr_t*> args; args.reserve(al, 5);
            args.push_back(al, coarray_handle);
            args.push_back(al, sub);
            args.push_back(al, offset);
            args.push_back(al, value);
            if (stat) {
                args.push_back(al, stat);
            }

            ASR::symbol_t *image_num_sym = declare_variable(
                fn_symtab, loc, "image_num", int32_type, ASR::intentType::Local, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::expr_t *image_num = ASRUtils::EXPR(ASR::make_Var_t(al, loc, image_num_sym));

            ASR::symbol_t *prif_img_idx_sym = get_or_create_prif_initial_team_index_subroutine(loc);
            Vec<ASR::call_arg_t> img_idx_args; img_idx_args.reserve(al, 4);
            ASR::call_arg_t h_arg; h_arg.loc = loc; h_arg.m_value = coarray_handle;
            ASR::call_arg_t s_arg; s_arg.loc = loc; s_arg.m_value = sub;
            ASR::call_arg_t i_arg; i_arg.loc = loc; i_arg.m_value = image_num;
            ASR::call_arg_t no_stat_arg; no_stat_arg.loc = loc; no_stat_arg.m_value = nullptr;
            img_idx_args.push_back(al, h_arg);
            img_idx_args.push_back(al, s_arg);
            img_idx_args.push_back(al, i_arg);
            img_idx_args.push_back(al, no_stat_arg);

            ASR::symbol_t *prif_sym = get_or_create_prif_atomic_access_int_sub(loc, is_define);
            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 5);
            ASR::call_arg_t image_arg; image_arg.loc = loc; image_arg.m_value = image_num;
            ASR::call_arg_t handle_arg; handle_arg.loc = loc; handle_arg.m_value = coarray_handle;
            ASR::call_arg_t offset_arg; offset_arg.loc = loc; offset_arg.m_value = offset;
            ASR::call_arg_t value_arg; value_arg.loc = loc; value_arg.m_value = value;
            ASR::call_arg_t stat_arg; stat_arg.loc = loc; stat_arg.m_value = stat;
            call_args.push_back(al, image_arg);
            call_args.push_back(al, handle_arg);
            call_args.push_back(al, offset_arg);
            call_args.push_back(al, value_arg);
            call_args.push_back(al, stat_arg);

            Vec<ASR::stmt_t*> body; body.reserve(al, 2);
            body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, prif_img_idx_sym, nullptr, img_idx_args.p, img_idx_args.n, nullptr, false)));
            body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, prif_sym, nullptr, call_args.p, call_args.n, nullptr, false)));

            Vec<char*> dep; dep.reserve(al, 2);
            dep.push_back(al, s2c(al, get_mangled_name("prif", "prif_initial_team_index")));
            dep.push_back(al, s2c(al, get_mangled_name("prif",
                is_define ? "prif_atomic_define_int" : "prif_atomic_ref_int")));

            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, symbol_name), dep.p, dep.n,
                args.p, args.n, body.p, body.n, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Implementation, nullptr,
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);

            global_scope->add_symbol(symbol_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        ASR::symbol_t* get_or_create_prif_initial_team_index_subroutine(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_initial_team_index");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            
            ASR::symbol_t *handle_sym = get_or_create_prif_coarray_handle_struct(loc);
            ASR::expr_t *coarray_handle = make_struct_var(
                fn_symtab, loc, "coarray_handle", handle_sym,
                ASR::intentType::In, ASR::presenceType::Required, false);

            ASR::ttype_t *i64 = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
            ASR::dimension_t d; d.loc = loc; d.m_start = nullptr; d.m_length = nullptr;
            dims.push_back(al, d);
            ASR::ttype_t *i64_arr = ASRUtils::make_Array_t_util(al, loc, i64, dims.p, dims.n);
            ASR::expr_t *sub = b.Variable(fn_symtab, "sub", i64_arr,
                ASR::intentType::In, nullptr, ASR::abiType::Source, false);

            ASR::ttype_t *i32 = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            ASR::symbol_t *initial_team_index_sym = declare_variable(
                fn_symtab, loc, "initial_team_index", i32, ASR::intentType::Out, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::expr_t *initial_team_index = ASRUtils::EXPR(ASR::make_Var_t(al, loc, initial_team_index_sym));

            ASR::symbol_t *stat_sym = declare_variable(
                fn_symtab, loc, "stat", i32, ASR::intentType::Out, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Optional, false);
            ASR::expr_t *stat = ASRUtils::EXPR(ASR::make_Var_t(al, loc, stat_sym));

            Vec<ASR::expr_t*> args; args.reserve(al, 4);
            args.push_back(al, coarray_handle);
            args.push_back(al, sub);
            args.push_back(al, initial_team_index);
            args.push_back(al, stat);

            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        ASR::symbol_t* get_or_create_prif_get_wrapper(const Location &loc,
                              ASR::ttype_t *return_type,
                              ASR::expr_t *base_expr) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string type_suffix = ASRUtils::type_to_str_with_kind(return_type, base_expr);
            std::string symbol_name = "lcompilers_prif_get_" + type_suffix;

            if (ASR::symbol_t *existing = global_scope->get_symbol(symbol_name)) {
                return existing;
            }

            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);

            ASR::ttype_t *int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            ASR::ttype_t *cptr_type = ASRUtils::TYPE(ASR::make_CPtr_t(al, loc, ASR::cptr_kindType::CPtrUnspecified));
            ASR::symbol_t *handle_sym = get_or_create_prif_coarray_handle_struct(loc);

            ASR::expr_t *coarray_handle = make_struct_var(
                fn_symtab, loc, "coarray_handle", handle_sym,
                ASR::intentType::In, ASR::presenceType::Required, false);
            
            Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
            ASR::dimension_t d; d.loc = loc; d.m_start = nullptr; d.m_length = nullptr;
            dims.push_back(al, d);
            ASR::ttype_t *i64_arr = ASRUtils::make_Array_t_util(al, loc, int64_type, dims.p, dims.n);
            ASR::expr_t *sub = b.Variable(fn_symtab, "sub", i64_arr,
                                               ASR::intentType::In, nullptr,
                                               ASR::abiType::Source, true);
            ASR::expr_t *offset = b.Variable(fn_symtab, "offset", int64_type,
                                             ASR::intentType::In, nullptr,
                                             ASR::abiType::Source, true);
            ASR::expr_t *return_var = b.Variable(fn_symtab, "result", return_type,
                                                 ASR::intentType::ReturnVar, nullptr,
                                                 ASR::abiType::Source, true);

            Vec<ASR::expr_t*> args; args.reserve(al, 3);
            args.push_back(al, coarray_handle);
            args.push_back(al, sub);
            args.push_back(al, offset);

            ASR::expr_t *return_ptr = ASRUtils::EXPR(ASR::make_PointerToCPtr_t(
                al, loc,
                ASRUtils::EXPR(ASR::make_GetPointer_t(al, loc, return_var,
                    ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, ASRUtils::expr_type(return_var))), nullptr)),
                cptr_type, nullptr));

            ASR::expr_t *size_in_bytes = get_size_in_bytes_expr(loc, return_type);

            ASR::symbol_t *prif_get_sym = get_or_create_prif_get_subroutine(loc);

            ASR::symbol_t *image_num_sym = declare_variable(
                fn_symtab, loc, "image_num", int32_type, ASR::intentType::Local, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::expr_t *image_num = ASRUtils::EXPR(ASR::make_Var_t(al, loc, image_num_sym));

            ASR::symbol_t *prif_img_idx_sym = get_or_create_prif_initial_team_index_subroutine(loc);
            Vec<ASR::call_arg_t> img_idx_args; img_idx_args.reserve(al, 4);
            ASR::call_arg_t h_arg; h_arg.loc = loc; h_arg.m_value = coarray_handle;
            ASR::call_arg_t s_arg; s_arg.loc = loc; s_arg.m_value = sub;
            ASR::call_arg_t i_arg; i_arg.loc = loc; i_arg.m_value = image_num;
            ASR::call_arg_t stat_arg; stat_arg.loc = loc; stat_arg.m_value = nullptr;
            img_idx_args.push_back(al, h_arg);
            img_idx_args.push_back(al, s_arg);
            img_idx_args.push_back(al, i_arg);
            img_idx_args.push_back(al, stat_arg);

            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 5);

            ASR::call_arg_t image_arg; image_arg.loc = loc; image_arg.m_value = image_num;
            ASR::call_arg_t handle_arg; handle_arg.loc = loc; handle_arg.m_value = coarray_handle;
            ASR::call_arg_t offset_arg; offset_arg.loc = loc; offset_arg.m_value = offset;
            ASR::call_arg_t buffer_arg; buffer_arg.loc = loc; buffer_arg.m_value = return_ptr;
            ASR::call_arg_t size_arg; size_arg.loc = loc; size_arg.m_value = size_in_bytes;

            call_args.push_back(al, image_arg);
            call_args.push_back(al, handle_arg);
            call_args.push_back(al, offset_arg);
            call_args.push_back(al, buffer_arg);
            call_args.push_back(al, size_arg);

            Vec<ASR::stmt_t*> body; body.reserve(al, 2);
            body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, prif_img_idx_sym, nullptr, img_idx_args.p, img_idx_args.n, nullptr, false)));
            body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, prif_get_sym, nullptr, call_args.p, call_args.n, nullptr, false)));

            Vec<char*> dep; dep.reserve(al, 2);
            dep.push_back(al, s2c(al, get_mangled_name("prif", "prif_initial_team_index")));
            dep.push_back(al, s2c(al, get_mangled_name("prif", "prif_get")));

            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, symbol_name), dep.p, dep.n,
                args.p, args.n, body.p, body.n, return_var,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Implementation, nullptr,
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);

            global_scope->add_symbol(symbol_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        ASR::symbol_t* get_or_create_prif_put_wrapper(const Location &loc, ASR::ttype_t *value_type, ASR::expr_t *base_expr) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string type_suffix = ASRUtils::type_to_str_with_kind(value_type, base_expr);
            std::string symbol_name = "lcompilers_prif_put_" + type_suffix;

            if (ASR::symbol_t *existing = global_scope->get_symbol(symbol_name)) {
                return existing;
            }

            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);

            ASR::ttype_t *int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            ASR::ttype_t *cptr_type = ASRUtils::TYPE(ASR::make_CPtr_t(al, loc, ASR::cptr_kindType::CPtrUnspecified));
            ASR::symbol_t *handle_sym = get_or_create_prif_coarray_handle_struct(loc);

            ASR::expr_t *coarray_handle = make_struct_var(
                fn_symtab, loc, "coarray_handle", handle_sym,
                ASR::intentType::In, ASR::presenceType::Required, false);

            Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
            ASR::dimension_t d; d.loc = loc; d.m_start = nullptr; d.m_length = nullptr;
            dims.push_back(al, d);
            ASR::ttype_t *i64_arr = ASRUtils::make_Array_t_util(al, loc, int64_type, dims.p, dims.n);
            ASR::expr_t *sub = b.Variable(fn_symtab, "sub", i64_arr,
                                               ASR::intentType::In, nullptr,
                                               ASR::abiType::Source, true);

            ASR::expr_t *offset = b.Variable(fn_symtab, "offset", int64_type,
                                             ASR::intentType::In, nullptr,
                                             ASR::abiType::Source, true);
            ASR::expr_t *value_var = b.Variable(fn_symtab, "value", value_type,
                                                 ASR::intentType::In, nullptr,
                                                 ASR::abiType::Source, true);

            Vec<ASR::expr_t*> args; args.reserve(al, 4);
            args.push_back(al, coarray_handle);
            args.push_back(al, sub);
            args.push_back(al, offset);
            args.push_back(al, value_var);

            ASR::expr_t *value_ptr = ASRUtils::EXPR(ASR::make_PointerToCPtr_t(
                al, loc,
                ASRUtils::EXPR(ASR::make_GetPointer_t(al, loc, value_var,
                    ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, ASRUtils::expr_type(value_var))), nullptr)),
                cptr_type, nullptr));

            ASR::expr_t *size_in_bytes = get_size_in_bytes_expr(loc, value_type);
            ASR::symbol_t *prif_sym = get_or_create_prif_put_subroutine(loc);

            ASR::symbol_t *image_num_sym = declare_variable(
                fn_symtab, loc, "image_num", int32_type, ASR::intentType::Local, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::expr_t *image_num = ASRUtils::EXPR(ASR::make_Var_t(al, loc, image_num_sym));

            ASR::symbol_t *prif_img_idx_sym = get_or_create_prif_initial_team_index_subroutine(loc);
            Vec<ASR::call_arg_t> img_idx_args; img_idx_args.reserve(al, 4);
            ASR::call_arg_t h_arg; h_arg.loc = loc; h_arg.m_value = coarray_handle;
            ASR::call_arg_t s_arg; s_arg.loc = loc; s_arg.m_value = sub;
            ASR::call_arg_t i_arg; i_arg.loc = loc; i_arg.m_value = image_num;
            ASR::call_arg_t stat_arg; stat_arg.loc = loc; stat_arg.m_value = nullptr;
            img_idx_args.push_back(al, h_arg);
            img_idx_args.push_back(al, s_arg);
            img_idx_args.push_back(al, i_arg);
            img_idx_args.push_back(al, stat_arg);

            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 5);

            ASR::call_arg_t image_arg; image_arg.loc = loc; image_arg.m_value = image_num;
            ASR::call_arg_t handle_arg; handle_arg.loc = loc; handle_arg.m_value = coarray_handle;
            ASR::call_arg_t offset_arg; offset_arg.loc = loc; offset_arg.m_value = offset;
            ASR::call_arg_t buffer_arg; buffer_arg.loc = loc; buffer_arg.m_value = value_ptr;
            ASR::call_arg_t size_arg; size_arg.loc = loc; size_arg.m_value = size_in_bytes;

            call_args.push_back(al, image_arg);
            call_args.push_back(al, handle_arg);
            call_args.push_back(al, offset_arg);
            call_args.push_back(al, buffer_arg);
            call_args.push_back(al, size_arg);

            Vec<ASR::stmt_t*> body; body.reserve(al, 2);
            body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, prif_img_idx_sym, nullptr, img_idx_args.p, img_idx_args.n, nullptr, false)));
            body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, prif_sym, nullptr, call_args.p, call_args.n, nullptr, false)));

            Vec<char*> dep; dep.reserve(al, 2);
            dep.push_back(al, s2c(al, get_mangled_name("prif", "prif_initial_team_index")));
            dep.push_back(al, s2c(al, get_mangled_name("prif", "prif_put")));

            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, symbol_name), dep.p, dep.n,
                args.p, args.n, body.p, body.n, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Implementation, nullptr,
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);

            global_scope->add_symbol(symbol_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        ASR::expr_t* make_cptr_from_expr(const Location &loc, ASR::expr_t *expr) {
            ASR::ttype_t *cptr_type = ASRUtils::TYPE(ASR::make_CPtr_t(al, loc, ASR::cptr_kindType::CPtrUnspecified));
            ASR::ttype_t *ptr_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(expr))));
            return ASRUtils::EXPR(ASR::make_PointerToCPtr_t(
                al, loc,
                ASRUtils::EXPR(ASR::make_GetPointer_t(al, loc, expr, ptr_type, nullptr)),
                cptr_type, nullptr));
        }

        ASR::expr_t* make_prif_handle_expr(const Location &loc, ASR::expr_t *expr) {
            (void)loc;
            ASR::expr_t *base_expr = get_handle_base_expr(expr);
            if (ASR::is_a<ASR::Var_t>(*base_expr)) {
                ASR::symbol_t *var_sym = ASR::down_cast<ASR::Var_t>(base_expr)->m_v;
                ASR::symbol_t *orig_sym = ASRUtils::symbol_get_past_external(var_sym);
                
                auto companions = get_coarray_companions(orig_sym);
                ASR::symbol_t *hsym_orig = companions.first;
                
                SymbolTable *orig_scope = ASRUtils::symbol_parent_symtab(hsym_orig);
                SymbolTable *current_scope = ASRUtils::symbol_parent_symtab(var_sym);
                ASR::symbol_t *hsym_use = get_symbol_in_scope(orig_scope, current_scope, hsym_orig, loc);
                return ASRUtils::EXPR(ASR::make_Var_t(al, loc, hsym_use));
            }
            throw LCompilersException(
                "make_prif_handle_expr not yet implemented for non-Var_t expressions");
        }

        ASR::expr_t* get_handle_base_expr(ASR::expr_t *expr) {
            while (ASR::is_a<ASR::Cast_t>(*expr)) {
                expr = ASR::down_cast<ASR::Cast_t>(expr)->m_arg;
            }
            while (ASR::is_a<ASR::ArrayPhysicalCast_t>(*expr)) {
                expr = ASR::down_cast<ASR::ArrayPhysicalCast_t>(expr)->m_arg;
            }
            if (ASR::is_a<ASR::ArrayItem_t>(*expr)) {
                return get_handle_base_expr(ASR::down_cast<ASR::ArrayItem_t>(expr)->m_v);
            }
            if (ASR::is_a<ASR::ArraySection_t>(*expr)) {
                return get_handle_base_expr(ASR::down_cast<ASR::ArraySection_t>(expr)->m_v);
            }
            return expr;
        }

        ASR::expr_t* compute_offset_bytes(const Location &loc,
                                          ASR::expr_t *base_expr,
                                          ASR::expr_t *size_in_bytes) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            if (ASR::is_a<ASR::Var_t>(*base_expr)) {
                return b.i2i_t(b.i32(0), int64_type);
            }
            else if (!ASR::is_a<ASR::ArrayItem_t>(*base_expr)) {
                throw LCompilersException("compute_offset_bytes: unsupported coarray base expression");
            }

            ASR::ArrayItem_t *item = ASR::down_cast<ASR::ArrayItem_t>(base_expr);
            ASR::expr_t *arr_expr = item->m_v;
            size_t n_args = item->n_args;

            ASR::expr_t *offset_elements = b.i2i_t(b.i32(0), int64_type);
            ASR::expr_t *stride = b.i2i_t(b.i32(1), int64_type);

            for (size_t i = 0; i < n_args; i++) {
                ASR::array_index_t idx = item->m_args[i];
                if (!idx.m_right) {
                    continue;
                }
                ASR::ttype_t *int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
                ASR::expr_t *dim_expr = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc,
                    static_cast<int64_t>(i + 1), int32_type));
                ASR::expr_t *lbound = ASRUtils::EXPR(ASR::make_ArrayBound_t(
                    al, loc, arr_expr, dim_expr, int32_type,
                    ASR::arrayboundType::LBound, nullptr));
                ASR::expr_t *extent = ASRUtils::get_size(arr_expr, static_cast<int>(i + 1), al);

                ASR::expr_t *index_offset = b.Sub(idx.m_right, lbound);
                ASR::expr_t *index_offset64 = b.i2i_t(index_offset, int64_type);
                offset_elements = b.Add(offset_elements, b.Mul(index_offset64, stride));
                stride = b.Mul(stride, b.i2i_t(extent, int64_type));
            }

            return b.Mul(offset_elements, size_in_bytes);
        }

        // Gets the size of a single element of the given type.
        ASR::expr_t* get_size_in_bytes_expr(const Location &loc, ASR::ttype_t *ttype) {
            ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            ASR::ttype_t *base_type = ASRUtils::type_get_past_array(
                ASRUtils::type_get_past_allocatable(
                    ASRUtils::type_get_past_pointer(ttype)));
            auto [size_bytes, _align] = ASRUtils::compute_type_size_align(base_type);
            (void)_align;
            if (size_bytes <= 0) {
                throw LCompilersException(
                    "get_size_in_bytes_expr: runtime-sized types "
                    "are not supported in coarray lowering");
            }
            return ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, size_bytes, int64_type));
        }

        // Gets the total size in bytes of the variable.
        // It accounts for the array size by multiplying the total number of elements
        // by the size of a single element.
        ASR::expr_t* get_total_size_in_bytes_expr(const Location &loc,
                                            ASR::Variable_t *var) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *orig_type = original_types[&(var->base)];
            ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            ASR::expr_t *elem_size = get_size_in_bytes_expr(loc, var->m_type);
            ASR::ttype_t *array_type =
                ASRUtils::type_get_past_allocatable(ASRUtils::type_get_past_pointer(orig_type));
            if (!ASR::is_a<ASR::Array_t>(*array_type)) {
                return elem_size;
            }
            ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(array_type);
            ASR::expr_t *total = elem_size;
            for (size_t i = 0; i < arr->n_dims; i++) {
                if (!arr->m_dims[i].m_length) {
                    return ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0, int64_type));
                }
                ASR::expr_t *len = b.i2i_t(arr->m_dims[i].m_length, int64_type);
                total = b.Mul(total, len);
            }
            return total;
        }

        ASR::expr_t* get_dynamic_total_size_in_bytes_expr(const Location &loc,
                                            ASR::Variable_t *var,
                                            ASR::dimension_t *dims, size_t n_dims,
                                            ASR::expr_t *source = nullptr) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            ASR::expr_t *elem_size = get_size_in_bytes_expr(loc, var->m_type);
            ASR::expr_t *total = elem_size;
            if (n_dims > 0 && dims) {
                for (size_t i = 0; i < n_dims; i++) {
                    if (!dims[i].m_length) {
                        LCOMPILERS_ASSERT_MSG(false, "Deferred dimensions are not supported yet");
                    }
                    ASR::expr_t *len = b.i2i_t(dims[i].m_length, int64_type);
                    total = b.Mul(total, len);
                }
            } else if (source && n_dims > 0 &&
                    ASRUtils::is_array(ASRUtils::expr_type(source))) {
                for (size_t i = 0; i < n_dims; i++) {
                    ASR::expr_t *dim_idx = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, i+1, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4))));
                    ASR::expr_t *len_expr = ASRUtils::EXPR(ASR::make_ArraySize_t(al, loc, source, dim_idx, int64_type, nullptr));
                    total = b.Mul(total, len_expr);
                }
            }
            return total;
        }

    public:
        struct SavedCoarray {
            ASR::Variable_t *var;
            ASR::symbol_t *handle_sym;
            ASR::symbol_t *data_sym;
            ASR::expr_t *init_value;
            // The program unit whose startup initializer allocates this
            // coarray, and the scope that declared it. Both are recorded
            // here rather than derived from `var` later, because a coarray
            // declared by a procedure no longer lives in that procedure by
            // the time the initializers are generated: `hoist_saved_pointer`
            // has moved it to the translation unit's scope.
            ASR::asr_t *owner;
            SymbolTable *decl_scope;
            Location loc;
        };
        Vec<SavedCoarray> saved_coarrays;

        std::map<ASR::symbol_t*, std::pair<ASR::symbol_t*, ASR::symbol_t*>> coarray_companions;
        std::map<ASR::symbol_t*, ASR::ttype_t*> original_types;

        ASR::ttype_t* get_type_compatible_with_pointer(const Location &loc, ASR::ttype_t *type) {
            type = ASRUtils::type_get_past_allocatable(type);
            if (ASR::is_a<ASR::Array_t>(*type)) {
                ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(type);
                Vec<ASR::dimension_t> new_dims;
                new_dims.reserve(al, arr->n_dims);
                for (size_t i = 0; i < arr->n_dims; i++) {
                    ASR::dimension_t d;
                    d.loc = arr->m_dims[i].loc;
                    d.m_start = nullptr;
                    d.m_length = nullptr;
                    new_dims.push_back(al, d);
                }
                return ASRUtils::make_Array_t_util(al, loc, arr->m_type, new_dims.p, new_dims.n);
            }
            return type;
        }

        ASR::expr_t* create_shape_expr_from_dims(const Location &loc, ASR::dimension_t *dims, size_t n_array_dims, ASR::expr_t *source = nullptr) {
            std::vector<ASR::expr_t*> shape_vec;
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            for (size_t i = 0; i < n_array_dims; i++) {
                ASR::dimension_t d = dims[i];
                LCOMPILERS_ASSERT(d.m_length);
                ASR::expr_t *len_expr = d.m_length;
                if (!ASRUtils::is_integer(*ASRUtils::expr_type(len_expr))) {
                    throw LCompilersException("Array dimension length must be an integer");
                } else if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(len_expr)) != 4) {
                    len_expr = b.i2i_t(len_expr, int32_type);
                }
                else if (source && ASRUtils::is_array(ASRUtils::expr_type(source))) {
                    // A scalar SOURCE= or MOLD= is broadcast, so the shape
                    // comes from the allocate's own bounds.
                    ASR::expr_t *dim_idx = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, i+1, int32_type));
                    len_expr = ASRUtils::EXPR(ASR::make_ArraySize_t(al, loc, source, dim_idx, int32_type, nullptr));
                }
                shape_vec.push_back(len_expr);
            }
            if (shape_vec.size() > 0) {
                return b.ArrayConstant(shape_vec, int32_type, false);
            }
            return nullptr;
        }

        ASR::expr_t* create_lbound_expr_from_dims(const Location &loc, ASR::dimension_t *dims, size_t n_array_dims) {
            std::vector<ASR::expr_t*> lb_vec;
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            for (size_t i = 0; i < n_array_dims; i++) {
                ASR::dimension_t d = dims[i];
                LCOMPILERS_ASSERT(d.m_start);
                ASR::expr_t *start_expr = d.m_start;
                if (!ASRUtils::is_integer(*ASRUtils::expr_type(start_expr))) {
                    throw LCompilersException("Array dimension start must be an integer");
                } else if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(start_expr)) != 4) {
                    start_expr = b.i2i_t(start_expr, int32_type);
                }
                lb_vec.push_back(start_expr);
            }
            if (lb_vec.size() > 0) {
                return b.ArrayConstant(lb_vec, int32_type, false);
            }
            return nullptr;
        }

        ASR::expr_t* create_shape_expr(const Location &loc, ASR::ttype_t *type) {
            type = ASRUtils::type_get_past_allocatable_pointer(type);
            if (ASR::is_a<ASR::Array_t>(*type)) {
                ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(type);
                std::vector<ASR::expr_t*> shape_vec;
                ASRUtils::ASRBuilder b(al, loc);
                ASR::ttype_t *int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
                for (size_t i = 0; i < arr->n_dims; i++) {
                    ASR::dimension_t d = arr->m_dims[i];
                    if (d.m_length) {
                        ASR::expr_t *len_expr = d.m_length;
                        if (!ASRUtils::is_integer(*ASRUtils::expr_type(len_expr))) {
                            throw LCompilersException("Array dimension length must be an integer");
                        } else if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(len_expr)) != 4) {
                            len_expr = b.i2i_t(len_expr, int32_type);
                        }
                        shape_vec.push_back(len_expr);
                    } else {
                        shape_vec.push_back(ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0, int32_type)));
                    }
                }
                if (shape_vec.size() > 0) {
                    return b.ArrayConstant(shape_vec, int32_type, false);
                }
            }
            return nullptr;
        }

        ASR::expr_t* create_lbound_expr(const Location &loc, ASR::ttype_t *type) {
            type = ASRUtils::type_get_past_allocatable_pointer(type);
            if (ASR::is_a<ASR::Array_t>(*type)) {
                ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(type);
                std::vector<ASR::expr_t*> lb_vec;
                ASRUtils::ASRBuilder b(al, loc);
                ASR::ttype_t *int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
                for (size_t i = 0; i < arr->n_dims; i++) {
                    ASR::dimension_t d = arr->m_dims[i];
                    ASR::expr_t *start_expr = d.m_start;
                    if (start_expr) {
                        if (!ASRUtils::is_integer(*ASRUtils::expr_type(start_expr))) {
                            throw LCompilersException("Array dimension start must be an integer");
                        } else if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(start_expr)) != 4) {
                            start_expr = b.i2i_t(start_expr, int32_type);
                        }
                        lb_vec.push_back(start_expr);
                    } else {
                        lb_vec.push_back(ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 1, int32_type)));
                    }
                }
                if (lb_vec.size() > 0) {
                    return b.ArrayConstant(lb_vec, int32_type, false);
                }
            }
            return nullptr;
        }

        std::pair<ASR::symbol_t*, ASR::symbol_t*> get_coarray_companions(ASR::symbol_t *sym) {
            auto it = coarray_companions.find(sym);
            if (it != coarray_companions.end()) {
                return it->second;
            }
            ASR::symbol_t *orig_sym = ASRUtils::symbol_get_past_external(sym);
            it = coarray_companions.find(orig_sym);
            if (it != coarray_companions.end()) {
                return it->second;
            }
            std::string vname = ASRUtils::symbol_name(orig_sym);
            SymbolTable *orig_scope = ASRUtils::symbol_parent_symtab(orig_sym);
            std::string hname = vname + "__coarray_handle";
            std::string dname = vname + "__coarray_data";
            ASR::symbol_t *hsym = orig_scope->get_symbol(hname);
            ASR::symbol_t *dsym = orig_scope->get_symbol(dname);
            LCOMPILERS_ASSERT_MSG(hsym && dsym, "Coarray companion variables not found");
            coarray_companions[sym] = {hsym, dsym};
            return {hsym, dsym};
        }

        PRIFInterface(Allocator &al_, ASR::TranslationUnit_t &unit_,
                bool separate_compilation_)
            : al(al_), unit(unit_),
              separate_compilation(separate_compilation_) {
                saved_coarrays.reserve(al, 0);
            }

        // A module read from a `.mod` file is compiled into an object file of
        // its own. That object file allocates the module's saved coarrays and
        // binds them, so this translation unit only names that initializer
        // and must not allocate or rebind anything of the module itself: the
        // companions it would bind to are its own, not the ones the defining
        // object file allocated.
        bool coarrays_defined_elsewhere(ASR::asr_t *owner) {
            if (owner == (ASR::asr_t*)&unit) return false;
            ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>(owner);
            if (!ASR::is_a<ASR::Module_t>(*sym)) return false;
            return ASRUtils::is_module_defined_separately(
                *ASR::down_cast<ASR::Module_t>(sym), separate_compilation);
        }

        std::string get_mangled_name(const std::string& module_name, const std::string& symbol_name) {
            return "__module_" + module_name + "_" + symbol_name;
        }

        // Create the prif_coarray_cleanup_interface Function symbol.
        // Represents: subroutine(prif_coarray_handle) bind(C)
        ASR::symbol_t* get_or_create_cleanup_interface(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string iface_name = "prif_coarray_cleanup_interface";
            if (ASR::symbol_t *existing = global_scope->get_symbol(iface_name)) {
                return existing;
            }
            SymbolTable *iface_symtab = al.make_new<SymbolTable>(global_scope);
            ASR::symbol_t *handle_struct = get_or_create_prif_coarray_handle_struct(loc);
            ASR::expr_t *handle_arg = make_struct_var(
                iface_symtab, loc, "handle", handle_struct,
                ASR::intentType::In, ASR::presenceType::Required, true); // deliberate value attrib
            Vec<ASR::expr_t*> iface_args; iface_args.reserve(al, 1);
            iface_args.push_back(al, handle_arg);
            ASR::asr_t *iface_fn = ASRUtils::make_Function_t_util(
                al, loc, iface_symtab, s2c(al, iface_name), nullptr, 0,
                iface_args.p, iface_args.n, nullptr, 0, nullptr,
                ASR::abiType::BindC, ASR::accessType::Public,
                ASR::deftypeType::Interface, nullptr,
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(iface_name, ASR::down_cast<ASR::symbol_t>(iface_fn));
            return ASR::down_cast<ASR::symbol_t>(iface_fn);
        }

        ASR::symbol_t* get_or_create_prif_deallocate_coarray_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_deallocate_coarray");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            
            ASR::symbol_t *handle_struct = get_or_create_prif_coarray_handle_struct(loc);
            ASR::expr_t *handle_var = make_struct_var(fn_symtab, loc, "coarray_handle",
                handle_struct, ASR::intentType::In, ASR::presenceType::Required, false);

            Vec<ASR::expr_t*> args; args.reserve(al, 4);
            args.push_back(al, handle_var);
            declare_prif_status_args(fn_symtab, loc, args);
            
            ASR::asr_t *fn = ASRUtils::make_Function_t_util( 
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        ASR::symbol_t* get_or_create_prif_allocate_coarray_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_allocate_coarray");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *i64 = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            ASR::ttype_t *cptr = ASRUtils::TYPE(ASR::make_CPtr_t(al, loc, ASR::cptr_kindType::CPtrUnspecified));
            // lcobounds: integer(8), dimension(:), intent(in)
            Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
            ASR::dimension_t d; d.loc = loc; d.m_start = nullptr; d.m_length = nullptr;
            dims.push_back(al, d);
            ASR::ttype_t *i64_arr = ASRUtils::make_Array_t_util(al, loc, i64, dims.p, dims.n);
            ASR::expr_t *lcobounds = b.Variable(fn_symtab, "lcobounds", i64_arr,
                ASR::intentType::In, nullptr, ASR::abiType::Source, false);
            ASR::expr_t *ucobounds = b.Variable(fn_symtab, "ucobounds", i64_arr,
                ASR::intentType::In, nullptr, ASR::abiType::Source, false);
            ASR::expr_t *size_arg = b.Variable(fn_symtab, "size_in_bytes", i64,
                ASR::intentType::In, nullptr, ASR::abiType::Source, false);
#if CAF_PRIF_VERSION >= 8
            // final_proc: procedure(prif_coarray_cleanup_interface), pointer, intent(in)
            ASR::symbol_t *handle_struct = get_or_create_prif_coarray_handle_struct(loc);
            ASR::symbol_t *cleanup_iface = get_or_create_cleanup_interface(loc);
            ASR::ttype_t *handle_type = ASRUtils::make_StructType_t_util(al, loc, handle_struct, true);
            Vec<ASR::ttype_t*> cleanup_arg_types; cleanup_arg_types.reserve(al, 1);
            cleanup_arg_types.push_back(al, handle_type);
            ASR::ttype_t *cleanup_func_type = ASRUtils::TYPE(ASR::make_FunctionType_t(
                al, loc, cleanup_arg_types.p, cleanup_arg_types.n,
                nullptr, ASR::abiType::BindC, ASR::deftypeType::Interface,
                nullptr, false, false, false, false, false, nullptr, 0, false,
                ASR::exec_spaceType::Host));
            ASR::ttype_t *cleanup_ptr_type = ASRUtils::TYPE(
                ASR::make_Pointer_t(al, loc, cleanup_func_type));
            ASR::expr_t *final_proc = b.Variable(fn_symtab, "final_proc", cleanup_ptr_type,
                ASR::intentType::In, cleanup_iface, ASR::abiType::BindC, false);
#else
            ASR::expr_t *final_func = b.Variable(fn_symtab, "final_func", cptr,
                ASR::intentType::In, nullptr, ASR::abiType::Source, false);
#endif
            ASR::expr_t *handle_var = make_struct_var(fn_symtab, loc, "coarray_handle",
                handle_struct, ASR::intentType::Out, ASR::presenceType::Required, false);
            ASR::expr_t *alloc_mem = b.Variable(fn_symtab, "allocated_memory", cptr,
                ASR::intentType::Out, nullptr, ASR::abiType::Source, false);

            Vec<ASR::expr_t*> args; args.reserve(al, 9);
            args.push_back(al, lcobounds);
            args.push_back(al, ucobounds);
            args.push_back(al, size_arg);
#if CAF_PRIF_VERSION >= 8
            args.push_back(al, final_proc);
#else 
            args.push_back(al, final_func);
#endif
            args.push_back(al, handle_var);
            args.push_back(al, alloc_mem);
            declare_prif_status_args(fn_symtab, loc, args);
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }
        
        ASR::symbol_t* get_or_create_prif_team_type_struct(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string symbol_name = get_mangled_name("prif", "prif_team_type");
            if (ASR::symbol_t *existing = global_scope->get_symbol(symbol_name)) return existing;

            SymbolTable *struct_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::asr_t *struct_asr = ASR::make_Struct_t(
                al, loc, struct_symtab, s2c(al, symbol_name), nullptr,
                nullptr, 0, nullptr, 0, nullptr, 0,
                ASR::abiType::Source, ASR::accessType::Public,
                false, false, false, nullptr, 0, nullptr, nullptr, nullptr, 0, nullptr);
            ASR::symbol_t *struct_sym = ASR::down_cast<ASR::symbol_t>(struct_asr);
            ASR::Struct_t *struct_t = ASR::down_cast<ASR::Struct_t>(struct_sym);
            global_scope->add_symbol(symbol_name, struct_sym);
            std::string type_info_symbol_name = get_mangled_name("prif", "prif_dummy_team_descriptor");
            ASR::symbol_t* type_info_sym = get_or_create_dummy_struct(loc, type_info_symbol_name);
            ASR::ttype_t* type_info_type = ASRUtils::make_StructType_t_util(al, loc, type_info_sym, true);
            ASR::ttype_t *info_ptr_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, type_info_type ));
            declare_variable(struct_symtab, loc, "info", info_ptr_type, ASR::intentType::Local, type_info_sym, ASR::abiType::Source, ASR::accessType::Private, ASR::presenceType::Required, false);

            Vec<char*> members; members.reserve(al, 1);
            members.push_back(al, s2c(al, "info"));

            struct_t->m_members = members.p;
            struct_t->n_members = members.n;

            ASR::ttype_t *struct_type = ASRUtils::make_StructType_t_util(al, loc, struct_sym, true);
            struct_t->m_struct_signature = struct_type;

            return struct_sym;
        }

        static bool type_declaration_in_use(ASR::symbol_t *decl, SymbolTable *symtab) {
            for (auto &item : symtab->get_scope()) {
                ASR::symbol_t *sym = item.second;
                if (ASR::is_a<ASR::Variable_t>(*sym) &&
                        ASR::down_cast<ASR::Variable_t>(sym)->m_type_declaration == decl) {
                    return true;
                }
                if (SymbolTable *child = ASRUtils::symbol_symtab(sym)) {
                    if (type_declaration_in_use(decl, child)) return true;
                }
            }
            return false;
        }

        // Rebuild `t` with the team type replaced by prif_team_type, keeping
        // any array / allocatable / pointer wrapping.
        ASR::ttype_t* retype_team_ttype(ASR::ttype_t *t, ASR::symbol_t *prif_decl) {
            // Keep the location of the node being replaced.
            const Location &tloc = t->base.loc;
            if (ASR::is_a<ASR::Allocatable_t>(*t)) {
                ASR::Allocatable_t *at = ASR::down_cast<ASR::Allocatable_t>(t);
                return ASRUtils::TYPE(ASR::make_Allocatable_t(al, tloc,
                    retype_team_ttype(at->m_type, prif_decl)));
            }
            if (ASR::is_a<ASR::Pointer_t>(*t)) {
                ASR::Pointer_t *pt = ASR::down_cast<ASR::Pointer_t>(t);
                return ASRUtils::TYPE(ASR::make_Pointer_t(al, tloc,
                    retype_team_ttype(pt->m_type, prif_decl)));
            }
            if (ASR::is_a<ASR::Array_t>(*t)) {
                ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(t);
                return ASRUtils::TYPE(ASR::make_Array_t(al, tloc,
                    retype_team_ttype(arr->m_type, prif_decl),
                    arr->m_dims, arr->n_dims, arr->m_physical_type,
                    arr->m_memory_space));
            }
            LCOMPILERS_ASSERT(ASR::is_a<ASR::StructType_t>(*t));
            return ASRUtils::make_StructType_t_util(al, tloc, prif_decl, true);
        }

        void collect_team_variables(SymbolTable *symtab, std::vector<ASR::Variable_t*> &vars,
                std::vector<ASR::symbol_t*> &struct_owners) {
            for (auto &item : symtab->get_scope()) {
                ASR::symbol_t *sym = item.second;
                if (ASR::is_a<ASR::Variable_t>(*sym)) {
                    ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
                    if (v->m_type_declaration != nullptr &&
                            ASRUtils::is_iso_fortran_env_team_type_symbol(
                                unit.m_symtab, v->m_type_declaration)) {
                        vars.push_back(v);
                        // A struct's dependency list names the types of its members.
                        if (symtab->asr_owner != nullptr &&
                                ASR::is_a<ASR::symbol_t>(*symtab->asr_owner)) {
                            ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(symtab->asr_owner);
                            if (ASR::is_a<ASR::Struct_t>(*owner) &&
                                    std::find(struct_owners.begin(), struct_owners.end(), owner)
                                        == struct_owners.end()) {
                                struct_owners.push_back(owner);
                            }
                        }
                    }
                } else if (SymbolTable *child = ASRUtils::symbol_symtab(sym)) {
                    collect_team_variables(child, vars, struct_owners);
                }
            }
        }

        // Retype every variable of iso_fortran_env's team_type (scalars, arrays,
        // components, dummy arguments, ...) to prif_team_type, so that every team
        // value seen by the lowering has PRIF's type.
        void retype_all_team_variables(const Location &loc) {
            std::vector<ASR::Variable_t*> vars;
            std::vector<ASR::symbol_t*> struct_owners;
            collect_team_variables(unit.m_symtab, vars, struct_owners);
            if (vars.empty()) return;
            ASR::symbol_t *prif_decl = get_or_create_prif_team_type_struct(loc);
            std::vector<ASR::symbol_t*> orig_decls;
            for (ASR::Variable_t *v : vars) {
                orig_decls.push_back(v->m_type_declaration);
                v->m_type_declaration = prif_decl;
                v->m_type = retype_team_ttype(v->m_type, prif_decl);
            }
            // A struct's dependency list names the types of its members, so in
            // the structs touched above, replace the old team type by PRIF's.
            std::vector<std::string> orig_names;
            for (ASR::symbol_t *orig_decl : orig_decls) {
                orig_names.push_back(ASRUtils::symbol_name(orig_decl));
            }
            std::string prif_name = ASRUtils::symbol_name(prif_decl);
            for (ASR::symbol_t *owner : struct_owners) {
                ASR::Struct_t *st = ASR::down_cast<ASR::Struct_t>(owner);
                Vec<char*> deps; deps.reserve(al, st->n_dependencies + 1);
                bool has_prif = false;
                for (size_t i = 0; i < st->n_dependencies; i++) {
                    std::string dep = st->m_dependencies[i];
                    if (dep == prif_name) has_prif = true;
                    bool is_orig = false;
                    for (auto &n : orig_names) {
                        if (n == dep) is_orig = true;
                    }
                    if (!is_orig) deps.push_back(al, st->m_dependencies[i]);
                }
                if (!has_prif) deps.push_back(al, s2c(al, prif_name));
                st->m_dependencies = deps.p;
                st->n_dependencies = deps.size();
            }
            // Drop the import, not the type defined in iso_fortran_env,
            // and only once nothing else still names it.
            for (ASR::symbol_t *orig_decl : orig_decls) {
                if (!ASR::is_a<ASR::ExternalSymbol_t>(*orig_decl)) continue;
                SymbolTable *parent_symtab = ASRUtils::symbol_parent_symtab(orig_decl);
                LCOMPILERS_ASSERT(parent_symtab != nullptr);
                std::string sym_name = std::string(ASRUtils::symbol_name(orig_decl));
                if (parent_symtab->get_symbol(sym_name) == orig_decl &&
                        !type_declaration_in_use(orig_decl, parent_symtab)) {
                    parent_symtab->erase_symbol(sym_name);
                }
            }
        }

        ASR::symbol_t* get_or_create_prif_init_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_init");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *int32_type = int32;
            // exit_code: integer(c_int), intent(out), optional
            ASR::symbol_t *ec_sym = declare_variable(
                fn_symtab, loc, "stat", int32_type, ASR::intentType::Out, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::expr_t *ec_expr = ASRUtils::EXPR(ASR::make_Var_t(al, loc, ec_sym));
            Vec<ASR::expr_t*> args; args.reserve(al, 1);
            args.push_back(al, ec_expr);
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        ASR::symbol_t* get_or_create_prif_num_images_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_num_images");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *int32_type = int32;
            
            ASR::symbol_t *ni_sym = declare_variable(
                fn_symtab, loc, "num_images", int32_type, ASR::intentType::Out, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::expr_t *ni_expr = ASRUtils::EXPR(ASR::make_Var_t(al, loc, ni_sym));
            Vec<ASR::expr_t*> args; args.reserve(al, 1);
            args.push_back(al, ni_expr);
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        // prif_num_images_with_team(team, num_images)
        ASR::symbol_t* get_or_create_prif_num_images_with_team_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_num_images_with_team");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);

            ASR::symbol_t *team_type_sym = get_or_create_prif_team_type_struct(loc);
            ASR::ttype_t *team_type = ASRUtils::make_StructType_t_util(al, loc, team_type_sym, true);
            ASR::symbol_t *team_sym = declare_variable(
                fn_symtab, loc, "team", team_type, ASR::intentType::In, team_type_sym,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::symbol_t *ni_sym = declare_variable(
                fn_symtab, loc, "num_images", int32, ASR::intentType::Out, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);

            Vec<ASR::expr_t*> args; args.reserve(al, 2);
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, team_sym)));
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, ni_sym)));
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, true, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        // prif_num_images_with_team_number(team_number, num_images)
        ASR::symbol_t* get_or_create_prif_num_images_with_team_number_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_num_images_with_team_number");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));

            ASR::symbol_t *tn_sym = declare_variable(
                fn_symtab, loc, "team_number", int64_type, ASR::intentType::In, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::symbol_t *ni_sym = declare_variable(
                fn_symtab, loc, "num_images", int32, ASR::intentType::Out, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);

            Vec<ASR::expr_t*> args; args.reserve(al, 2);
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, tn_sym)));
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, ni_sym)));
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        ASR::symbol_t* get_or_create_prif_this_image_no_coarray_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_this_image_no_coarray");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *int32_type = int32;

            ASR::symbol_t *team_type_sym = get_or_create_prif_team_type_struct(loc);
            ASR::ttype_t *team_type = ASRUtils::make_StructType_t_util(al, loc, team_type_sym, true);

            ASR::symbol_t *team_sym = declare_variable(
                fn_symtab, loc, "team", team_type, ASR::intentType::In, team_type_sym,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Optional, false);
            ASR::expr_t *team_expr = ASRUtils::EXPR(ASR::make_Var_t(al, loc, team_sym));

            ASR::symbol_t *ti_sym = declare_variable(
                fn_symtab, loc, "this_image", int32_type, ASR::intentType::Out, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::expr_t *ti_expr = ASRUtils::EXPR(ASR::make_Var_t(al, loc, ti_sym));

            Vec<ASR::expr_t*> args; args.reserve(al, 2);
            args.push_back(al, team_expr);
            args.push_back(al, ti_expr);

            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, true, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        // prif_team_number(team, team_number)
        ASR::symbol_t* get_or_create_prif_team_number_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_team_number");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));

            ASR::symbol_t *team_type_sym = get_or_create_prif_team_type_struct(loc);
            ASR::ttype_t *team_type = ASRUtils::make_StructType_t_util(al, loc, team_type_sym, true);
            ASR::symbol_t *team_sym = declare_variable(
                fn_symtab, loc, "team", team_type, ASR::intentType::In, team_type_sym,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Optional, false);
            ASR::symbol_t *tn_sym = declare_variable(
                fn_symtab, loc, "team_number", int64_type, ASR::intentType::Out, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);

            Vec<ASR::expr_t*> args; args.reserve(al, 2);
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, team_sym)));
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, tn_sym)));
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, true, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        ASR::symbol_t* get_or_create_prif_stop_sub(const Location &loc) {
            return get_or_create_prif_stop_like_sub(loc, "prif_stop");
        }

        ASR::symbol_t* get_or_create_prif_error_stop_sub(const Location &loc) {
            return get_or_create_prif_stop_like_sub(loc, "prif_error_stop");
        }

        // ERROR STOP becomes a call of prif_error_stop, so that PRIF takes
        // care of terminating all the images. The stop code is passed as
        // stop_code_int or stop_code_char. An integer stop code of another
        // kind is converted to integer(4), as an exit status cannot be wider.
        // F2023 requires a scalar default character or scalar integer.
        ASR::stmt_t* make_prif_error_stop_call(const Location &loc, ASR::expr_t *code) {
            return make_prif_stop_like_call(loc, code, true);
        }

        // STOP becomes a call of prif_stop, for the same reason and with the
        // same rules for the stop code as ERROR STOP above.
        ASR::stmt_t* make_prif_stop_call(const Location &loc, ASR::expr_t *code) {
            return make_prif_stop_like_call(loc, code, false);
        }

        ASR::stmt_t* make_prif_stop_like_call(const Location &loc, ASR::expr_t *code,
                bool is_error_stop) {
            ASR::expr_t *sci = nullptr, *scc = nullptr;
            if (code) {
                ASR::ttype_t *t = ASRUtils::expr_type(code);
                LCOMPILERS_ASSERT(!ASRUtils::is_array(t));
                if (ASRUtils::is_integer(*t)) {
                    if (ASRUtils::extract_kind_from_ttype_t(t) != 4) {
                        ASR::ttype_t *i4 = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
                        sci = ASRUtils::EXPR(ASR::make_Cast_t(al, loc, code,
                            ASR::cast_kindType::IntegerToInteger, i4, nullptr, nullptr));
                    } else {
                        sci = code;
                    }
                } else if (ASRUtils::is_string_only(t)) {
                    LCOMPILERS_ASSERT(ASRUtils::extract_kind_from_ttype_t(t) == 1);
                    scc = code;
                } else {
                    LCOMPILERS_ASSERT_MSG(false, "the stop code must be an integer or a character");
                }
            }
            ASR::symbol_t *stop_sub = is_error_stop ? get_or_create_prif_error_stop_sub(loc)
                : get_or_create_prif_stop_sub(loc);
            Vec<ASR::call_arg_t> args; args.reserve(al, 3);
            ASR::call_arg_t quiet_arg; quiet_arg.loc = loc;
            quiet_arg.m_value = ASRUtils::EXPR(ASR::make_LogicalConstant_t(
                al, loc, false, ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 1))));
            ASR::call_arg_t sci_arg; sci_arg.loc = loc; sci_arg.m_value = sci;
            ASR::call_arg_t scc_arg; scc_arg.loc = loc; scc_arg.m_value = scc;
            args.push_back(al, quiet_arg);
            args.push_back(al, sci_arg);
            args.push_back(al, scc_arg);
            return ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, stop_sub, nullptr, args.p, args.n, nullptr, false));
        }

        ASR::symbol_t* get_or_create_prif_stop_like_sub(const Location &loc, const std::string &prif_name) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", prif_name);
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *logical_type = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 1));
            ASR::ttype_t *int32_type = int32;
            ASR::ttype_t *str_type = ASRUtils::TYPE(ASR::make_String_t(
                al, loc, 1, nullptr,
                ASR::string_length_kindType::AssumedLength,
                ASR::string_physical_typeType::DescriptorString));
            ASR::expr_t *quiet = b.Variable(fn_symtab, "quiet", logical_type,
                ASR::intentType::In, nullptr, ASR::abiType::Source, false);
            // stop_code_int: integer(c_int), intent(in), optional
            ASR::symbol_t *sci_sym = declare_variable(
                fn_symtab, loc, "stop_code_int", int32_type, ASR::intentType::In, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Optional, false);
            ASR::expr_t *sci = ASRUtils::EXPR(ASR::make_Var_t(al, loc, sci_sym));
            // stop_code_char: character(*), intent(in), optional
            ASR::symbol_t *scc_sym = declare_variable(
                fn_symtab, loc, "stop_code_char", str_type, ASR::intentType::In, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Optional, false);
            ASR::expr_t *scc = ASRUtils::EXPR(ASR::make_Var_t(al, loc, scc_sym));
            Vec<ASR::expr_t*> args; args.reserve(al, 3);
            args.push_back(al, quiet);
            args.push_back(al, sci);
            args.push_back(al, scc);
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }


        ASR::symbol_t* get_or_create_prif_change_team_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_change_team");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            
            ASR::symbol_t *team_type_sym = get_or_create_prif_team_type_struct(loc);
            ASR::ttype_t *team_type = ASRUtils::make_StructType_t_util(al, loc, team_type_sym, true);

            ASR::symbol_t *team_sym = declare_variable(
                fn_symtab, loc, "team", team_type, ASR::intentType::In, team_type_sym,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::expr_t *team = ASRUtils::EXPR(ASR::make_Var_t(al, loc, team_sym));

            Vec<ASR::expr_t*> args; args.reserve(al, 4);
            args.push_back(al, team);
            declare_prif_status_args(fn_symtab, loc, args);

            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, true, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        ASR::stmt_t* make_prif_change_team_call(const Location &loc,
                                             ASR::expr_t *team,
                                             ASR::expr_t *stat = nullptr,
                                             ASR::expr_t *errmsg = nullptr,
                                             ASR::expr_t *errmsg_alloc = nullptr) {
            ASR::symbol_t *sub = get_or_create_prif_change_team_sub(loc);
            select_errmsg_arg(errmsg, errmsg_alloc);
            
            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 4);

            ASR::call_arg_t arg1; arg1.loc = loc; arg1.m_value = team;
            ASR::call_arg_t arg2; arg2.loc = loc; arg2.m_value = stat;
            ASR::call_arg_t arg3; arg3.loc = loc; arg3.m_value = errmsg;
            ASR::call_arg_t arg4; arg4.loc = loc; arg4.m_value = errmsg_alloc;

            call_args.push_back(al, arg1);
            call_args.push_back(al, arg2);
            call_args.push_back(al, arg3);
            call_args.push_back(al, arg4);

            return ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, sub, nullptr, call_args.p, call_args.n, nullptr, false));
        }

        ASR::symbol_t* get_or_create_prif_end_team_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_end_team");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);

            Vec<ASR::expr_t*> args; args.reserve(al, 3);
            declare_prif_status_args(fn_symtab, loc, args);

            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, true, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        ASR::stmt_t* make_prif_end_team_call(const Location &loc,
                                             ASR::expr_t *stat = nullptr,
                                             ASR::expr_t *errmsg = nullptr,
                                             ASR::expr_t *errmsg_alloc = nullptr) {
            ASR::symbol_t *sub = get_or_create_prif_end_team_sub(loc);
            select_errmsg_arg(errmsg, errmsg_alloc);
            
            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 3);

            ASR::call_arg_t arg1; arg1.loc = loc; arg1.m_value = stat;
            ASR::call_arg_t arg2; arg2.loc = loc; arg2.m_value = errmsg;
            ASR::call_arg_t arg3; arg3.loc = loc; arg3.m_value = errmsg_alloc;

            call_args.push_back(al, arg1);
            call_args.push_back(al, arg2);
            call_args.push_back(al, arg3);

            return ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, sub, nullptr, call_args.p, call_args.n, nullptr, false));
        }

        // prif_alias_create(source_handle, alias_lcobounds, alias_ucobounds,
        //                   data_pointer_offset, alias_handle)
        ASR::symbol_t* get_or_create_prif_alias_create_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_alias_create");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::symbol_t *handle_struct = get_or_create_prif_coarray_handle_struct(loc);
            ASR::expr_t *source_handle = make_struct_var(fn_symtab, loc, "source_handle",
                handle_struct, ASR::intentType::In, ASR::presenceType::Required, false);
            Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
            ASR::dimension_t d; d.loc = loc; d.m_start = nullptr; d.m_length = nullptr;
            dims.push_back(al, d);
            ASR::ttype_t *i64_arr = ASRUtils::make_Array_t_util(al, loc, int64, dims.p, dims.n);
            ASR::expr_t *alias_lcobounds = b.Variable(fn_symtab, "alias_lcobounds", i64_arr,
                ASR::intentType::In, nullptr, ASR::abiType::Source, false);
            ASR::expr_t *alias_ucobounds = b.Variable(fn_symtab, "alias_ucobounds", i64_arr,
                ASR::intentType::In, nullptr, ASR::abiType::Source, false);
            ASR::expr_t *data_pointer_offset = b.Variable(fn_symtab, "data_pointer_offset", int64,
                ASR::intentType::In, nullptr, ASR::abiType::Source, false);
            ASR::expr_t *alias_handle = make_struct_var(fn_symtab, loc, "alias_handle",
                handle_struct, ASR::intentType::Out, ASR::presenceType::Required, false);

            Vec<ASR::expr_t*> args; args.reserve(al, 5);
            args.push_back(al, source_handle);
            args.push_back(al, alias_lcobounds);
            args.push_back(al, alias_ucobounds);
            args.push_back(al, data_pointer_offset);
            args.push_back(al, alias_handle);
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        // prif_alias_destroy(alias_handle)
        ASR::symbol_t* get_or_create_prif_alias_destroy_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_alias_destroy");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASR::symbol_t *handle_struct = get_or_create_prif_coarray_handle_struct(loc);
            ASR::expr_t *alias_handle = make_struct_var(fn_symtab, loc, "alias_handle",
                handle_struct, ASR::intentType::In, ASR::presenceType::Required, false);

            Vec<ASR::expr_t*> args; args.reserve(al, 1);
            args.push_back(al, alias_handle);
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        // Declare the alias handle of each associate name of a CHANGE TEAM
        // statement, and file it as the associate name's companion. This is
        // done for every construct before any is lowered: a construct nested
        // in another, whose selector is an associate name of the outer one,
        // is in the outer one's scope, which is lowered before its body. The
        // associate name has no storage of its own, so no data companion.
        void declare_coarray_association_companions(const ASR::ChangeTeam_t &x) {
            const Location &loc = x.base.base.loc;
            ASR::symbol_t *handle_struct = get_or_create_prif_coarray_handle_struct(loc);
            for (size_t i = 0; i < x.n_coarray_associations; i++) {
                ASR::symbol_t *name_sym = ASR::down_cast<ASR::Var_t>(
                    x.m_coarray_associations[i].m_associate_name)->m_v;
                ASR::Variable_t *name_var = ASR::down_cast<ASR::Variable_t>(name_sym);
                ASR::ttype_t *handle_type = ASRUtils::make_StructType_t_util(
                    al, loc, handle_struct, true);
                ASR::symbol_t *alias_handle_sym = declare_variable(
                    ASRUtils::symbol_parent_symtab(name_sym), loc,
                    std::string(name_var->m_name) + "__coarray_handle",
                    handle_type, ASR::intentType::Local, handle_struct,
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::presenceType::Required, false);
                coarray_companions[name_sym] = {alias_handle_sym, nullptr};
                original_types[name_sym] = name_var->m_type;
            }
        }

        // Establish the coarray associations of a CHANGE TEAM statement, right
        // after the team has changed, and end them right before it changes
        // back. Each associate name gets an alias handle of its own cobounds
        // for the selector's storage, which is the handle every coindexed
        // reference to it and every cobound query of it uses, and it is
        // pointer associated with the selector, through which every local
        // reference to it goes.
        void make_coarray_association_stmts(const Location &loc,
                ASR::coarray_association_t *assocs, size_t n_assocs,
                Vec<ASR::stmt_t*> &create_body, Vec<ASR::stmt_t*> &destroy_body) {
            if (n_assocs == 0) return;
            ASRUtils::ASRBuilder b(al, loc);
            ASR::symbol_t *create_sub = get_or_create_prif_alias_create_sub(loc);
            ASR::symbol_t *destroy_sub = get_or_create_prif_alias_destroy_sub(loc);
            for (size_t i = 0; i < n_assocs; i++) {
                ASR::expr_t *name_expr = assocs[i].m_associate_name;
                ASR::expr_t *selector = assocs[i].m_selector;
                ASR::symbol_t *name_sym = ASR::down_cast<ASR::Var_t>(name_expr)->m_v;
                ASR::Variable_t *name_var = ASR::down_cast<ASR::Variable_t>(name_sym);
                LCOMPILERS_ASSERT(name_var->n_codims > 0);
                LCOMPILERS_ASSERT(ASRUtils::is_pointer(name_var->m_type));

                ASR::symbol_t *alias_handle_sym = get_coarray_companions(name_sym).first;

                ASR::expr_t *lcobounds = nullptr;
                ASR::expr_t *ucobounds = nullptr;
                make_cobounds_arrays(loc, name_var->m_codims, name_var->n_codims,
                    int64, lcobounds, ucobounds);
                ASR::expr_t *alias_handle = ASRUtils::EXPR(
                    ASR::make_Var_t(al, loc, alias_handle_sym));

                Vec<ASR::call_arg_t> create_args; create_args.reserve(al, 5);
                ASR::call_arg_t a1; a1.loc = loc;
                a1.m_value = make_prif_handle_expr(loc, selector);
                // The cobounds are assumed-shape dummies of
                // prif_alias_create, so they are passed by descriptor.
                ASR::call_arg_t a2; a2.loc = loc;
                a2.m_value = ASRUtils::cast_to_descriptor(al, lcobounds);
                ASR::call_arg_t a3; a3.loc = loc;
                a3.m_value = ASRUtils::cast_to_descriptor(al, ucobounds);
                // The associate name is associated with the whole selector.
                ASR::call_arg_t a4; a4.loc = loc; a4.m_value = b.i64(0);
                ASR::call_arg_t a5; a5.loc = loc; a5.m_value = alias_handle;
                create_args.push_back(al, a1);
                create_args.push_back(al, a2);
                create_args.push_back(al, a3);
                create_args.push_back(al, a4);
                create_args.push_back(al, a5);
                create_body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(
                    al, loc, create_sub, nullptr,
                    create_args.p, create_args.n, nullptr, false)));
                create_body.push_back(al, ASRUtils::STMT(ASR::make_Associate_t(
                    al, loc, name_expr, selector,
                    ASR::pointer_bounds_formType::NoPointerBounds)));

                Vec<ASR::call_arg_t> destroy_args; destroy_args.reserve(al, 1);
                ASR::call_arg_t d1; d1.loc = loc; d1.m_value = alias_handle;
                destroy_args.push_back(al, d1);
                destroy_body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(
                    al, loc, destroy_sub, nullptr,
                    destroy_args.p, destroy_args.n, nullptr, false)));
            }
        }

        ASR::symbol_t* get_or_create_prif_get_team_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_get_team");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASR::ttype_t *int32_type = int32;

            ASR::symbol_t *team_type_sym = get_or_create_prif_team_type_struct(loc);
            ASR::ttype_t *team_type = ASRUtils::make_StructType_t_util(al, loc, team_type_sym, true);

            ASR::symbol_t *level_sym = declare_variable(
                fn_symtab, loc, "level", int32_type, ASR::intentType::In, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Optional, false);
            ASR::expr_t *level = ASRUtils::EXPR(ASR::make_Var_t(al, loc, level_sym));

            ASR::symbol_t *team_sym = declare_variable(
                fn_symtab, loc, "team", team_type, ASR::intentType::Out, team_type_sym,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::expr_t *team = ASRUtils::EXPR(ASR::make_Var_t(al, loc, team_sym));

            Vec<ASR::expr_t*> args; args.reserve(al, 2);
            args.push_back(al, level);
            args.push_back(al, team);

            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        // get_team() used anywhere but as the right-hand side of an assignment:
        // a function returning the team, wrapping the prif_get_team subroutine.
        ASR::symbol_t* get_or_create_prif_get_team_wrapper(const Location &loc, bool with_level) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = with_level ? "lcompilers_prif_get_team_level"
                                              : "lcompilers_prif_get_team";
            std::string dep_name = get_mangled_name("prif", "prif_get_team");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASR::symbol_t *team_type_sym = get_or_create_prif_team_type_struct(loc);
            ASR::ttype_t *team_type = ASRUtils::make_StructType_t_util(al, loc, team_type_sym, true);

            ASR::symbol_t *ret_sym = declare_variable(
                fn_symtab, loc, sym_name, team_type, ASR::intentType::ReturnVar, team_type_sym,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);

            Vec<ASR::expr_t*> fargs; fargs.reserve(al, 1);
            ASR::expr_t *level_expr = nullptr;
            if (with_level) {
                ASR::symbol_t *level_sym = declare_variable(
                    fn_symtab, loc, "level", int32, ASR::intentType::In, nullptr,
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::presenceType::Required, false);
                level_expr = ASRUtils::EXPR(ASR::make_Var_t(al, loc, level_sym));
                fargs.push_back(al, level_expr);
            }

            ASR::symbol_t *sub = get_or_create_prif_get_team_sub(loc);
            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 2);
            ASR::call_arg_t arg1; arg1.loc = loc; arg1.m_value = level_expr;
            ASR::call_arg_t arg2; arg2.loc = loc;
            arg2.m_value = ASRUtils::EXPR(ASR::make_Var_t(al, loc, ret_sym));
            call_args.push_back(al, arg1);
            call_args.push_back(al, arg2);

            Vec<ASR::stmt_t*> body; body.reserve(al, 1);
            body.push_back(al, ASRUtils::STMT(ASRUtils::make_SubroutineCall_t_util(
                al, loc, sub, sub, call_args.p, call_args.n, nullptr, nullptr, false)));

            Vec<char*> deps; deps.reserve(al, 1);
            deps.push_back(al, s2c(al, dep_name));

            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), deps.p, deps.n,
                fargs.p, fargs.n, body.p, body.n, ASRUtils::EXPR(ASR::make_Var_t(al, loc, ret_sym)),
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Implementation, nullptr,
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            ASR::symbol_t *wrapper_fn = ASR::down_cast<ASR::symbol_t>(fn);
            global_scope->add_symbol(sym_name, wrapper_fn);
            return wrapper_fn;
        }

        ASR::expr_t* make_prif_get_team_call_expr(const Location &loc, ASR::expr_t *level) {
            ASR::symbol_t *wrapper_fn = get_or_create_prif_get_team_wrapper(loc, level != nullptr);
            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 1);
            if (level) {
                // PRIF's `level` is a c_int, so convert other integer kinds.
                if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(level)) != 4) {
                    level = ASRUtils::EXPR(ASR::make_Cast_t(
                        al, loc, level, ASR::cast_kindType::IntegerToInteger,
                        int32, nullptr, nullptr));
                }
                ASR::call_arg_t arg; arg.loc = loc; arg.m_value = level;
                call_args.push_back(al, arg);
            }
            ASR::symbol_t *team_type_sym = get_or_create_prif_team_type_struct(loc);
            ASR::ttype_t *team_type = ASRUtils::make_StructType_t_util(al, loc, team_type_sym, true);
            return ASRUtils::EXPR(ASR::make_FunctionCall_t(
                al, loc, wrapper_fn, wrapper_fn, call_args.p, call_args.n,
                team_type, nullptr, nullptr));
        }

        ASR::symbol_t* get_or_create_prif_form_team_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_form_team");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *int32_type = int32;
            ASR::ttype_t *int64_type = int64;
            
            ASR::symbol_t *team_type_sym = get_or_create_prif_team_type_struct(loc);
            ASR::ttype_t *team_type = ASRUtils::make_StructType_t_util(al, loc, team_type_sym, true);

            ASR::symbol_t *team_number_sym = declare_variable(
                fn_symtab, loc, "team_number", int64_type, ASR::intentType::In, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::expr_t *team_number = ASRUtils::EXPR(ASR::make_Var_t(al, loc, team_number_sym));

            ASR::symbol_t *team_sym = declare_variable(
                fn_symtab, loc, "team", team_type, ASR::intentType::Out, team_type_sym,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::expr_t *team = ASRUtils::EXPR(ASR::make_Var_t(al, loc, team_sym));

            ASR::symbol_t *new_index_sym = declare_variable(
                fn_symtab, loc, "new_index", int32_type, ASR::intentType::In, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Optional, false);
            ASR::expr_t *new_index = ASRUtils::EXPR(ASR::make_Var_t(al, loc, new_index_sym));

            Vec<ASR::expr_t*> args; args.reserve(al, 6);
            args.push_back(al, team_number);
            args.push_back(al, team);
            args.push_back(al, new_index);
            declare_prif_status_args(fn_symtab, loc, args);

            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, true, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        ASR::stmt_t* make_prif_form_team_call(const Location &loc,
                                             ASR::expr_t *team_number,
                                             ASR::expr_t *team,
                                             ASR::expr_t *new_index = nullptr,
                                             ASR::expr_t *stat = nullptr,
                                             ASR::expr_t *errmsg = nullptr,
                                             ASR::expr_t *errmsg_alloc = nullptr) {
            ASR::symbol_t *sub = get_or_create_prif_form_team_sub(loc);
            select_errmsg_arg(errmsg, errmsg_alloc);
            
            // Note: team_number might be passed as int32, we should cast to int64
            ASRUtils::ASRBuilder b(al, loc);
            if (team_number) {
                if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(team_number)) != 8) {
                    team_number = b.i2i_t(team_number, int64);
                }
            }
            
            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 6);

            ASR::call_arg_t arg1; arg1.loc = loc; arg1.m_value = team_number;
            ASR::call_arg_t arg2; arg2.loc = loc; arg2.m_value = team;
            ASR::call_arg_t arg3; arg3.loc = loc; arg3.m_value = new_index;
            ASR::call_arg_t arg4; arg4.loc = loc; arg4.m_value = stat;
            ASR::call_arg_t arg5; arg5.loc = loc; arg5.m_value = errmsg;
            ASR::call_arg_t arg6; arg6.loc = loc; arg6.m_value = errmsg_alloc;

            call_args.push_back(al, arg1);
            call_args.push_back(al, arg2);
            call_args.push_back(al, arg3);
            call_args.push_back(al, arg4);
            call_args.push_back(al, arg5);
            call_args.push_back(al, arg6);

            return ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, sub, nullptr, call_args.p, call_args.n, nullptr, false));
        }

        ASR::symbol_t* get_or_create_prif_sync_all_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_sync_all");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);

            Vec<ASR::expr_t*> args; args.reserve(al, 3);
            declare_prif_status_args(fn_symtab, loc, args);

            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }
        ASR::symbol_t* get_or_create_prif_sync_images_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_sync_images");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *int32_type = int32;
            
            Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
            ASR::dimension_t d; d.loc = loc; d.m_start = nullptr; d.m_length = nullptr;
            dims.push_back(al, d);
            ASR::ttype_t *image_set_type_assumed = ASRUtils::make_Array_t_util(al, loc, int32_type, dims.p, dims.n);
                
            ASR::symbol_t *image_set_sym = declare_variable(
                fn_symtab, loc, "image_set", image_set_type_assumed, ASR::intentType::In, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Optional, false);
            ASR::expr_t *image_set = ASRUtils::EXPR(ASR::make_Var_t(al, loc, image_set_sym));
            
            Vec<ASR::expr_t*> args; args.reserve(al, 4);
            args.push_back(al, image_set);
            
            declare_prif_status_args(fn_symtab, loc, args);
            
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }


        ASR::symbol_t* get_or_create_prif_sync_memory_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_sync_memory");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            Vec<ASR::expr_t*> args; args.reserve(al, 3);
            declare_prif_status_args(fn_symtab, loc, args);
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        ASR::symbol_t* get_or_create_prif_sync_team_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_sync_team");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::symbol_t *team_type_sym = get_or_create_prif_team_type_struct(loc);
            ASR::ttype_t *team_type = ASRUtils::make_StructType_t_util(al, loc, team_type_sym, true);

            ASR::symbol_t *team_sym = declare_variable(
                fn_symtab, loc, "team", team_type, ASR::intentType::In, team_type_sym,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::expr_t *team = ASRUtils::EXPR(ASR::make_Var_t(al, loc, team_sym));

            Vec<ASR::expr_t*> args; args.reserve(al, 4);
            args.push_back(al, team);
            declare_prif_status_args(fn_symtab, loc, args);
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        void declare_prif_status_args(SymbolTable *fn_symtab, const Location &loc, Vec<ASR::expr_t*> &args) {
            ASR::ttype_t *str_type = ASRUtils::TYPE(ASR::make_String_t(
                al, loc, 1, nullptr,
                ASR::string_length_kindType::AssumedLength,
                ASR::string_physical_typeType::DescriptorString));

            ASR::symbol_t *stat_sym = declare_variable(
                fn_symtab, loc, "stat", int32, ASR::intentType::Out, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Optional, false);
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, stat_sym)));

            ASR::symbol_t *errmsg_sym = declare_variable(
                fn_symtab, loc, "errmsg", str_type, ASR::intentType::InOut, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Optional, false);
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, errmsg_sym)));

            ASR::symbol_t *errmsg_alloc_sym = declare_variable(
                fn_symtab, loc, "errmsg_alloc", allocatable_deferred_string(), ASR::intentType::InOut, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Optional, false);
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, errmsg_alloc_sym)));
        }

        void select_errmsg_arg(ASR::expr_t *&errmsg, ASR::expr_t *&errmsg_alloc) {
            if (errmsg &&
                ASRUtils::is_allocatable(ASRUtils::expr_type(errmsg))) {
                errmsg_alloc = errmsg;
                errmsg = nullptr;
            }
        }
        ASR::symbol_t* get_or_create_prif_collective_sub(const Location &loc, const std::string &prif_name,
                const std::string &image_arg_name = "result_image",
                ASR::presenceType image_presence = ASR::presenceType::Optional) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", prif_name);
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *int32_type = int32;

            std::string derived_type_name = "~assumed_type";
            ASR::symbol_t *type_declaration = global_scope->resolve_symbol(derived_type_name);
            if (!type_declaration) {
                SymbolTable *struct_symtab = al.make_new<SymbolTable>(global_scope);
                ASR::asr_t* dtype = ASR::make_Struct_t(al, loc, struct_symtab,
                                                s2c(al, derived_type_name), nullptr, nullptr, 0, nullptr, 0,
                                                nullptr, 0, ASR::abiType::Source, ASR::accessType::Public, false, true, false,
                                                nullptr, 0, nullptr, nullptr, nullptr, 0, nullptr);
                ASR::symbol_t* struct_symbol = ASR::down_cast<ASR::symbol_t>(dtype);
                ASR::ttype_t* struct_type = ASRUtils::make_StructType_t_util(al, loc, struct_symbol, true);
                ASR::Struct_t* struct_ = ASR::down_cast<ASR::Struct_t>(struct_symbol);
                struct_->m_struct_signature = struct_type;
                type_declaration = struct_symbol;
                global_scope->add_symbol(derived_type_name, type_declaration);
            }
            ASR::ttype_t * assumed_type = ASRUtils::make_StructType_t_util(al, loc, type_declaration, false);
            ASR::ttype_t * a_type_assumed = ASRUtils::TYPE(ASR::make_Array_t(al, loc, assumed_type, nullptr, 0, ASR::array_physical_typeType::AssumedRankArray, ASR::memory_spaceType::Global));

            ASR::symbol_t *a_sym = declare_variable(
                fn_symtab, loc, "a", a_type_assumed, ASR::intentType::InOut, type_declaration,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::down_cast<ASR::Variable_t>(a_sym)->m_target_attr = true;
            ASR::expr_t *a = ASRUtils::EXPR(ASR::make_Var_t(al, loc, a_sym));

            ASR::symbol_t *image_sym = declare_variable(
                fn_symtab, loc, image_arg_name, int32_type, ASR::intentType::In, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                image_presence, false);
            ASR::expr_t *image = ASRUtils::EXPR(ASR::make_Var_t(al, loc, image_sym));

            Vec<ASR::expr_t*> args; args.reserve(al, 5);
            args.push_back(al, a);
            args.push_back(al, image);
            declare_prif_status_args(fn_symtab, loc, args);

            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        ASR::symbol_t* get_or_create_prif_co_minmax_character_sub(const Location &loc, const std::string &prif_name) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", prif_name);
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *int32_type = int32;

            ASR::ttype_t *a_char_type = ASRUtils::TYPE(ASR::make_String_t(
                al, loc, 1, nullptr,
                ASR::string_length_kindType::AssumedLength,
                ASR::string_physical_typeType::DescriptorString));
            ASR::ttype_t *a_type_assumed = ASRUtils::TYPE(ASR::make_Array_t(
                al, loc, a_char_type, nullptr, 0,
                ASR::array_physical_typeType::AssumedRankArray, ASR::memory_spaceType::Global));

            ASR::symbol_t *a_sym = declare_variable(
                fn_symtab, loc, "a", a_type_assumed, ASR::intentType::InOut, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::down_cast<ASR::Variable_t>(a_sym)->m_target_attr = true;
            ASR::expr_t *a = ASRUtils::EXPR(ASR::make_Var_t(al, loc, a_sym));

            ASR::symbol_t *res_img_sym = declare_variable(
                fn_symtab, loc, "result_image", int32_type, ASR::intentType::In, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Optional, false);
            ASR::expr_t *res_img = ASRUtils::EXPR(ASR::make_Var_t(al, loc, res_img_sym));

            Vec<ASR::expr_t*> args; args.reserve(al, 5);
            args.push_back(al, a);
            args.push_back(al, res_img);
            declare_prif_status_args(fn_symtab, loc, args);

            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        ASR::symbol_t* get_or_create_prif_co_broadcast_cptr_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_co_broadcast_cptr");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *int32_type = int32;
            // Define c_ptr type and size_in_bytes type (integer 8 / c_size_t)
            ASR::ttype_t *c_ptr_type = ASRUtils::TYPE(ASR::make_CPtr_t(al, loc, ASR::cptr_kindType::CPtrUnspecified));
            ASR::ttype_t *size_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));

            ASR::symbol_t *a_ptr_sym = declare_variable(
                fn_symtab, loc, "a_ptr", c_ptr_type, ASR::intentType::In, nullptr,
                ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);
            ASR::expr_t *a_ptr_arg = ASRUtils::EXPR(ASR::make_Var_t(al, loc, a_ptr_sym));

            ASR::symbol_t *size_sym = declare_variable(
                fn_symtab, loc, "size_in_bytes", size_type, ASR::intentType::In, nullptr,
                ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);
            ASR::expr_t *size_arg = ASRUtils::EXPR(ASR::make_Var_t(al, loc, size_sym));

            ASR::symbol_t *image_sym = declare_variable(
                fn_symtab, loc, "source_image", int32_type, ASR::intentType::In, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::expr_t *image_arg = ASRUtils::EXPR(ASR::make_Var_t(al, loc, image_sym));

            Vec<ASR::expr_t*> args; args.reserve(al, 6);
            args.push_back(al, a_ptr_arg);
            args.push_back(al, size_arg);
            args.push_back(al, image_arg);
            declare_prif_status_args(fn_symtab, loc, args); // Adds stat, errmsg, errmsg_alloc

            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        void make_static_struct_broadcast(Allocator &al, const Location &loc, ASR::expr_t *payload,
                    ASR::expr_t *source_image, ASR::expr_t *stat, ASR::expr_t *errmsg,
                   Vec<ASR::stmt_t*> &body)
        {
            ASR::ttype_t *payload_type = ASRUtils::expr_type(payload);
            int64_t s0_size = ASRUtils::get_type_byte_size(payload_type);
            ASR::symbol_t *struct_sym = ASRUtils::symbol_get_past_external(
                ASRUtils::get_struct_sym_from_struct_expr(payload));
            if (struct_sym != nullptr && ASR::is_a<ASR::Struct_t>(*struct_sym)) {
                auto [size, _align] = ASRUtils::compute_struct_type_size_align(
                    ASR::down_cast<ASR::Struct_t>(struct_sym));
                (void)_align;
                if (size > 0) {
                    int64_t n_elements = ASRUtils::get_fixed_size_of_array(payload_type);
                    s0_size = n_elements > 0 ? size * n_elements : size;
                }
            }

            ASR::ttype_t *int8_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            ASR::ttype_t *cptr_type = ASRUtils::TYPE(ASR::make_CPtr_t(al, loc, ASR::cptr_kindType::CPtrUnspecified));

            ASR::expr_t *payload_cptr = ASRUtils::EXPR(ASR::make_PointerToCPtr_t(
                al, loc, payload, cptr_type, nullptr));

            ASR::expr_t *size_expr = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                al, loc, s0_size, int8_type));

            ASR::stmt_t* new_call = make_prif_co_broadcast_cptr_call(
                loc, payload_cptr, size_expr, source_image, stat, errmsg, nullptr);

            body.push_back(al, new_call);
        }

        ASR::stmt_t* make_prif_co_minmaxsum_call(const Location &loc, const std::string &prif_name,
                                           ASR::expr_t *a,
                                           ASR::expr_t *result_image = nullptr,
                                           ASR::expr_t *stat = nullptr,
                                           ASR::expr_t *errmsg = nullptr,
                                           ASR::expr_t *errmsg_alloc = nullptr) {
            ASR::ttype_t *a_type = ASRUtils::expr_type(a);
            ASR::symbol_t *sub = ASRUtils::is_character(*a_type)
                                        ? get_or_create_prif_co_minmax_character_sub(loc, prif_name + "_character")
                                        : get_or_create_prif_collective_sub(loc, prif_name);
            select_errmsg_arg(errmsg, errmsg_alloc);
            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 5);
            
            ASR::call_arg_t arg1; arg1.loc = loc; arg1.m_value = a;
            ASR::call_arg_t arg2; arg2.loc = loc; arg2.m_value = result_image;
            ASR::call_arg_t arg3; arg3.loc = loc; arg3.m_value = stat;
            ASR::call_arg_t arg4; arg4.loc = loc; arg4.m_value = errmsg;
            ASR::call_arg_t arg5; arg5.loc = loc; arg5.m_value = errmsg_alloc;

            call_args.push_back(al, arg1);
            call_args.push_back(al, arg2);
            call_args.push_back(al, arg3);
            call_args.push_back(al, arg4);
            call_args.push_back(al, arg5);

            return ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, sub, nullptr, call_args.p, call_args.n, nullptr, false));
        }

        ASR::stmt_t* make_prif_co_broadcast_call(const Location &loc,
                                           ASR::expr_t *a,
                                           ASR::expr_t *source_image = nullptr,
                                           ASR::expr_t *stat = nullptr,
                                           ASR::expr_t *errmsg = nullptr,
                                           ASR::expr_t *errmsg_alloc = nullptr) {
            ASR::symbol_t *sub = get_or_create_prif_collective_sub(loc, "prif_co_broadcast",
                "source_image", ASR::presenceType::Required);
            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 5);

            ASR::call_arg_t arg1; arg1.loc = loc; arg1.m_value = a;
            ASR::call_arg_t arg2; arg2.loc = loc; arg2.m_value = source_image;
            ASR::call_arg_t arg3; arg3.loc = loc; arg3.m_value = stat;
            ASR::call_arg_t arg4; arg4.loc = loc; arg4.m_value = errmsg;
            ASR::call_arg_t arg5; arg5.loc = loc; arg5.m_value = errmsg_alloc;

            call_args.push_back(al, arg1);
            call_args.push_back(al, arg2);
            call_args.push_back(al, arg3);
            call_args.push_back(al, arg4);
            call_args.push_back(al, arg5);

            return ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, sub, nullptr, call_args.p, call_args.n, nullptr, false));
        }
        ASR::stmt_t* make_prif_co_broadcast_cptr_call(const Location &loc,
                                           ASR::expr_t *a_ptr,
                                           ASR::expr_t *size_in_bytes,
                                           ASR::expr_t *source_image = nullptr,
                                           ASR::expr_t *stat = nullptr,
                                           ASR::expr_t *errmsg = nullptr,
                                           ASR::expr_t *errmsg_alloc = nullptr) {
            ASR::symbol_t *sub = get_or_create_prif_co_broadcast_cptr_sub(loc);
            select_errmsg_arg(errmsg, errmsg_alloc);
            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 6);

            ASR::call_arg_t arg1; arg1.loc = loc; arg1.m_value = a_ptr;
            ASR::call_arg_t arg2; arg2.loc = loc; arg2.m_value = size_in_bytes;
            ASR::call_arg_t arg3; arg3.loc = loc; arg3.m_value = source_image;
            ASR::call_arg_t arg4; arg4.loc = loc; arg4.m_value = stat;
            ASR::call_arg_t arg5; arg5.loc = loc; arg5.m_value = errmsg;
            ASR::call_arg_t arg6; arg6.loc = loc; arg6.m_value = errmsg_alloc;

            call_args.push_back(al, arg1);
            call_args.push_back(al, arg2);
            call_args.push_back(al, arg3);
            call_args.push_back(al, arg4);
            call_args.push_back(al, arg5);
            call_args.push_back(al, arg6);

            return ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, sub, nullptr, call_args.p, call_args.n, nullptr, false));
        }

        ASR::stmt_t* make_prif_sync_all_call(const Location &loc,
                                             ASR::expr_t *stat = nullptr,
                                             ASR::expr_t *errmsg = nullptr,
                                             ASR::expr_t *errmsg_alloc = nullptr) {
            ASR::symbol_t *sub = get_or_create_prif_sync_all_sub(loc);
            select_errmsg_arg(errmsg, errmsg_alloc);
            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 3);

            ASR::call_arg_t arg1; arg1.loc = loc; arg1.m_value = stat;
            ASR::call_arg_t arg2; arg2.loc = loc; arg2.m_value = errmsg;
            ASR::call_arg_t arg3; arg3.loc = loc; arg3.m_value = errmsg_alloc;

            call_args.push_back(al, arg1);
            call_args.push_back(al, arg2);
            call_args.push_back(al, arg3);

            return ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, sub, nullptr, call_args.p, call_args.n, nullptr, false));
        }

        ASR::stmt_t* make_prif_sync_memory_call(const Location &loc,
                                             ASR::expr_t *stat = nullptr,
                                             ASR::expr_t *errmsg = nullptr,
                                             ASR::expr_t *errmsg_alloc = nullptr) {
            ASR::symbol_t *sub = get_or_create_prif_sync_memory_sub(loc);
            select_errmsg_arg(errmsg, errmsg_alloc);
            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 3);

            ASR::call_arg_t arg1; arg1.loc = loc; arg1.m_value = stat;
            ASR::call_arg_t arg2; arg2.loc = loc; arg2.m_value = errmsg;
            ASR::call_arg_t arg3; arg3.loc = loc; arg3.m_value = errmsg_alloc;

            call_args.push_back(al, arg1);
            call_args.push_back(al, arg2);
            call_args.push_back(al, arg3);

            return ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, sub, nullptr, call_args.p, call_args.n, nullptr, false));
        }

        ASR::stmt_t* make_prif_sync_team_call(const Location &loc,
                                             ASR::expr_t *team,
                                             ASR::expr_t *stat = nullptr,
                                             ASR::expr_t *errmsg = nullptr,
                                             ASR::expr_t *errmsg_alloc = nullptr) {
            ASR::symbol_t *sub = get_or_create_prif_sync_team_sub(loc);
            select_errmsg_arg(errmsg, errmsg_alloc);
            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 4);

            ASR::call_arg_t arg1; arg1.loc = loc; arg1.m_value = team;
            ASR::call_arg_t arg2; arg2.loc = loc; arg2.m_value = stat;
            ASR::call_arg_t arg3; arg3.loc = loc; arg3.m_value = errmsg;
            ASR::call_arg_t arg4; arg4.loc = loc; arg4.m_value = errmsg_alloc;

            call_args.push_back(al, arg1);
            call_args.push_back(al, arg2);
            call_args.push_back(al, arg3);
            call_args.push_back(al, arg4);

            return ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, sub, nullptr, call_args.p, call_args.n, nullptr, false));
        }
        
        ASR::stmt_t* make_prif_sync_images_call(const Location &loc,
                                             ASR::expr_t *image_set = nullptr,
                                             ASR::expr_t *stat = nullptr,
                                             ASR::expr_t *errmsg = nullptr,
                                             ASR::expr_t *errmsg_alloc = nullptr) {
            ASR::symbol_t *sub = get_or_create_prif_sync_images_sub(loc);
            select_errmsg_arg(errmsg, errmsg_alloc);
            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 4);

            // The image set is an assumed-shape dummy of prif_sync_images.
            ASR::call_arg_t arg1; arg1.loc = loc; arg1.m_value = image_set;
            if (image_set && ASRUtils::is_array(ASRUtils::expr_type(image_set))) {
                arg1.m_value = ASRUtils::cast_to_descriptor(al, image_set);
            }
            ASR::call_arg_t arg2; arg2.loc = loc; arg2.m_value = stat;
            ASR::call_arg_t arg3; arg3.loc = loc; arg3.m_value = errmsg;
            ASR::call_arg_t arg4; arg4.loc = loc; arg4.m_value = errmsg_alloc;

            call_args.push_back(al, arg1);
            call_args.push_back(al, arg2);
            call_args.push_back(al, arg3);
            call_args.push_back(al, arg4);

            return ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, sub, nullptr, call_args.p, call_args.n, nullptr, false));
        }

        // Whether `var` has the SAVE attribute. F2023 8.5.16: a variable
        // declared in the scoping unit of a main program, a module or a
        // submodule implicitly has it, "which may be confirmed by explicit
        // specification". Writing `save` therefore does not change what the
        // declaration means, so it must not change what is generated for it:
        // every saved coarray of such a unit is allocated by that unit's
        // initializer, whichever way it was spelled.
        static bool has_save_attribute(ASR::Variable_t *var) {
            if (var->m_storage == ASR::storage_typeType::Save) return true;
            if (var->m_intent != ASR::intentType::Local) return false;
            ASR::symbol_t *owner = ASRUtils::get_asr_owner(&var->base);
            return owner != nullptr && (ASR::is_a<ASR::Module_t>(*owner) ||
                ASR::is_a<ASR::Program_t>(*owner));
        }

        // The link name of the companions of a saved coarray owned by a
        // module. They are hoisted into the translation unit's scope, and
        // every unit that uses the module derives the same name for them, so
        // a unit that only uses the module refers to the very storage the
        // module's own object file allocated. A name unique to the compiling
        // unit, which is what these would otherwise get under separate
        // compilation, would name storage nothing ever allocates.
        //
        // The scopes between the module and the declaration are part of the
        // name: two procedures of one module may each declare a saved coarray
        // of the same name.
        std::string module_companion_basename(ASR::Variable_t *var) {
            std::vector<std::string> path;
            ASR::symbol_t *owner = ASRUtils::get_asr_owner(&var->base);
            while (owner != nullptr && !ASR::is_a<ASR::Module_t>(*owner)) {
                path.push_back(ASRUtils::symbol_name(owner));
                owner = ASRUtils::get_asr_owner(owner);
            }
            LCOMPILERS_ASSERT(owner != nullptr && ASR::is_a<ASR::Module_t>(*owner));
            std::string name = get_mangled_name(ASRUtils::symbol_name(owner), "");
            for (auto it = path.rbegin(); it != path.rend(); it++) {
                name += *it + "_";
            }
            return name + var->m_name;
        }

        // A saved coarray's Fortran pointer, on its way out of the procedure
        // that declares it and into the translation unit's scope.
        struct HoistedPointer {
            ASR::Variable_t *var;
            std::string key;   // the name it is filed under where declared
            std::string name;  // the name it takes in the global scope
            ASR::abiType abi;
            ASR::accessType access;
        };

        // Move a saved coarray's Fortran pointer out of the procedure that
        // declares it and into the translation unit's scope, under a derived
        // name. Everything that reads the coarray holds the symbol itself, in
        // an ASR::Var_t, and the global scope encloses every procedure, so
        // renaming the symbol renames every reference to it: nothing has to
        // be rewritten to follow it, and `declare_coarray_companions` has
        // already made sure the new name is not one a user variable visible
        // to those references could shadow.
        //
        // What this buys: the pointer now lives where the unit's startup
        // initializer can reach it, so that initializer binds it once, right
        // after the allocation, and the procedure body is left with nothing to
        // do on entry. Binding it again per call was both wasted work in the
        // procedure's critical path and a repeated write to a `save` pointer,
        // which is a conflicting write when the procedure is called from
        // within `do concurrent` with offloading.
        void hoist_saved_pointer(const HoistedPointer &h) {
            SymbolTable *from = ASRUtils::symbol_parent_symtab(&h.var->base);
            std::string name = unit.m_symtab->get_unique_name(h.name, false);
            from->erase_symbol(h.key);
            h.var->m_name = s2c(al, name);
            h.var->m_parent_symtab = unit.m_symtab;
            h.var->m_abi = h.abi;
            h.var->m_access = h.access;
            unit.m_symtab->add_symbol(name, &h.var->base);
        }

        void declare_coarray_companions(SymbolTable *scope, const Location &loc) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *cptr = b.CPtr();
            ASR::symbol_t *handle_struct = get_or_create_prif_coarray_handle_struct(loc);

            // Applied once the loop below is done: taking a symbol out of
            // `scope` while iterating it would invalidate the iterator.
            std::vector<HoistedPointer> hoists;

            for (auto &item : scope->get_scope()) {
                ASR::symbol_t *sym = item.second;
                if (!ASR::is_a<ASR::Variable_t>(*sym)) continue;
                ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(sym);
                if (var->n_codims == 0) continue;
                
                // If it's already a Pointer, it might have been processed by a previous pass
                if (ASRUtils::is_pointer(var->m_type)) continue;

                std::string vname = var->m_name;
                bool is_save = has_save_attribute(var);
                SymbolTable *companion_scope = scope;
                std::string hname = vname + "__coarray_handle";
                std::string dname = vname + "__coarray_data";
                ASR::abiType companion_abi = ASR::abiType::Source;
                ASR::accessType companion_access = ASR::accessType::Public;
                ASR::asr_t *sc_owner = nullptr;
                // The name this coarray's own pointer takes in the global
                // scope, empty when it stays where it was declared.
                std::string pname;

                if (is_save && scope != unit.m_symtab) {
                    companion_scope = unit.m_symtab;
                    sc_owner = saved_coarray_owner(var);
                    bool module_owned = sc_owner != (ASR::asr_t*)&unit
                        && ASR::is_a<ASR::Module_t>(
                            *ASR::down_cast<ASR::symbol_t>(sc_owner));
                    // Only a coarray a procedure declares is hoisted. One a
                    // module or a program declares is already somewhere that
                    // unit's initializer can see, and an allocatable one is
                    // bound by the ALLOCATE statement rather than at startup.
                    bool procedure_local = scope->asr_owner != nullptr
                        && ASR::is_a<ASR::symbol_t>(*scope->asr_owner)
                        && ASR::is_a<ASR::Function_t>(
                            *ASR::down_cast<ASR::symbol_t>(scope->asr_owner))
                        && !ASRUtils::is_allocatable(var->m_type);
                    if (module_owned) {
                        // Deterministic, so a unit that only uses the module
                        // derives the name the module's own object file gave
                        // these, and exported, so it can refer to them. No
                        // user variable can shadow these: a Fortran name
                        // cannot begin with an underscore.
                        std::string base = module_companion_basename(var);
                        hname = companion_scope->get_unique_name(
                            base + "__coarray_handle", false);
                        dname = companion_scope->get_unique_name(
                            base + "__coarray_data", false);
                        if (procedure_local) pname = base + "__coarray_ptr";
                        if (coarrays_defined_elsewhere(sc_owner)) {
                            // That object file defines and allocates them;
                            // here they are only referred to.
                            companion_abi = ASR::abiType::ExternalUndefined;
                        }
                    } else {
                        // A coarray of an external procedure or of a program,
                        // or of a procedure either contains, is reachable
                        // from this translation unit only, so its companions
                        // are private to it: another translation unit
                        // declaring a coarray of the same name gets
                        // companions of the same name, and exported the two
                        // would clash at link time.
                        companion_access = ASR::accessType::Private;
                        // A Fortran name cannot begin with an underscore.
                        // Reserve a prefix distinct from module companions
                        // and initializers, so no user variable in this or
                        // any nested scope can shadow a hoisted companion.
                        std::string base = "__cac_" + vname;
                        hname = companion_scope->get_unique_name(
                            base + "__coarray_handle", false);
                        dname = companion_scope->get_unique_name(
                            base + "__coarray_data", false);
                        if (procedure_local) {
                            pname = companion_scope->get_unique_name(
                                base + "__coarray_ptr", false);
                        }
                    }
                }

                ASR::ttype_t *ht = ASRUtils::make_StructType_t_util(al, loc, handle_struct, true);
                ASR::symbol_t *handle_sym = declare_variable(
                    companion_scope, loc, hname, ht, ASR::intentType::Local, handle_struct,
                    companion_abi, companion_access,
                    ASR::presenceType::Required, false);

                ASR::symbol_t *data_sym = declare_variable(
                    companion_scope, loc, dname, cptr, ASR::intentType::Local, nullptr,
                    companion_abi, companion_access,
                    ASR::presenceType::Required, false);

                coarray_companions[sym] = {handle_sym, data_sym};

                if (is_save && !ASRUtils::is_allocatable(var->m_type)) {
                    SavedCoarray sc;
                    sc.var = var;
                    sc.handle_sym = handle_sym;
                    sc.data_sym = data_sym;
                    sc.init_value = var->m_value;
                    sc.owner = sc_owner ? sc_owner : saved_coarray_owner(var);
                    sc.decl_scope = scope;
                    sc.loc = loc;
                    saved_coarrays.push_back(al, sc);
                    var->m_value = nullptr;
                    var->m_symbolic_value = nullptr;
                }

                ASR::ttype_t *orig_type = var->m_type;
                original_types[sym] = orig_type;
                ASR::ttype_t *deferred_type = get_type_compatible_with_pointer(loc, orig_type);
                ASR::ttype_t *ptr_type = ASRUtils::TYPE(
                    ASR::make_Pointer_t(al, loc, deferred_type));
                var->m_type = ptr_type;

                if (!pname.empty()) {
                    HoistedPointer h;
                    h.var = var;
                    h.key = item.first;
                    h.name = pname;
                    h.abi = companion_abi;
                    h.access = companion_access;
                    hoists.push_back(h);
                }
            }

            for (const HoistedPointer &h : hoists) hoist_saved_pointer(h);
        }

        // The lcobounds and ucobounds arrays PRIF takes for the codimensions
        // `codims`: integer(8) array constants, of `corank` and `corank - 1`
        // elements. The cobounds are copied rather than shared: a call that
        // takes them may land in another procedure (a startup initializer),
        // and a later pass that rewrites a variable reference there must not
        // rewrite the declaration's codimensions along with it.
        void make_cobounds_arrays(const Location &loc, ASR::codimension_t *codims,
                                  size_t corank, ASR::ttype_t *i64,
                                  ASR::expr_t *&lcobounds, ASR::expr_t *&ucobounds) {
            ASRUtils::ASRBuilder b(al, loc);
            ASRUtils::ExprStmtDuplicator duplicator(al);
            std::vector<ASR::expr_t*> lco_vec;
            std::vector<ASR::expr_t*> uco_vec;
            for (size_t ci = 0; ci < corank; ci++) {
                ASR::expr_t *lb_expr = codims[ci].m_start;
                ASR::expr_t *ub_expr = codims[ci].m_end;
                if (lb_expr) {
                    lco_vec.push_back(b.i2i_t(duplicator.duplicate_expr(lb_expr), i64));
                } else {
                    lco_vec.push_back(b.i64(1));
                }
                if (ci == corank - 1) {
                    LCOMPILERS_ASSERT(ub_expr == nullptr);
                } else {
                    LCOMPILERS_ASSERT(ub_expr);
                    uco_vec.push_back(b.i2i_t(duplicator.duplicate_expr(ub_expr), i64));
                }
            }
            lcobounds = b.ArrayConstant(lco_vec, i64, false);
            ucobounds = b.ArrayConstant(uco_vec, i64, false);
        }

        void emit_allocate_call(ASR::Variable_t *var,
                                ASR::codimension_t *codims, size_t n_codims,
                                ASR::expr_t *hexpr, ASR::expr_t *dexpr,
                                ASR::symbol_t *alloc_sub, ASR::symbol_t *handle_struct,
                                ASR::ttype_t *i64, const Location &loc,
                                Vec<ASR::stmt_t*> &new_body,
                                ASR::expr_t *custom_size = nullptr,
                                ASR::expr_t *stat = nullptr,
                                ASR::expr_t *errmsg = nullptr) {
            if (var->n_codims <= 0) {
                throw LCompilersException("Coarray variable must have codimensions");
            }
            int64_t corank = var->n_codims;
            Vec<ASR::codimension_t> eff_codims; eff_codims.reserve(al, corank);
            for (int64_t ci = 0; ci < corank; ci++) {
                if (n_codims > 0 && codims && ci < (int64_t)n_codims) {
                    eff_codims.push_back(al, codims[ci]);
                } else {
                    eff_codims.push_back(al, var->m_codims[ci]);
                }
            }
            ASR::expr_t *lcobounds_val = nullptr;
            ASR::expr_t *ucobounds_val = nullptr;
            make_cobounds_arrays(loc, eff_codims.p, eff_codims.n, i64,
                lcobounds_val, ucobounds_val);
            ASR::expr_t *sz = custom_size ? custom_size : get_total_size_in_bytes_expr(loc, var);
            
            ASR::ttype_t *handle_type_fp = ASRUtils::make_StructType_t_util(
                al, loc, handle_struct, true);
            Vec<ASR::ttype_t*> fp_arg_types; fp_arg_types.reserve(al, 1);
            fp_arg_types.push_back(al, handle_type_fp);
            ASR::ttype_t *cleanup_ft = ASRUtils::TYPE(ASR::make_FunctionType_t(
                al, loc, fp_arg_types.p, fp_arg_types.n,
                nullptr, ASR::abiType::BindC, ASR::deftypeType::Interface,
                nullptr, false, false, false, false, false, nullptr, 0, false,
                ASR::exec_spaceType::Host));
            ASR::expr_t *null_fptr = ASRUtils::EXPR(
                ASR::make_PointerNullConstant_t(al, loc, cleanup_ft, nullptr));
            
            ASR::expr_t *errmsg_alloc = nullptr;
            select_errmsg_arg(errmsg, errmsg_alloc);

            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 9);
            // The cobounds are assumed-shape dummies of
            // prif_allocate_coarray, so they are passed by descriptor.
            ASR::call_arg_t a1; a1.loc=loc;
            a1.m_value=ASRUtils::cast_to_descriptor(al, lcobounds_val);
            ASR::call_arg_t a2; a2.loc=loc;
            a2.m_value=ASRUtils::cast_to_descriptor(al, ucobounds_val);
            ASR::call_arg_t a3; a3.loc=loc; a3.m_value=sz;
            ASR::call_arg_t a4; a4.loc=loc; a4.m_value=null_fptr;
            ASR::call_arg_t a5; a5.loc=loc; a5.m_value=hexpr;
            ASR::call_arg_t a6; a6.loc=loc; a6.m_value=dexpr;
            ASR::call_arg_t a7; a7.loc=loc; a7.m_value=stat;
            ASR::call_arg_t a8; a8.loc=loc; a8.m_value=errmsg;
            ASR::call_arg_t a9; a9.loc=loc; a9.m_value=errmsg_alloc;
            call_args.push_back(al, a1);
            call_args.push_back(al, a2);
            call_args.push_back(al, a3);
            call_args.push_back(al, a4);
            call_args.push_back(al, a5);
            call_args.push_back(al, a6);
            call_args.push_back(al, a7);
            call_args.push_back(al, a8);
            call_args.push_back(al, a9);
            ASR::stmt_t *call_stmt = ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, alloc_sub, nullptr,
                call_args.p, call_args.n, nullptr, false));
            new_body.push_back(al, call_stmt);
        }

        void make_allocate_coarray_stmts(const Location &loc, ASR::expr_t *expr,
                                         ASR::dimension_t *dims, size_t n_dims,
                                         ASR::codimension_t *codims, size_t n_codims,
                                         ASR::expr_t *stat, ASR::expr_t *errmsg,
                                         Vec<ASR::stmt_t*> &new_body,
                                         ASR::expr_t *source = nullptr) {
            ASR::symbol_t *sym = nullptr;
            if (expr->type == ASR::exprType::Var) {
                sym = ASR::down_cast<ASR::Var_t>(expr)->m_v;
            }
            LCOMPILERS_ASSERT(sym && ASR::is_a<ASR::Variable_t>(*sym));
            ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(sym);
            LCOMPILERS_ASSERT(var->n_codims > 0 && ASRUtils::is_allocatable(original_types[sym]));

            ASR::dimension_t *var_dims = nullptr;
            size_t n_array_dims = ASRUtils::extract_dimensions_from_ttype(var->m_type, var_dims);

            ASR::ttype_t *i64 = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            ASR::symbol_t *handle_struct = get_or_create_prif_coarray_handle_struct(loc);
            ASR::symbol_t *alloc_sub = get_or_create_prif_allocate_coarray_sub(loc);
            
            auto companions = get_coarray_companions(sym);
            ASR::symbol_t *hsym_orig = companions.first;
            ASR::symbol_t *dsym_orig = companions.second;

            ASR::expr_t *hexpr = ASRUtils::EXPR(ASR::make_Var_t(al, loc, hsym_orig));
            ASR::expr_t *dexpr = ASRUtils::EXPR(ASR::make_Var_t(al, loc, dsym_orig));

            ASR::expr_t *sz = get_dynamic_total_size_in_bytes_expr(loc, var, dims, n_dims, source);
            
            emit_allocate_call(var, codims, n_codims, hexpr, dexpr, alloc_sub, handle_struct, i64, loc, new_body, sz, stat, errmsg);
            

            ASR::expr_t *shape_expr = nullptr;
            ASR::expr_t *lbound_expr = nullptr;
            if (n_array_dims > 0) {
                shape_expr = create_shape_expr_from_dims(loc, dims, n_array_dims, source);
                lbound_expr = create_lbound_expr_from_dims(loc, dims, n_array_dims);
            }
            ASR::expr_t *var_expr = ASRUtils::EXPR(ASR::make_Var_t(al, loc, sym));
            ASR::stmt_t *cfp_stmt = ASRUtils::STMT(
                ASR::make_CPtrToPointer_t(al, loc, dexpr, var_expr, shape_expr, lbound_expr));
            Vec<ASR::stmt_t*> cfp_body; cfp_body.reserve(al, 1);
            cfp_body.push_back(al, cfp_stmt);
            // With STAT=, the data pointer is undefined after a failed allocation.
            append_unless_error(loc, stat, true, cfp_body, new_body);
        }

        void make_deallocate_coarray_stmts(const Location &loc, ASR::expr_t *expr,
                                           ASR::expr_t *stat, ASR::expr_t *errmsg,
                                           Vec<ASR::stmt_t*> &new_body) {
            ASR::symbol_t *sym = nullptr;
            if (expr->type == ASR::exprType::Var) {
                sym = ASR::down_cast<ASR::Var_t>(expr)->m_v;
            }
            LCOMPILERS_ASSERT(sym && ASR::is_a<ASR::Variable_t>(*sym));
            LCOMPILERS_ASSERT(ASR::down_cast<ASR::Variable_t>(sym)->n_codims > 0 && ASRUtils::is_allocatable(original_types[sym]));

            ASR::symbol_t *dealloc_sub = get_or_create_prif_deallocate_coarray_sub(loc);
            
            auto companions = get_coarray_companions(sym);
            ASR::symbol_t *hsym_orig = companions.first;
            ASR::expr_t *hexpr = ASRUtils::EXPR(ASR::make_Var_t(al, loc, hsym_orig));

            ASR::expr_t *errmsg_alloc = nullptr;
            select_errmsg_arg(errmsg, errmsg_alloc);

            Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 4);
            ASR::call_arg_t a1; a1.loc=loc; a1.m_value=hexpr;
            ASR::call_arg_t a2; a2.loc=loc; a2.m_value=stat;
            ASR::call_arg_t a3; a3.loc=loc; a3.m_value=errmsg;
            ASR::call_arg_t a4; a4.loc=loc; a4.m_value=errmsg_alloc;
            call_args.push_back(al, a1);
            call_args.push_back(al, a2);
            call_args.push_back(al, a3);
            call_args.push_back(al, a4);

            ASR::stmt_t *call_stmt = ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, dealloc_sub, nullptr,
                call_args.p, call_args.n, nullptr, false));
            new_body.push_back(al, call_stmt);

            Vec<ASR::expr_t*> nullify_vars;
            nullify_vars.reserve(al, 1);
            nullify_vars.push_back(al, expr);
            ASR::stmt_t *nullify_stmt = ASRUtils::STMT(ASR::make_Nullify_t(
                al, loc, nullify_vars.p, nullify_vars.n));
            Vec<ASR::stmt_t*> nullify_body; nullify_body.reserve(al, 1);
            nullify_body.push_back(al, nullify_stmt);
            // With STAT=, the pointer is kept when the deallocation failed.
            append_unless_error(loc, stat, true, nullify_body, new_body);
        }

        // The statements run when ALLOCATE or DEALLOCATE of an allocatable
        // coarray finds its allocation status wrong. Both are error conditions
        // (F2023 9.7.1.3 and 9.7.3.2) that prif_allocate_coarray and
        // prif_deallocate_coarray cannot detect, because PRIF never sees the
        // variable. With STAT= the status is set to 1 and ERRMSG= is filled in,
        // otherwise error termination is started.
        void make_error_condition_stmts(const Location &loc,
                const std::string &message, ASR::expr_t *stat,
                ASR::expr_t *errmsg, Vec<ASR::stmt_t*> &out) {
            auto make_string = [&](int kind) {
                ASR::ttype_t *int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
                ASR::expr_t *len = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc,
                    message.size(), int_type));
                ASR::ttype_t *str_type = ASRUtils::TYPE(ASR::make_String_t(al, loc,
                    kind, len, ASR::string_length_kindType::ExpressionLength,
                    ASR::string_physical_typeType::DescriptorString));
                return ASRUtils::EXPR(ASR::make_StringConstant_t(al, loc,
                    s2c(al, message), str_type));
            };
            if (stat) {
                ASR::ttype_t *stat_type = ASRUtils::extract_type(ASRUtils::expr_type(stat));
                ASR::expr_t *one = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                    al, loc, 1, stat_type));
                out.push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                    al, loc, stat, one, nullptr, false, false)));
                if (errmsg) {
                    ASR::ttype_t *errmsg_type = ASRUtils::expr_type(errmsg);
                    int kind = ASRUtils::extract_kind_from_ttype_t(errmsg_type);
                    out.push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                        al, loc, errmsg, make_string(kind), nullptr,
                        ASRUtils::is_allocatable(errmsg_type), false)));
                }
            } else {
                out.push_back(al, ASRUtils::STMT(ASR::make_ErrorStop_t(
                    al, loc, make_string(1))));
            }
        }

        ASR::expr_t *make_is_allocated_test(const Location &loc, ASR::expr_t *expr) {
            ASR::ttype_t *bool_type = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4));
            return ASRUtils::EXPR(ASR::make_PointerAssociated_t(
                al, loc, expr, nullptr, bool_type, nullptr));
        }

        // DEALLOCATE of an allocatable coarray: an unallocated one is an error.
        void make_checked_deallocate_coarray_stmts(const Location &loc,
                ASR::expr_t *expr, ASR::expr_t *stat, ASR::expr_t *errmsg,
                Vec<ASR::stmt_t*> &new_body) {
            Vec<ASR::stmt_t*> then_body; then_body.reserve(al, 2);
            make_deallocate_coarray_stmts(loc, expr, stat, errmsg, then_body);
            Vec<ASR::stmt_t*> else_body; else_body.reserve(al, 2);
            make_error_condition_stmts(loc,
                "Attempt to deallocate an unallocated allocatable variable",
                stat, errmsg, else_body);
            new_body.push_back(al, ASRUtils::STMT(ASR::make_If_t(
                al, loc, nullptr, make_is_allocated_test(loc, expr),
                then_body.p, then_body.n, else_body.p, else_body.n)));
        }

        // ALLOCATE of an allocatable coarray: an allocated one is an error.
        // `alloc_body` holds the statements that do the allocation; they only
        // run when the coarray is not allocated yet. The pointer is null
        // before the first ALLOCATE (a local one is nullified on entry, the
        // others are null from the start).
        void make_checked_allocate_stmts(const Location &loc, ASR::expr_t *expr,
                Vec<ASR::stmt_t*> &alloc_body, ASR::expr_t *stat,
                ASR::expr_t *errmsg, Vec<ASR::stmt_t*> &new_body) {
            Vec<ASR::stmt_t*> then_body; then_body.reserve(al, 2);
            make_error_condition_stmts(loc,
                "Attempt to allocate an already allocated allocatable variable",
                stat, errmsg, then_body);
            new_body.push_back(al, ASRUtils::STMT(ASR::make_If_t(
                al, loc, nullptr, make_is_allocated_test(loc, expr),
                then_body.p, then_body.n, alloc_body.p, alloc_body.n)));
        }

        // With STAT=, the statements of every object after the first one of an
        // ALLOCATE or DEALLOCATE run only while STAT is still 0. So the error
        // of an earlier object is never overwritten by the success of a later
        // one: the statement stops at the first error.
        void append_unless_error(const Location &loc, ASR::expr_t *stat,
                bool not_first, Vec<ASR::stmt_t*> &stmts, Vec<ASR::stmt_t*> &body) {
            if (!stat || !not_first) {
                for (size_t k = 0; k < stmts.n; k++) body.push_back(al, stmts.p[k]);
                return;
            }
            ASR::ttype_t *stat_type = ASRUtils::extract_type(ASRUtils::expr_type(stat));
            ASR::expr_t *zero = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                al, loc, 0, stat_type));
            ASR::ttype_t *bool_type = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4));
            ASR::expr_t *no_error = ASRUtils::EXPR(ASR::make_IntegerCompare_t(
                al, loc, stat, ASR::cmpopType::Eq, zero, bool_type, nullptr));
            body.push_back(al, ASRUtils::STMT(ASR::make_If_t(
                al, loc, nullptr, no_error, stmts.p, stmts.n, nullptr, 0)));
        }

        // A local allocatable coarray that is neither SAVE nor a dummy is
        // deallocated when its procedure is left (F2023 9.7.3.2). Its
        // companions only hold something after an ALLOCATE statement, so the
        // pointer is nullified on entry and the exit code deallocates only
        // when the pointer is associated.
        void collect_scope_exit_coarrays(SymbolTable *scope,
                                         std::vector<ASR::symbol_t*> &out) {
            for (auto &item : scope->get_scope()) {
                ASR::symbol_t *sym = item.second;
                if (!ASR::is_a<ASR::Variable_t>(*sym)) continue;
                ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(sym);
                if (var->n_codims == 0) continue;
                if (var->m_intent != ASR::intentType::Local) continue;
                if (has_save_attribute(var)) continue;
                auto it = original_types.find(sym);
                if (it == original_types.end() ||
                        !ASRUtils::is_allocatable(it->second)) continue;
                out.push_back(sym);
            }
        }

        void make_scope_entry_nullify_stmts(const Location &loc,
                SymbolTable *scope, Vec<ASR::stmt_t*> &out) {
            std::vector<ASR::symbol_t*> syms;
            collect_scope_exit_coarrays(scope, syms);
            if (syms.empty()) return;
            Vec<ASR::expr_t*> vars; vars.reserve(al, syms.size());
            for (ASR::symbol_t *sym : syms) {
                vars.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, sym)));
            }
            out.push_back(al, ASRUtils::STMT(ASR::make_Nullify_t(
                al, loc, vars.p, vars.n)));
        }

        void make_scope_exit_dealloc_stmts(const Location &loc,
                SymbolTable *scope, Vec<ASR::stmt_t*> &out) {
            std::vector<ASR::symbol_t*> syms;
            collect_scope_exit_coarrays(scope, syms);
            for (ASR::symbol_t *sym : syms) {
                ASR::expr_t *var_expr = ASRUtils::EXPR(ASR::make_Var_t(al, loc, sym));
                Vec<ASR::stmt_t*> then_body; then_body.reserve(al, 2);
                make_deallocate_coarray_stmts(loc, var_expr, nullptr, nullptr, then_body);
                ASR::ttype_t *bool_type = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4));
                ASR::expr_t *test = ASRUtils::EXPR(ASR::make_PointerAssociated_t(
                    al, loc, var_expr, nullptr, bool_type, nullptr));
                out.push_back(al, ASRUtils::STMT(ASR::make_If_t(
                    al, loc, nullptr, test, then_body.p, then_body.n, nullptr, 0)));
            }
        }

        // Nothing is emitted here for a saved coarray. Every one of them is
        // bound to the storage its companion holds by the startup initializer
        // of the unit that owns it, which runs before anything can observe it
        // -- a coarray a procedure declares as well, since `hoist_saved_pointer`
        // put its pointer where that initializer can reach it. Binding one
        // again on entry to a scope would only repeat work already done.
        void allocate_coarrays(SymbolTable *scope) {
            for (auto &item : scope->get_scope()) {
                ASR::symbol_t *sym = item.second;
                if (!ASR::is_a<ASR::Variable_t>(*sym)) continue;
                ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(sym);
                if (var->n_codims == 0) continue;
                ASR::ttype_t *orig_type = original_types.count(sym) ? original_types[sym] : var->m_type;
                if (ASRUtils::is_allocatable(orig_type)) continue;

                if (has_save_attribute(var)) continue;

                // Nothing is left for this pass to do here. A coarray that is
                // neither allocatable nor saved has no storage to refer to, and
                // allocating one at this point would put a PRIF collective in a
                // procedure body: after startup the only coarray allocations are
                // the ones an ALLOCATE statement lowers to. Emitting one here
                // would miscompile the program rather than merely under-implement
                // it, so stop instead.
                if (var->m_intent != ASR::intentType::Local) {
                    throw LCompilersException(
                        "coarray dummy arguments are not implemented yet");
                }
                throw LCompilersException(
                    "a coarray must be a dummy argument or have the allocatable "
                    "or save attribute; this is not yet diagnosed during semantics");
            }
        }

        // The name of this translation unit's initializer, built from the
        // procedures that declare its saved coarrays. It is private to the
        // translation unit, so another one's of the same name cannot clash
        // with it at link time.
        std::string get_tu_init_function_name(const std::vector<size_t> &indices) {
            std::string fn_name = "__lfortran_coarray_init";
            std::set<std::string> parent_names;
            for (size_t i : indices) {
                SymbolTable *var_scope = saved_coarrays.p[i].decl_scope;
                if (var_scope->asr_owner &&
                    ASR::is_a<ASR::symbol_t>(*var_scope->asr_owner)) {
                    parent_names.insert(ASRUtils::symbol_name(
                        ASR::down_cast<ASR::symbol_t>(var_scope->asr_owner)));
                }
            }
            for (const auto &pn : parent_names) {
                fn_name += "_" + pn;
            }
            return fn_name;
        }

        // Emit a prif_init(exit_code) call into body, declaring exit_code
        // in the given scope. Reusable by both generate_tu_init_function
        // and visit_Program.
        void emit_prif_init_call(SymbolTable *scope, const Location &loc,
                                 Vec<ASR::stmt_t*> &body) {
            ASR::ttype_t *int32_type = ASRUtils::TYPE(
                ASR::make_Integer_t(al, loc, 4));
            ASR::symbol_t *ec_sym = declare_variable(
                scope, loc, "stat", int32_type,
                ASR::intentType::Local, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::expr_t *ec_expr = ASRUtils::EXPR(
                ASR::make_Var_t(al, loc, ec_sym));
            ASR::symbol_t *init_sub = get_or_create_prif_init_sub(loc);
            Vec<ASR::call_arg_t> init_args; init_args.reserve(al, 1);
            ASR::call_arg_t ec_arg; ec_arg.loc = loc;
            ec_arg.m_value = ec_expr;
            init_args.push_back(al, ec_arg);
            body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, init_sub, nullptr,
                init_args.p, init_args.n, nullptr, false)));
        }

        // The program unit that owns `var`, which is the unit whose startup
        // initializer allocates it. A saved coarray of an external procedure
        // is owned by no program unit, so the translation unit itself takes
        // it and the target's startup has to run that one.
        ASR::asr_t* saved_coarray_owner(ASR::Variable_t *var) {
            SymbolTable *scope = ASRUtils::symbol_parent_symtab(&var->base);
            while (scope != nullptr && scope != unit.m_symtab) {
                if (scope->asr_owner == nullptr ||
                        !ASR::is_a<ASR::symbol_t>(*scope->asr_owner)) break;
                ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>(scope->asr_owner);
                if (ASR::is_a<ASR::Module_t>(*sym) || ASR::is_a<ASR::Program_t>(*sym)) {
                    return (ASR::asr_t*)sym;
                }
                scope = ASRUtils::symbol_parent_symtab(sym);
            }
            return (ASR::asr_t*)&unit;
        }

        // Allocate one saved coarray, bind its Fortran pointer to the storage
        // and apply its initial value, written in `scope`.
        void emit_saved_coarray_init(const SavedCoarray &sc, SymbolTable *scope,
                const Location &loc, Vec<ASR::stmt_t*> &body) {
            ASR::Variable_t *var = sc.var;
            ASR::symbol_t *handle_struct = get_or_create_prif_coarray_handle_struct(loc);
            ASR::symbol_t *alloc_sub = get_or_create_prif_allocate_coarray_sub(loc);

            ASR::symbol_t *hsym_use = get_symbol_in_scope(
                ASRUtils::symbol_parent_symtab(sc.handle_sym), scope,
                sc.handle_sym, loc);
            ASR::symbol_t *dsym_use = get_symbol_in_scope(
                ASRUtils::symbol_parent_symtab(sc.data_sym), scope,
                sc.data_sym, loc);

            ASR::expr_t *hexpr = ASRUtils::EXPR(ASR::make_Var_t(al, loc, hsym_use));
            ASR::expr_t *dexpr = ASRUtils::EXPR(ASR::make_Var_t(al, loc, dsym_use));

            emit_allocate_call(var, nullptr, 0, hexpr, dexpr, alloc_sub,
                handle_struct, int64, loc, body);

            // Bind the Fortran pointer to the storage just allocated, once
            // and for all: this is the only place a saved coarray is bound,
            // so anything else the same initializer runs, such as
            // `ptr => co_var`, finds it already associated, and so does every
            // later call to the procedure that declares it. The pointer is
            // always in reach from here -- it is declared either by the unit
            // this initializer belongs to, or, when a procedure declares it,
            // in the translation unit's scope, which encloses everything.
            LCOMPILERS_ASSERT(
                ASRUtils::symbol_parent_symtab(&var->base) == scope->parent ||
                ASRUtils::symbol_parent_symtab(&var->base) == unit.m_symtab);
            ASR::expr_t *bound = ASRUtils::EXPR(
                ASR::make_Var_t(al, loc, &var->base));
            ASR::ttype_t *orig_type = original_types[&var->base];
            body.push_back(al, ASRUtils::STMT(
                ASR::make_CPtrToPointer_t(al, loc, dexpr, bound,
                    create_shape_expr(loc, orig_type),
                    create_lbound_expr(loc, orig_type))));
            if (sc.init_value) {
                body.push_back(al, ASRUtils::STMT(
                    ASR::make_Assignment_t(al, loc, bound, sc.init_value,
                        nullptr, false, false, false, false)));
            }
        }

        // Put every saved coarray's allocation into the startup initializer of
        // the program unit that declares it. Those initializers are called
        // from ASR — a module's from the program that uses it — so nothing
        // depends on the link order or on a target running constructors.
        void generate_saved_coarray_init(const Location &loc) {
            if (saved_coarrays.n == 0) return;
            std::vector<ASR::asr_t*> owners;
            std::map<ASR::asr_t*, std::vector<size_t>> by_owner;
            for (size_t i = 0; i < saved_coarrays.n; i++) {
                ASR::asr_t *owner = saved_coarrays.p[i].owner;
                if (by_owner.find(owner) == by_owner.end()) owners.push_back(owner);
                by_owner[owner].push_back(i);
            }
            for (ASR::asr_t *owner : owners) {
                if (owner == (ASR::asr_t*)&unit) {
                    generate_tu_init_function(loc, by_owner[owner]);
                    continue;
                }
                if (coarrays_defined_elsewhere(owner)) {
                    // Name the initializer the defining object file emits, so
                    // the call the global-init pass adds to the program
                    // resolves to that one definition, and leave it bodyless.
                    ASRUtils::get_or_create_global_init(al, unit, owner, true);
                    continue;
                }
                ASR::Function_t *fn = ASRUtils::get_or_create_global_init(
                    al, unit, owner);
                Vec<ASR::stmt_t*> body;
                body.reserve(al, by_owner[owner].size() * 3 + 1);
                // prif_init is idempotent and this initializer can be the
                // first thing in the program that needs the runtime.
                emit_prif_init_call(fn->m_symtab, loc, body);
                for (size_t i : by_owner[owner]) {
                    emit_saved_coarray_init(saved_coarrays.p[i], fn->m_symtab,
                        loc, body);
                }
                // Ahead of whatever the initializer already holds: an
                // initialization can read a coarray, as `integer, pointer ::
                // ptr => co_var` does, so the storage has to exist first.
                std::vector<ASR::stmt_t*> stmts;
                for (size_t j = 0; j < body.n; j++) stmts.push_back(body[j]);
                ASRUtils::global_init_prepend_stmts(al, fn, stmts);
            }
        }

        // A saved coarray of an external procedure belongs to no program unit,
        // so nothing in Fortran can call its initializer: the translation unit
        // names it and each backend runs it the way that target starts up.
        void generate_tu_init_function(const Location &loc,
                const std::vector<size_t> &indices) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string fn_name = get_tu_init_function_name(indices);

            // Avoid creating duplicate if already present
            if (global_scope->get_symbol(fn_name)) return;

            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);

            Vec<ASR::stmt_t*> body;
            body.reserve(al, indices.size() * 3 + 1);

            // prif_init() must run first since the target starts this before
            // main(), before the program body's own prif_init call.
            emit_prif_init_call(fn_symtab, loc, body);

            for (size_t i : indices) {
                emit_saved_coarray_init(saved_coarrays.p[i], fn_symtab, loc, body);
            }

            Vec<char*> deps; deps.reserve(al, 2);
            deps.push_back(al, s2c(al, get_mangled_name("prif", "prif_init")));
            deps.push_back(al, s2c(al, get_mangled_name("prif", "prif_allocate_coarray")));

            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, fn_name), deps.p, deps.n,
                nullptr, 0, body.p, body.n, nullptr,
                ASR::abiType::Source, ASR::accessType::Private,
                ASR::deftypeType::Implementation, nullptr,
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);

            global_scope->add_symbol(fn_name, ASR::down_cast<ASR::symbol_t>(fn));
            unit.m_global_init = s2c(al, fn_name);
        }

        ASR::expr_t* make_prif_get_call(const Location &loc,
                        ASR::expr_t *base_expr,
                        ASR::coarray_index_t *coindices,
                        size_t n_coindices,
                        ASR::ttype_t *return_type) {
            return_type = ASRUtils::type_get_past_allocatable(return_type);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));

            Vec<ASR::expr_t*> sub_elems; sub_elems.reserve(al, n_coindices == 0 ? 1 : n_coindices);
            if (n_coindices == 0) {
                LCOMPILERS_ASSERT(false);
            } else {
                for (size_t i = 0; i < n_coindices; i++) {
                    if (coindices[i].m_index) {
                        sub_elems.push_back(al, b.i2i_t(coindices[i].m_index, int64_type));
                    } else {
                        LCOMPILERS_ASSERT(false);
                    }
                }
            }

            Vec<ASR::dimension_t> arr_d; arr_d.reserve(al, 1);
            ASR::dimension_t ad; ad.loc = loc;
            ad.m_start = b.i32(1);
            ad.m_length = b.i32(static_cast<int64_t>(sub_elems.n));
            arr_d.push_back(al, ad);
            ASR::ttype_t *sub_arr_t = ASRUtils::make_Array_t_util(al, loc, int64_type, arr_d.p, arr_d.n);
            std::vector<ASR::expr_t*> sub_vec;
            for (size_t i = 0; i < sub_elems.n; i++) {
                sub_vec.push_back(sub_elems.p[i]);
            }
            ASR::expr_t *sub = b.ArrayConstant(sub_vec, int64_type, false, sub_arr_t);

            ASR::expr_t *handle_base = get_handle_base_expr(base_expr);
            ASR::expr_t *coarray_handle = make_prif_handle_expr(loc, handle_base);
            ASR::symbol_t *wrapper = get_or_create_prif_get_wrapper(loc, return_type, base_expr);

            ASR::expr_t *size_in_bytes = get_size_in_bytes_expr(loc, return_type);
            ASR::expr_t *offset = compute_offset_bytes(loc, base_expr, size_in_bytes);

            Vec<ASR::call_arg_t> args;
            args.reserve(al, 3);
            ASR::call_arg_t handle_arg; handle_arg.loc = loc; handle_arg.m_value = coarray_handle;
            ASR::call_arg_t sub_arg; sub_arg.loc = loc; sub_arg.m_value = sub;
            ASR::call_arg_t offset_arg; offset_arg.loc = loc; offset_arg.m_value = offset;
            args.push_back(al, handle_arg);
            args.push_back(al, sub_arg);
            args.push_back(al, offset_arg);

            return ASRUtils::EXPR(ASR::make_FunctionCall_t(
                al, loc, wrapper, wrapper,
                args.p, args.n, return_type, nullptr, nullptr));
        }

        // atomic_define(atom, value [, stat]) / atomic_ref(value, atom [, stat])
        // with atom = a[...] a scalar coarray of type integer(atomic_int_kind).
        ASR::stmt_t* make_prif_atomic_access_call(const Location &loc, bool is_define,
                ASR::CoarrayRef_t *atom, ASR::expr_t *value, ASR::expr_t *stat) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));

            std::vector<ASR::expr_t*> sub_vec;
            for (size_t i = 0; i < atom->n_coindices; i++) {
                LCOMPILERS_ASSERT(atom->m_coindices[i].m_index != nullptr);
                sub_vec.push_back(b.i2i_t(atom->m_coindices[i].m_index, int64_type));
            }
            Vec<ASR::dimension_t> arr_d; arr_d.reserve(al, 1);
            ASR::dimension_t ad; ad.loc = loc;
            ad.m_start = b.i32(1);
            ad.m_length = b.i32(static_cast<int64_t>(sub_vec.size()));
            arr_d.push_back(al, ad);
            ASR::ttype_t *sub_arr_t = ASRUtils::make_Array_t_util(al, loc, int64_type, arr_d.p, arr_d.n);
            ASR::expr_t *sub = b.ArrayConstant(sub_vec, int64_type, false, sub_arr_t);

            ASR::expr_t *handle_base = get_handle_base_expr(atom->m_var);
            ASR::expr_t *coarray_handle = make_prif_handle_expr(loc, handle_base);
            ASR::expr_t *size_in_bytes = get_size_in_bytes_expr(loc, int64_type);
            ASR::expr_t *offset = compute_offset_bytes(loc, atom->m_var, size_in_bytes);

            if (is_define && ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(value)) != 8) {
                value = b.i2i_t(value, int64_type);
            }
            ASR::symbol_t *wrapper = get_or_create_prif_atomic_access_wrapper(
                loc, is_define, stat != nullptr);

            Vec<ASR::call_arg_t> args; args.reserve(al, 5);
            ASR::call_arg_t handle_arg; handle_arg.loc = loc; handle_arg.m_value = coarray_handle;
            ASR::call_arg_t sub_arg; sub_arg.loc = loc; sub_arg.m_value = sub;
            ASR::call_arg_t offset_arg; offset_arg.loc = loc; offset_arg.m_value = offset;
            ASR::call_arg_t value_arg; value_arg.loc = loc; value_arg.m_value = value;
            args.push_back(al, handle_arg);
            args.push_back(al, sub_arg);
            args.push_back(al, offset_arg);
            args.push_back(al, value_arg);
            if (stat) {
                ASR::call_arg_t stat_arg; stat_arg.loc = loc; stat_arg.m_value = stat;
                args.push_back(al, stat_arg);
            }
            return ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, wrapper, nullptr, args.p, args.n, nullptr, false));
        }

        ASR::stmt_t* make_prif_put_call(const Location &loc,
                        ASR::expr_t *base_expr,
                        ASR::coarray_index_t *coindices,
                        size_t n_coindices,
                        ASR::expr_t *value_expr) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));

            Vec<ASR::expr_t*> sub_elems; sub_elems.reserve(al, n_coindices == 0 ? 1 : n_coindices);
            if (n_coindices == 0) {
                LCOMPILERS_ASSERT(false);
            } else {
                for (size_t i = 0; i < n_coindices; i++) {
                    if (coindices[i].m_index) {
                        sub_elems.push_back(al, b.i2i_t(coindices[i].m_index, int64_type));
                    } else {
                        LCOMPILERS_ASSERT(false);
                    }
                }
            }

            Vec<ASR::dimension_t> arr_d; arr_d.reserve(al, 1);
            ASR::dimension_t ad; ad.loc = loc;
            ad.m_start = b.i32(1);
            ad.m_length = b.i32(static_cast<int64_t>(sub_elems.n));
            arr_d.push_back(al, ad);
            ASR::ttype_t *sub_arr_t = ASRUtils::make_Array_t_util(al, loc, int64_type, arr_d.p, arr_d.n);
            std::vector<ASR::expr_t*> sub_vec;
            for (size_t i = 0; i < sub_elems.n; i++) {
                sub_vec.push_back(sub_elems.p[i]);
            }
            ASR::expr_t *sub = b.ArrayConstant(sub_vec, int64_type, false, sub_arr_t);

            ASR::expr_t *handle_base = get_handle_base_expr(base_expr);
            ASR::expr_t *coarray_handle = make_prif_handle_expr(loc, handle_base);

            ASR::ttype_t *value_type = ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(value_expr));
            ASR::symbol_t *wrapper = get_or_create_prif_put_wrapper(loc, value_type, base_expr);

            ASR::expr_t *size_in_bytes = get_size_in_bytes_expr(loc, value_type);
            ASR::expr_t *offset = compute_offset_bytes(loc, base_expr, size_in_bytes);

            Vec<ASR::call_arg_t> args;
            args.reserve(al, 4);
            ASR::call_arg_t handle_arg; handle_arg.loc = loc; handle_arg.m_value = coarray_handle;
            ASR::call_arg_t sub_arg; sub_arg.loc = loc; sub_arg.m_value = sub;
            ASR::call_arg_t offset_arg; offset_arg.loc = loc; offset_arg.m_value = offset;
            ASR::call_arg_t value_arg; value_arg.loc = loc; value_arg.m_value = value_expr;

            args.push_back(al, handle_arg);
            args.push_back(al, sub_arg);
            args.push_back(al, offset_arg);
            args.push_back(al, value_arg);

            return ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, wrapper, nullptr,
                args.p, args.n, nullptr, false));
        }

        // Call a wrapper function around the PRIF query subroutine `sub`
        // (result as last argument), created on first use. `query_arg` of type
        // `arg_type` is passed as the first argument; with `arg_type` null and
        // `has_leading_arg`, that argument is absent.
        ASR::expr_t* make_prif_image_query_call(const Location &loc,
                ASR::ttype_t *type, const std::string &wrapper_name,
                ASR::symbol_t *sub,
                const std::string &prif_name,
                bool has_leading_arg, ASR::ttype_t *arg_type,
                ASR::symbol_t *arg_type_decl, bool by_value,
                ASR::expr_t *query_arg, ASR::ttype_t *result_type = nullptr) {
            LCOMPILERS_ASSERT((arg_type == nullptr) == (query_arg == nullptr));
            if (result_type == nullptr) result_type = int32;
            LCOMPILERS_ASSERT(arg_type == nullptr || has_leading_arg);
            SymbolTable *global_scope = unit.m_symtab;
            ASR::symbol_t *wrapper_fn = global_scope->get_symbol(wrapper_name);
            if (!wrapper_fn) {
                SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);

                ASR::symbol_t *ret_sym = declare_variable(
                    fn_symtab, loc, wrapper_name, result_type, ASR::intentType::ReturnVar, nullptr,
                    ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);

                Vec<ASR::expr_t*> wrapper_args; wrapper_args.reserve(al, 1);
                Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 2);
                if (has_leading_arg) {
                    ASR::call_arg_t lead_arg; lead_arg.loc = loc;
                    lead_arg.m_value = nullptr;
                    if (arg_type) {
                        ASR::symbol_t *arg_sym = declare_variable(
                            fn_symtab, loc, "query_arg", arg_type, ASR::intentType::In,
                            arg_type_decl, ASR::abiType::Source, ASR::accessType::Public,
                            ASR::presenceType::Required, by_value);
                        lead_arg.m_value = ASRUtils::EXPR(ASR::make_Var_t(al, loc, arg_sym));
                        wrapper_args.push_back(al, lead_arg.m_value);
                    }
                    call_args.push_back(al, lead_arg);
                }
                ASR::call_arg_t res_arg; res_arg.loc = loc;
                res_arg.m_value = ASRUtils::EXPR(ASR::make_Var_t(al, loc, ret_sym));
                call_args.push_back(al, res_arg);

                Vec<ASR::stmt_t*> body; body.reserve(al, 1);
                body.push_back(al, ASRUtils::STMT(ASRUtils::make_SubroutineCall_t_util(
                    al, loc, sub, sub, call_args.p, call_args.n, nullptr, nullptr, false)));

                Vec<char*> deps;
                deps.reserve(al, 1);
                deps.push_back(al, s2c(al, get_mangled_name("prif", prif_name)));

                ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                    al, loc, fn_symtab, s2c(al, wrapper_name), deps.p, deps.n,
                    wrapper_args.p, wrapper_args.n, body.p, body.n,
                    ASRUtils::EXPR(ASR::make_Var_t(al, loc, ret_sym)),
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::deftypeType::Implementation, nullptr,
                    false, false, false, false, false, nullptr, 0,
                    false, false, false, nullptr);
                wrapper_fn = ASR::down_cast<ASR::symbol_t>(fn);
                global_scope->add_symbol(wrapper_name, wrapper_fn);
            }
            Vec<ASR::call_arg_t> args; args.reserve(al, 1);
            if (query_arg) {
                ASR::call_arg_t arg; arg.loc = loc; arg.m_value = query_arg;
                args.push_back(al, arg);
            }
            return ASRUtils::EXPR(ASR::make_FunctionCall_t(
                al, loc, wrapper_fn, wrapper_fn, args.p, args.n,
                type, nullptr, nullptr));
        }

        // NUM_IMAGES([TEAM | TEAM_NUMBER]); `arg` is null if absent
        ASR::expr_t* make_prif_num_images_call(const Location &loc, ASR::ttype_t *type,
                ASR::expr_t *arg = nullptr) {
            if (arg == nullptr) {
                return make_prif_image_query_call(loc, type,
                    "lcompilers_prif_num_images",
                    get_or_create_prif_num_images_sub(loc),
                    "prif_num_images",
                    false, nullptr, nullptr, false, nullptr);
            }
            if (ASRUtils::is_integer(*ASRUtils::expr_type(arg))) {
                ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
                if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(arg)) != 8) {
                    ASRUtils::ASRBuilder b(al, loc);
                    arg = b.i2i_t(arg, int64_type);
                }
                return make_prif_image_query_call(loc, type,
                    "lcompilers_prif_num_images_with_team_number",
                    get_or_create_prif_num_images_with_team_number_sub(loc),
                    "prif_num_images_with_team_number",
                    true, int64_type, nullptr, true, arg);
            }
            ASR::symbol_t *team_type_sym = get_or_create_prif_team_type_struct(loc);
            return make_prif_image_query_call(loc, type,
                "lcompilers_prif_num_images_with_team",
                get_or_create_prif_num_images_with_team_sub(loc),
                "prif_num_images_with_team",
                true, ASRUtils::make_StructType_t_util(al, loc, team_type_sym, true),
                team_type_sym, false, arg);
        }

        ASR::symbol_t* get_or_create_prif_this_image_with_dim_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_this_image_with_dim");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) return existing;
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASR::symbol_t *handle_sym = get_or_create_prif_coarray_handle_struct(loc);
            ASR::ttype_t *handle_struct_type = ASRUtils::make_StructType_t_util(al, loc, handle_sym, true);
            ASR::symbol_t *team_type_sym = get_or_create_prif_team_type_struct(loc);
            ASR::ttype_t *team_type = ASRUtils::make_StructType_t_util(al, loc, team_type_sym, true);
            ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));

            ASR::symbol_t *coarray_sym = declare_variable(fn_symtab, loc, "coarray_handle", handle_struct_type, ASR::intentType::In, handle_sym, ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);
            ASR::symbol_t *dim_sym = declare_variable(fn_symtab, loc, "dim", int32, ASR::intentType::In, nullptr, ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);
            ASR::symbol_t *team_sym = declare_variable(fn_symtab, loc, "team", team_type, ASR::intentType::In, team_type_sym, ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Optional, false);
            ASR::symbol_t *cosubscript_sym = declare_variable(fn_symtab, loc, "cosubscript", int64_type, ASR::intentType::Out, nullptr, ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);
            Vec<ASR::expr_t*> args; args.reserve(al, 4);
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, coarray_sym)));
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, dim_sym)));
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, team_sym)));
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, cosubscript_sym)));
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0, args.p, args.n, nullptr, 0, nullptr, ASR::abiType::Source, ASR::accessType::Public, ASR::deftypeType::Interface, s2c(al, sym_name), false, false, true, false, false, nullptr, 0, false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        // THIS_IMAGE(COARRAY, DIM [, TEAM]); `team` is null if absent
        ASR::expr_t* make_prif_this_image_with_dim_call(const Location &loc, ASR::ttype_t *type,
                ASR::expr_t *coarray, ASR::expr_t *dim, ASR::expr_t *team = nullptr) {
            SymbolTable *global_scope = unit.m_symtab;
            int result_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::type_get_past_array(type));
            std::string sym_name = std::string("lcompilers_prif_this_image_with_dim")
                + (team ? "_with_team" : "") + "_k" + std::to_string(result_kind);
            std::string dep_name = get_mangled_name("prif", "prif_this_image_with_dim");
            ASR::symbol_t *handle_sym = get_or_create_prif_coarray_handle_struct(loc);
            ASR::ttype_t *handle_struct_type = ASRUtils::make_StructType_t_util(al, loc, handle_sym, true);
            ASR::symbol_t *team_type_sym = get_or_create_prif_team_type_struct(loc);
            if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(dim)) != 4) {
                ASRUtils::ASRBuilder b(al, loc);
                dim = b.i2i_t(dim, int32);
            }
            ASR::symbol_t *wrapper_fn = global_scope->get_symbol(sym_name);
            if (!wrapper_fn) {
                SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
                ASR::symbol_t *ret_sym = declare_variable(
                    fn_symtab, loc, sym_name, type, ASR::intentType::ReturnVar, nullptr,
                    ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);
                ASR::symbol_t *coarray_sym = declare_variable(
                    fn_symtab, loc, "coarray_ptr", handle_struct_type, ASR::intentType::In, handle_sym,
                    ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);
                ASR::symbol_t *dim_sym = declare_variable(
                    fn_symtab, loc, "dim_val", int32, ASR::intentType::In, nullptr,
                    ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, true);
                ASR::symbol_t *team_sym = nullptr;
                if (team) {
                    team_sym = declare_variable(
                        fn_symtab, loc, "team", ASRUtils::make_StructType_t_util(al, loc, team_type_sym, true),
                        ASR::intentType::In, team_type_sym,
                        ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);
                }
                ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
                ASR::symbol_t *sub_res_sym = declare_variable(
                    fn_symtab, loc, "sub_res", int64_type, ASR::intentType::Local, nullptr,
                    ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);

                ASR::symbol_t *sub = get_or_create_prif_this_image_with_dim_sub(loc);
                Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 4);
                ASR::call_arg_t c_arg; c_arg.loc = loc;
                c_arg.m_value = ASRUtils::EXPR(ASR::make_Var_t(al, loc, coarray_sym));
                call_args.push_back(al, c_arg);
                ASR::call_arg_t d_arg; d_arg.loc = loc;
                d_arg.m_value = ASRUtils::EXPR(ASR::make_Var_t(al, loc, dim_sym));
                call_args.push_back(al, d_arg);
                ASR::call_arg_t t_arg; t_arg.loc = loc;
                t_arg.m_value = team_sym ? ASRUtils::EXPR(ASR::make_Var_t(al, loc, team_sym)) : nullptr;
                call_args.push_back(al, t_arg);
                ASR::call_arg_t r_arg; r_arg.loc = loc;
                r_arg.m_value = ASRUtils::EXPR(ASR::make_Var_t(al, loc, sub_res_sym));
                call_args.push_back(al, r_arg);

                Vec<ASR::stmt_t*> body; body.reserve(al, 2);
                body.push_back(al, ASRUtils::STMT(ASRUtils::make_SubroutineCall_t_util(
                    al, loc, sub, sub, call_args.p, call_args.n, nullptr, nullptr, false)));
                ASR::expr_t *cast_res = ASRUtils::EXPR(ASR::make_Cast_t(
                    al, loc, ASRUtils::EXPR(ASR::make_Var_t(al, loc, sub_res_sym)),
                    ASR::cast_kindType::IntegerToInteger, type, nullptr, nullptr));
                body.push_back(al, ASRUtils::STMT(ASR::make_Assignment_t(
                    al, loc, ASRUtils::EXPR(ASR::make_Var_t(al, loc, ret_sym)), cast_res, nullptr, false, false, false, false)));

                Vec<char*> deps; deps.reserve(al, 1);
                deps.push_back(al, s2c(al, dep_name));
                Vec<ASR::expr_t*> wrapper_args; wrapper_args.reserve(al, 3);
                wrapper_args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, coarray_sym)));
                wrapper_args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, dim_sym)));
                if (team_sym) {
                    wrapper_args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, team_sym)));
                }
                ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                    al, loc, fn_symtab, s2c(al, sym_name), deps.p, deps.n,
                    wrapper_args.p, wrapper_args.n, body.p, body.n, ASRUtils::EXPR(ASR::make_Var_t(al, loc, ret_sym)),
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::deftypeType::Implementation, nullptr,
                    false, false, false, false, false, nullptr, 0,
                    false, false, false, nullptr);
                wrapper_fn = ASR::down_cast<ASR::symbol_t>(fn);
                global_scope->add_symbol(sym_name, wrapper_fn);
            }

            Vec<ASR::call_arg_t> call_wrapper_args; call_wrapper_args.reserve(al, 3);
            ASR::call_arg_t w_coarray_arg; w_coarray_arg.loc = loc;
            w_coarray_arg.m_value = make_prif_handle_expr(loc, coarray);
            call_wrapper_args.push_back(al, w_coarray_arg);
            ASR::call_arg_t w_dim_arg; w_dim_arg.loc = loc;
            w_dim_arg.m_value = dim;
            call_wrapper_args.push_back(al, w_dim_arg);
            if (team) {
                ASR::call_arg_t w_team_arg; w_team_arg.loc = loc;
                w_team_arg.m_value = team;
                call_wrapper_args.push_back(al, w_team_arg);
            }
            return ASRUtils::EXPR(ASR::make_FunctionCall_t(al, loc, wrapper_fn, wrapper_fn,
                call_wrapper_args.p, call_wrapper_args.n, type, nullptr, nullptr));
        }

        ASR::symbol_t* get_or_create_prif_this_image_with_coarray_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_this_image_with_coarray");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) return existing;
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::symbol_t *handle_sym = get_or_create_prif_coarray_handle_struct(loc);
            ASR::expr_t *coarray_handle = make_struct_var(
                fn_symtab, loc, "coarray_handle", handle_sym,
                ASR::intentType::In, ASR::presenceType::Required, false);
            ASR::symbol_t *team_type_sym = get_or_create_prif_team_type_struct(loc);
            ASR::expr_t *team_var = make_struct_var(
                fn_symtab, loc, "team", team_type_sym,
                ASR::intentType::In, ASR::presenceType::Optional, false);
            ASR::ttype_t *i64 = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
            ASR::dimension_t d; d.loc = loc; d.m_start = nullptr; d.m_length = nullptr;
            dims.push_back(al, d);
            ASR::ttype_t *i64_arr = ASRUtils::make_Array_t_util(al, loc, i64, dims.p, dims.n);
            ASR::expr_t *cosubscripts = b.Variable(fn_symtab, "cosubscripts", i64_arr,
                ASR::intentType::Out, nullptr, ASR::abiType::Source, false);
            Vec<ASR::expr_t*> args; args.reserve(al, 3);
            args.push_back(al, coarray_handle);
            args.push_back(al, team_var);
            args.push_back(al, cosubscripts);
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        // THIS_IMAGE(COARRAY [, TEAM]): one call to prif_this_image_with_coarray;
        // `team` is null if absent
        ASR::expr_t* make_prif_this_image_coarray_call(const Location &loc, ASR::ttype_t *return_type,
                int corank, ASR::expr_t *coarray, ASR::expr_t *team = nullptr) {
            SymbolTable *global_scope = unit.m_symtab;
            int return_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::type_get_past_array(return_type));
            std::string symbol_name = std::string("lcompilers_prif_this_image_coarray")
                + (team ? "_with_team" : "") + "_corank" + std::to_string(corank)
                + "_k" + std::to_string(return_kind);
            ASR::symbol_t *wrapper_sym = global_scope->get_symbol(symbol_name);
            if (!wrapper_sym) {
                SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
                ASRUtils::ASRBuilder b(al, loc);
                ASR::symbol_t *handle_sym = get_or_create_prif_coarray_handle_struct(loc);
                ASR::expr_t *coarray_handle = make_struct_var(
                    fn_symtab, loc, "coarray_handle", handle_sym,
                    ASR::intentType::In, ASR::presenceType::Required, false);
                Vec<ASR::expr_t*> args; args.reserve(al, 2);
                args.push_back(al, coarray_handle);
                ASR::expr_t *team_var = nullptr;
                if (team) {
                    ASR::symbol_t *team_type_sym = get_or_create_prif_team_type_struct(loc);
                    team_var = make_struct_var(
                        fn_symtab, loc, "team", team_type_sym,
                        ASR::intentType::In, ASR::presenceType::Required, false);
                    args.push_back(al, team_var);
                }
                ASR::expr_t *return_var = b.Variable(fn_symtab, "result", return_type,
                                                     ASR::intentType::ReturnVar, nullptr,
                                                     ASR::abiType::Source, true);
                ASR::symbol_t *prif_sym = get_or_create_prif_this_image_with_coarray_sub(loc);

                ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
                Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
                ASR::dimension_t d; d.loc = loc;
                d.m_start = b.i2i_t(b.i32(1), int64_type);
                d.m_length = b.i2i_t(b.i32(corank), int64_type);
                dims.push_back(al, d);
                ASR::ttype_t *i64_arr = ASRUtils::make_Array_t_util(al, loc, int64_type, dims.p, dims.n);
                ASR::symbol_t *cosub_sym = declare_variable(
                    fn_symtab, loc, "cosubscripts", i64_arr, ASR::intentType::Local, nullptr,
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::presenceType::Required, false);
                ASR::expr_t *cosubs = ASRUtils::EXPR(ASR::make_Var_t(al, loc, cosub_sym));

                Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 3);
                ASR::call_arg_t handle_arg; handle_arg.loc = loc; handle_arg.m_value = coarray_handle;
                ASR::call_arg_t team_arg; team_arg.loc = loc; team_arg.m_value = team_var;
                ASR::call_arg_t cosub_arg; cosub_arg.loc = loc;
                // `cosubscripts` is an assumed-shape dummy of prif_this_image_with_coarray.
                cosub_arg.m_value = ASRUtils::cast_to_descriptor(al, cosubs);
                call_args.push_back(al, handle_arg);
                call_args.push_back(al, team_arg);
                call_args.push_back(al, cosub_arg);

                Vec<ASR::stmt_t*> body; body.reserve(al, 2);
                body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(
                    al, loc, prif_sym, nullptr, call_args.p, call_args.n, nullptr, false)));
                body.push_back(al, b.Assignment(return_var, b.i2i_t(cosubs, return_type)));

                Vec<char*> dep; dep.reserve(al, 1);
                dep.push_back(al, s2c(al, get_mangled_name("prif", "prif_this_image_with_coarray")));
                ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                    al, loc, fn_symtab, s2c(al, symbol_name), dep.p, dep.n,
                    args.p, args.n, body.p, body.n, return_var,
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::deftypeType::Implementation, nullptr,
                    false, false, false, false, false, nullptr, 0,
                    false, false, false, nullptr);
                global_scope->add_symbol(symbol_name, ASR::down_cast<ASR::symbol_t>(fn));
                wrapper_sym = ASR::down_cast<ASR::symbol_t>(fn);
            }
            Vec<ASR::call_arg_t> call_wrapper_args; call_wrapper_args.reserve(al, 2);
            ASR::call_arg_t w_coarray_arg; w_coarray_arg.loc = loc;
            w_coarray_arg.m_value = make_prif_handle_expr(loc, coarray);
            call_wrapper_args.push_back(al, w_coarray_arg);
            if (team) {
                ASR::call_arg_t w_team_arg; w_team_arg.loc = loc;
                w_team_arg.m_value = team;
                call_wrapper_args.push_back(al, w_team_arg);
            }
            return ASRUtils::EXPR(ASR::make_FunctionCall_t(al, loc, wrapper_sym, wrapper_sym,
                call_wrapper_args.p, call_wrapper_args.n, return_type, nullptr, nullptr));
        }

        // THIS_IMAGE([TEAM]); `team` is null if absent
        ASR::expr_t* make_prif_this_image_call(const Location &loc, ASR::ttype_t *type,
                ASR::expr_t *team = nullptr) {
            ASR::symbol_t *sub = get_or_create_prif_this_image_no_coarray_sub(loc);
            if (team == nullptr) {
                return make_prif_image_query_call(loc, type,
                    "lcompilers_prif_this_image", sub, "prif_this_image_no_coarray",
                    true, nullptr, nullptr, false, nullptr);
            }
            ASR::symbol_t *team_type_sym = get_or_create_prif_team_type_struct(loc);
            return make_prif_image_query_call(loc, type,
                "lcompilers_prif_this_image_with_team", sub, "prif_this_image_no_coarray",
                true, ASRUtils::make_StructType_t_util(al, loc, team_type_sym, true),
                team_type_sym, false, team);
        }
        // TEAM_NUMBER([TEAM]); `team` is null if absent. PRIF returns an
        // integer(c_int64_t), which is converted to the default integer `type`.
        ASR::expr_t* make_prif_team_number_call(const Location &loc, ASR::ttype_t *type,
                ASR::expr_t *team = nullptr) {
            ASR::symbol_t *sub = get_or_create_prif_team_number_sub(loc);
            ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            ASR::expr_t *call;
            if (team == nullptr) {
                call = make_prif_image_query_call(loc, int64_type,
                    "lcompilers_prif_team_number", sub, "prif_team_number",
                    true, nullptr, nullptr, false, nullptr, int64_type);
            } else {
                ASR::symbol_t *team_type_sym = get_or_create_prif_team_type_struct(loc);
                call = make_prif_image_query_call(loc, int64_type,
                    "lcompilers_prif_team_number_with_team", sub, "prif_team_number",
                    true, ASRUtils::make_StructType_t_util(al, loc, team_type_sym, true),
                    team_type_sym, false, team, int64_type);
            }
            if (ASRUtils::extract_kind_from_ttype_t(type) == 8) {
                return call;
            }
            ASRUtils::ASRBuilder b(al, loc);
            return b.i2i_t(call, type);
        }

        ASR::symbol_t* get_or_create_prif_lcobound_with_dim_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_lcobound_with_dim");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) return existing;
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASR::symbol_t *handle_sym = get_or_create_prif_coarray_handle_struct(loc);
            ASR::ttype_t *handle_struct_type = ASRUtils::make_StructType_t_util(al, loc, handle_sym, true);
            ASR::ttype_t *int32_type = int32;
            ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            
            ASR::symbol_t *coarray_sym = declare_variable(fn_symtab, loc, "coarray", handle_struct_type, ASR::intentType::In, handle_sym, ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);
            ASR::symbol_t *dim_sym = declare_variable(fn_symtab, loc, "dim", int32_type, ASR::intentType::In, nullptr, ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);
            ASR::symbol_t *lcobound_sym = declare_variable(fn_symtab, loc, "lcobound", int64_type, ASR::intentType::Out, nullptr, ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);
            Vec<ASR::expr_t*> args; args.reserve(al, 3);
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, coarray_sym)));
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, dim_sym)));
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, lcobound_sym)));
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0, args.p, args.n, nullptr, 0, nullptr, ASR::abiType::Source, ASR::accessType::Public, ASR::deftypeType::Interface, s2c(al, sym_name), false, false, false, false, false, nullptr, 0, false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        ASR::symbol_t* get_or_create_prif_ucobound_with_dim_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_ucobound_with_dim");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) return existing;
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASR::symbol_t *handle_sym = get_or_create_prif_coarray_handle_struct(loc);
            ASR::ttype_t *handle_struct_type = ASRUtils::make_StructType_t_util(al, loc, handle_sym, true);
            ASR::ttype_t *int32_type = int32;
            ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));

            ASR::symbol_t *coarray_sym = declare_variable(fn_symtab, loc, "coarray", handle_struct_type, ASR::intentType::In, handle_sym, ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);
            ASR::symbol_t *dim_sym = declare_variable(fn_symtab, loc, "dim", int32_type, ASR::intentType::In, nullptr, ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);
            ASR::symbol_t *ucobound_sym = declare_variable(fn_symtab, loc, "ucobound", int64_type, ASR::intentType::Out, nullptr, ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);
            Vec<ASR::expr_t*> args; args.reserve(al, 3);
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, coarray_sym)));
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, dim_sym)));
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, ucobound_sym)));
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0, args.p, args.n, nullptr, 0, nullptr, ASR::abiType::Source, ASR::accessType::Public, ASR::deftypeType::Interface, s2c(al, sym_name), false, false, false, false, false, nullptr, 0, false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        ASR::expr_t* make_prif_lcobound_call(const Location &loc, ASR::ttype_t *type, ASR::expr_t *coarray, ASR::expr_t *dim) {
            LCOMPILERS_ASSERT(dim != nullptr);
            SymbolTable *global_scope = unit.m_symtab;
            int result_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::type_get_past_array(type));
            std::string sym_name = "lcompilers_prif_lcobound_with_dim_k" + std::to_string(result_kind);
            std::string dep_name = get_mangled_name("prif", "prif_lcobound_with_dim");
            ASR::symbol_t *handle_sym = get_or_create_prif_coarray_handle_struct(loc);
            ASR::ttype_t *handle_struct_type = ASRUtils::make_StructType_t_util(al, loc, handle_sym, true);
            ASR::symbol_t *wrapper_fn = global_scope->get_symbol(sym_name);
            if (!wrapper_fn) {
                SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
                ASR::symbol_t *ret_sym = declare_variable(
                    fn_symtab, loc, sym_name, type, ASR::intentType::ReturnVar, nullptr,
                    ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);

                ASR::symbol_t *coarray_sym = declare_variable(
                    fn_symtab, loc, "coarray_ptr", handle_struct_type, ASR::intentType::In, handle_sym,
                    ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);

                ASR::ttype_t *int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
                ASR::symbol_t *dim_sym = declare_variable(
                    fn_symtab, loc, "dim_val", int32_type, ASR::intentType::In, nullptr,
                    ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, true);

                ASR::symbol_t *sub = get_or_create_prif_lcobound_with_dim_sub(loc);
                Vec<ASR::call_arg_t> call_args; 
                call_args.reserve(al, 3);

                ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
                ASR::symbol_t *sub_res_sym = declare_variable(
                    fn_symtab, loc, "sub_res", int64_type, ASR::intentType::Local, nullptr,
                    ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);

                ASR::call_arg_t sub_coarray_arg; sub_coarray_arg.loc = loc;
                sub_coarray_arg.m_value = ASRUtils::EXPR(ASR::make_Var_t(al, loc, coarray_sym));
                call_args.push_back(al, sub_coarray_arg);

                ASR::call_arg_t sub_dim_arg; sub_dim_arg.loc = loc;
                sub_dim_arg.m_value = ASRUtils::EXPR(ASR::make_Var_t(al, loc, dim_sym));
                call_args.push_back(al, sub_dim_arg);

                ASR::call_arg_t arg; arg.loc = loc;
                arg.m_value = ASRUtils::EXPR(ASR::make_Var_t(al, loc, sub_res_sym));
                call_args.push_back(al, arg);

                Vec<ASR::stmt_t*> body; body.reserve(al, 2);
                body.push_back(al, ASRUtils::STMT(ASRUtils::make_SubroutineCall_t_util(
                    al, loc, sub, sub, call_args.p, call_args.n, nullptr, nullptr, false)));
                
                ASR::expr_t *cast_res = ASRUtils::EXPR(ASR::make_Cast_t(
                    al, loc, ASRUtils::EXPR(ASR::make_Var_t(al, loc, sub_res_sym)),
                    ASR::cast_kindType::IntegerToInteger, type, nullptr, nullptr));
                
                body.push_back(al, ASRUtils::STMT(ASR::make_Assignment_t(
                    al, loc, ASRUtils::EXPR(ASR::make_Var_t(al, loc, ret_sym)), cast_res, nullptr, false, false, false, false)));

                Vec<char*> deps;
                deps.reserve(al, 1);
                deps.push_back(al, s2c(al, dep_name));

                Vec<ASR::expr_t*> wrapper_args;
                wrapper_args.reserve(al, 2);
                wrapper_args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, coarray_sym)));
                wrapper_args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, dim_sym)));

                ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                    al, loc, fn_symtab, s2c(al, sym_name), deps.p, deps.n,
                    wrapper_args.p, wrapper_args.n, body.p, body.n, ASRUtils::EXPR(ASR::make_Var_t(al, loc, ret_sym)),
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::deftypeType::Implementation, nullptr,
                    false, false, false, false, false, nullptr, 0,
                    false, false, false, nullptr);
                wrapper_fn = ASR::down_cast<ASR::symbol_t>(fn);
                global_scope->add_symbol(sym_name, wrapper_fn);
            }

            Vec<ASR::call_arg_t> call_wrapper_args;
            call_wrapper_args.reserve(al, 2);
            ASR::call_arg_t w_coarray_arg; w_coarray_arg.loc = loc;
            w_coarray_arg.m_value = make_prif_handle_expr(loc, coarray);
            call_wrapper_args.push_back(al, w_coarray_arg);
            ASR::call_arg_t w_dim_arg; w_dim_arg.loc = loc;
            w_dim_arg.m_value = dim;
            call_wrapper_args.push_back(al, w_dim_arg);
            return ASRUtils::EXPR(ASR::make_FunctionCall_t(al, loc, wrapper_fn, wrapper_fn, call_wrapper_args.p, call_wrapper_args.n, type, nullptr, nullptr));
        }

        ASR::expr_t* make_prif_ucobound_call(const Location &loc, ASR::ttype_t *type, ASR::expr_t *coarray, ASR::expr_t *dim) {
            LCOMPILERS_ASSERT(dim != nullptr);
            SymbolTable *global_scope = unit.m_symtab;
            int result_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::type_get_past_array(type));
            std::string sym_name = "lcompilers_prif_ucobound_with_dim_k" + std::to_string(result_kind);
            std::string dep_name = get_mangled_name("prif", "prif_ucobound_with_dim");
            ASR::symbol_t *handle_sym = get_or_create_prif_coarray_handle_struct(loc);
            ASR::ttype_t *handle_struct_type = ASRUtils::make_StructType_t_util(al, loc, handle_sym, true);
            ASR::symbol_t *wrapper_fn = global_scope->get_symbol(sym_name);
            if (!wrapper_fn) {
                SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
                ASR::symbol_t *ret_sym = declare_variable(
                    fn_symtab, loc, sym_name, type, ASR::intentType::ReturnVar, nullptr,
                    ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);

                ASR::symbol_t *coarray_sym = declare_variable(
                    fn_symtab, loc, "coarray_ptr", handle_struct_type, ASR::intentType::In, handle_sym,
                    ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);

                ASR::ttype_t *int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
                ASR::symbol_t *dim_sym = declare_variable(
                    fn_symtab, loc, "dim_val", int32_type, ASR::intentType::In, nullptr,
                    ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, true);

                ASR::symbol_t *sub = get_or_create_prif_ucobound_with_dim_sub(loc);
                Vec<ASR::call_arg_t> call_args; 
                call_args.reserve(al, 3);

                ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
                ASR::symbol_t *sub_res_sym = declare_variable(
                    fn_symtab, loc, "sub_res", int64_type, ASR::intentType::Local, nullptr,
                    ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false);

                ASR::call_arg_t sub_coarray_arg; sub_coarray_arg.loc = loc;
                sub_coarray_arg.m_value = ASRUtils::EXPR(ASR::make_Var_t(al, loc, coarray_sym));
                call_args.push_back(al, sub_coarray_arg);

                ASR::call_arg_t sub_dim_arg; sub_dim_arg.loc = loc;
                sub_dim_arg.m_value = ASRUtils::EXPR(ASR::make_Var_t(al, loc, dim_sym));
                call_args.push_back(al, sub_dim_arg);

                ASR::call_arg_t arg; arg.loc = loc;
                arg.m_value = ASRUtils::EXPR(ASR::make_Var_t(al, loc, sub_res_sym));
                call_args.push_back(al, arg);

                Vec<ASR::stmt_t*> body; body.reserve(al, 2);
                body.push_back(al, ASRUtils::STMT(ASRUtils::make_SubroutineCall_t_util(
                    al, loc, sub, sub, call_args.p, call_args.n, nullptr, nullptr, false)));
                
                ASR::expr_t *cast_res = ASRUtils::EXPR(ASR::make_Cast_t(
                    al, loc, ASRUtils::EXPR(ASR::make_Var_t(al, loc, sub_res_sym)),
                    ASR::cast_kindType::IntegerToInteger, type, nullptr, nullptr));
                
                body.push_back(al, ASRUtils::STMT(ASR::make_Assignment_t(
                    al, loc, ASRUtils::EXPR(ASR::make_Var_t(al, loc, ret_sym)), cast_res, nullptr, false, false, false, false)));

                Vec<char*> deps;
                deps.reserve(al, 1);
                deps.push_back(al, s2c(al, dep_name));

                Vec<ASR::expr_t*> wrapper_args;
                wrapper_args.reserve(al, 2);
                wrapper_args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, coarray_sym)));
                wrapper_args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, dim_sym)));

                ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                    al, loc, fn_symtab, s2c(al, sym_name), deps.p, deps.n,
                    wrapper_args.p, wrapper_args.n, body.p, body.n, ASRUtils::EXPR(ASR::make_Var_t(al, loc, ret_sym)),
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::deftypeType::Implementation, nullptr,
                    false, false, false, false, false, nullptr, 0,
                    false, false, false, nullptr);
                wrapper_fn = ASR::down_cast<ASR::symbol_t>(fn);
                global_scope->add_symbol(sym_name, wrapper_fn);
            }

            Vec<ASR::call_arg_t> call_wrapper_args;
            call_wrapper_args.reserve(al, 2);
            ASR::call_arg_t w_coarray_arg; w_coarray_arg.loc = loc;
            w_coarray_arg.m_value = make_prif_handle_expr(loc, coarray);
            call_wrapper_args.push_back(al, w_coarray_arg);
            ASR::call_arg_t w_dim_arg; w_dim_arg.loc = loc;
            w_dim_arg.m_value = dim;
            call_wrapper_args.push_back(al, w_dim_arg);
            return ASRUtils::EXPR(ASR::make_FunctionCall_t(al, loc, wrapper_fn, wrapper_fn, call_wrapper_args.p, call_wrapper_args.n, type, nullptr, nullptr));
        }

        ASR::symbol_t* get_or_create_prif_coshape_subroutine(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_coshape");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            
            ASR::symbol_t *handle_sym = get_or_create_prif_coarray_handle_struct(loc);
            ASR::expr_t *coarray_handle = make_struct_var(
                fn_symtab, loc, "coarray_handle", handle_sym,
                ASR::intentType::In, ASR::presenceType::Required, false);

            ASR::ttype_t *i64 = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
            ASR::dimension_t d; d.loc = loc; d.m_start = nullptr; d.m_length = nullptr;
            dims.push_back(al, d);
            ASR::ttype_t *i64_arr = ASRUtils::make_Array_t_util(al, loc, i64, dims.p, dims.n);
            ASR::expr_t *sizes = b.Variable(fn_symtab, "sizes", i64_arr,
                ASR::intentType::Out, nullptr, ASR::abiType::Source, false);

            Vec<ASR::expr_t*> args; args.reserve(al, 2);
            args.push_back(al, coarray_handle);
            args.push_back(al, sizes);

            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        ASR::expr_t* make_prif_coshape_call(const Location &loc, ASR::ttype_t *return_type, int corank, ASR::expr_t *coarray) {
            SymbolTable *global_scope = unit.m_symtab;
            int return_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::type_get_past_array(return_type));
            std::string symbol_name = "lcompilers_prif_coshape_corank" + std::to_string(corank) + "_k" + std::to_string(return_kind);

            ASR::symbol_t *wrapper_sym = global_scope->get_symbol(symbol_name);
            if (!wrapper_sym) {
                SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
                ASRUtils::ASRBuilder b(al, loc);

                ASR::symbol_t *handle_sym = get_or_create_prif_coarray_handle_struct(loc);
                ASR::expr_t *coarray_handle = make_struct_var(
                    fn_symtab, loc, "coarray_handle", handle_sym,
                    ASR::intentType::In, ASR::presenceType::Required, false);

                Vec<ASR::expr_t*> args; args.reserve(al, 1);
                args.push_back(al, coarray_handle);

                ASR::expr_t *return_var = b.Variable(fn_symtab, "result", return_type,
                                                     ASR::intentType::ReturnVar, nullptr,
                                                     ASR::abiType::Source, true);

                ASR::symbol_t *prif_sym = get_or_create_prif_coshape_subroutine(loc);

                ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
                Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
                ASR::dimension_t d; d.loc = loc;
                d.m_start = b.i2i_t(b.i32(1), int64_type);
                d.m_length = b.i2i_t(b.i32(corank), int64_type);
                dims.push_back(al, d);
                ASR::ttype_t *i64_arr = ASRUtils::make_Array_t_util(al, loc, int64_type, dims.p, dims.n);
                
                ASR::symbol_t *sizes_sym = declare_variable(
                    fn_symtab, loc, "sizes", i64_arr, ASR::intentType::Local, nullptr,
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::presenceType::Required, false);
                ASR::expr_t *sizes = ASRUtils::EXPR(ASR::make_Var_t(al, loc, sizes_sym));

                Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 2);
                ASR::call_arg_t handle_arg; handle_arg.loc = loc; handle_arg.m_value = coarray_handle;
                // `sizes` is an assumed-shape dummy of prif_coshape.
                ASR::call_arg_t sizes_arg; sizes_arg.loc = loc;
                sizes_arg.m_value = ASRUtils::cast_to_descriptor(al, sizes);
                call_args.push_back(al, handle_arg);
                call_args.push_back(al, sizes_arg);

                Vec<ASR::stmt_t*> body; body.reserve(al, 2);
                
                body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(
                    al, loc, prif_sym, nullptr, call_args.p, call_args.n, nullptr, false)));
                
                body.push_back(al, b.Assignment(return_var, b.i2i_t(sizes, return_type)));

                Vec<char*> dep; dep.reserve(al, 1);
                dep.push_back(al, s2c(al, get_mangled_name("prif", "prif_coshape")));

                ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                    al, loc, fn_symtab, s2c(al, symbol_name), dep.p, dep.n,
                    args.p, args.n, body.p, body.n, return_var,
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::deftypeType::Implementation, nullptr,
                    false, false, false, false, false, nullptr, 0,
                    false, false, false, nullptr);

                global_scope->add_symbol(symbol_name, ASR::down_cast<ASR::symbol_t>(fn));
                wrapper_sym = ASR::down_cast<ASR::symbol_t>(fn);
            }

            Vec<ASR::call_arg_t> call_wrapper_args; call_wrapper_args.reserve(al, 1);
            ASR::call_arg_t w_coarray_arg; w_coarray_arg.loc = loc;
            w_coarray_arg.m_value = make_prif_handle_expr(loc, coarray);
            call_wrapper_args.push_back(al, w_coarray_arg);

            return ASRUtils::EXPR(ASR::make_FunctionCall_t(al, loc, wrapper_sym, wrapper_sym, call_wrapper_args.p, call_wrapper_args.n, return_type, nullptr, nullptr));
        }

        // The optional third argument of IMAGE_INDEX, which selects the PRIF
        // procedure.
        enum class ImageIndexTeamArg { None, Team, TeamNumber };

        static std::string prif_image_index_name(ImageIndexTeamArg team_arg) {
            switch (team_arg) {
                case ImageIndexTeamArg::Team: return "prif_image_index_with_team";
                case ImageIndexTeamArg::TeamNumber: return "prif_image_index_with_team_number";
                default: return "prif_image_index";
            }
        }

        // Represents one of:
        //   subroutine prif_image_index(coarray_handle, sub, image_index)
        //   subroutine prif_image_index_with_team(coarray_handle, sub, team, image_index)
        //   subroutine prif_image_index_with_team_number(coarray_handle, sub, team_number, image_index)
        //     type(prif_coarray_handle), intent(in) :: coarray_handle
        //     integer(c_int64_t), intent(in) :: sub(:)
        //     type(prif_team_type), intent(in) :: team
        //     integer(c_int64_t), intent(in) :: team_number
        //     integer(c_int), intent(out) :: image_index
        ASR::symbol_t* get_or_create_prif_image_index_sub(const Location &loc,
                ImageIndexTeamArg team_arg) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", prif_image_index_name(team_arg));
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);

            ASR::symbol_t *handle_sym = get_or_create_prif_coarray_handle_struct(loc);
            ASR::expr_t *coarray_handle = make_struct_var(
                fn_symtab, loc, "coarray_handle", handle_sym,
                ASR::intentType::In, ASR::presenceType::Required, false);

            ASR::ttype_t *i64 = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
            ASR::dimension_t d; d.loc = loc; d.m_start = nullptr; d.m_length = nullptr;
            dims.push_back(al, d);
            ASR::ttype_t *i64_arr = ASRUtils::make_Array_t_util(al, loc, i64, dims.p, dims.n);
            ASR::expr_t *sub = b.Variable(fn_symtab, "sub", i64_arr,
                ASR::intentType::In, nullptr, ASR::abiType::Source, false);

            ASR::expr_t *team = make_image_index_team_arg(fn_symtab, loc, team_arg);

            ASR::expr_t *image_index = b.Variable(fn_symtab, "image_index", int32,
                ASR::intentType::Out, nullptr, ASR::abiType::Source, false);

            Vec<ASR::expr_t*> args; args.reserve(al, 4);
            args.push_back(al, coarray_handle);
            args.push_back(al, sub);
            if (team) {
                args.push_back(al, team);
            }
            args.push_back(al, image_index);

            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        // Declares the `team` (prif_team_type) or `team_number`
        // (integer(c_int64_t)) dummy of an image_index procedure in `fn_symtab`.
        ASR::expr_t* make_image_index_team_arg(SymbolTable *fn_symtab, const Location &loc,
                ImageIndexTeamArg team_arg) {
            if (team_arg == ImageIndexTeamArg::Team) {
                ASR::symbol_t *team_type_sym = get_or_create_prif_team_type_struct(loc);
                ASR::ttype_t *team_type = ASRUtils::make_StructType_t_util(al, loc, team_type_sym, true);
                ASR::symbol_t *team_sym = declare_variable(
                    fn_symtab, loc, "team", team_type, ASR::intentType::In, team_type_sym,
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::presenceType::Required, false);
                return ASRUtils::EXPR(ASR::make_Var_t(al, loc, team_sym));
            }
            if (team_arg == ImageIndexTeamArg::TeamNumber) {
                ASRUtils::ASRBuilder b(al, loc);
                return b.Variable(fn_symtab, "team_number", int64,
                    ASR::intentType::In, nullptr, ASR::abiType::Source, false);
            }
            return nullptr;
        }

        // `sub` is the rank-1 integer(8) array of cosubscripts and
        // `team_number` an integer(8) scalar; the semantics casts them to
        // that kind. `team_or_number` is the optional third argument: a team
        // (prif_team_type, after the team variables are retyped) or a team
        // number.
        ASR::expr_t* make_prif_image_index_call(const Location &loc, ASR::ttype_t *return_type,
                ASR::expr_t *coarray, ASR::expr_t *sub, ASR::expr_t *team_or_number) {
            SymbolTable *global_scope = unit.m_symtab;
            ImageIndexTeamArg team_arg = ImageIndexTeamArg::None;
            if (team_or_number) {
                team_arg = ASRUtils::is_integer(*ASRUtils::expr_type(team_or_number))
                    ? ImageIndexTeamArg::TeamNumber : ImageIndexTeamArg::Team;
            }
            std::string prif_name = prif_image_index_name(team_arg);
            std::string symbol_name = "lcompilers_" + prif_name;

            ASR::symbol_t *wrapper_sym = global_scope->get_symbol(symbol_name);
            if (!wrapper_sym) {
                SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
                ASRUtils::ASRBuilder b(al, loc);

                ASR::symbol_t *handle_sym = get_or_create_prif_coarray_handle_struct(loc);
                ASR::expr_t *coarray_handle = make_struct_var(
                    fn_symtab, loc, "coarray_handle", handle_sym,
                    ASR::intentType::In, ASR::presenceType::Required, false);

                ASR::ttype_t *i64 = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
                Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
                ASR::dimension_t d; d.loc = loc; d.m_start = nullptr; d.m_length = nullptr;
                dims.push_back(al, d);
                ASR::ttype_t *i64_arr = ASRUtils::make_Array_t_util(al, loc, i64, dims.p, dims.n);
                ASR::expr_t *sub_arg = b.Variable(fn_symtab, "sub", i64_arr,
                    ASR::intentType::In, nullptr, ASR::abiType::Source, false);

                ASR::expr_t *team_dummy = make_image_index_team_arg(fn_symtab, loc, team_arg);

                Vec<ASR::expr_t*> args; args.reserve(al, 3);
                args.push_back(al, coarray_handle);
                args.push_back(al, sub_arg);
                if (team_dummy) {
                    args.push_back(al, team_dummy);
                }

                ASR::expr_t *return_var = b.Variable(fn_symtab, symbol_name, int32,
                    ASR::intentType::ReturnVar, nullptr, ASR::abiType::Source, false);

                ASR::symbol_t *prif_sym = get_or_create_prif_image_index_sub(loc, team_arg);
                Vec<ASR::call_arg_t> call_args; call_args.reserve(al, 4);
                ASR::call_arg_t handle_arg; handle_arg.loc = loc; handle_arg.m_value = coarray_handle;
                // pass_array_by_data turns `sub` into a data pointer and then
                // rewrites this cast to PointerArray -> DescriptorArray; it
                // inserts no cast of its own.
                ASR::call_arg_t sub_call_arg; sub_call_arg.loc = loc;
                sub_call_arg.m_value = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                    al, loc, sub_arg, ASR::array_physical_typeType::DescriptorArray,
                    ASR::array_physical_typeType::DescriptorArray,
                    ASRUtils::duplicate_type(al, i64_arr), nullptr));
                ASR::call_arg_t index_arg; index_arg.loc = loc; index_arg.m_value = return_var;
                call_args.push_back(al, handle_arg);
                call_args.push_back(al, sub_call_arg);
                if (team_dummy) {
                    ASR::call_arg_t team_call_arg; team_call_arg.loc = loc;
                    team_call_arg.m_value = team_dummy;
                    call_args.push_back(al, team_call_arg);
                }
                call_args.push_back(al, index_arg);

                Vec<ASR::stmt_t*> body; body.reserve(al, 1);
                body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(
                    al, loc, prif_sym, nullptr, call_args.p, call_args.n, nullptr, false)));

                Vec<char*> dep; dep.reserve(al, 1);
                dep.push_back(al, s2c(al, get_mangled_name("prif", prif_name)));

                ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                    al, loc, fn_symtab, s2c(al, symbol_name), dep.p, dep.n,
                    args.p, args.n, body.p, body.n, return_var,
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::deftypeType::Implementation, nullptr,
                    false, false, false, false, false, nullptr, 0,
                    false, false, false, nullptr);

                global_scope->add_symbol(symbol_name, ASR::down_cast<ASR::symbol_t>(fn));
                wrapper_sym = ASR::down_cast<ASR::symbol_t>(fn);
            }

            Vec<ASR::call_arg_t> call_wrapper_args; call_wrapper_args.reserve(al, 3);
            ASR::call_arg_t w_coarray_arg; w_coarray_arg.loc = loc;
            w_coarray_arg.m_value = make_prif_handle_expr(loc, coarray);
            call_wrapper_args.push_back(al, w_coarray_arg);
            // `sub` is an assumed-shape dummy of the wrapper.
            ASR::call_arg_t w_sub_arg; w_sub_arg.loc = loc;
            w_sub_arg.m_value = ASRUtils::cast_to_descriptor(al, sub);
            call_wrapper_args.push_back(al, w_sub_arg);
            if (team_or_number) {
                ASR::call_arg_t w_team_arg; w_team_arg.loc = loc;
                w_team_arg.m_value = team_or_number;
                call_wrapper_args.push_back(al, w_team_arg);
            }

            return ASRUtils::EXPR(ASR::make_FunctionCall_t(al, loc, wrapper_sym, wrapper_sym,
                call_wrapper_args.p, call_wrapper_args.n, return_type, nullptr, nullptr));
        }

};

class CoarrayPrifReplacer : public ASR::BaseExprReplacer<CoarrayPrifReplacer> {
    public:
        Allocator &al;
        PRIFInterface &prif;
        SymbolTable *current_scope = nullptr;

        CoarrayPrifReplacer(Allocator &al_, PRIFInterface &prif_)
            : al(al_), prif(prif_) {}

        // A coarray this pass turned into a pointer (a saved or allocatable
        // one) is a descriptor array now, which a cast of it must start from.
        void replace_ArrayPhysicalCast(ASR::ArrayPhysicalCast_t *x) {
            ASR::BaseExprReplacer<CoarrayPrifReplacer>::replace_ArrayPhysicalCast(x);
            ASR::symbol_t *sym = nullptr;
            if (ASR::is_a<ASR::Var_t>(*x->m_arg)) {
                sym = ASR::down_cast<ASR::Var_t>(x->m_arg)->m_v;
            } else if (ASR::is_a<ASR::StructInstanceMember_t>(*x->m_arg)) {
                sym = ASR::down_cast<ASR::StructInstanceMember_t>(x->m_arg)->m_m;
            }
            if (sym == nullptr ||
                    !prif.original_types.count(ASRUtils::symbol_get_past_external(sym))) {
                return;
            }
            ASR::ttype_t *arg_type = ASRUtils::expr_type(x->m_arg);
            if (!ASRUtils::is_pointer(arg_type) || !ASRUtils::is_array(arg_type)) return;
            ASR::array_physical_typeType old = ASRUtils::extract_physical_type(arg_type);
            if (old == x->m_old) return;
            if (old == x->m_new) {
                *current_expr = x->m_arg;
                return;
            }
            x->m_old = old;
        }

        void replace_CoarrayRef(ASR::CoarrayRef_t *x) {
            ASR::expr_t *call = prif.make_prif_get_call(
                x->base.base.loc, x->m_var, x->m_coindices,
                x->n_coindices, x->m_type);
            *current_expr = call;
        }

        void replace_IntrinsicElementalFunction(ASR::IntrinsicElementalFunction_t *x) {
            std::string intrinsic_name = ASRUtils::get_intrinsic_name(x->m_intrinsic_id);
            // Lower the arguments first, so that a GET_TEAM() nested anywhere in an
            // actual argument (e.g. foo(GET_TEAM())) is also replaced.
            {
                for (size_t i = 0; i < x->n_args; i++) {
                    if (x->m_args[i] == nullptr) continue;
                    ASR::expr_t **saved = current_expr;
                    current_expr = &(x->m_args[i]);
                    replace_expr(*current_expr);
                    current_expr = saved;
                }
            }
            if (intrinsic_name == "ThisImage" && x->n_args >= 2) {
                ASR::expr_t *team = x->n_args == 3 ? x->m_args[2] : nullptr;
                *current_expr = prif.make_prif_this_image_with_dim_call(
                    x->base.base.loc, x->m_type, x->m_args[0], x->m_args[1], team);
            } else if (intrinsic_name == "NumImages" || intrinsic_name == "ThisImage") {
                ASR::expr_t *arg = x->n_args == 1 ? x->m_args[0] : nullptr;
                ASR::expr_t *call = intrinsic_name == "NumImages"
                    ? prif.make_prif_num_images_call(x->base.base.loc, x->m_type, arg)
                    : prif.make_prif_this_image_call(x->base.base.loc, x->m_type, arg);
                *current_expr = call;
            } else if (intrinsic_name == "TeamNumber") {
                ASR::expr_t *team = x->n_args == 1 ? x->m_args[0] : nullptr;
                *current_expr = prif.make_prif_team_number_call(x->base.base.loc, x->m_type, team);
            } else if (intrinsic_name == "GetTeam") {
                // m_args[0] is the hidden team_type; [1] is the optional level
                ASR::expr_t *level = x->n_args >= 2 ? x->m_args[1] : nullptr;
                *current_expr = prif.make_prif_get_team_call_expr(x->base.base.loc, level);
            } else if (intrinsic_name == "LCoBound") {
                ASR::expr_t *coarray = x->m_args[0];
                LCOMPILERS_ASSERT(x->n_args >= 2);
                ASR::expr_t *dim = x->m_args[1];
                ASR::expr_t *call = prif.make_prif_lcobound_call(
                    x->base.base.loc, x->m_type, coarray, dim);
                *current_expr = call;
            } else if (intrinsic_name == "UCoBound") {
                ASR::expr_t *coarray = x->m_args[0];
                LCOMPILERS_ASSERT(x->n_args >= 2);
                ASR::expr_t *dim = x->m_args[1];
                ASR::expr_t *call = prif.make_prif_ucobound_call(
                    x->base.base.loc, x->m_type, coarray, dim);
                *current_expr = call;
            } else {
                ASR::BaseExprReplacer<CoarrayPrifReplacer>::replace_IntrinsicElementalFunction(x);
            }
        }

        void replace_IntrinsicArrayFunction(ASR::IntrinsicArrayFunction_t *x) {
            if (x->m_arr_intrinsic_id == static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::Coshape)) {
                ASR::expr_t *coarray = x->m_args[0];
                int corank = checked_integer_cast<int>(ASRUtils::expr_corank(coarray));
                *current_expr = prif.make_prif_coshape_call(x->base.base.loc, x->m_type, corank, coarray);
            } else if (x->m_arr_intrinsic_id == static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::ThisImageCoarray)) {
                ASR::expr_t *coarray = x->m_args[0];
                ASR::expr_t *team = x->n_args >= 2 ? x->m_args[1] : nullptr;
                if (team) {
                    ASR::expr_t **saved = current_expr;
                    current_expr = &(x->m_args[1]);
                    replace_expr(*current_expr);
                    current_expr = saved;
                    team = x->m_args[1];
                }
                ASR::dimension_t *m_dims = nullptr;
                size_t n_dims = ASRUtils::extract_dimensions_from_ttype(x->m_type, m_dims);
                LCOMPILERS_ASSERT(n_dims == 1);
                int64_t corank = 0;
                bool ok = ASRUtils::extract_value(m_dims[0].m_length, corank);
                LCOMPILERS_ASSERT(ok);
                (void)ok; (void)n_dims;
                *current_expr = prif.make_prif_this_image_coarray_call(
                    x->base.base.loc, x->m_type, static_cast<int>(corank), coarray, team);
            } else if (x->m_arr_intrinsic_id == static_cast<int64_t>(ASRUtils::IntrinsicArrayFunctions::ImageIndex)) {
                LCOMPILERS_ASSERT(x->n_args == 2 || x->n_args == 3);
                *current_expr = prif.make_prif_image_index_call(x->base.base.loc, x->m_type,
                    x->m_args[0], x->m_args[1], x->n_args == 3 ? x->m_args[2] : nullptr);
            } else {
                ASR::BaseExprReplacer<CoarrayPrifReplacer>::replace_IntrinsicArrayFunction(x);
            }
        }
};

// Replaces each EXIT that names a CHANGE TEAM construct with a branch to
// `label`, which the caller places at the end of the construct's body, so
// that END TEAM still executes. The construct disappears when it is lowered
// to PRIF calls, so the EXIT has nothing else to refer to.
class ChangeTeamExitReplacer : public ASR::BaseStmtReplacer<ChangeTeamExitReplacer> {
    public:
        Allocator &al;
        std::string name;
        int64_t label;
        bool used = false;

        ChangeTeamExitReplacer(Allocator &al, const std::string &name,
                int64_t label) : al{al}, name{name}, label{label} {}

        void replace_body(ASR::stmt_t **m_body, size_t n_body) {
            for (size_t i = 0; i < n_body; i++) {
                ASR::stmt_t **saved = current_stmt;
                current_stmt = &m_body[i];
                replace_stmt(m_body[i]);
                current_stmt = saved;
            }
        }

        void replace_Exit(ASR::Exit_t *x) {
            if (x->m_stmt_name && to_lower(x->m_stmt_name) == name) {
                *current_stmt = ASRUtils::STMT(ASR::make_GoTo_t(al,
                    x->base.base.loc, label, s2c(al, std::to_string(label))));
                used = true;
            }
        }

        void replace_BlockCall(ASR::BlockCall_t *x) {
            ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(x->m_m);
            replace_body(block->m_body, block->n_body);
        }

        void replace_AssociateBlockCall(ASR::AssociateBlockCall_t *x) {
            ASR::AssociateBlock_t *block =
                ASR::down_cast<ASR::AssociateBlock_t>(x->m_m);
            replace_body(block->m_body, block->n_body);
        }
};

class CoarrayPrifVisitor : public ASR::CallReplacerOnExpressionsVisitor<CoarrayPrifVisitor> {
    private:
        CoarrayPrifReplacer replacer;
        // Labels made for the end of a named CHANGE TEAM construct. User
        // labels have at most 5 digits, so these start above them.
        int64_t next_change_team_exit_label = 100000;
        ASR::Function_t *current_func = nullptr;
        // BLOCK constructs being visited, outermost first.
        std::vector<ASR::Block_t*> block_stack;
        std::vector<const ASR::Block_t*> done_blocks;

        void emit_packed_co_broadcast(const Location &loc,
                ASR::expr_t* a, ASR::expr_t* source_image,
                ASR::expr_t* stat, ASR::expr_t* errmsg,
                Vec<ASR::stmt_t*> &body) {
            SymbolTable* scope = current_scope;
            if (!scope) scope = replacer.prif.get_global_scope();
            if (scope == replacer.prif.get_global_scope()) {
                ASR::expr_t* base_expr = a;
                while (ASR::is_a<ASR::ArrayPhysicalCast_t>(*base_expr))
                    base_expr = ASR::down_cast<ASR::ArrayPhysicalCast_t>(base_expr)->m_arg;
                if (ASR::is_a<ASR::ArraySection_t>(*base_expr))
                    base_expr = ASR::down_cast<ASR::ArraySection_t>(base_expr)->m_v;
                if (ASR::is_a<ASR::Var_t>(*base_expr)) {
                    SymbolTable* var_scope = ASRUtils::symbol_parent_symtab(
                        ASR::down_cast<ASR::Var_t>(base_expr)->m_v);
                    if (var_scope) scope = var_scope;
                }
            }
            ASRUtils::ASRBuilder b(replacer.al, loc);
            int n_dims = ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(a));
            LCOMPILERS_ASSERT_MSG(n_dims >= 1, "emit_packed_co_broadcast called for non-array")
            ASR::ttype_t* elem_type = ASRUtils::extract_type(ASRUtils::expr_type(a));
            Vec<ASR::dimension_t> empty_dims; empty_dims.reserve(replacer.al, n_dims);
            for (int i = 0; i < n_dims; i++) {
                ASR::dimension_t d; d.loc = loc; d.m_start = nullptr; d.m_length = nullptr;
                empty_dims.push_back(replacer.al, d);
            }
            ASR::ttype_t* arr_type = ASRUtils::make_Array_t_util(
                replacer.al, loc, elem_type, empty_dims.p, empty_dims.n,
                ASR::abiType::Source, false,
                ASR::array_physical_typeType::DescriptorArray);
            ASR::ttype_t* alloc_type = ASRUtils::TYPE(ASR::make_Allocatable_t(
                replacer.al, loc, arr_type));
            ASR::symbol_t* struct_sym = ASRUtils::get_struct_sym_from_struct_expr(a);
            std::string tmp_name = scope->get_unique_name("__co_broadcast_tmp");
            ASR::symbol_t* tmp_sym = replacer.prif.declare_variable(
                scope, loc, tmp_name, alloc_type,
                ASR::intentType::Local, struct_sym,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            ASR::expr_t* tmp_var = ASRUtils::EXPR(ASR::make_Var_t(replacer.al, loc, tmp_sym));

            ASR::ttype_t* logical_type = ASRUtils::TYPE(ASR::make_Logical_t(replacer.al, loc, 4));
            ASR::expr_t* is_cont = ASRUtils::EXPR(ASR::make_ArrayIsContiguous_t(
                replacer.al, loc, a, logical_type, nullptr));
            ASR::expr_t* not_cont = ASRUtils::EXPR(ASR::make_LogicalNot_t(
                replacer.al, loc, is_cont, ASRUtils::expr_type(is_cont), nullptr));

            Vec<ASR::dimension_t> alloc_dims; alloc_dims.reserve(replacer.al, n_dims);
            ASR::ttype_t* int32_type = ASRUtils::TYPE(ASR::make_Integer_t(replacer.al, loc, 4));
            for (int i = 0; i < n_dims; i++) {
                ASR::dimension_t d; d.loc = loc; d.m_start = b.i32(1);
                ASR::expr_t* dim_idx = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                    replacer.al, loc, i+1, int32_type));
                ASR::expr_t* dim_len = ASRUtils::EXPR(ASR::make_ArraySize_t(
                    replacer.al, loc, a, dim_idx, int32_type, nullptr));
                d.m_length = dim_len;
                alloc_dims.push_back(replacer.al, d);
            }
            Vec<ASR::alloc_arg_t> alloc_args; alloc_args.reserve(replacer.al, 1);
            ASR::alloc_arg_t alloc_arg; alloc_arg.loc = loc; alloc_arg.m_a = tmp_var;
            alloc_arg.m_dims = alloc_dims.p; alloc_arg.n_dims = alloc_dims.n;
            alloc_arg.m_len_expr = nullptr; alloc_arg.m_type = nullptr;
            alloc_arg.m_sym_subclass = nullptr; alloc_arg.m_codims = nullptr; alloc_arg.n_codims = 0;
            alloc_args.push_back(replacer.al, alloc_arg);
            Vec<ASR::expr_t*> dealloc_vars; dealloc_vars.reserve(replacer.al, 1);
            dealloc_vars.push_back(replacer.al, tmp_var);

            ASR::stmt_t* call_orig = replacer.prif.make_prif_co_broadcast_call(
                loc, a, source_image, stat, errmsg);
            ASR::stmt_t* call_tmp = replacer.prif.make_prif_co_broadcast_call(
                loc, tmp_var, source_image, stat, errmsg);

            Vec<ASR::stmt_t*> then_body; then_body.reserve(replacer.al, 5);
            // Localized workaround for lfortran issue #2979: pack a
            // non-contiguous CoBroadcast array into a contiguous temp at
            // the call site. This handles the `contiguous a(..)` dummy
            // inside `contiguous_co_broadcast` when the generic
            // `array_passed_in_function_call` cannot (AssumedRank).
            // Can be removed once the compiler correctly handles
            // `contiguous` AssumedRank dummies via generic
            // caller-side `internal_pack`/`unpack`.
            then_body.push_back(replacer.al, ASRUtils::STMT(ASR::make_Allocate_t(
                replacer.al, loc, alloc_args.p, alloc_args.n, nullptr, nullptr, nullptr)));
            then_body.push_back(replacer.al, ASRUtils::STMT(ASR::make_Assignment_t(
                replacer.al, loc, tmp_var, a, nullptr, false, false, false, false)));
            then_body.push_back(replacer.al, call_tmp);
            then_body.push_back(replacer.al, ASRUtils::STMT(ASR::make_Assignment_t(
                replacer.al, loc, a, tmp_var, nullptr, false, false, false, false)));
            then_body.push_back(replacer.al, ASRUtils::STMT(ASR::make_ExplicitDeallocate_t(
                replacer.al, loc, dealloc_vars.p, dealloc_vars.n, nullptr, nullptr)));

            Vec<ASR::stmt_t*> else_body; else_body.reserve(replacer.al, 1);
            else_body.push_back(replacer.al, call_orig);

            ASR::stmt_t* if_stmt = ASRUtils::STMT(ASR::make_If_t(
                replacer.al, loc, nullptr, not_cont, then_body.p, then_body.n, else_body.p, else_body.n));
            body.push_back(replacer.al, if_stmt);
        }

    public:
        CoarrayPrifVisitor(Allocator &al_, PRIFInterface &prif)
            : replacer(al_, prif) {
        }

        void call_replacer() {
            replacer.current_expr = current_expr;
            replacer.current_scope = current_scope;
            replacer.replace_expr(*current_expr);
        }

        void visit_Function(const ASR::Function_t &x) {
            ASR::Function_t &xx = const_cast<ASR::Function_t &>(x);
            ASR::Function_t *saved_func = current_func;
            current_func = &xx;
            Vec<ASR::stmt_t*> entry; entry.reserve(replacer.al, 1);
            replacer.prif.make_scope_entry_nullify_stmts(xx.base.base.loc, xx.m_symtab, entry);
            if (entry.size() > 0) {
                Vec<ASR::stmt_t*> nb; nb.reserve(replacer.al, xx.n_body + entry.size());
                for (size_t i = 0; i < entry.size(); i++) nb.push_back(replacer.al, entry[i]);
                for (size_t i = 0; i < xx.n_body; i++) nb.push_back(replacer.al, xx.m_body[i]);
                xx.m_body = nb.p;
                xx.n_body = nb.size();
            }
            ASR::CallReplacerOnExpressionsVisitor<CoarrayPrifVisitor>::visit_Function(x);
            if (xx.n_body == 0 || xx.m_body[xx.n_body - 1]->type != ASR::stmtType::Return) {
                Vec<ASR::stmt_t*> exit_stmts; exit_stmts.reserve(replacer.al, 1);
                replacer.prif.make_scope_exit_dealloc_stmts(xx.base.base.loc, xx.m_symtab, exit_stmts);
                if (exit_stmts.size() > 0) {
                    Vec<ASR::stmt_t*> nb; nb.reserve(replacer.al, xx.n_body + exit_stmts.size());
                    for (size_t i = 0; i < xx.n_body; i++) nb.push_back(replacer.al, xx.m_body[i]);
                    for (size_t i = 0; i < exit_stmts.size(); i++) nb.push_back(replacer.al, exit_stmts[i]);
                    xx.m_body = nb.p;
                    xx.n_body = nb.size();
                }
            }
            current_func = saved_func;
        }

        // A local allocatable coarray of a BLOCK construct is deallocated when
        // the construct is left, like one of a procedure: the pointer is
        // nullified on entry and the exit code deallocates it only when it is
        // associated. The other ways out of the construct (RETURN and
        // EXIT <block-name>) are handled in transform_stmts.
        void visit_Block(const ASR::Block_t &x) {
            for (const ASR::Block_t *d : done_blocks) if (d == &x) return;
            done_blocks.push_back(&x);
            ASR::Block_t &xx = const_cast<ASR::Block_t &>(x);
            Vec<ASR::stmt_t*> entry; entry.reserve(replacer.al, 1);
            replacer.prif.make_scope_entry_nullify_stmts(xx.base.base.loc, xx.m_symtab, entry);
            if (entry.size() > 0) {
                Vec<ASR::stmt_t*> nb; nb.reserve(replacer.al, xx.n_body + entry.size());
                for (size_t i = 0; i < entry.size(); i++) nb.push_back(replacer.al, entry[i]);
                for (size_t i = 0; i < xx.n_body; i++) nb.push_back(replacer.al, xx.m_body[i]);
                xx.m_body = nb.p;
                xx.n_body = nb.size();
            }
            block_stack.push_back(&xx);
            ASR::CallReplacerOnExpressionsVisitor<CoarrayPrifVisitor>::visit_Block(x);
            block_stack.pop_back();
            bool ends_with_jump = false;
            if (xx.n_body > 0) {
                ASR::stmt_t *last = xx.m_body[xx.n_body - 1];
                ends_with_jump = last->type == ASR::stmtType::Return;
                if (last->type == ASR::stmtType::Exit) {
                    ASR::Exit_t *e = ASR::down_cast<ASR::Exit_t>(last);
                    ends_with_jump = e->m_stmt_name && xx.m_name
                        && std::string(e->m_stmt_name) == std::string(xx.m_name);
                }
            }
            if (!ends_with_jump) {
                Vec<ASR::stmt_t*> exit_stmts; exit_stmts.reserve(replacer.al, 1);
                replacer.prif.make_scope_exit_dealloc_stmts(xx.base.base.loc, xx.m_symtab, exit_stmts);
                if (exit_stmts.size() > 0) {
                    Vec<ASR::stmt_t*> nb; nb.reserve(replacer.al, xx.n_body + exit_stmts.size());
                    for (size_t i = 0; i < xx.n_body; i++) nb.push_back(replacer.al, xx.m_body[i]);
                    for (size_t i = 0; i < exit_stmts.size(); i++) nb.push_back(replacer.al, exit_stmts[i]);
                    xx.m_body = nb.p;
                    xx.n_body = nb.size();
                }
            }
        }

        void visit_Assignment(const ASR::Assignment_t &x) {
            ASR::Assignment_t &xx = const_cast<ASR::Assignment_t &>(x);
            if (xx.m_target) {
                visit_expr(*xx.m_target);
            }

            ASR::expr_t **current_expr_copy_1 = current_expr;
            current_expr = &(xx.m_value);
            call_replacer();
            current_expr = current_expr_copy_1;
            if (xx.m_value && visit_expr_after_replacement) {
                visit_expr(*xx.m_value);
            }
            if (x.m_overloaded) {
                visit_stmt(*x.m_overloaded);
            }
        }

        void transform_stmts(ASR::stmt_t **&m_body, size_t &n_body) {
            Vec<ASR::stmt_t*> body;
            body.reserve(replacer.al, n_body);
            for (size_t i=0; i<n_body; i++) {
                if (m_body[i]->type == ASR::stmtType::SyncAll) {
                    ASR::SyncAll_t *x = ASR::down_cast<ASR::SyncAll_t>(m_body[i]);
                    body.push_back(replacer.al, replacer.prif.make_prif_sync_all_call(
                        x->base.base.loc, x->m_stat, x->m_errmsg));
                } else if (m_body[i]->type == ASR::stmtType::Stop) {
                    ASR::Stop_t *x = ASR::down_cast<ASR::Stop_t>(m_body[i]);
                    body.push_back(replacer.al, replacer.prif.make_prif_stop_call(
                        x->base.base.loc, x->m_code));
                } else if (m_body[i]->type == ASR::stmtType::ErrorStop) {
                    ASR::ErrorStop_t *x = ASR::down_cast<ASR::ErrorStop_t>(m_body[i]);
                    ASR::stmt_t *call = replacer.prif.make_prif_error_stop_call(
                        x->base.base.loc, x->m_code);
                    body.push_back(replacer.al, call ? call : m_body[i]);
                } else if (m_body[i]->type == ASR::stmtType::SyncImages) {
                    ASR::SyncImages_t *x = ASR::down_cast<ASR::SyncImages_t>(m_body[i]);
                    ASR::expr_t *image_set = x->m_image_set;
                    if (image_set && !ASRUtils::is_array(ASRUtils::expr_type(image_set))) {
                        ASRUtils::ASRBuilder b(replacer.al, x->base.base.loc);
                        Vec<ASR::dimension_t> dims; dims.reserve(replacer.al, 1);
                        ASR::dimension_t d; d.loc = x->base.base.loc; d.m_start = b.i32(1); d.m_length = b.i32(1);
                        dims.push_back(replacer.al, d);
                        ASR::ttype_t *scalar_type = ASRUtils::expr_type(image_set);
                        std::vector<ASR::expr_t*> elems = {image_set};
                        image_set = b.ArrayConstant(elems, scalar_type, false);
                    }
                    body.push_back(replacer.al, replacer.prif.make_prif_sync_images_call(
                        x->base.base.loc, image_set, x->m_stat, x->m_errmsg));
                } else if (m_body[i]->type == ASR::stmtType::SyncMemory) {
                    ASR::SyncMemory_t *x = ASR::down_cast<ASR::SyncMemory_t>(m_body[i]);
                    body.push_back(replacer.al, replacer.prif.make_prif_sync_memory_call(
                        x->base.base.loc, x->m_stat, x->m_errmsg));
                } else if (m_body[i]->type == ASR::stmtType::SyncTeam) {
                    ASR::SyncTeam_t *x = ASR::down_cast<ASR::SyncTeam_t>(m_body[i]);
                    body.push_back(replacer.al, replacer.prif.make_prif_sync_team_call(
                        x->base.base.loc, x->m_team, x->m_stat, x->m_errmsg));

                } else if (m_body[i]->type == ASR::stmtType::ChangeTeam) {
                    ASR::ChangeTeam_t *x = ASR::down_cast<ASR::ChangeTeam_t>(m_body[i]);
                    body.push_back(replacer.al, replacer.prif.make_prif_change_team_call(
                        x->base.base.loc, x->m_team, x->m_stat, x->m_errmsg));
                    // The alias handles declared for the associations are
                    // created before the body runs, and destroyed after it.
                    Vec<ASR::stmt_t*> alias_destroy_stmts;
                    alias_destroy_stmts.reserve(replacer.al, x->n_coarray_associations);
                    replacer.prif.make_coarray_association_stmts(x->base.base.loc,
                        x->m_coarray_associations, x->n_coarray_associations,
                        body, alias_destroy_stmts);
                    transform_stmts(x->m_body, x->n_body);
                    bool exit_label_used = false;
                    int64_t exit_label = 0;
                    if (x->m_name) {
                        exit_label = next_change_team_exit_label++;
                        ChangeTeamExitReplacer exits(replacer.al,
                            to_lower(x->m_name), exit_label);
                        exits.replace_body(x->m_body, x->n_body);
                        exit_label_used = exits.used;
                    }
                    for (size_t j = 0; j < x->n_body; j++) {
                        body.push_back(replacer.al, x->m_body[j]);
                    }
                    if (exit_label_used) {
                        body.push_back(replacer.al, ASRUtils::STMT(
                            ASR::make_GoToTarget_t(replacer.al, x->base.base.loc,
                                exit_label, s2c(replacer.al, std::to_string(exit_label)))));
                    }
                    for (size_t j = 0; j < alias_destroy_stmts.n; j++) {
                        body.push_back(replacer.al, alias_destroy_stmts[j]);
                    }
                    body.push_back(replacer.al, replacer.prif.make_prif_end_team_call(
                        x->base.base.loc, x->m_end_stat, x->m_end_errmsg));
                } else if (m_body[i]->type == ASR::stmtType::FormTeam) {
                    ASR::FormTeam_t *x = ASR::down_cast<ASR::FormTeam_t>(m_body[i]);
                    body.push_back(replacer.al, replacer.prif.make_prif_form_team_call(
                        x->base.base.loc, x->m_team_number, x->m_team, x->m_new_index, x->m_stat, x->m_errmsg));
                } else if (m_body[i]->type == ASR::stmtType::IntrinsicImpureSubroutine) {
                    ASR::IntrinsicImpureSubroutine_t *x = ASR::down_cast<ASR::IntrinsicImpureSubroutine_t>(m_body[i]);
                    std::string intrinsic_name = ASRUtils::get_intrinsic_subroutine_name(x->m_sub_intrinsic_id);
                    if (intrinsic_name == "AtomicDefine" || intrinsic_name == "AtomicRef") {
                        bool is_define = intrinsic_name == "AtomicDefine";
                        ASR::expr_t *atom = x->m_args[is_define ? 0 : 1];
                        ASR::expr_t *value = x->m_args[is_define ? 1 : 0];
                        ASR::expr_t *stat = x->n_args >= 3 ? x->m_args[2] : nullptr;
                        LCOMPILERS_ASSERT(ASR::is_a<ASR::CoarrayRef_t>(*atom));
                        body.push_back(replacer.al, replacer.prif.make_prif_atomic_access_call(
                            x->base.base.loc, is_define, ASR::down_cast<ASR::CoarrayRef_t>(atom),
                            value, stat));
                    } else if (intrinsic_name == "CoSum") {
                        ASR::expr_t *a = nullptr;
                        ASR::expr_t *result_image = nullptr;
                        ASR::expr_t *stat = nullptr;
                        ASR::expr_t *errmsg = nullptr;
                        if (x->n_args >= 1) a = x->m_args[0];
                        if (x->n_args >= 2) result_image = x->m_args[1];
                        if (x->n_args >= 3) stat = x->m_args[2];
                        if (x->n_args >= 4) errmsg = x->m_args[3];
                        
                        body.push_back(replacer.al, replacer.prif.make_prif_co_minmaxsum_call(
                            x->base.base.loc, "prif_co_sum", a, result_image, stat, errmsg));
                    } 
                    else if (intrinsic_name == "CoMax") {
                        ASR::expr_t *a = nullptr;
                        ASR::expr_t *result_image = nullptr;
                        ASR::expr_t *stat = nullptr;
                        ASR::expr_t *errmsg = nullptr;
                        if (x->n_args >= 1) a = x->m_args[0];
                        if (x->n_args >= 2) result_image = x->m_args[1];
                        if (x->n_args >= 3) stat = x->m_args[2];
                        if (x->n_args >= 4) errmsg = x->m_args[3];
                        
                        body.push_back(replacer.al, replacer.prif.make_prif_co_minmaxsum_call(
                            x->base.base.loc, "prif_co_max", a, result_image, stat, errmsg));
                    }
                    else if (intrinsic_name == "CoMin") {
                        ASR::expr_t *a = nullptr;
                        ASR::expr_t *result_image = nullptr;
                        ASR::expr_t *stat = nullptr;
                        ASR::expr_t *errmsg = nullptr;
                        if (x->n_args >= 1) a = x->m_args[0];
                        if (x->n_args >= 2) result_image = x->m_args[1];
                        if (x->n_args >= 3) stat = x->m_args[2];
                        if (x->n_args >= 4) errmsg = x->m_args[3];
                             
                        body.push_back(replacer.al, replacer.prif.make_prif_co_minmaxsum_call(
                            x->base.base.loc, "prif_co_min", a, result_image, stat, errmsg));
                    }
                    else if (intrinsic_name == "CoBroadcast") {
                        ASR::expr_t *a = nullptr;
                        ASR::expr_t *source_image = nullptr;
                        ASR::expr_t *stat = nullptr;
                        ASR::expr_t *errmsg = nullptr;
                        if (x->n_args >= 1) a = x->m_args[0];
                        if (x->n_args >= 2) source_image = x->m_args[1];
                        if (x->n_args >= 3) stat = x->m_args[2];
                        if (x->n_args >= 4) errmsg = x->m_args[3];

                        LCOMPILERS_ASSERT(a != nullptr);

                        ASR::ttype_t* a_type = ASRUtils::expr_type(a);
                        ASR::ttype_t* base_type = ASRUtils::extract_type(a_type);
                        bool is_array = ASRUtils::is_array(a_type);
                        bool is_struct = base_type && ASR::is_a<ASR::StructType_t>(*base_type);

                        if (is_struct && !is_array) {
                            replacer.prif.make_static_struct_broadcast(
                                replacer.al, x->base.base.loc, a, source_image, stat, errmsg,
                                body
                            );
                        } else if (is_array) {
                            emit_packed_co_broadcast(x->base.base.loc, a, source_image, stat, errmsg, body);
                        } else {
                            body.push_back(replacer.al, replacer.prif.make_prif_co_broadcast_call(
                                x->base.base.loc, a, source_image, stat, errmsg));
                        }
                }
                    else {
                        body.push_back(replacer.al, m_body[i]);
                    }
                } else if (m_body[i]->type == ASR::stmtType::Assignment) {
                    ASR::Assignment_t *a = ASR::down_cast<ASR::Assignment_t>(m_body[i]);
                    if (a->m_target && ASR::is_a<ASR::CoarrayRef_t>(*a->m_target)) {
                        ASR::expr_t **current_expr_copy_1 = current_expr;
                        current_expr = &(a->m_value);
                        call_replacer();
                        current_expr = current_expr_copy_1;
                        if (a->m_value && visit_expr_after_replacement) {
                            visit_expr(*a->m_value);
                        }

                        ASR::CoarrayRef_t *coarray_ref = ASR::down_cast<ASR::CoarrayRef_t>(a->m_target);
                        ASR::stmt_t *put_call = replacer.prif.make_prif_put_call(
                            a->base.base.loc, coarray_ref->m_var, coarray_ref->m_coindices,
                            coarray_ref->n_coindices, a->m_value);
                        body.push_back(replacer.al, put_call);
                    }
                    else {
                        body.push_back(replacer.al, m_body[i]);
                    }
                } else if (m_body[i]->type == ASR::stmtType::Allocate) {
                    ASR::Allocate_t *x = ASR::down_cast<ASR::Allocate_t>(m_body[i]);
                    bool is_coarray_allocate = false;
                    for (size_t j = 0; j < x->n_args; j++) {
                        ASR::symbol_t *sym = nullptr;
                        if (x->m_args[j].m_a->type == ASR::exprType::Var) {
                            sym = ASR::down_cast<ASR::Var_t>(x->m_args[j].m_a)->m_v;
                        }
                        if (sym && ASR::is_a<ASR::Variable_t>(*sym)) {
                            ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(sym);
                            if (var->n_codims > 0) {
                                is_coarray_allocate = true;
                                break;
                            }
                        }
                    }
                    if (is_coarray_allocate) {
                        Vec<ASR::alloc_arg_t> non_coarray_args;
                        non_coarray_args.reserve(replacer.al, x->n_args);
                        size_t n_done = 0;
                        bool needs_sync = false;
                        // The assignments that follow the ALLOCATE for a scalar SOURCE=
                        // (one per scalar object, in order) that were moved into the
                        // allocation of their object; and whether the next one can still
                        // be matched by position.
                        size_t k = 0;
                        bool can_move_init = true;
                        for (size_t j = 0; j < x->n_args; j++) {
                            ASR::expr_t *a = x->m_args[j].m_a;
                            ASR::ttype_t *arg_type = ASRUtils::type_get_past_allocatable_pointer(
                                ASRUtils::expr_type(a));
                            bool scalar_init = x->m_source && !ASRUtils::is_array(arg_type) &&
                                !ASR::is_a<ASR::StructType_t>(*arg_type);
                            bool is_co = false;
                            if (a->type == ASR::exprType::Var) {
                                ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(a)->m_v;
                                if (sym && ASR::is_a<ASR::Variable_t>(*sym)) {
                                    if (ASR::down_cast<ASR::Variable_t>(sym)->n_codims > 0) {
                                        is_co = true;
                                    }
                                }
                            }
                            if (is_co) {
                                ASR::dimension_t *dims = x->m_args[j].m_dims;
                                size_t n_dims = x->m_args[j].n_dims;
                                ASR::codimension_t *codims = x->m_args[j].m_codims;
                                size_t n_codims = x->m_args[j].n_codims;
                                Vec<ASR::stmt_t*> alloc_body; alloc_body.reserve(replacer.al, 4);
                                replacer.prif.make_allocate_coarray_stmts(
                                    x->base.base.loc, a, dims, n_dims, codims, n_codims, x->m_stat, x->m_errmsg, alloc_body, x->m_source);
                                // The Allocate is replaced, so the array_op
                                // pass does not copy SOURCE= into the new
                                // elements of an array: copy it here. The
                                // elements are defined by the copy, not
                                // finalized (F2018 7.5.6.3).
                                if (x->m_source && x->m_args[j].m_type == nullptr &&
                                        ASRUtils::is_array(ASRUtils::expr_type(a))) {
                                    ASRUtils::ExprStmtDuplicator duplicator(replacer.al);
                                    ASR::expr_t *source_copy = duplicator.duplicate_expr(x->m_source);
                                    Vec<ASR::stmt_t*> copy_body; copy_body.reserve(replacer.al, 1);
                                    copy_body.push_back(replacer.al, ASRUtils::STMT(
                                        ASRUtils::make_Assignment_t_util(replacer.al,
                                            x->base.base.loc, a, source_copy, nullptr,
                                            false, false, true)));
                                    // The images are synchronized once, after all the initializations of
                                    // the statement (see below), and not once per object.
                                    needs_sync = true;
                                    replacer.prif.append_unless_error(x->base.base.loc,
                                        x->m_stat, true, copy_body, alloc_body);
                                }
                                // A scalar SOURCE= is copied by an assignment that follows the
                                // ALLOCATE. Move it next to the allocation of its object, so that
                                // the object is initialized as soon as it is allocated.
                                if (scalar_init && can_move_init) {
                                    ASR::symbol_t *asym = ASR::down_cast<ASR::Var_t>(a)->m_v;
                                    ASR::Assignment_t *asn = nullptr;
                                    if (i + 1 + k < n_body &&
                                            m_body[i + 1 + k]->type == ASR::stmtType::Assignment) {
                                        asn = ASR::down_cast<ASR::Assignment_t>(m_body[i + 1 + k]);
                                    }
                                    if (asn && asn->m_target->type == ASR::exprType::Var &&
                                            ASR::down_cast<ASR::Var_t>(asn->m_target)->m_v == asym) {
                                        Vec<ASR::stmt_t*> copy_body; copy_body.reserve(replacer.al, 1);
                                        copy_body.push_back(replacer.al, m_body[i + 1 + k]);
                                        needs_sync = true;
                                        replacer.prif.append_unless_error(x->base.base.loc,
                                            x->m_stat, true, copy_body, alloc_body);
                                        k++;
                                    } else {
                                        can_move_init = false;
                                    }
                                }
                                Vec<ASR::stmt_t*> obj_body; obj_body.reserve(replacer.al, 2);
                                replacer.prif.make_checked_allocate_stmts(
                                    x->base.base.loc, a, alloc_body, x->m_stat, x->m_errmsg, obj_body);
                                replacer.prif.append_unless_error(x->base.base.loc, x->m_stat,
                                    n_done > 0, obj_body, body);
                                n_done++;
                            } else {
                                non_coarray_args.push_back(replacer.al, x->m_args[j]);
                                // Its assignment comes before the ones of the later objects.
                                if (scalar_init) can_move_init = false;
                            }
                        }
                        if (non_coarray_args.size() > 0) {
                            ASR::stmt_t *new_alloc = ASRUtils::STMT(ASR::make_Allocate_t(
                                replacer.al, x->base.base.loc, non_coarray_args.p, non_coarray_args.size(), x->m_stat, x->m_errmsg, x->m_source));
                            Vec<ASR::stmt_t*> rest; rest.reserve(replacer.al, 1);
                            rest.push_back(replacer.al, new_alloc);
                            replacer.prif.append_unless_error(x->base.base.loc, x->m_stat, true, rest, body);
                        }

                        // The assignments moved above are skipped here.
                        i += k;
                        // The images are synchronized once, after all the initializations.
                        // It does not depend on stat: some objects may have been initialized
                        // even if a later one failed. After an error (stat /= 0) the sync
                        // gets no stat and errmsg, so that it keeps the first error.
                        if (needs_sync) {
                            Vec<ASR::stmt_t*> sync_ok; sync_ok.reserve(replacer.al, 1);
                            sync_ok.push_back(replacer.al, replacer.prif.make_prif_sync_all_call(
                                x->base.base.loc, x->m_stat, x->m_errmsg));
                            Vec<ASR::stmt_t*> sync_stmts; sync_stmts.reserve(replacer.al, 1);
                            replacer.prif.append_unless_error(x->base.base.loc, x->m_stat,
                                true, sync_ok, sync_stmts);
                            if (x->m_stat) {
                                LCOMPILERS_ASSERT(sync_stmts.size() == 1 &&
                                    sync_stmts[0]->type == ASR::stmtType::If);
                                Vec<ASR::stmt_t*> sync_failed; sync_failed.reserve(replacer.al, 1);
                                sync_failed.push_back(replacer.al, replacer.prif.make_prif_sync_all_call(
                                    x->base.base.loc, nullptr, nullptr));
                                ASR::If_t *if_sync = ASR::down_cast<ASR::If_t>(sync_stmts[0]);
                                if_sync->m_orelse = sync_failed.p;
                                if_sync->n_orelse = sync_failed.size();
                            }
                            for (size_t q = 0; q < sync_stmts.size(); q++) {
                                body.push_back(replacer.al, sync_stmts[q]);
                            }
                        }
                    } else {
                        body.push_back(replacer.al, m_body[i]);
                    }
                } else if (m_body[i]->type == ASR::stmtType::ExplicitDeallocate) {
                    ASR::ExplicitDeallocate_t *x = ASR::down_cast<ASR::ExplicitDeallocate_t>(m_body[i]);
                    bool is_coarray_deallocate = false;
                    for (size_t j = 0; j < x->n_vars; j++) {
                        ASR::symbol_t *sym = nullptr;
                        if (x->m_vars[j]->type == ASR::exprType::Var) {
                            sym = ASR::down_cast<ASR::Var_t>(x->m_vars[j])->m_v;
                        }
                        if (sym && ASR::is_a<ASR::Variable_t>(*sym)) {
                            ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(sym);
                            if (var->n_codims > 0) {
                                is_coarray_deallocate = true;
                                break;
                            }
                        }
                    }
                    if (is_coarray_deallocate) {
                        Vec<ASR::expr_t*> non_coarray_vars;
                        non_coarray_vars.reserve(replacer.al, x->n_vars);
                        size_t n_done = 0;
                        for (size_t j = 0; j < x->n_vars; j++) {
                            ASR::expr_t *a = x->m_vars[j];
                            bool is_co = false;
                            if (a->type == ASR::exprType::Var) {
                                ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(a)->m_v;
                                if (sym && ASR::is_a<ASR::Variable_t>(*sym)) {
                                    if (ASR::down_cast<ASR::Variable_t>(sym)->n_codims > 0) {
                                        is_co = true;
                                    }
                                }
                            }
                            if (is_co) {
                                Vec<ASR::stmt_t*> obj_body; obj_body.reserve(replacer.al, 2);
                                replacer.prif.make_checked_deallocate_coarray_stmts(
                                    x->base.base.loc, a, x->m_stat, x->m_errmsg, obj_body);
                                replacer.prif.append_unless_error(x->base.base.loc, x->m_stat,
                                    n_done > 0, obj_body, body);
                                n_done++;
                            } else {
                                non_coarray_vars.push_back(replacer.al, a);
                            }
                        }
                        if (non_coarray_vars.size() > 0) {
                            ASR::stmt_t *new_dealloc = ASRUtils::STMT(ASR::make_ExplicitDeallocate_t(
                                replacer.al, x->base.base.loc, non_coarray_vars.p, non_coarray_vars.size(), x->m_stat, x->m_errmsg));
                            Vec<ASR::stmt_t*> rest; rest.reserve(replacer.al, 1);
                            rest.push_back(replacer.al, new_dealloc);
                            replacer.prif.append_unless_error(x->base.base.loc, x->m_stat, true, rest, body);
                        }
                    } else {
                        body.push_back(replacer.al, m_body[i]);
                    }
                } else if (m_body[i]->type == ASR::stmtType::Return && current_func) {
                    // Leaving the procedure leaves every BLOCK around the RETURN.
                    for (size_t k = block_stack.size(); k-- > 0;) {
                        replacer.prif.make_scope_exit_dealloc_stmts(
                            m_body[i]->base.loc, block_stack[k]->m_symtab, body);
                    }
                    replacer.prif.make_scope_exit_dealloc_stmts(
                        m_body[i]->base.loc, current_func->m_symtab, body);
                    body.push_back(replacer.al, m_body[i]);
                } else if (m_body[i]->type == ASR::stmtType::Exit && !block_stack.empty()
                        && ASR::down_cast<ASR::Exit_t>(m_body[i])->m_stmt_name) {
                    // EXIT <block-name> leaves that BLOCK and the ones inside it.
                    // (An EXIT <loop-name> out of a BLOCK is not handled here.)
                    const char *name = ASR::down_cast<ASR::Exit_t>(m_body[i])->m_stmt_name;
                    size_t target = block_stack.size();
                    for (size_t k = block_stack.size(); k-- > 0;) {
                        if (block_stack[k]->m_name && std::string(block_stack[k]->m_name) == name) {
                            target = k;
                            break;
                        }
                    }
                    if (target < block_stack.size()) {
                        for (size_t k = block_stack.size(); k-- > target;) {
                            replacer.prif.make_scope_exit_dealloc_stmts(
                                m_body[i]->base.loc, block_stack[k]->m_symtab, body);
                        }
                    }
                    body.push_back(replacer.al, m_body[i]);
                }
                else {
                    body.push_back(replacer.al, m_body[i]);
                }
            }
            m_body = body.p;
            n_body = body.n;
            for (size_t i=0; i<n_body; i++) {
                visit_stmt(*m_body[i]);
            }
        }
};

// CoarrayCompanionVisitor traverses the ASR and declares companion
// variables for coarrays in each scope (Program, Function, Module)
// before any allocation or lookup is performed.
class CoarrayCompanionVisitor : public ASR::BaseWalkVisitor<CoarrayCompanionVisitor> {
    private:
        void process_scope(SymbolTable *symtab, const Location &loc) {
            prif.declare_coarray_companions(symtab, loc);
            for (auto &item : symtab->get_scope()) {
                visit_symbol(*item.second);
            }
        }
    public:
        PRIFInterface &prif;

        CoarrayCompanionVisitor(PRIFInterface &prif_)
            : prif(prif_) {}

        void visit_Module(const ASR::Module_t &x) {
            process_scope(x.m_symtab, x.base.base.loc);
        }

        void visit_Program(const ASR::Program_t &x) {
            process_scope(x.m_symtab, x.base.base.loc);
        }

        void visit_Function(const ASR::Function_t &x) {
            process_scope(x.m_symtab, x.base.base.loc);
        }

        // An allocatable coarray declared in a BLOCK construct needs its
        // companions like one declared in a procedure: it is deallocated when
        // the construct is left (F2023 9.7.3.2).
        void visit_Block(const ASR::Block_t &x) {
            bool needs_companions = false;
            for (auto &item : x.m_symtab->get_scope()) {
                if (!ASR::is_a<ASR::Variable_t>(*item.second)) continue;
                ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(item.second);
                if (var->n_codims > 0 && var->m_intent == ASR::intentType::Local
                        && var->m_storage != ASR::storage_typeType::Save
                        && ASRUtils::is_allocatable(var->m_type)) {
                    needs_companions = true;
                }
            }
            if (needs_companions) {
                process_scope(x.m_symtab, x.base.base.loc);
            } else {
                ASR::BaseWalkVisitor<CoarrayCompanionVisitor>::visit_Block(x);
            }
        }

        void visit_ChangeTeam(const ASR::ChangeTeam_t &x) {
            prif.declare_coarray_association_companions(x);
            ASR::BaseWalkVisitor<CoarrayCompanionVisitor>::visit_ChangeTeam(x);
        }
};

// CoarrayInitVisitor traverses the AST and inserts initialization
// code for coarrays in each scope (Program, Function, Module).
// It emits a call to prif_allocate_coarray. It also ensures the
// global PRIF runtime initialization and cleanup routines are called.
class CoarrayInitVisitor : public ASR::BaseWalkVisitor<CoarrayInitVisitor> {
    private:
    public:
        Allocator &al;
        PRIFInterface &prif;
        CoarrayInitVisitor(Allocator &al_, PRIFInterface &prif_)
            : al(al_), prif(prif_) {}

        void visit_TranslationUnit(const ASR::TranslationUnit_t &x) {
            // Process the rest of the symbol table normally
            for (auto &item : x.m_symtab->get_scope()) {
                visit_symbol(*item.second);
            }
            // Generate per-TU init function for saved coarrays
            Location loc; loc.first = 1; loc.last = 1;
            prif.generate_saved_coarray_init(loc);
        }

        void visit_Module(const ASR::Module_t &x) {
            for (auto &item : x.m_symtab->get_scope()) {
                visit_symbol(*item.second);
            }
        }

        void visit_Program(const ASR::Program_t &x) {
            ASR::Program_t &xx = const_cast<ASR::Program_t &>(x);

            Vec<ASR::stmt_t*> new_body;
            new_body.reserve(al, xx.n_body + 16);
            Location loc = xx.base.base.loc;

            ASRUtils::ASRBuilder b(al, loc);

            // Insert prif_init() call first
            prif.emit_prif_init_call(xx.m_symtab, loc, new_body);

            // Allocate coarrays for all used modules first
            for (auto &item : prif.get_global_scope()->get_scope()) {
                if (ASR::is_a<ASR::Module_t>(*item.second)) {
                    ASR::Module_t *mod = ASR::down_cast<ASR::Module_t>(item.second);
                    if (prif.coarrays_defined_elsewhere(
                            (ASR::asr_t*)&mod->base)) continue;
                    prif.allocate_coarrays(mod->m_symtab);
                }
            }

            // Allocate coarrays in Program scope
            prif.allocate_coarrays(xx.m_symtab);

            // Need to synchronize all the images after completing 
            // initialization of any save coarrays allocated above,
            // to prevent potential races with coindexed access below.
            new_body.push_back(al, prif.make_prif_sync_all_call(loc));

            // Append original body
            for (size_t i = 0; i < xx.n_body; i++) {
                new_body.push_back(al, xx.m_body[i]);
            }

            // Append prif_stop() at the end
            ASR::symbol_t *stop_sub = prif.get_or_create_prif_stop_sub(loc);
            Vec<ASR::call_arg_t> stop_args; stop_args.reserve(al, 3);
            ASR::call_arg_t quiet_arg; quiet_arg.loc = loc;
            quiet_arg.m_value = ASRUtils::EXPR(ASR::make_LogicalConstant_t(
                al, loc, false, ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 1))));
            ASR::call_arg_t sci_arg; sci_arg.loc = loc; sci_arg.m_value = nullptr;
            ASR::call_arg_t scc_arg; scc_arg.loc = loc; scc_arg.m_value = nullptr;
            stop_args.push_back(al, quiet_arg);
            stop_args.push_back(al, sci_arg);
            stop_args.push_back(al, scc_arg);
            new_body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(
                al, loc, stop_sub, nullptr, stop_args.p, stop_args.n, nullptr, false)));

            xx.m_body = new_body.p;
            xx.n_body = new_body.n;
            for (auto &item : xx.m_symtab->get_scope()) {
                visit_symbol(*item.second);
            }
        }

        void visit_Function(const ASR::Function_t &x) {
            // Nothing is prepended to a procedure's body: a saved coarray it
            // declares is allocated and bound by a startup initializer, and
            // the rest are rejected here.
            prif.allocate_coarrays(x.m_symtab);
            for (auto &item : x.m_symtab->get_scope()) {
                visit_symbol(*item.second);
            }
        }
};

void pass_replace_coarray(Allocator &al, ASR::TranslationUnit_t &unit,
                               const LCompilers::PassOptions &po) {
    if (po.coarray != true) {
        return;
    }
    PRIFInterface prif(al, unit, po.separate_compilation);
    // The `lcompilers_prif_*` helpers are defined in every translation unit
    // that needs them, so they must not be exported.
    PassUtils::make_new_tu_functions_private(unit, [&]() {
        // Phase 0: retype all team variables to PRIF's team type
        prif.retype_all_team_variables(unit.base.base.loc);

        // Phase 1: Declare coarray companion variables
        CoarrayCompanionVisitor comp_v(prif);
        comp_v.visit_TranslationUnit(unit);

        // Phase 2: Create allocation calls for coarrays
        CoarrayInitVisitor init_v(al, prif);
        init_v.visit_TranslationUnit(unit);

        // Phase 3: Replace coarray expressions
        CoarrayPrifVisitor v(al, prif);
        v.visit_TranslationUnit(unit);
    });

    // Phase 4: Update dependencies
    PassUtils::UpdateDependenciesVisitor(al).visit_TranslationUnit(unit);
}

} // namespace LCompilers
