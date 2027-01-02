#include <functional>
#include <libasr/asr.h>
#include <libasr/asr_builder.h>
#include <libasr/asr_utils.h>
#include <libasr/containers.h>
#include <libasr/pass/replace_coarray.h>
#include <libasr/pass/global_init.h>
#include <libasr/pass/intent_out_deallocate.h>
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

        // The subroutine `prif_get`, `prif_put` or `prif_put_with_notify`
        // that transfers a contiguous block of bytes.
        ASR::symbol_t* get_or_create_prif_transfer_subroutine(const Location &loc,
                bool is_put, bool has_notify) {
            // NOTIFY= is only for puts.
            LCOMPILERS_ASSERT(!(has_notify && !is_put));
            SymbolTable *global_scope = unit.m_symtab;
            std::string symbol_name = get_mangled_name("prif",
                std::string(is_put ? "prif_put" : "prif_get") + (has_notify ? "_with_notify" : ""));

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
            if (has_notify) {
                // The variable of the NOTIFY=, a coarray of notify_type, as
                // its handle and the offset of the element.
                ASR::expr_t *notify_handle = make_struct_var(
                    fn_symtab, loc, "notify_coarray_handle", handle_sym,
                    ASR::intentType::In, ASR::presenceType::Required, false);
                ASR::expr_t *notify_offset = b.Variable(fn_symtab, "notify_offset", int64_type,
                                                        ASR::intentType::In, nullptr,
                                                        ASR::abiType::Source, false);
                args.push_back(al, notify_handle);
                args.push_back(al, notify_offset);
            }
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

        ASR::symbol_t* get_or_create_prif_initial_team_index_subroutine(const Location &loc,
                bool with_team = false) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", with_team
                ? "prif_initial_team_index_with_team" : "prif_initial_team_index");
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
            if (with_team) {
                args.push_back(al, make_prif_team_arg(fn_symtab, loc,
                    PRIFTeamArg::Team));
            }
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

            ASR::expr_t *size_in_bytes = get_size_in_bytes_expr(loc, return_type,
                ASRUtils::get_struct_sym_from_struct_expr(base_expr));

            ASR::symbol_t *prif_get_sym = get_or_create_prif_transfer_subroutine(loc, false, false);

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
            return coarray_handle_of(loc, base_expr);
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
                // The index and the lower bound are 64-bit, because the lower
                // bound or the difference may not fit in 32 bits.
                ASR::expr_t *lbound = ASRUtils::EXPR(ASR::make_ArrayBound_t(
                    al, loc, arr_expr, dim_expr, int64_type,
                    ASR::arrayboundType::LBound, nullptr));
                ASR::expr_t *extent = ASRUtils::get_size(arr_expr, static_cast<int>(i + 1), al);

                ASR::expr_t *index = idx.m_right;
                if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(index)) != 8) {
                    index = b.i2i_t(index, int64_type);
                }
                ASR::expr_t *index_offset64 = b.Sub(index, lbound);
                offset_elements = b.Add(offset_elements, b.Mul(index_offset64, stride));
                stride = b.Mul(stride, b.i2i_t(extent, int64_type));
            }

            return b.Mul(offset_elements, size_in_bytes);
        }

        // Gets the size of a single element of the given type. For a derived
        // type, `type_decl` is its declaration: the type alone omits the
        // components inherited from a parent type.
        ASR::expr_t* get_size_in_bytes_expr(const Location &loc, ASR::ttype_t *ttype,
                                            ASR::symbol_t *type_decl) {
            ASR::ttype_t *int64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            ASR::ttype_t *base_type = ASRUtils::type_get_past_array(
                ASRUtils::type_get_past_allocatable(
                    ASRUtils::type_get_past_pointer(ttype)));
            ASR::symbol_t *struct_sym = ASR::is_a<ASR::StructType_t>(*base_type)
                ? ASRUtils::symbol_get_past_external(type_decl) : nullptr;
            int64_t size_bytes = struct_sym && ASR::is_a<ASR::Struct_t>(*struct_sym)
                ? ASRUtils::compute_struct_type_size_align(
                    ASR::down_cast<ASR::Struct_t>(struct_sym)).first
                : ASRUtils::compute_type_size_align(base_type).first;
            if (size_bytes < 0) {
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
            ASR::expr_t *elem_size = get_size_in_bytes_expr(loc, var->m_type,
                var->m_type_declaration);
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
            ASR::expr_t *elem_size = get_size_in_bytes_expr(loc, var->m_type,
                var->m_type_declaration);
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

        // An integer array made of `vec`: of kind 8 if one of the elements has
        // kind 8 (a size or a lower bound that may not fit in 4 bytes), and of
        // kind 4 otherwise.
        ASR::expr_t* make_index_array(const Location &loc, std::vector<ASR::expr_t*> &vec) {
            if (vec.empty()) return nullptr;
            int kind = 4;
            for (ASR::expr_t *e : vec) {
                if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(e)) == 8) kind = 8;
            }
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, kind));
            for (ASR::expr_t *&e : vec) {
                if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(e)) != kind) {
                    e = b.i2i_t(e, type);
                }
            }
            return b.ArrayConstant(vec, type, false);
        }

        ASR::expr_t* create_shape_expr_from_dims(const Location &loc, ASR::dimension_t *dims, size_t n_array_dims, ASR::expr_t *source = nullptr) {
            std::vector<ASR::expr_t*> shape_vec;
            ASR::ttype_t *int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            for (size_t i = 0; i < n_array_dims; i++) {
                ASR::dimension_t d = dims[i];
                LCOMPILERS_ASSERT(d.m_length);
                ASR::expr_t *len_expr = d.m_length;
                if (!ASRUtils::is_integer(*ASRUtils::expr_type(len_expr))) {
                    throw LCompilersException("Array dimension length must be an integer");
                } else if (source && ASRUtils::is_array(ASRUtils::expr_type(source))) {
                    // A scalar SOURCE= or MOLD= is broadcast, so the shape
                    // comes from the allocate's own bounds.
                    ASR::expr_t *dim_idx = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, i+1, int32_type));
                    // The size has the kind of the length that it replaces, so that
                    // a length that does not fit in 4 bytes is kept.
                    int len_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(len_expr));
                    ASR::ttype_t *len_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, len_kind));
                    len_expr = ASRUtils::EXPR(ASR::make_ArraySize_t(al, loc, source, dim_idx, len_type, nullptr));
                }
                shape_vec.push_back(len_expr);
            }
            return make_index_array(loc, shape_vec);
        }

        ASR::expr_t* create_lbound_expr_from_dims(const Location &loc, ASR::dimension_t *dims, size_t n_array_dims) {
            std::vector<ASR::expr_t*> lb_vec;
            for (size_t i = 0; i < n_array_dims; i++) {
                ASR::dimension_t d = dims[i];
                LCOMPILERS_ASSERT(d.m_start);
                ASR::expr_t *start_expr = d.m_start;
                if (!ASRUtils::is_integer(*ASRUtils::expr_type(start_expr))) {
                    throw LCompilersException("Array dimension start must be an integer");
                }
                lb_vec.push_back(start_expr);
            }
            return make_index_array(loc, lb_vec);
        }

        ASR::expr_t* create_shape_expr(const Location &loc, ASR::ttype_t *type) {
            type = ASRUtils::type_get_past_allocatable_pointer(type);
            if (ASR::is_a<ASR::Array_t>(*type)) {
                ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(type);
                std::vector<ASR::expr_t*> shape_vec;
                ASR::ttype_t *int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
                for (size_t i = 0; i < arr->n_dims; i++) {
                    ASR::dimension_t d = arr->m_dims[i];
                    if (d.m_length) {
                        ASR::expr_t *len_expr = d.m_length;
                        if (!ASRUtils::is_integer(*ASRUtils::expr_type(len_expr))) {
                            throw LCompilersException("Array dimension length must be an integer");
                        }
                        shape_vec.push_back(len_expr);
                    } else {
                        shape_vec.push_back(ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0, int32_type)));
                    }
                }
                return make_index_array(loc, shape_vec);
            }
            return nullptr;
        }

        ASR::expr_t* create_lbound_expr(const Location &loc, ASR::ttype_t *type) {
            type = ASRUtils::type_get_past_allocatable_pointer(type);
            if (ASR::is_a<ASR::Array_t>(*type)) {
                ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(type);
                std::vector<ASR::expr_t*> lb_vec;
                ASR::ttype_t *int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
                for (size_t i = 0; i < arr->n_dims; i++) {
                    ASR::dimension_t d = arr->m_dims[i];
                    ASR::expr_t *start_expr = d.m_start;
                    if (start_expr) {
                        if (!ASRUtils::is_integer(*ASRUtils::expr_type(start_expr))) {
                            throw LCompilersException("Array dimension start must be an integer");
                        }
                        lb_vec.push_back(start_expr);
                    } else {
                        lb_vec.push_back(ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 1, int32_type)));
                    }
                }
                return make_index_array(loc, lb_vec);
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

        // Whether `.and.` and `.or.` evaluate their right operand only when
        // the left one does not determine the result (--logical-short-circuit).
        bool logical_short_circuit = false;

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
            return ASRUtils::mangle_module_symbol(module_name, symbol_name);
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
            // stat: integer(c_int), intent(out), optional (since PRIF 0.9)
            ASR::symbol_t *ec_sym = declare_variable(
                fn_symtab, loc, "stat", int32_type, ASR::intentType::Out, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Optional, false);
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

        // How a PRIF procedure that computes an image index takes a team: no
        // team, a `team`, or a `team_number`. It is used by IMAGE_INDEX, NUM_IMAGES
        // and the image selector.
        enum class PRIFTeamArg { None, Team, TeamNumber };

        static std::string prif_num_images_name(PRIFTeamArg team_arg) {
            switch (team_arg) {
                case PRIFTeamArg::Team: return "prif_num_images_with_team";
                case PRIFTeamArg::TeamNumber: return "prif_num_images_with_team_number";
                default: return "prif_num_images";
            }
        }

        // Represents one of:
        //   subroutine prif_num_images(num_images)
        //   subroutine prif_num_images_with_team(team, num_images)
        //   subroutine prif_num_images_with_team_number(team_number, num_images)
        //     type(prif_team_type), intent(in) :: team
        //     integer(c_int64_t), intent(in) :: team_number
        //     integer(c_int), intent(out) :: num_images
        ASR::symbol_t* get_or_create_prif_num_images_sub(const Location &loc,
                PRIFTeamArg team_arg = PRIFTeamArg::None) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", prif_num_images_name(team_arg));
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);

            Vec<ASR::expr_t*> args; args.reserve(al, 2);
            if (ASR::expr_t *team = make_prif_team_arg(fn_symtab, loc, team_arg)) {
                args.push_back(al, team);
            }
            ASR::symbol_t *ni_sym = declare_variable(
                fn_symtab, loc, "num_images", int32, ASR::intentType::Out, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false);
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, ni_sym)));
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface,
                s2c(al, sym_name),
                false, false, team_arg == PRIFTeamArg::Team, false, false, nullptr, 0,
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

        // subroutine prif_event_post(image_num, coarray_handle, offset,
        //                            stat, errmsg, errmsg_alloc)
        //     integer(c_int), intent(in) :: image_num
        //     type(prif_coarray_handle), intent(in) :: coarray_handle
        //     integer(c_size_t), intent(in) :: offset
        // With `direct_var` false, prif_event_post_indirect, which has
        //     integer(c_intptr_t), intent(in) :: event_var_ptr
        // in place of `coarray_handle` and `offset`.
        ASR::symbol_t* get_or_create_prif_event_post_sub(const Location &loc,
                bool direct_var = true) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif",
                direct_var ? "prif_event_post" : "prif_event_post_indirect");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);

            Vec<ASR::expr_t*> args; args.reserve(al, 6);
            args.push_back(al, b.Variable(fn_symtab, "image_num", int32,
                ASR::intentType::In, nullptr, ASR::abiType::Source, false));
            if (direct_var) {
                ASR::symbol_t *handle_sym = get_or_create_prif_coarray_handle_struct(loc);
                args.push_back(al, make_struct_var(fn_symtab, loc, "coarray_handle",
                    handle_sym, ASR::intentType::In, ASR::presenceType::Required, false));
                args.push_back(al, b.Variable(fn_symtab, "offset", int64,
                    ASR::intentType::In, nullptr, ASR::abiType::Source, false));
            } else {
                args.push_back(al, b.Variable(fn_symtab, "event_var_ptr", int64,
                    ASR::intentType::In, nullptr, ASR::abiType::Source, false));
            }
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

        // subroutine prif_event_wait(event_var_ptr, until_count,
        //                            stat, errmsg, errmsg_alloc)
        //     type(c_ptr), intent(in) :: event_var_ptr
        //     integer(c_int64_t), intent(in), optional :: until_count
        // prif_notify_wait has the same arguments, with notify_var_ptr in
        // place of event_var_ptr. `proc_name` and `ptr_name` select one.
        ASR::symbol_t* get_or_create_prif_wait_sub(const Location &loc,
                const std::string &proc_name, const std::string &ptr_name) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", proc_name);
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);

            Vec<ASR::expr_t*> args; args.reserve(al, 5);
            args.push_back(al, b.Variable(fn_symtab, ptr_name, b.CPtr(),
                ASR::intentType::In, nullptr, ASR::abiType::Source, false));
            ASR::symbol_t *until_count_sym = declare_variable(
                fn_symtab, loc, "until_count", int64, ASR::intentType::In, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Optional, false);
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, until_count_sym)));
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

        // subroutine prif_event_query(event_var_ptr, count, stat)
        //     type(c_ptr), intent(in) :: event_var_ptr
        //     integer(c_int64_t), intent(out) :: count
        //     integer(c_int), intent(out), optional :: stat
        ASR::symbol_t* get_or_create_prif_event_query_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif", "prif_event_query");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);

            Vec<ASR::expr_t*> args; args.reserve(al, 3);
            args.push_back(al, b.Variable(fn_symtab, "event_var_ptr", b.CPtr(),
                ASR::intentType::In, nullptr, ASR::abiType::Source, false));
            args.push_back(al, b.Variable(fn_symtab, "count", int64,
                ASR::intentType::Out, nullptr, ASR::abiType::Source, false));
            ASR::symbol_t *stat_sym = declare_variable(
                fn_symtab, loc, "stat", int32, ASR::intentType::Out, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Optional, false);
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, stat_sym)));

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

        // The index, in the initial team, of the executing image. It does not
        // change while the program runs, so the program queries it once at
        // startup and every use reads this hidden global. Being bind(C) and
        // without an initializer, it has common linkage: every translation
        // unit names the same storage under separate compilation too.
        ASR::expr_t* get_initial_image_index_var(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string name = "__lfortran_caf_initial_image_index";
            ASR::symbol_t *sym = global_scope->get_symbol(name);
            if (sym == nullptr) {
                sym = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
                    al, loc, global_scope, s2c(al, name), nullptr, 0,
                    ASR::intentType::Local, nullptr, nullptr,
                    ASR::storage_typeType::Default, int32, nullptr,
                    ASR::abiType::BindC, ASR::accessType::Public,
                    ASR::presenceType::Required, false, false, false,
                    s2c(al, name)));
                global_scope->add_symbol(name, sym);
            }
            return ASRUtils::EXPR(ASR::make_Var_t(al, loc, sym));
        }

        // Set the global of get_initial_image_index_var. At program startup,
        // before any CHANGE TEAM, the current team is the initial team, so
        // THIS_IMAGE() without a team is the index in the initial team.
        void emit_initial_image_index_init(const Location &loc,
                Vec<ASR::stmt_t*> &body) {
            Vec<ASR::call_arg_t> args; args.reserve(al, 2);
            ASR::call_arg_t a; a.loc = loc;
            a.m_value = nullptr; args.push_back(al, a);
            a.m_value = get_initial_image_index_var(loc); args.push_back(al, a);
            body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                get_or_create_prif_this_image_no_coarray_sub(loc), nullptr,
                args.p, args.n, nullptr, false)));
        }

        // EVENT POST (event_var [, STAT=stat] [, ERRMSG=errmsg]). A coindexed
        // `event_var` is lowered to prif_event_post on the image of its
        // cosubscripts. Otherwise the event is on the executing image, and its
        // address is passed to prif_event_post_indirect.
        void make_prif_event_post_stmts(const Location &loc, ASR::expr_t *event_var,
                ASR::expr_t *stat, ASR::expr_t *errmsg, SymbolTable *scope,
                Vec<ASR::stmt_t*> &out) {
            ASR::symbol_t *post_sub = nullptr;
            Vec<ASR::call_arg_t> args; args.reserve(al, 6);
            ASR::call_arg_t a; a.loc = loc;
            if (ASR::is_a<ASR::CoarrayRef_t>(*event_var)) {
                ASR::CoarrayRef_t *cref = ASR::down_cast<ASR::CoarrayRef_t>(event_var);
                RemoteRef r = analyze_coindexed(loc, cref->m_var, scope, out);
                ASRUtils::ExprStmtDuplicator dup(al);
                a.m_value = emit_image_num(loc, r.handle, cref->m_coindices,
                    cref->n_coindices, scope, out); args.push_back(al, a);
                a.m_value = dup.duplicate_expr(r.handle); args.push_back(al, a);
                a.m_value = r.offset; args.push_back(al, a);
                post_sub = get_or_create_prif_event_post_sub(loc);
            } else {
                a.m_value = get_initial_image_index_var(loc); args.push_back(al, a);
                a.m_value = address_of(loc, event_var); args.push_back(al, a);
                post_sub = get_or_create_prif_event_post_sub(loc, /*direct_var=*/false);
            }
            ASR::expr_t *errmsg_alloc = nullptr;
            select_errmsg_arg(errmsg, errmsg_alloc);
            a.m_value = stat; args.push_back(al, a);
            a.m_value = errmsg; args.push_back(al, a);
            a.m_value = errmsg_alloc; args.push_back(al, a);
            out.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                post_sub, nullptr, args.p, args.n, nullptr, false)));
        }

        // EVENT WAIT (event_var [, UNTIL_COUNT=until_count] [, STAT=stat]
        // [, ERRMSG=errmsg]) is lowered to prif_event_wait, and with `notify`
        // NOTIFY WAIT (notify_var [, ...]) to prif_notify_wait, on the address
        // of `var`, which is not coindexed.
        ASR::stmt_t* make_prif_wait_call(const Location &loc, ASR::expr_t *var,
                ASR::expr_t *until_count, ASR::expr_t *stat, ASR::expr_t *errmsg,
                bool notify = false) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *type = ASRUtils::type_get_past_allocatable_pointer(
                ASRUtils::expr_type(var));
            ASR::expr_t *var_ptr = ASRUtils::EXPR(ASR::make_PointerToCPtr_t(al, loc,
                ASRUtils::EXPR(ASR::make_GetPointer_t(al, loc, var,
                    ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, type)), nullptr)),
                b.CPtr(), nullptr));
            if (until_count && ASRUtils::extract_kind_from_ttype_t(
                    ASRUtils::expr_type(until_count)) != 8) {
                until_count = b.i2i_t(until_count, int64);
            }
            ASR::expr_t *errmsg_alloc = nullptr;
            select_errmsg_arg(errmsg, errmsg_alloc);
            Vec<ASR::call_arg_t> args; args.reserve(al, 5);
            ASR::call_arg_t a; a.loc = loc;
            a.m_value = var_ptr; args.push_back(al, a);
            a.m_value = until_count; args.push_back(al, a);
            a.m_value = stat; args.push_back(al, a);
            a.m_value = errmsg; args.push_back(al, a);
            a.m_value = errmsg_alloc; args.push_back(al, a);
            ASR::symbol_t *wait_sub = notify
                ? get_or_create_prif_wait_sub(loc, "prif_notify_wait", "notify_var_ptr")
                : get_or_create_prif_wait_sub(loc, "prif_event_wait", "event_var_ptr");
            return ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                wait_sub, nullptr,
                args.p, args.n, nullptr, false));
        }

        // EVENT_QUERY (event, count [, stat]), lowered to prif_event_query on
        // the address of `event`, which is not coindexed. PRIF returns the
        // count as integer(c_int64_t) and the status as integer(c_int), so a
        // count or a stat of another kind receives it through a temporary.
        void make_prif_event_query_stmts(const Location &loc, ASR::expr_t *event_var,
                ASR::expr_t *count, ASR::expr_t *stat, SymbolTable *scope,
                Vec<ASR::stmt_t*> &out) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *event_type = ASRUtils::type_get_past_allocatable_pointer(
                ASRUtils::expr_type(event_var));
            ASR::expr_t *event_var_ptr = ASRUtils::EXPR(ASR::make_PointerToCPtr_t(al, loc,
                ASRUtils::EXPR(ASR::make_GetPointer_t(al, loc, event_var,
                    ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, event_type)), nullptr)),
                b.CPtr(), nullptr));
            ASR::ttype_t *count_type = ASRUtils::expr_type(count);
            ASR::expr_t *count_arg = count;
            if (ASRUtils::extract_kind_from_ttype_t(count_type) != 8) {
                count_arg = ASRUtils::EXPR(ASR::make_Var_t(al, loc, declare_variable(
                    scope, loc, "__event_query_count", int64, ASR::intentType::Local,
                    nullptr, ASR::abiType::Source, ASR::accessType::Public,
                    ASR::presenceType::Required, false)));
            }
            ASR::expr_t *stat_arg = stat;
            if (stat && ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(stat)) != 4) {
                stat_arg = ASRUtils::EXPR(ASR::make_Var_t(al, loc, declare_variable(
                    scope, loc, "__event_query_stat", int32, ASR::intentType::Local,
                    nullptr, ASR::abiType::Source, ASR::accessType::Public,
                    ASR::presenceType::Required, false)));
            }
            Vec<ASR::call_arg_t> args; args.reserve(al, 3);
            ASR::call_arg_t a; a.loc = loc;
            a.m_value = event_var_ptr; args.push_back(al, a);
            a.m_value = count_arg; args.push_back(al, a);
            a.m_value = stat_arg; args.push_back(al, a);
            out.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                get_or_create_prif_event_query_sub(loc), nullptr,
                args.p, args.n, nullptr, false)));
            if (count_arg != count) {
                out.push_back(al, b.Assignment(count, b.i2i_t(count_arg, count_type)));
            }
            if (stat_arg != stat) {
                out.push_back(al, b.Assignment(stat,
                    b.i2i_t(stat_arg, ASRUtils::expr_type(stat))));
            }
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
            // The hidden handle dummies of the coarray dummies of the
            // procedure that owns `scope`, appended once the loop is done.
            std::vector<std::pair<size_t, ASR::symbol_t*>> hidden;

            for (auto &item : scope->get_scope()) {
                ASR::symbol_t *sym = item.second;
                if (!ASR::is_a<ASR::Variable_t>(*sym)) continue;
                ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(sym);
                if (var->n_codims == 0) continue;
                
                // If it's already a Pointer, it might have been processed by a previous pass
                if (ASRUtils::is_pointer(var->m_type)) continue;
                if (coarray_companions.count(sym)) continue;

                if (ASRUtils::is_arg_dummy(var->m_intent)) {
                    declare_coarray_dummy(scope, sym, var, loc, hidden);
                    continue;
                }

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
                        && (ASR::is_a<ASR::Function_t>(
                                *ASR::down_cast<ASR::symbol_t>(scope->asr_owner))
                            // A BLOCK construct is nested in a procedure or in
                            // a program, and its saved coarray is out of reach
                            // of the initializer, like a procedure's.
                            || ASR::is_a<ASR::Block_t>(
                                *ASR::down_cast<ASR::symbol_t>(scope->asr_owner)))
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
            if (!hidden.empty()) {
                ASR::Function_t *fn = ASR::down_cast<ASR::Function_t>(
                    ASR::down_cast<ASR::symbol_t>(scope->asr_owner));
                if (!functions_with_coarray_dummies_done.count(fn)) {
                    functions_with_coarray_dummies_done.insert(fn);
                    append_hidden_handle_args(fn, hidden);
                }
            }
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
            ASR::symbol_t *dealloc_sub = get_or_create_prif_deallocate_coarray_sub(loc);
            ASR::expr_t *hexpr = nullptr;
            if (expr->type == ASR::exprType::Var) {
                ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(expr)->m_v;
                LCOMPILERS_ASSERT(sym && ASR::is_a<ASR::Variable_t>(*sym));
                LCOMPILERS_ASSERT(ASR::down_cast<ASR::Variable_t>(sym)->n_codims > 0 && ASRUtils::is_allocatable(original_types[sym]));
                auto companions = get_coarray_companions(sym);
                hexpr = ASRUtils::EXPR(ASR::make_Var_t(al, loc, companions.first));
            } else {
                hexpr = coarray_handle_of(loc, expr);
            }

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

        // Deallocates the allocated allocatable coarray components of the
        // derived-type object `obj`, and those of its nonallocatable,
        // nonpointer derived-type components.
        void make_component_coarray_dealloc_stmts(const Location &loc,
                ASR::expr_t *obj, SymbolTable *scope, Vec<ASR::stmt_t*> &out) {
            ASR::symbol_t *s = ASRUtils::get_struct_sym_from_struct_expr(obj);
            if (s == nullptr) return;
            s = ASRUtils::symbol_get_past_external(s);
            while (s && ASR::is_a<ASR::Struct_t>(*s)) {
                ASR::Struct_t *st = ASR::down_cast<ASR::Struct_t>(s);
                for (size_t i = 0; i < st->n_members; i++) {
                    ASR::symbol_t *m = st->m_symtab->get_symbol(st->m_members[i]);
                    if (m == nullptr || !ASR::is_a<ASR::Variable_t>(*m)) continue;
                    ASR::Variable_t *mv = ASR::down_cast<ASR::Variable_t>(m);
                    bool is_coarray = component_handles.count(m) > 0;
                    if (!is_coarray && !ASR::is_a<ASR::StructType_t>(*mv->m_type)) continue;
                    ASR::expr_t *member = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(
                        al, loc, obj, ASRUtils::import_struct_instance_member(al, m, scope),
                        mv->m_type, nullptr));
                    if (!is_coarray) {
                        make_component_coarray_dealloc_stmts(loc, member, scope, out);
                        continue;
                    }
                    Vec<ASR::stmt_t*> then_body; then_body.reserve(al, 2);
                    make_deallocate_coarray_stmts(loc, member, nullptr, nullptr, then_body);
                    out.push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr,
                        make_is_allocated_test(loc, member), then_body.p, then_body.n,
                        nullptr, 0)));
                }
                s = st->m_parent ? ASRUtils::symbol_get_past_external(st->m_parent) : nullptr;
            }
        }

        void make_scope_exit_dealloc_stmts(const Location &loc,
                SymbolTable *scope, Vec<ASR::stmt_t*> &out) {
            make_dummy_alias_destroy_stmts(loc, scope, out);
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
            // A local of a type with allocatable coarray components, which
            // is a nonallocatable, nonpointer scalar (F2023 C826), has them
            // deallocated as well (F2023 9.7.3.2).
            for (auto &item : scope->get_scope()) {
                if (!ASR::is_a<ASR::Variable_t>(*item.second)) continue;
                ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(item.second);
                if (var->m_intent != ASR::intentType::Local || has_save_attribute(var) ||
                        !ASR::is_a<ASR::StructType_t>(*var->m_type)) continue;
                make_component_coarray_dealloc_stmts(loc,
                    ASRUtils::EXPR(ASR::make_Var_t(al, loc, item.second)), scope, out);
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

        // Emit a prif_init() call into body (without optional stat).
        // Reusable by both generate_tu_init_function and visit_Program.
        void emit_prif_init_call(const Location &loc, Vec<ASR::stmt_t*> &body) {
            ASR::symbol_t *init_sub = get_or_create_prif_init_sub(loc);
            Vec<ASR::call_arg_t> init_args; init_args.reserve(al, 1);
            ASR::call_arg_t ec_arg; ec_arg.loc = loc; ec_arg.m_value = nullptr;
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

        // Append to `out` the default initialization of the derived type of
        // the coarray `coarray`, whose type before this pass is `orig_type`:
        // the storage PRIF allocates for it is not initialized. Returns
        // whether anything was appended.
        bool emit_coarray_default_init(ASR::expr_t *coarray, ASR::ttype_t *orig_type,
                SymbolTable *scope, Vec<ASR::stmt_t*> &out) {
            ASR::ttype_t *elem_type = ASRUtils::type_get_past_array(
                ASRUtils::type_get_past_allocatable_pointer(orig_type));
            if (!ASR::is_a<ASR::StructType_t>(*elem_type)
                    || ASRUtils::is_class_type(elem_type)) {
                return false;
            }
            size_t n = out.n;
            default_initialize_entity(al, coarray, scope, out);
            return out.n > n;
        }

        // Allocate one saved coarray, bind its Fortran pointer to the storage
        // and apply its initial value, written in `scope`. Returns whether
        // that is the default initialization of its derived type.
        bool emit_saved_coarray_init(const SavedCoarray &sc, SymbolTable *scope,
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
                return false;
            }
            return emit_coarray_default_init(bound, orig_type, scope, body);
        }

        // After the default initialization of saved coarrays, before any
        // image can use one: another image can define a coarray of this one,
        // as EVENT POST does, only once it is initialized here.
        void emit_saved_coarray_inits(const std::vector<size_t> &indices,
                SymbolTable *scope, const Location &loc, Vec<ASR::stmt_t*> &body) {
            bool default_initialized = false;
            for (size_t i : indices) {
                if (emit_saved_coarray_init(
                    saved_coarrays.p[i], scope, loc, body))
                    default_initialized = true;
            }
            if (default_initialized) {
                body.push_back(al, make_prif_sync_all_call(loc));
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
                emit_prif_init_call(loc, body);
                emit_saved_coarray_inits(by_owner[owner], fn->m_symtab, loc, body);
                // Ahead of whatever the initializer already holds: an
                // initialization can read a coarray, as `integer, pointer ::
                // ptr => co_var` does, so the storage has to exist first.
                std::vector<ASR::stmt_t*> stmts;
                for (size_t j = 0; j < body.n; j++) stmts.push_back(body[j]);
                ASRUtils::global_init_prepend_stmts(al, fn, stmts);
            }
            std::set<std::string> modules;
            for (ASR::asr_t *owner : owners) {
                if (owner == (ASR::asr_t*)&unit) continue;
                ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>(owner);
                if (ASR::is_a<ASR::Module_t>(*sym)) {
                    modules.insert(ASRUtils::symbol_name(sym));
                }
            }
            start_runtime_in_dependent_inits(modules, loc);
        }

        // The initializer of a module that uses a module with saved coarrays,
        // directly or not, can run that module's initializer first, so it
        // needs the coarray runtime as well. It starts the runtime itself, so
        // that an initializer shows on its own whether it needs it.
        void start_runtime_in_dependent_inits(const std::set<std::string> &owners,
                const Location &loc) {
            for (auto &item : unit.m_symtab->get_scope()) {
                if (!ASR::is_a<ASR::Module_t>(*item.second)) continue;
                ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(item.second);
                if (m->m_global_init == nullptr || owners.count(item.first)
                        || coarrays_defined_elsewhere((ASR::asr_t*)item.second)
                        || !depends_on_module(m, owners)) {
                    continue;
                }
                Vec<ASR::stmt_t*> call;
                call.reserve(al, 1);
                emit_prif_init_call(loc, call);
                ASRUtils::global_init_prepend_stmts(al,
                    ASRUtils::get_or_create_global_init(al, unit,
                        (ASR::asr_t*)item.second), {call[0]});
            }
        }

        // Whether `m` uses one of the modules `names`, directly or not.
        bool depends_on_module(const ASR::Module_t *m,
                const std::set<std::string> &names) {
            std::set<std::string> seen;
            std::vector<const ASR::Module_t*> todo = {m};
            while (!todo.empty()) {
                const ASR::Module_t *current = todo.back();
                todo.pop_back();
                std::vector<std::string> used(current->m_dependencies,
                    current->m_dependencies + current->n_dependencies);
                if (current->m_parent_module) used.push_back(current->m_parent_module);
                for (const std::string &name : used) {
                    if (names.count(name)) return true;
                    if (!seen.insert(name).second) continue;
                    ASR::symbol_t *sym = unit.m_symtab->get_symbol(name);
                    if (sym && ASR::is_a<ASR::Module_t>(*sym)) {
                        todo.push_back(ASR::down_cast<ASR::Module_t>(sym));
                    }
                }
            }
            return false;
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
            emit_prif_init_call(loc, body);

            emit_saved_coarray_inits(indices, fn_symtab, loc, body);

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

            ASR::expr_t *size_in_bytes = get_size_in_bytes_expr(loc, return_type,
                ASRUtils::get_struct_sym_from_struct_expr(base_expr));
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
            ASR::expr_t *size_in_bytes = get_size_in_bytes_expr(loc, int64_type, nullptr);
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

        // ---------------------------------------------------------------
        // Coindexed objects: elements, sections and whole arrays, of coarray
        // variables, coarray dummy arguments and coarray components. A
        // coindexed designator is lowered to a remote transfer described by
        // its coarray's handle, the byte offset of its first element from the
        // start of the coarray's storage, and, for an array, the extent and
        // the byte stride of each dimension. The storage of a coarray has the
        // same layout on every image, so the offset and the strides computed
        // from the local designator describe the remote one as well.
        // ---------------------------------------------------------------

        // The hidden handle arguments appended to a procedure with coarray
        // dummies, in the order of the dummies: (position of the dummy in
        // the procedure's arguments, handle dummy).
        std::map<ASR::Function_t*, std::vector<std::pair<size_t, ASR::symbol_t*>>> hidden_handle_args;
        std::set<ASR::Function_t*> functions_with_coarray_dummies_done;
        // A nonallocatable coarray dummy -> its alias: a local handle,
        // created on entry from the handle of its actual argument's coarray,
        // with the dummy's own cobounds and the dummy's storage as its data.
        struct DummyAlias {
            ASR::symbol_t *source = nullptr;  // the hidden handle dummy
            ASR::symbol_t *alias = nullptr;
            // For an assumed-shape dummy, which may be associated with a
            // noncontiguous actual argument: the local integer(8) holding
            // the byte stride of each dimension. Empty for a contiguous one.
            std::vector<ASR::symbol_t*> strides;
        };
        std::map<ASR::symbol_t*, DummyAlias> dummy_aliases;
        // A pointer associated with a subobject of a coarray -> that
        // subobject. An array section passed to a coarray dummy is passed
        // through such a pointer (see array_struct_temporary).
        std::map<ASR::symbol_t*, ASR::expr_t*> coarray_pointer_targets;
        // An allocatable coarray component -> its hidden handle component.
        std::map<ASR::symbol_t*, ASR::symbol_t*> component_handles;
        std::set<ASR::Struct_t*> structs_done;

        ASR::ttype_t* i64_type(const Location &loc) {
            return ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
        }

        ASR::ttype_t* i64_array_type(const Location &loc) {
            Vec<ASR::dimension_t> dims; dims.reserve(al, 1);
            ASR::dimension_t d; d.loc = loc; d.m_start = nullptr; d.m_length = nullptr;
            dims.push_back(al, d);
            return ASRUtils::make_Array_t_util(al, loc, i64_type(loc), dims.p, dims.n);
        }

        // The address held by the C pointer `cptr` as an integer(8).
        ASR::expr_t* cptr_to_int(const Location &loc, ASR::expr_t *cptr) {
            ASR::ttype_t *u64 = ASRUtils::TYPE(ASR::make_UnsignedInteger_t(al, loc, 8));
            ASR::expr_t *u = ASRUtils::EXPR(ASR::make_Cast_t(al, loc, cptr,
                ASR::cast_kindType::CPtrToUnsignedInteger, u64, nullptr, nullptr));
            return ASRUtils::EXPR(ASR::make_Cast_t(al, loc, u,
                ASR::cast_kindType::UnsignedIntegerToInteger, i64_type(loc), nullptr, nullptr));
        }

        // The address of `e`, a variable or a subobject of one, as an
        // integer(8). An array is taken through a descriptor, as by C_LOC.
        ASR::expr_t* address_of(const Location &loc, ASR::expr_t *e) {
            ASR::ttype_t *t = ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(e));
            if (ASRUtils::is_array(t)) {
                size_t rank = ASRUtils::extract_n_dims_from_ttype(t);
                Vec<ASR::dimension_t> dims; dims.reserve(al, rank);
                for (size_t i = 0; i < rank; i++) {
                    ASR::dimension_t d; d.loc = loc; d.m_start = nullptr; d.m_length = nullptr;
                    dims.push_back(al, d);
                }
                t = ASRUtils::make_Array_t_util(al, loc, ASRUtils::type_get_past_array(t),
                    dims.p, dims.n, ASR::abiType::Source, false,
                    ASR::array_physical_typeType::DescriptorArray);
            }
            ASR::ttype_t *cptr_type = ASRUtils::TYPE(ASR::make_CPtr_t(al, loc,
                ASR::cptr_kindType::CPtrUnspecified));
            ASR::expr_t *ptr = ASRUtils::EXPR(ASR::make_GetPointer_t(al, loc, e,
                ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, t)), nullptr));
            return cptr_to_int(loc, ASRUtils::EXPR(ASR::make_PointerToCPtr_t(al, loc, ptr,
                cptr_type, nullptr)));
        }

        // `e`, an integer(8) expression, or a new local of `scope` that a
        // statement added to `out` assigns its value to, so that it is
        // evaluated once however often the result is used.
        ASR::expr_t* evaluate_once(const Location &loc, ASR::expr_t *e,
                SymbolTable *scope, Vec<ASR::stmt_t*> &out) {
            if (ASR::is_a<ASR::Var_t>(*e) || ASRUtils::is_value_constant(e)) return e;
            ASR::symbol_t *sym = declare_variable(scope, loc, "__caf_subscript",
                i64_type(loc), ASR::intentType::Local, nullptr, ASR::abiType::Source,
                ASR::accessType::Public, ASR::presenceType::Required, false);
            ASR::expr_t *v = ASRUtils::EXPR(ASR::make_Var_t(al, loc, sym));
            out.push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(al, loc,
                v, e, nullptr, false, false)));
            return v;
        }

        // A rank-1 integer(8) array constructor of `elems`, passed to an
        // assumed-shape dummy.
        ASR::expr_t* i64_array_arg(const Location &loc, const std::vector<ASR::expr_t*> &elems) {
            ASRUtils::ASRBuilder b(al, loc);
            Vec<ASR::dimension_t> arr_d; arr_d.reserve(al, 1);
            ASR::dimension_t ad; ad.loc = loc;
            ad.m_start = b.i32(1);
            ad.m_length = b.i32(static_cast<int64_t>(elems.size()));
            arr_d.push_back(al, ad);
            ASR::ttype_t *t = ASRUtils::make_Array_t_util(al, loc, i64_type(loc), arr_d.p, arr_d.n);
            return ASRUtils::cast_to_descriptor(al, b.ArrayConstant(elems, i64_type(loc), false, t));
        }

        // subroutine prif_local_data_pointer(coarray_handle, local_data) bind(C)
        ASR::symbol_t* get_or_create_prif_local_data_pointer_sub(const Location &loc) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = "prif_local_data_pointer";
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::symbol_t *handle_struct = get_or_create_prif_coarray_handle_struct(loc);
            ASR::expr_t *handle = make_struct_var(fn_symtab, loc, "coarray_handle",
                handle_struct, ASR::intentType::In, ASR::presenceType::Required, true);
            ASR::expr_t *local_data = b.Variable(fn_symtab, "local_data", b.CPtr(),
                ASR::intentType::Out, nullptr, ASR::abiType::BindC, false);
            Vec<ASR::expr_t*> args; args.reserve(al, 2);
            args.push_back(al, handle);
            args.push_back(al, local_data);
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::BindC, ASR::accessType::Public,
                ASR::deftypeType::Interface, s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        // subroutine prif_get_strided / prif_put_strided(image_num,
        //     coarray_handle, offset, remote_stride, current_image_buffer,
        //     current_image_stride, element_size, extent, stat, errmsg,
        //     errmsg_alloc)
        ASR::symbol_t* get_or_create_prif_strided_sub(const Location &loc, bool is_put) {
            SymbolTable *global_scope = unit.m_symtab;
            std::string sym_name = get_mangled_name("prif",
                is_put ? "prif_put_strided" : "prif_get_strided");
            if (ASR::symbol_t *existing = global_scope->get_symbol(sym_name)) {
                return existing;
            }
            SymbolTable *fn_symtab = al.make_new<SymbolTable>(global_scope);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::symbol_t *handle_struct = get_or_create_prif_coarray_handle_struct(loc);
            Vec<ASR::expr_t*> args; args.reserve(al, 11);
            args.push_back(al, b.Variable(fn_symtab, "image_num", int32,
                ASR::intentType::In, nullptr, ASR::abiType::Source, false));
            args.push_back(al, make_struct_var(fn_symtab, loc, "coarray_handle",
                handle_struct, ASR::intentType::In, ASR::presenceType::Required, false));
            args.push_back(al, b.Variable(fn_symtab, "offset", int64,
                ASR::intentType::In, nullptr, ASR::abiType::Source, false));
            args.push_back(al, b.Variable(fn_symtab, "remote_stride", i64_array_type(loc),
                ASR::intentType::In, nullptr, ASR::abiType::Source, false));
            args.push_back(al, b.Variable(fn_symtab, "current_image_buffer", b.CPtr(),
                ASR::intentType::In, nullptr, ASR::abiType::Source, false));
            args.push_back(al, b.Variable(fn_symtab, "current_image_stride", i64_array_type(loc),
                ASR::intentType::In, nullptr, ASR::abiType::Source, false));
            args.push_back(al, b.Variable(fn_symtab, "element_size", int64,
                ASR::intentType::In, nullptr, ASR::abiType::Source, false));
            args.push_back(al, b.Variable(fn_symtab, "extent", i64_array_type(loc),
                ASR::intentType::In, nullptr, ASR::abiType::Source, false));
            declare_prif_status_args(fn_symtab, loc, args);
            ASR::asr_t *fn = ASRUtils::make_Function_t_util(
                al, loc, fn_symtab, s2c(al, sym_name), nullptr, 0,
                args.p, args.n, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::Interface, s2c(al, sym_name),
                false, false, false, false, false, nullptr, 0,
                false, false, false, nullptr);
            global_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(fn));
            return ASR::down_cast<ASR::symbol_t>(fn);
        }

        // The coarray component a StructInstanceMember selects, or null.
        ASR::symbol_t* coarray_component_of(ASR::expr_t *e) {
            e = ASRUtils::get_past_array_physical_cast(e);
            if (!ASR::is_a<ASR::StructInstanceMember_t>(*e)) return nullptr;
            ASR::symbol_t *m = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_m);
            return component_handles.count(m) ? m : nullptr;
        }

        // A coarray variable (or dummy) that `e` names, or null.
        ASR::symbol_t* coarray_variable_of(ASR::expr_t *e) {
            e = ASRUtils::get_past_array_physical_cast(e);
            if (!ASR::is_a<ASR::Var_t>(*e)) return nullptr;
            ASR::symbol_t *s = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(e)->m_v);
            if (!ASR::is_a<ASR::Variable_t>(*s)) return nullptr;
            return ASR::down_cast<ASR::Variable_t>(s)->n_codims > 0 ? s : nullptr;
        }

        // The handle of the coarray that the (non-coindexed) designator
        // `e`, a whole coarray, a coarray component, or a subobject of
        // either, belongs to.
        ASR::expr_t* coarray_handle_of(const Location &loc, ASR::expr_t *e) {
            e = ASRUtils::get_past_array_physical_cast(e);
            while (ASR::is_a<ASR::ArraySection_t>(*e) || ASR::is_a<ASR::ArrayItem_t>(*e)) {
                e = ASRUtils::get_past_array_physical_cast(ASR::is_a<ASR::ArraySection_t>(*e)
                    ? ASR::down_cast<ASR::ArraySection_t>(e)->m_v
                    : ASR::down_cast<ASR::ArrayItem_t>(e)->m_v);
            }
            if (ASR::symbol_t *comp = coarray_component_of(e)) {
                ASR::StructInstanceMember_t *sim = ASR::down_cast<ASR::StructInstanceMember_t>(e);
                ASR::symbol_t *hmem = component_handles[comp];
                ASR::symbol_t *hmem_use = hmem;
                // The handle is named like the component is: from the scope
                // that names the component through an external symbol.
                if (ASR::is_a<ASR::ExternalSymbol_t>(*sim->m_m)) {
                    SymbolTable *use_scope = ASRUtils::symbol_parent_symtab(sim->m_m);
                    if (ASR::symbol_t *imported = ASRUtils::import_struct_instance_member(
                            al, hmem, use_scope)) {
                        hmem_use = imported;
                    }
                }
                ASR::symbol_t *handle_struct = get_or_create_prif_coarray_handle_struct(loc);
                return ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al, loc, sim->m_v,
                    hmem_use, ASRUtils::make_StructType_t_util(al, loc, handle_struct, true), nullptr));
            }
            if (ASR::is_a<ASR::Var_t>(*e)) {
                auto it = coarray_pointer_targets.find(ASR::down_cast<ASR::Var_t>(e)->m_v);
                if (it != coarray_pointer_targets.end()) {
                    return coarray_handle_of(loc, it->second);
                }
                return make_prif_handle_expr(loc, e);
            }
            throw LCompilersException("coarray lowering: unsupported coarray designator");
        }

        // The size in bytes of one element of the coarray `base`.
        ASR::expr_t* element_size_of(const Location &loc, ASR::expr_t *base) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *t = ASRUtils::type_get_past_array(ASRUtils::type_get_past_allocatable_pointer(
                ASRUtils::expr_type(base)));
            if (ASR::is_a<ASR::String_t>(*t)) {
                ASR::String_t *st = ASR::down_cast<ASR::String_t>(t);
                int64_t len = 0;
                if (st->m_len && ASRUtils::extract_value(st->m_len, len)) {
                    return b.i64(len * st->m_kind);
                }
                return b.Mul(b.i2i_t(b.StringLen(base), i64_type(loc)), b.i64(st->m_kind));
            }
            return get_size_in_bytes_expr(loc, t,
                ASRUtils::get_struct_sym_from_struct_expr(base));
        }

        struct RemoteRef {
            ASR::expr_t *handle = nullptr;
            ASR::expr_t *base = nullptr;       // the local coarray (or component)
            ASR::expr_t *offset = nullptr;     // integer(8) bytes
            ASR::expr_t *elem_size = nullptr;  // integer(8) bytes
            ASR::ttype_t *elem_type = nullptr; // scalar type of an element
            std::vector<ASR::expr_t*> extents; // integer(8), one per transferred dim
            std::vector<ASR::expr_t*> strides; // integer(8) bytes
            // The STAT= of the image selector.
            ASR::expr_t *stat = nullptr;
            // The NOTIFY= of a put: the handle of the notify coarray and the
            // offset, in bytes, of the element in it.
            ASR::expr_t *notify_handle = nullptr;
            ASR::expr_t *notify_offset = nullptr;
        };

        // The remote designator `designator`. Its subscripts are evaluated
        // once, by statements added to `out` that declare locals of `scope`.
        RemoteRef analyze_coindexed(const Location &loc, ASR::expr_t *designator,
                SymbolTable *scope, Vec<ASR::stmt_t*> &out) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *i64 = i64_type(loc);
            RemoteRef r;
            ASR::expr_t *d = ASRUtils::get_past_array_physical_cast(designator);
            ASR::array_index_t *args = nullptr;
            [[maybe_unused]] size_t n_args = 0;
            bool selected = false;
            if (ASR::is_a<ASR::ArraySection_t>(*d)) {
                ASR::ArraySection_t *s = ASR::down_cast<ASR::ArraySection_t>(d);
                args = s->m_args; n_args = s->n_args; d = ASRUtils::get_past_array_physical_cast(s->m_v); selected = true;
            } else if (ASR::is_a<ASR::ArrayItem_t>(*d)) {
                ASR::ArrayItem_t *s = ASR::down_cast<ASR::ArrayItem_t>(d);
                args = s->m_args; n_args = s->n_args; d = ASRUtils::get_past_array_physical_cast(s->m_v); selected = true;
            }
            r.base = d;
            r.handle = coarray_handle_of(loc, d);
            r.elem_type = ASRUtils::type_get_past_array(
                ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(d)));
            r.elem_size = element_size_of(loc, d);
            // The data of the alias of a nonallocatable coarray dummy is the
            // dummy's storage.
            r.offset = b.i64(0);
            const std::vector<ASR::symbol_t*> *dummy_strides = nullptr;
            if (ASR::symbol_t *v = coarray_variable_of(d)) {
                auto it = dummy_aliases.find(v);
                if (it != dummy_aliases.end() && !it->second.strides.empty()) {
                    dummy_strides = &it->second.strides;
                }
            }
            auto once = [&](ASR::expr_t *e) { return evaluate_once(loc, e, scope, out); };
            ASR::ttype_t *base_type = ASRUtils::expr_type(d);
            if (!ASRUtils::is_array(base_type)) {
                return r;
            }
            int rank = ASRUtils::extract_n_dims_from_ttype(base_type);
            LCOMPILERS_ASSERT(!selected || (int)n_args == rank);
            ASR::expr_t *memstride = b.i64(1);
            for (int i = 0; i < rank; i++) {
                ASR::expr_t *dim = b.i32(i + 1);
                ASR::expr_t *dimstride = dummy_strides
                    ? ASRUtils::EXPR(ASR::make_Var_t(al, loc, (*dummy_strides)[i]))
                    : b.Mul(memstride, r.elem_size);
                // 64-bit, because a bound or a size may not fit in 32 bits.
                ASR::expr_t *lb = ASRUtils::EXPR(ASR::make_ArrayBound_t(al, loc, d, dim,
                    i64, ASR::arrayboundType::LBound, nullptr));
                ASR::expr_t *ub = ASRUtils::EXPR(ASR::make_ArrayBound_t(al, loc, d, dim,
                    i64, ASR::arrayboundType::UBound, nullptr));
                ASR::expr_t *size = ASRUtils::EXPR(ASR::make_ArraySize_t(al, loc, d,
                    dim, i64, nullptr));
                if (!selected) {
                    r.extents.push_back(size);
                    r.strides.push_back(dimstride);
                } else {
                    ASR::array_index_t &a = args[i];
                    bool scalar = a.m_left == nullptr && a.m_step == nullptr && a.m_right != nullptr;
                    if (scalar) {
                        if (ASRUtils::is_array(ASRUtils::expr_type(a.m_right))) {
                            throw LCompilersException(
                                "coarray lowering: vector subscripts of a coindexed object are not supported yet");
                        }
                        ASR::expr_t *idx = once(b.i2i_t(a.m_right, i64));
                        r.offset = b.Add(r.offset, b.Mul(b.Sub(idx, lb), dimstride));
                    } else {
                        ASR::expr_t *l = a.m_left ? once(b.i2i_t(a.m_left, i64)) : lb;
                        ASR::expr_t *u = a.m_right ? once(b.i2i_t(a.m_right, i64)) : ub;
                        ASR::expr_t *s = a.m_step ? once(b.i2i_t(a.m_step, i64)) : b.i64(1);
                        ASR::expr_t *extent = once(b.Max(b.Div(b.Add(b.Sub(u, l), s), s), b.i64(0)));
                        r.extents.push_back(extent);
                        r.strides.push_back(b.Mul(s, dimstride));
                        r.offset = b.Add(r.offset, b.Mul(b.Sub(l, lb), dimstride));
                    }
                }
                memstride = b.Mul(memstride, size);
            }
            return r;
        }

        // The index, in the initial team, of the image the cosubscripts
        // select, computed into a new local of `scope`.
        ASR::expr_t* emit_image_num(const Location &loc, ASR::expr_t *handle,
                ASR::coarray_index_t *coindices, size_t n_coindices,
                SymbolTable *scope, Vec<ASR::stmt_t*> &out,
                ASR::expr_t *team = nullptr) {
            ASRUtils::ASRBuilder b(al, loc);
            std::vector<ASR::expr_t*> sub;
            for (size_t i = 0; i < n_coindices; i++) {
                LCOMPILERS_ASSERT(coindices[i].m_index);
                sub.push_back(b.i2i_t(coindices[i].m_index, i64_type(loc)));
            }
            ASR::symbol_t *img_sym = declare_variable(scope, loc, "__caf_image", int32,
                ASR::intentType::Local, nullptr, ASR::abiType::Source,
                ASR::accessType::Public, ASR::presenceType::Required, false);
            ASR::expr_t *img = ASRUtils::EXPR(ASR::make_Var_t(al, loc, img_sym));
            Vec<ASR::call_arg_t> args; args.reserve(al, 5);
            ASR::call_arg_t a; a.loc = loc;
            a.m_value = handle; args.push_back(al, a);
            a.m_value = i64_array_arg(loc, sub); args.push_back(al, a);
            if (team) { a.m_value = team; args.push_back(al, a); }
            a.m_value = img; args.push_back(al, a);
            a.m_value = nullptr; args.push_back(al, a);
            out.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                get_or_create_prif_initial_team_index_subroutine(loc, team != nullptr), nullptr,
                args.p, args.n, nullptr, false)));
            return img;
        }

        // The length of the strings of the variable that the designator `e`
        // is a subobject of, as declared, or null when it is deferred: a
        // temporary of that length pads a shorter value assigned to it.
        ASR::expr_t* declared_string_len(const Location &loc, ASR::expr_t *e) {
            e = ASRUtils::get_past_array_physical_cast(e);
            while (ASR::is_a<ASR::ArraySection_t>(*e) || ASR::is_a<ASR::ArrayItem_t>(*e)) {
                e = ASRUtils::get_past_array_physical_cast(ASR::is_a<ASR::ArraySection_t>(*e)
                    ? ASR::down_cast<ASR::ArraySection_t>(e)->m_v
                    : ASR::down_cast<ASR::ArrayItem_t>(e)->m_v);
            }
            if (!ASR::is_a<ASR::Var_t>(*e)) return nullptr;
            ASR::symbol_t *s = ASR::down_cast<ASR::Var_t>(e)->m_v;
            if (!ASR::is_a<ASR::Variable_t>(*ASRUtils::symbol_get_past_external(s))) return nullptr;
            ASR::ttype_t *t = ASRUtils::extract_type(ASRUtils::symbol_type(s));
            if (!ASR::is_a<ASR::String_t>(*t)) return nullptr;
            ASR::String_t *st = ASR::down_cast<ASR::String_t>(t);
            if (st->m_len_kind == ASR::string_length_kindType::AssumedLength) {
                ASRUtils::ASRBuilder b(al, loc);
                return b.StringLen(ASRUtils::EXPR(ASR::make_Var_t(al, loc, s)));
            }
            if (st->m_len_kind == ASR::string_length_kindType::ExpressionLength && st->m_len) {
                ASRUtils::ExprStmtDuplicator dup(al);
                return dup.duplicate_expr(st->m_len);
            }
            return nullptr;
        }

        // A local temporary of `scope` that holds the value of the remote
        // designator `r`: a scalar, or an allocatable array of the
        // transferred extents. It is (re)allocated by the statements added
        // to `out`.
        ASR::expr_t* make_transfer_buffer(const Location &loc, const RemoteRef &r,
                SymbolTable *scope, Vec<ASR::stmt_t*> &out) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t *elem = r.elem_type;
            ASR::expr_t *len_expr = nullptr;
            bool deferred_len = false;
            if (ASR::is_a<ASR::String_t>(*elem)) {
                ASR::String_t *st = ASR::down_cast<ASR::String_t>(elem);
                int64_t len = 0;
                if (!(st->m_len && ASRUtils::extract_value(st->m_len, len))) {
                    if (ASR::expr_t *declared = declared_string_len(loc, r.base)) {
                        elem = ASRUtils::TYPE(ASR::make_String_t(al, loc, st->m_kind, declared,
                            ASR::string_length_kindType::ExpressionLength,
                            ASR::string_physical_typeType::DescriptorString));
                    } else {
                        deferred_len = true;
                        len_expr = b.StringLen(r.base);
                        elem = ASRUtils::TYPE(ASR::make_String_t(al, loc, st->m_kind, nullptr,
                            ASR::string_length_kindType::DeferredLength,
                            ASR::string_physical_typeType::DescriptorString));
                    }
                }
            }
            ASR::symbol_t *type_decl = nullptr;
            if (ASR::is_a<ASR::StructType_t>(*elem)) {
                type_decl = ASRUtils::get_struct_sym_from_struct_expr(r.base);
            }
            size_t rank = r.extents.size();
            ASR::ttype_t *t = elem;
            if (rank > 0) {
                Vec<ASR::dimension_t> dims; dims.reserve(al, rank);
                for (size_t i = 0; i < rank; i++) {
                    ASR::dimension_t d; d.loc = loc; d.m_start = nullptr; d.m_length = nullptr;
                    dims.push_back(al, d);
                }
                t = ASRUtils::make_Array_t_util(al, loc, elem, dims.p, dims.n,
                    ASR::abiType::Source, false, ASR::array_physical_typeType::DescriptorArray);
            }
            if (rank > 0 || deferred_len) {
                t = ASRUtils::TYPE(ASR::make_Allocatable_t(al, loc, t));
            }
            ASR::symbol_t *sym = declare_variable(scope, loc, "__caf_buffer", t,
                ASR::intentType::Local, type_decl, ASR::abiType::Source,
                ASR::accessType::Public, ASR::presenceType::Required, false);
            ASR::expr_t *v = ASRUtils::EXPR(ASR::make_Var_t(al, loc, sym));
            if (rank > 0 || deferred_len) {
                Vec<ASR::expr_t*> dv; dv.reserve(al, 1); dv.push_back(al, v);
                out.push_back(al, ASRUtils::STMT(ASR::make_ImplicitDeallocate_t(al, loc,
                    dv.p, dv.n)));
                Vec<ASR::dimension_t> dims; dims.reserve(al, rank);
                for (size_t i = 0; i < rank; i++) {
                    ASR::dimension_t d; d.loc = loc; d.m_start = b.i32(1);
                    d.m_length = b.i2i_t(r.extents[i], int32);
                    dims.push_back(al, d);
                }
                out.push_back(al, b.Allocate(v, dims.p, dims.n, len_expr));
            }
            return v;
        }

        // The statement that transfers `r` from or to `buffer` on image `img`.
        ASR::stmt_t* make_transfer_call(const Location &loc, bool is_put,
                const RemoteRef &r, ASR::expr_t *img, ASR::expr_t *buffer) {
            ASRUtils::ASRBuilder b(al, loc);
            ASR::expr_t *buf = make_cptr_from_expr(loc, buffer);
            Vec<ASR::call_arg_t> args; args.reserve(al, 11);
            ASR::call_arg_t a; a.loc = loc;
            if (r.extents.empty()) {
                ASR::symbol_t *sub = get_or_create_prif_transfer_subroutine(loc,
                    is_put, r.notify_handle != nullptr);
                a.m_value = img; args.push_back(al, a);
                a.m_value = r.handle; args.push_back(al, a);
                a.m_value = r.offset; args.push_back(al, a);
                a.m_value = buf; args.push_back(al, a);
                a.m_value = r.elem_size; args.push_back(al, a);
                if (r.notify_handle) {
                    a.m_value = r.notify_handle; args.push_back(al, a);
                    a.m_value = r.notify_offset; args.push_back(al, a);
                }
                a.m_value = r.stat; args.push_back(al, a);
                for (int k = 0; k < 2; k++) { a.m_value = nullptr; args.push_back(al, a); }
                return ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc, sub, nullptr,
                    args.p, args.n, nullptr, false));
            }
            // prif_put_strided_with_notify is not used yet.
            LCOMPILERS_ASSERT(!r.notify_handle);
            std::vector<ASR::expr_t*> local_strides;
            ASR::expr_t *ls = r.elem_size;
            for (size_t i = 0; i < r.extents.size(); i++) {
                local_strides.push_back(ls);
                ls = b.Mul(ls, r.extents[i]);
            }
            a.m_value = img; args.push_back(al, a);
            a.m_value = r.handle; args.push_back(al, a);
            a.m_value = r.offset; args.push_back(al, a);
            a.m_value = i64_array_arg(loc, r.strides); args.push_back(al, a);
            a.m_value = buf; args.push_back(al, a);
            a.m_value = i64_array_arg(loc, local_strides); args.push_back(al, a);
            a.m_value = r.elem_size; args.push_back(al, a);
            a.m_value = i64_array_arg(loc, r.extents); args.push_back(al, a);
            a.m_value = r.stat; args.push_back(al, a);
            for (int k = 0; k < 2; k++) { a.m_value = nullptr; args.push_back(al, a); }
            ASR::stmt_t *call = ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                get_or_create_prif_strided_sub(loc, is_put), nullptr,
                args.p, args.n, nullptr, false));
            // Nothing is transferred for an empty section, and the address
            // of its first element may not even be one of the array's.
            ASR::expr_t *nonempty = nullptr;
            for (ASR::expr_t *e : r.extents) {
                ASR::expr_t *t = b.Gt(e, b.i64(0));
                nonempty = nonempty ? b.And(nonempty, t) : t;
            }
            return b.If(nonempty, {call}, {});
        }

        // The value of the coindexed object `x`, read into a temporary by
        // statements added to `out`.
        ASR::expr_t* lower_coindexed_read(ASR::CoarrayRef_t *x, SymbolTable *scope,
                Vec<ASR::stmt_t*> &out) {
            const Location &loc = x->base.base.loc;
            RemoteRef r = analyze_coindexed(loc, x->m_var, scope, out);
            r.stat = x->m_stat;
            ASR::expr_t *img = emit_image_num(loc, r.handle, x->m_coindices,
                x->n_coindices, scope, out, x->m_team);
            ASR::expr_t *buffer = make_transfer_buffer(loc, r, scope, out);
            out.push_back(al, make_transfer_call(loc, false, r, img, buffer));
            return buffer;
        }

        // The coindexed object `x` where the statement may define it, as an
        // input item or an actual argument whose dummy is not INTENT(IN): it
        // is read into a temporary by statements added to `before`, and the
        // temporary is written back by statements added to `after`. If
        // `needs_old_value` is false, the temporary is only given the default
        // initialization of its type instead of being read.
        ASR::expr_t* lower_coindexed_update(ASR::CoarrayRef_t *x, SymbolTable *scope,
                Vec<ASR::stmt_t*> &before, Vec<ASR::stmt_t*> &after,
                bool needs_old_value) {
            const Location &loc = x->base.base.loc;
            RemoteRef r = analyze_coindexed(loc, x->m_var, scope, before);
            r.stat = x->m_stat;
            ASR::expr_t *img = emit_image_num(loc, r.handle, x->m_coindices,
                x->n_coindices, scope, before, x->m_team);
            ASR::expr_t *buffer = make_transfer_buffer(loc, r, scope, before);
            if (needs_old_value) {
                before.push_back(al, make_transfer_call(loc, false, r, img, buffer));
            } else if (ASRUtils::is_struct(*r.elem_type)) {
                default_initialize_entity(al, buffer, scope, before);
            }
            ASRUtils::ExprStmtDuplicator dup(al);
            RemoteRef w = r;
            w.handle = dup.duplicate_expr(r.handle);
            w.offset = dup.duplicate_expr(r.offset);
            w.elem_size = dup.duplicate_expr(r.elem_size);
            for (ASR::expr_t *&e : w.extents) e = dup.duplicate_expr(e);
            for (ASR::expr_t *&e : w.strides) e = dup.duplicate_expr(e);
            if (w.stat) w.stat = dup.duplicate_expr(r.stat);
            after.push_back(al, make_transfer_call(loc, true, w,
                dup.duplicate_expr(img), dup.duplicate_expr(buffer)));
            return buffer;
        }

        // `x = value` for the coindexed object `x`.
        void lower_coindexed_write(const Location &loc, ASR::CoarrayRef_t *x,
                ASR::expr_t *value, SymbolTable *scope, Vec<ASR::stmt_t*> &out) {
            RemoteRef r = analyze_coindexed(loc, x->m_var, scope, out);
            r.stat = x->m_stat;
            if (x->m_notify) {
                // The notify coarray is on the image the cosubscripts select.
                RemoteRef n = analyze_coindexed(loc, x->m_notify, scope, out);
                r.notify_handle = n.handle;
                r.notify_offset = n.offset;
            }
            ASR::expr_t *img = emit_image_num(loc, r.handle, x->m_coindices,
                x->n_coindices, scope, out, x->m_team);
            ASR::expr_t *buffer = make_transfer_buffer(loc, r, scope, out);
            out.push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(al, loc,
                buffer, value, nullptr, false, false)));
            out.push_back(al, make_transfer_call(loc, true, r, img, buffer));
        }

        // Whether the coindexed object `x` can also be read by an expression,
        // a call of a generated function, for a context where the statements
        // of the general lowering cannot be placed: a scalar element of a
        // coarray variable that is not a nonallocatable coarray dummy. STAT=
        // and TEAM= are not supported by the generated function yet.
        bool is_simple_coindexed(ASR::CoarrayRef_t *x) {
            if (x->m_stat || x->m_team) return false;
            if (ASRUtils::is_array(x->m_type)) return false;
            ASR::ttype_t *t = ASRUtils::type_get_past_allocatable_pointer(x->m_type);
            if (ASR::is_a<ASR::String_t>(*t) || ASR::is_a<ASR::StructType_t>(*t)) return false;
            ASR::expr_t *d = ASRUtils::get_past_array_physical_cast(x->m_var);
            if (ASR::is_a<ASR::ArrayItem_t>(*d)) d = ASRUtils::get_past_array_physical_cast(ASR::down_cast<ASR::ArrayItem_t>(d)->m_v);
            ASR::symbol_t *v = coarray_variable_of(d);
            return v && !dummy_aliases.count(v);
        }

        // Records `ptr => target` when `target` is a subobject of a coarray.
        void record_coarray_pointer(ASR::expr_t *ptr, ASR::expr_t *target) {
            if (!ASR::is_a<ASR::Var_t>(*ptr)) return;
            ASR::expr_t *e = ASRUtils::get_past_array_physical_cast(target);
            while (ASR::is_a<ASR::ArraySection_t>(*e) || ASR::is_a<ASR::ArrayItem_t>(*e)) {
                e = ASRUtils::get_past_array_physical_cast(ASR::is_a<ASR::ArraySection_t>(*e)
                    ? ASR::down_cast<ASR::ArraySection_t>(e)->m_v
                    : ASR::down_cast<ASR::ArrayItem_t>(e)->m_v);
            }
            if (coarray_variable_of(e) || coarray_component_of(e)) {
                coarray_pointer_targets[ASR::down_cast<ASR::Var_t>(ptr)->m_v] = target;
            }
        }

        // Whether `e` is a coarray (a variable or a component) whose storage
        // this pass manages.
        bool is_lowered_coarray(ASR::expr_t *e) {
            e = ASRUtils::get_past_array_physical_cast(e);
            if (coarray_component_of(e)) return true;
            ASR::symbol_t *v = coarray_variable_of(e);
            return v && ASRUtils::is_pointer(ASR::down_cast<ASR::Variable_t>(v)->m_type) &&
                original_types.count(v) && ASRUtils::is_allocatable(original_types[v]);
        }

        // A coarray dummy gets a hidden dummy, the handle of the coarray its
        // actual argument belongs to, appended to the procedure's arguments
        // (F2023 15.5.2.9: the actual argument of a coarray dummy is a
        // coarray or a subobject of one, never a coindexed object); it is
        // optional when the dummy is. An allocatable coarray dummy is a
        // pointer to the coarray's storage, like any allocatable coarray,
        // and its handle is updated by an ALLOCATE or DEALLOCATE of the
        // dummy. A nonallocatable one keeps its type, and is reached through
        // an alias of that handle, created on entry: the dummy has its own
        // cobounds, and its actual argument may be a subobject.
        void declare_coarray_dummy(SymbolTable *scope, ASR::symbol_t *sym,
                ASR::Variable_t *var, const Location &loc,
                std::vector<std::pair<size_t, ASR::symbol_t*>> &hidden) {
            ASR::Function_t *fn = nullptr;
            if (scope->asr_owner && ASR::is_a<ASR::symbol_t>(*scope->asr_owner)) {
                ASR::symbol_t *o = ASR::down_cast<ASR::symbol_t>(scope->asr_owner);
                if (ASR::is_a<ASR::Function_t>(*o)) fn = ASR::down_cast<ASR::Function_t>(o);
            }
            if (fn == nullptr) {
                throw LCompilersException("coarray lowering: a coarray dummy outside a procedure");
            }
            size_t idx = fn->n_args;
            for (size_t i = 0; i < fn->n_args; i++) {
                if (ASR::is_a<ASR::Var_t>(*fn->m_args[i]) &&
                        ASR::down_cast<ASR::Var_t>(fn->m_args[i])->m_v == sym) {
                    idx = i;
                    break;
                }
            }
            if (idx == fn->n_args) {
                throw LCompilersException("coarray lowering: coarray dummy not found in its procedure's arguments");
            }
            std::string vname = var->m_name;
            bool alloc = ASRUtils::is_allocatable(var->m_type);
            ASR::symbol_t *handle_struct = get_or_create_prif_coarray_handle_struct(loc);
            ASR::ttype_t *ht = ASRUtils::make_StructType_t_util(al, loc, handle_struct, true);
            ASR::symbol_t *handle_sym = declare_variable(scope, loc,
                vname + "__coarray_handle", ht,
                alloc ? ASR::intentType::InOut : ASR::intentType::In, handle_struct,
                ASR::abiType::Source, ASR::accessType::Public,
                var->m_presence, false);
            original_types[sym] = var->m_type;
            if (alloc) {
                ASRUtils::ASRBuilder b(al, loc);
                ASR::symbol_t *data_sym = declare_variable(scope, loc,
                    vname + "__coarray_data", b.CPtr(), ASR::intentType::Local, nullptr,
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::presenceType::Required, false);
                var->m_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, loc,
                    get_type_compatible_with_pointer(loc, var->m_type)));
                coarray_companions[sym] = {handle_sym, data_sym};
            } else {
                DummyAlias &da = dummy_aliases[sym];
                da.source = handle_sym;
                da.alias = declare_variable(scope, loc, vname + "__coarray_alias", ht,
                    ASR::intentType::Local, handle_struct, ASR::abiType::Source,
                    ASR::accessType::Public, ASR::presenceType::Required, false);
                if (ASRUtils::is_array(var->m_type) && ASRUtils::extract_physical_type(
                        var->m_type) == ASR::array_physical_typeType::DescriptorArray) {
                    size_t rank = ASRUtils::extract_n_dims_from_ttype(var->m_type);
                    for (size_t i = 0; i < rank; i++) {
                        da.strides.push_back(declare_variable(scope, loc,
                            vname + "__coarray_stride", i64_type(loc), ASR::intentType::Local,
                            nullptr, ASR::abiType::Source, ASR::accessType::Public,
                            ASR::presenceType::Required, false));
                    }
                }
                // Everything that names the dummy's handle uses the alias.
                coarray_companions[sym] = {da.alias, handle_sym};
            }
            hidden.push_back({idx, handle_sym});
        }

        void append_hidden_handle_args(ASR::Function_t *fn,
                std::vector<std::pair<size_t, ASR::symbol_t*>> &hidden) {
            std::sort(hidden.begin(), hidden.end(),
                [](const std::pair<size_t, ASR::symbol_t*> &a,
                   const std::pair<size_t, ASR::symbol_t*> &b) { return a.first < b.first; });
            Vec<ASR::expr_t*> args; args.reserve(al, fn->n_args + hidden.size());
            for (size_t i = 0; i < fn->n_args; i++) args.push_back(al, fn->m_args[i]);
            ASR::FunctionType_t *ft = ASR::down_cast<ASR::FunctionType_t>(fn->m_function_signature);
            Vec<ASR::ttype_t*> types; types.reserve(al, ft->n_arg_types + hidden.size());
            for (size_t i = 0; i < ft->n_arg_types; i++) types.push_back(al, ft->m_arg_types[i]);
            for (auto &h : hidden) {
                args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, fn->base.base.loc, h.second)));
                types.push_back(al, ASRUtils::symbol_type(h.second));
            }
            fn->m_args = args.p; fn->n_args = args.size();
            ft->m_arg_types = types.p; ft->n_arg_types = types.size();
            hidden_handle_args[fn] = hidden;
        }

        // The procedure a call invokes, or the interface of the procedure
        // pointer or procedure component it invokes through.
        static ASR::Function_t* called_function(ASR::symbol_t *s) {
            s = ASRUtils::symbol_get_past_external(s);
            if (ASR::is_a<ASR::StructMethodDeclaration_t>(*s)) {
                s = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::StructMethodDeclaration_t>(s)->m_proc);
            } else if (ASR::is_a<ASR::Variable_t>(*s) &&
                    ASR::down_cast<ASR::Variable_t>(s)->m_type_declaration) {
                s = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Variable_t>(s)->m_type_declaration);
            }
            return ASR::is_a<ASR::Function_t>(*s) ? ASR::down_cast<ASR::Function_t>(s) : nullptr;
        }

        // The number of arguments of `fn` without the hidden handles.
        size_t n_declared_args(ASR::Function_t *fn) const {
            auto it = hidden_handle_args.find(fn);
            return fn->n_args - (it == hidden_handle_args.end() ? 0 : it->second.size());
        }

        // The arguments of a call of `callee`, with the handles of the actual
        // arguments of its coarray dummies appended.
        bool append_hidden_call_args(const Location &loc, ASR::symbol_t *callee,
                ASR::call_arg_t *&m_args, size_t &n_args) {
            ASR::Function_t *fn = called_function(callee);
            if (fn == nullptr) return false;
            auto it = hidden_handle_args.find(fn);
            if (it == hidden_handle_args.end()) return false;
            // A call is visited again after its arguments were appended.
            if (n_args == fn->n_args) return false;
            LCOMPILERS_ASSERT(n_args == fn->n_args - it->second.size());
            Vec<ASR::call_arg_t> args; args.reserve(al, n_args + it->second.size());
            for (size_t i = 0; i < n_args; i++) args.push_back(al, m_args[i]);
            for (auto &h : it->second) {
                ASR::expr_t *actual = m_args[h.first].m_value;
                ASR::call_arg_t a; a.loc = loc;
                a.m_value = actual ? coarray_handle_of(loc, actual) : nullptr;
                args.push_back(al, a);
            }
            m_args = args.p; n_args = args.size();
            return true;
        }

        // IF (PRESENT(dummy)) body
        ASR::stmt_t* if_present(const Location &loc, ASR::symbol_t *dummy,
                Vec<ASR::stmt_t*> &body) {
            ASRUtils::ASRBuilder b(al, loc);
            Vec<ASR::expr_t*> present_args; present_args.reserve(al, 1);
            present_args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, dummy)));
            ASR::expr_t *is_present = ASRUtils::EXPR(ASR::make_IntrinsicElementalFunction_t(
                al, loc, static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::Present),
                present_args.p, present_args.n, 0,
                ASRUtils::TYPE(ASR::make_Logical_t(al, loc, 4)), nullptr));
            return ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr, is_present,
                body.p, body.n, nullptr, 0));
        }

        // Adds `body`, about the coarray dummy `dummy`, to `out`: guarded by
        // the dummy's presence when it is optional.
        void append_for_dummy(const Location &loc, ASR::symbol_t *dummy,
                Vec<ASR::stmt_t*> &body, Vec<ASR::stmt_t*> &out) {
            if (ASR::down_cast<ASR::Variable_t>(dummy)->m_presence ==
                    ASR::presenceType::Optional) {
                out.push_back(al, if_present(loc, dummy, body));
                return;
            }
            for (size_t i = 0; i < body.size(); i++) out.push_back(al, body[i]);
        }

        // On entry to `fn`: the alias of each nonallocatable coarray dummy,
        // with the dummy's cobounds and the dummy's storage as its data, and
        // the byte strides of an assumed-shape one.
        void make_dummy_alias_stmts(const Location &loc, ASR::Function_t *fn,
                Vec<ASR::stmt_t*> &out) {
            ASRUtils::ASRBuilder b(al, loc);
            for (auto &item : fn->m_symtab->get_scope()) {
                auto it = dummy_aliases.find(item.second);
                if (it == dummy_aliases.end()) continue;
                const DummyAlias &da = it->second;
                ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(item.second);
                ASR::expr_t *dummy = ASRUtils::EXPR(ASR::make_Var_t(al, loc, item.second));
                ASR::expr_t *source = ASRUtils::EXPR(ASR::make_Var_t(al, loc, da.source));
                Vec<ASR::stmt_t*> body; body.reserve(al, 3);
                ASR::symbol_t *base_sym = declare_variable(fn->m_symtab, loc, "__caf_base",
                    b.CPtr(), ASR::intentType::Local, nullptr, ASR::abiType::Source,
                    ASR::accessType::Public, ASR::presenceType::Required, false);
                ASR::expr_t *base = ASRUtils::EXPR(ASR::make_Var_t(al, loc, base_sym));
                Vec<ASR::call_arg_t> args; args.reserve(al, 2);
                ASR::call_arg_t a; a.loc = loc;
                a.m_value = source; args.push_back(al, a);
                a.m_value = base; args.push_back(al, a);
                body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                    get_or_create_prif_local_data_pointer_sub(loc), nullptr,
                    args.p, args.n, nullptr, false)));
                ASR::expr_t *lcobounds = nullptr;
                ASR::expr_t *ucobounds = nullptr;
                make_cobounds_arrays(loc, var->m_codims, var->n_codims, i64_type(loc),
                    lcobounds, ucobounds);
                Vec<ASR::call_arg_t> cargs; cargs.reserve(al, 5);
                a.m_value = source; cargs.push_back(al, a);
                a.m_value = ASRUtils::cast_to_descriptor(al, lcobounds); cargs.push_back(al, a);
                a.m_value = ASRUtils::cast_to_descriptor(al, ucobounds); cargs.push_back(al, a);
                a.m_value = b.Sub(address_of(loc, dummy), cptr_to_int(loc, base));
                cargs.push_back(al, a);
                a.m_value = ASRUtils::EXPR(ASR::make_Var_t(al, loc, da.alias));
                cargs.push_back(al, a);
                body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                    get_or_create_prif_alias_create_sub(loc), nullptr,
                    cargs.p, cargs.n, nullptr, false)));
                // The byte stride of dimension `i` is the distance between
                // the first element and the next one along `i`, if any.
                std::vector<ASR::expr_t*> first;
                for (size_t i = 0; i < da.strides.size(); i++) {
                    first.push_back(b.ArrayLBound(dummy, i + 1, 8));
                }
                for (size_t i = 0; i < da.strides.size(); i++) {
                    std::vector<ASR::expr_t*> next = first;
                    next[i] = b.Add(first[i], b.i64(1));
                    ASR::expr_t *stride = ASRUtils::EXPR(ASR::make_Var_t(al, loc, da.strides[i]));
                    ASR::expr_t *extent = b.i2i_t(b.ArraySize(dummy, b.i32(i + 1),
                        int32), i64_type(loc));
                    body.push_back(al, b.If(b.Gt(extent, b.i64(1)), {
                        b.Assignment(stride, b.Sub(
                            address_of(loc, b.ArrayItem_01(dummy, next)),
                            address_of(loc, b.ArrayItem_01(dummy, first))))
                    }, {
                        b.Assignment(stride, b.i64(0))
                    }));
                }
                append_for_dummy(loc, item.second, body, out);
            }
        }

        // On exit from the procedure that owns `scope`: destroy the alias of
        // each of its nonallocatable coarray dummies.
        void make_dummy_alias_destroy_stmts(const Location &loc, SymbolTable *scope,
                Vec<ASR::stmt_t*> &out) {
            for (auto &item : scope->get_scope()) {
                auto it = dummy_aliases.find(item.second);
                if (it == dummy_aliases.end()) continue;
                Vec<ASR::call_arg_t> args; args.reserve(al, 1);
                ASR::call_arg_t a; a.loc = loc;
                a.m_value = ASRUtils::EXPR(ASR::make_Var_t(al, loc, it->second.alias));
                args.push_back(al, a);
                Vec<ASR::stmt_t*> body; body.reserve(al, 1);
                body.push_back(al, ASRUtils::STMT(ASR::make_SubroutineCall_t(al, loc,
                    get_or_create_prif_alias_destroy_sub(loc), nullptr,
                    args.p, args.n, nullptr, false)));
                append_for_dummy(loc, item.second, body, out);
            }
        }

        // An allocatable coarray component becomes a pointer to the
        // coarray's storage, and its handle a hidden component of the type,
        // appended to its components. Every translation unit that uses the
        // type does the same, so they all agree on its layout, which comes
        // from the components of the type (its interned signature, shared
        // by every entity of the type, is left alone).
        void declare_coarray_components(ASR::Struct_t *st) {
            if (structs_done.count(st)) return;
            structs_done.insert(st);
            std::vector<std::string> coarray_members;
            for (size_t i = 0; i < st->n_members; i++) {
                ASR::symbol_t *m = st->m_symtab->get_symbol(st->m_members[i]);
                if (m && ASR::is_a<ASR::Variable_t>(*m) &&
                        ASR::down_cast<ASR::Variable_t>(m)->n_codims > 0) {
                    coarray_members.push_back(st->m_members[i]);
                }
            }
            if (coarray_members.empty()) return;
            const Location &loc = st->base.base.loc;
            ASR::symbol_t *handle_struct = get_or_create_prif_coarray_handle_struct(loc);
            ASR::ttype_t *ht = ASRUtils::make_StructType_t_util(al, loc, handle_struct, true);
            Vec<char*> members; members.reserve(al, st->n_members + coarray_members.size());
            for (size_t i = 0; i < st->n_members; i++) members.push_back(al, st->m_members[i]);
            for (const std::string &name : coarray_members) {
                ASR::symbol_t *m = st->m_symtab->get_symbol(name);
                ASR::Variable_t *mv = ASR::down_cast<ASR::Variable_t>(m);
                if (!ASRUtils::is_allocatable(mv->m_type)) {
                    throw LCompilersException("coarray lowering: a coarray component must be allocatable");
                }
                original_types[m] = mv->m_type;
                ASR::ttype_t *ptr_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, loc,
                    get_type_compatible_with_pointer(loc, mv->m_type)));
                mv->m_type = ptr_type;
                mv->m_symbolic_value = ASRUtils::EXPR(ASR::make_PointerNullConstant_t(
                    al, loc, ptr_type, nullptr));
                mv->m_value = mv->m_symbolic_value;
                std::string hname = st->m_symtab->get_unique_name(name + "__coarray_handle", false);
                ASR::symbol_t *hsym = declare_variable(st->m_symtab, loc, hname, ht,
                    ASR::intentType::Local, handle_struct, ASR::abiType::Source,
                    mv->m_access, ASR::presenceType::Required, false);
                members.push_back(al, s2c(al, hname));
                component_handles[m] = hsym;
            }
            st->m_members = members.p; st->n_members = members.size();
        }

        // ALLOCATE of an allocatable coarray component.
        void make_allocate_component_coarray_stmts(const Location &loc, ASR::expr_t *expr,
                SymbolTable *scope, ASR::dimension_t *dims, size_t n_dims,
                ASR::codimension_t *codims, size_t n_codims,
                ASR::expr_t *stat, ASR::expr_t *errmsg,
                Vec<ASR::stmt_t*> &new_body, ASR::expr_t *source) {
            ASR::symbol_t *comp = coarray_component_of(expr);
            LCOMPILERS_ASSERT(comp);
            ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(comp);
            ASRUtils::ASRBuilder b(al, loc);
            ASR::symbol_t *data_sym = declare_variable(scope, loc, "__caf_data", b.CPtr(),
                ASR::intentType::Local, nullptr, ASR::abiType::Source,
                ASR::accessType::Public, ASR::presenceType::Required, false);
            ASR::expr_t *dexpr = ASRUtils::EXPR(ASR::make_Var_t(al, loc, data_sym));
            ASR::expr_t *hexpr = coarray_handle_of(loc, expr);
            ASR::expr_t *sz = get_dynamic_total_size_in_bytes_expr(loc, var, dims, n_dims, source);
            emit_allocate_call(var, codims, n_codims, hexpr, dexpr,
                get_or_create_prif_allocate_coarray_sub(loc),
                get_or_create_prif_coarray_handle_struct(loc), i64_type(loc), loc,
                new_body, sz, stat, errmsg);
            ASR::dimension_t *var_dims = nullptr;
            size_t n_array_dims = ASRUtils::extract_dimensions_from_ttype(var->m_type, var_dims);
            ASR::expr_t *shape_expr = nullptr;
            ASR::expr_t *lbound_expr = nullptr;
            if (n_array_dims > 0) {
                shape_expr = create_shape_expr_from_dims(loc, dims, n_array_dims, source);
                lbound_expr = create_lbound_expr_from_dims(loc, dims, n_array_dims);
            }
            Vec<ASR::stmt_t*> cfp_body; cfp_body.reserve(al, 1);
            cfp_body.push_back(al, ASRUtils::STMT(ASR::make_CPtrToPointer_t(al, loc,
                dexpr, expr, shape_expr, lbound_expr)));
            append_unless_error(loc, stat, true, cfp_body, new_body);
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
                    get_or_create_prif_num_images_sub(loc, PRIFTeamArg::TeamNumber),
                    "prif_num_images_with_team_number",
                    true, int64_type, nullptr, true, arg);
            }
            ASR::symbol_t *team_type_sym = get_or_create_prif_team_type_struct(loc);
            return make_prif_image_query_call(loc, type,
                "lcompilers_prif_num_images_with_team",
                get_or_create_prif_num_images_sub(loc, PRIFTeamArg::Team),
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

        static std::string prif_image_index_name(PRIFTeamArg team_arg) {
            switch (team_arg) {
                case PRIFTeamArg::Team: return "prif_image_index_with_team";
                case PRIFTeamArg::TeamNumber: return "prif_image_index_with_team_number";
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
                PRIFTeamArg team_arg) {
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

            ASR::expr_t *team = make_prif_team_arg(fn_symtab, loc, team_arg);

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
        // (integer(c_int64_t)) dummy of a PRIF image index procedure
        // (image_index or initial_team_index) in `fn_symtab`.
        ASR::expr_t* make_prif_team_arg(SymbolTable *fn_symtab, const Location &loc,
                PRIFTeamArg team_arg) {
            if (team_arg == PRIFTeamArg::Team) {
                ASR::symbol_t *team_type_sym = get_or_create_prif_team_type_struct(loc);
                ASR::ttype_t *team_type = ASRUtils::make_StructType_t_util(al, loc, team_type_sym, true);
                ASR::symbol_t *team_sym = declare_variable(
                    fn_symtab, loc, "team", team_type, ASR::intentType::In, team_type_sym,
                    ASR::abiType::Source, ASR::accessType::Public,
                    ASR::presenceType::Required, false);
                return ASRUtils::EXPR(ASR::make_Var_t(al, loc, team_sym));
            }
            if (team_arg == PRIFTeamArg::TeamNumber) {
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
            PRIFTeamArg team_arg = PRIFTeamArg::None;
            if (team_or_number) {
                team_arg = ASRUtils::is_integer(*ASRUtils::expr_type(team_or_number))
                    ? PRIFTeamArg::TeamNumber : PRIFTeamArg::Team;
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

                ASR::expr_t *team_dummy = make_prif_team_arg(fn_symtab, loc, team_arg);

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

        // Where the statements that a coindexed read needs are added, before
        // the statement being lowered; null where none can be added.
        Vec<ASR::stmt_t*> *pending = nullptr;

        // Where the statements that write back a coindexed object the
        // statement defines are added, after it; null where none can be.
        Vec<ASR::stmt_t*> *post = nullptr;

        // How a coindexed object that may be defined is written back.
        enum class WriteBack {
            // After the statement, which defines it: an input item, an
            // internal file, or an actual argument of a subroutine.
            AfterStatement,
            // After the function reference whose actual argument it is,
            // which must be moved before the statement for that: needed for
            // an INTENT(OUT) or INTENT(INOUT) dummy.
            AfterCall,
            // The same, but only if the reference can be moved: for a dummy
            // with no INTENT, which may or may not be defined.
            AfterCallIfMovable,
        };

        // The coindexed objects that the statement being lowered may define.
        std::map<ASR::CoarrayRef_t*, WriteBack> defined_refs;

        // Those of `defined_refs` whose old value is not needed: the whole
        // object is associated with an INTENT(OUT) dummy.
        std::set<ASR::CoarrayRef_t*> overwritten_refs;

        static bool is_numeric_or_logical(ASR::ttype_t *t) {
            t = ASRUtils::extract_type(t);
            return ASR::is_a<ASR::Integer_t>(*t) || ASR::is_a<ASR::Real_t>(*t) ||
                ASR::is_a<ASR::Complex_t>(*t) || ASR::is_a<ASR::Logical_t>(*t);
        }

        // Whether the objects of the derived type `s` hold only numbers and
        // logicals, in place, and are not finalized: nothing looks at the old
        // value of an INTENT(OUT) dummy of this type on entry (a finalizer or
        // the deallocation of a component would).
        static bool is_plain_struct(ASR::symbol_t *s) {
            s = ASRUtils::symbol_get_past_external(s);
            if (s == nullptr || !ASR::is_a<ASR::Struct_t>(*s)) return false;
            ASR::Struct_t *st = ASR::down_cast<ASR::Struct_t>(s);
            if (st->n_member_functions > 0) return false;
            if (st->m_parent && !is_plain_struct(st->m_parent)) return false;
            for (size_t i = 0; i < st->n_members; i++) {
                ASR::symbol_t *m = st->m_symtab->get_symbol(st->m_members[i]);
                if (m == nullptr || !ASR::is_a<ASR::Variable_t>(*m)) return false;
                ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(m);
                if (ASRUtils::is_allocatable(v->m_type) || ASRUtils::is_pointer(v->m_type)) {
                    return false;
                }
                if (ASRUtils::is_array(v->m_type) &&
                        !ASRUtils::is_fixed_size_array(v->m_type)) return false;
                if (is_numeric_or_logical(v->m_type)) continue;
                if (ASRUtils::is_class_type(ASRUtils::extract_type(v->m_type)) ||
                        !is_plain_struct(v->m_type_declaration)) return false;
            }
            return true;
        }

        // Whether an element of the INTENT(OUT) dummy of type `dummy` takes
        // all of an element of the coindexed actual argument `actual`, and
        // its old value is not used on entry.
        static bool covers_element(ASR::ttype_t *dummy, ASR::CoarrayRef_t *actual) {
            ASR::ttype_t *a = ASRUtils::extract_type(actual->m_type);
            if (is_numeric_or_logical(a)) return true;
            if (ASR::is_a<ASR::String_t>(*a)) {
                // The dummy may be shorter than the actual argument.
                ASR::ttype_t *d = ASRUtils::extract_type(dummy);
                if (!ASR::is_a<ASR::String_t>(*d)) return false;
                ASR::String_t *ds = ASR::down_cast<ASR::String_t>(d);
                if (ds->m_len_kind == ASR::string_length_kindType::AssumedLength) return true;
                ASR::String_t *as = ASR::down_cast<ASR::String_t>(a);
                int64_t d_len = 0, a_len = 0;
                return ds->m_len && as->m_len &&
                    ASRUtils::extract_value(ds->m_len, d_len) &&
                    ASRUtils::extract_value(as->m_len, a_len) && d_len == a_len;
            }
            return ASR::is_a<ASR::StructType_t>(*a) && !ASRUtils::is_class_type(a) &&
                is_plain_struct(ASRUtils::get_struct_sym_from_struct_expr(actual->m_var));
        }

        // Whether an INTENT(OUT) dummy of type `dummy` is associated with all
        // of the coindexed actual argument `actual`, so that nothing of the
        // old value is kept. An explicit-shape or assumed-size dummy array
        // may be associated with only the first elements.
        static bool covers_actual(ASR::ttype_t *dummy, ASR::CoarrayRef_t *actual) {
            if (!covers_element(dummy, actual)) return false;
            // An array is associated with a scalar dummy by an elemental call.
            if (!ASRUtils::is_array(dummy)) return true;
            if (!ASRUtils::is_array(actual->m_type) || ASRUtils::extract_physical_type(dummy)
                    != ASR::array_physical_typeType::DescriptorArray) {
                return false;
            }
            ASR::dimension_t *dims = nullptr;
            int rank = ASRUtils::extract_dimensions_from_ttype(dummy, dims);
            for (int i = 0; i < rank; i++) {
                if (dims[i].m_length) return false;
            }
            return true;
        }

        // Records the coindexed objects among the actual arguments `args`
        // of a call of `callee` that the procedure may define: those whose
        // dummy is neither INTENT(IN) nor VALUE, or all of them when the
        // dummies are not known.
        void mark_defined_args(ASR::symbol_t *callee, ASR::call_arg_t *args, size_t n_args,
                bool is_function) {
            ASR::Function_t *fn = callee ? PRIFInterface::called_function(callee) : nullptr;
            for (size_t i = 0; i < n_args; i++) {
                if (args[i].m_value == nullptr) continue;
                ASR::expr_t *e = ASRUtils::get_past_array_physical_cast(args[i].m_value);
                if (!ASR::is_a<ASR::CoarrayRef_t>(*e)) continue;
                bool explicit_intent = false;
                if (fn && i < fn->n_args && ASR::is_a<ASR::Var_t>(*fn->m_args[i])) {
                    ASR::symbol_t *d = ASRUtils::symbol_get_past_external(
                        ASR::down_cast<ASR::Var_t>(fn->m_args[i])->m_v);
                    if (ASR::is_a<ASR::Variable_t>(*d)) {
                        ASR::Variable_t *dv = ASR::down_cast<ASR::Variable_t>(d);
                        if (dv->m_intent == ASR::intentType::In || dv->m_value_attr) continue;
                        explicit_intent = dv->m_intent == ASR::intentType::Out ||
                            dv->m_intent == ASR::intentType::InOut;
                        // With fewer actual arguments than dummies, their
                        // positions may differ (a passed object is left out).
                        if (dv->m_intent == ASR::intentType::Out &&
                                n_args == prif.n_declared_args(fn) &&
                                covers_actual(dv->m_type, ASR::down_cast<ASR::CoarrayRef_t>(e))) {
                            overwritten_refs.insert(ASR::down_cast<ASR::CoarrayRef_t>(e));
                        }
                    }
                }
                defined_refs[ASR::down_cast<ASR::CoarrayRef_t>(e)] = !is_function
                    ? WriteBack::AfterStatement
                    : (explicit_intent ? WriteBack::AfterCall : WriteBack::AfterCallIfMovable);
            }
        }

        // Whether a temporary can hold the value of a function reference of
        // type `t`.
        static bool is_movable_result(ASR::ttype_t *t) {
            if (ASRUtils::is_array(t) || ASRUtils::is_allocatable(t) || ASRUtils::is_pointer(t)) {
                return false;
            }
            if (ASR::is_a<ASR::String_t>(*t)) {
                int64_t len = 0;
                ASR::String_t *st = ASR::down_cast<ASR::String_t>(t);
                return st->m_len && ASRUtils::extract_value(st->m_len, len);
            }
            return ASR::is_a<ASR::Integer_t>(*t) || ASR::is_a<ASR::Real_t>(*t) ||
                ASR::is_a<ASR::Complex_t>(*t) || ASR::is_a<ASR::Logical_t>(*t);
        }

        // The coindexed actual arguments of `x` that it may define.
        std::vector<ASR::CoarrayRef_t*> defined_args_of(ASR::FunctionCall_t *x) {
            std::vector<ASR::CoarrayRef_t*> refs;
            for (size_t i = 0; i < x->n_args; i++) {
                if (x->m_args[i].m_value == nullptr) continue;
                ASR::expr_t *e = ASRUtils::get_past_array_physical_cast(x->m_args[i].m_value);
                if (ASR::is_a<ASR::CoarrayRef_t>(*e) &&
                        defined_refs.count(ASR::down_cast<ASR::CoarrayRef_t>(e))) {
                    refs.push_back(ASR::down_cast<ASR::CoarrayRef_t>(e));
                }
            }
            return refs;
        }

        // A function reference that may define a coindexed actual argument
        // is evaluated into a temporary before the statement, and what it
        // defined is written back right after it:
        //     if (f(a(1)[n]) > 0) ...   ->   <read a(1)[n] into b>
        //                                    r = f(b)
        //                                    <write b back to a(1)[n]>
        //                                    if (r > 0) ...
        // Where it cannot be moved, an argument of a dummy with no INTENT is
        // only read.
        void replace_FunctionCall(ASR::FunctionCall_t *x) {
            mark_defined_args(x->m_name, x->m_args, x->n_args, true);
            std::vector<ASR::CoarrayRef_t*> refs = defined_args_of(x);
            if (refs.empty() || pending == nullptr || short_circuit_operands > 0 ||
                    !is_movable_result(x->m_type)) {
                // The reference may not be evaluated, and then the old value
                // is what is written back.
                for (ASR::CoarrayRef_t *r : refs) overwritten_refs.erase(r);
                if (post != nullptr && short_circuit_operands == 0) {
                    // In a statement with no nested body, writing back after
                    // the statement is as good.
                    for (ASR::CoarrayRef_t *r : refs) defined_refs[r] = WriteBack::AfterStatement;
                }
                ASR::BaseExprReplacer<CoarrayPrifReplacer>::replace_FunctionCall(x);
                return;
            }
            for (ASR::CoarrayRef_t *r : refs) defined_refs[r] = WriteBack::AfterStatement;
            ASR::expr_t **slot = current_expr;
            Vec<ASR::stmt_t*> after; after.reserve(al, 1);
            Vec<ASR::stmt_t*> *post_copy = post;
            post = &after;
            ASR::BaseExprReplacer<CoarrayPrifReplacer>::replace_FunctionCall(x);
            post = post_copy;
            current_expr = slot;
            const Location &loc = x->base.base.loc;
            ASR::symbol_t *result = prif.declare_variable(current_scope, loc, "__caf_result",
                x->m_type, ASR::intentType::Local, nullptr, ASR::abiType::Source,
                ASR::accessType::Public, ASR::presenceType::Required, false);
            pending->push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(al, loc,
                ASRUtils::EXPR(ASR::make_Var_t(al, loc, result)), *slot, nullptr, false, false)));
            for (size_t i = 0; i < after.size(); i++) pending->push_back(al, after[i]);
            *slot = ASRUtils::EXPR(ASR::make_Var_t(al, loc, result));
        }

        // How many right operands of a short-circuit `.and.` or `.or.` the
        // expression being lowered is in. What happens there must happen
        // only if that operand is evaluated, so it cannot be placed before
        // or after the statement.
        size_t short_circuit_operands = 0;

        void replace_LogicalBinOp(ASR::LogicalBinOp_t *x) {
            if (!prif.logical_short_circuit || !ASRUtils::is_logical(*x->m_type) ||
                    (x->m_op != ASR::logicalbinopType::And &&
                     x->m_op != ASR::logicalbinopType::Or)) {
                ASR::BaseExprReplacer<CoarrayPrifReplacer>::replace_LogicalBinOp(x);
                return;
            }
            ASR::expr_t **saved = current_expr;
            current_expr = &(x->m_left);
            replace_expr(x->m_left);
            current_expr = &(x->m_right);
            short_circuit_operands++;
            replace_expr(x->m_right);
            short_circuit_operands--;
            current_expr = saved;
        }

        // Lowers the subscripts and cosubscripts of `x`, which may
        // reference THIS_IMAGE() and the like.
        void replace_coarray_ref_subscripts(ASR::CoarrayRef_t *x) {
            ASR::expr_t **saved = current_expr;
            ASR::BaseExprReplacer<CoarrayPrifReplacer>::replace_CoarrayRef(x);
            for (size_t i = 0; i < x->n_coindices; i++) {
                if (x->m_coindices[i].m_index == nullptr) continue;
                current_expr = &(x->m_coindices[i].m_index);
                replace_expr(x->m_coindices[i].m_index);
            }
            current_expr = saved;
        }

        void replace_CoarrayRef(ASR::CoarrayRef_t *x) {
            replace_coarray_ref_subscripts(x);
            auto defined = defined_refs.find(x);
            if (defined != defined_refs.end()) {
                if (defined->second == WriteBack::AfterStatement &&
                        pending != nullptr && post != nullptr) {
                    *current_expr = prif.lower_coindexed_update(x, current_scope,
                        *pending, *post, overwritten_refs.count(x) == 0);
                    return;
                }
                if (defined->second != WriteBack::AfterCallIfMovable) {
                    throw LCompilersException("coarray lowering: a coindexed object "
                        "that is defined here is not supported yet");
                }
            }
            // Where no statement can be placed before the read, read a
            // scalar element by an expression instead: a specification
            // expression, or a right operand of a short-circuit operator.
            if ((pending == nullptr || short_circuit_operands > 0) &&
                    prif.is_simple_coindexed(x)) {
                *current_expr = prif.make_prif_get_call(
                    x->base.base.loc, x->m_var, x->m_coindices,
                    x->n_coindices, x->m_type);
                return;
            }
            if (pending == nullptr) {
                throw LCompilersException("coarray lowering: this coindexed object "
                    "is not supported in this context yet");
            }
            *current_expr = prif.lower_coindexed_read(x, current_scope, *pending);
        }

        void replace_IntrinsicImpureFunction(ASR::IntrinsicImpureFunction_t *x) {
            if (x->m_impure_intrinsic_id == static_cast<int64_t>(
                        ASRUtils::IntrinsicImpureFunctions::Allocated) &&
                    x->n_args == 1 && prif.is_lowered_coarray(x->m_args[0])) {
                *current_expr = ASRUtils::EXPR(ASR::make_PointerAssociated_t(al,
                    x->base.base.loc, x->m_args[0], nullptr, x->m_type, nullptr));
                return;
            }
            ASR::BaseExprReplacer<CoarrayPrifReplacer>::replace_IntrinsicImpureFunction(x);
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

// Finds, for each RETURN, EXIT, CYCLE and GO TO of a scoping unit, the BLOCK
// constructs that it leaves, innermost first. The target of an EXIT or CYCLE
// can be any construct around the BLOCK (a DO loop, an IF construct, ...), and
// the target of a GO TO a label anywhere, so the constructs and the BLOCKs
// around each statement are followed in source order.
class BlockLeaveCollector : public ASR::BaseWalkVisitor<BlockLeaveCollector> {
    private:
        struct Construct {
            std::string name;
            bool is_loop;
            size_t depth; // number of BLOCKs around the construct
        };
        std::map<const ASR::stmt_t*, std::vector<ASR::Block_t*>> &left;
        std::vector<Construct> constructs;
        std::vector<ASR::Block_t*> blocks;
        std::map<int64_t, std::vector<ASR::Block_t*>> label_blocks;
        std::vector<std::pair<const ASR::stmt_t*,
            std::pair<int64_t, std::vector<ASR::Block_t*>>>> gotos;

        void enter(const char *name, bool is_loop) {
            constructs.push_back({name ? to_lower(name) : std::string(), is_loop, blocks.size()});
        }

        void leave() { constructs.pop_back(); }

        // Leaving the construct leaves the BLOCKs from `depth` inwards.
        void record(const ASR::stmt_t *s, size_t depth) {
            std::vector<ASR::Block_t*> v;
            for (size_t k = blocks.size(); k-- > depth;) v.push_back(blocks[k]);
            if (!v.empty()) left[s] = v;
        }

        // The construct an EXIT or CYCLE refers to: the one with that name,
        // or the innermost DO loop when it has none.
        const Construct *target(const char *name) const {
            for (size_t k = constructs.size(); k-- > 0;) {
                if (name) {
                    if (constructs[k].name == to_lower(name)) return &constructs[k];
                } else if (constructs[k].is_loop) {
                    return &constructs[k];
                }
            }
            // An EXIT or CYCLE without a name always has a DO loop around it.
            // A name can refer to a construct whose name LFortran does not
            // keep (ASSOCIATE, SELECT TYPE, SELECT RANK); the backend reports it.
            if (!name) {
                throw LCompilersException("EXIT or CYCLE without a DO loop around it");
            }
            return nullptr;
        }

    public:
        BlockLeaveCollector(std::map<const ASR::stmt_t*, std::vector<ASR::Block_t*>> &left_)
            : left(left_) {}

        void collect(ASR::stmt_t **body, size_t n_body) {
            for (size_t i = 0; i < n_body; i++) visit_stmt(*body[i]);
            for (auto &g : gotos) {
                auto it = label_blocks.find(g.second.first);
                if (it == label_blocks.end()) continue;
                const std::vector<ASR::Block_t*> &from = g.second.second;
                const std::vector<ASR::Block_t*> &to = it->second;
                size_t p = 0;
                while (p < from.size() && p < to.size() && from[p] == to[p]) p++;
                std::vector<ASR::Block_t*> v;
                for (size_t k = from.size(); k-- > p;) v.push_back(from[k]);
                if (!v.empty()) left[g.first] = v;
            }
            constructs.clear(); blocks.clear(); label_blocks.clear(); gotos.clear();
        }

        // Contained procedures are visited on their own.
        void visit_Function(const ASR::Function_t &) {}

        void visit_DoLoop(const ASR::DoLoop_t &x) {
            enter(x.m_name, true);
            ASR::BaseWalkVisitor<BlockLeaveCollector>::visit_DoLoop(x);
            leave();
        }

        void visit_WhileLoop(const ASR::WhileLoop_t &x) {
            enter(x.m_name, true);
            ASR::BaseWalkVisitor<BlockLeaveCollector>::visit_WhileLoop(x);
            leave();
        }

        void visit_DoConcurrentLoop(const ASR::DoConcurrentLoop_t &x) {
            enter(nullptr, true);
            ASR::BaseWalkVisitor<BlockLeaveCollector>::visit_DoConcurrentLoop(x);
            leave();
        }

        void visit_If(const ASR::If_t &x) {
            enter(x.m_name, false);
            ASR::BaseWalkVisitor<BlockLeaveCollector>::visit_If(x);
            leave();
        }

        void visit_Select(const ASR::Select_t &x) {
            enter(x.m_name, false);
            ASR::BaseWalkVisitor<BlockLeaveCollector>::visit_Select(x);
            leave();
        }

        void visit_SelectRank(const ASR::SelectRank_t &x) {
            enter(x.m_name, false);
            ASR::BaseWalkVisitor<BlockLeaveCollector>::visit_SelectRank(x);
            leave();
        }

        void visit_SelectType(const ASR::SelectType_t &x) {
            enter(x.m_name, false);
            ASR::BaseWalkVisitor<BlockLeaveCollector>::visit_SelectType(x);
            leave();
        }

        void visit_ChangeTeam(const ASR::ChangeTeam_t &x) {
            enter(x.m_name, false);
            ASR::BaseWalkVisitor<BlockLeaveCollector>::visit_ChangeTeam(x);
            leave();
        }

        // The symbol tables are not walked: a BLOCK is reached only through
        // its BLOCK statement, so that the constructs around it are known.
        void visit_Block(const ASR::Block_t &x) {
            enter(x.m_name, false);
            blocks.push_back(const_cast<ASR::Block_t*>(&x));
            for (size_t i = 0; i < x.n_body; i++) visit_stmt(*x.m_body[i]);
            blocks.pop_back();
            leave();
        }

        // A BLOCK statement refers to its construct, it does not own it.
        void visit_BlockCall(const ASR::BlockCall_t &x) {
            visit_Block(*ASR::down_cast<ASR::Block_t>(x.m_m));
        }

        void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
            visit_AssociateBlock(*ASR::down_cast<ASR::AssociateBlock_t>(x.m_m));
        }

        void visit_AssociateBlock(const ASR::AssociateBlock_t &x) {
            enter(x.m_name, false);
            for (size_t i = 0; i < x.n_body; i++) visit_stmt(*x.m_body[i]);
            leave();
        }

        void visit_Exit(const ASR::Exit_t &x) {
            if (const Construct *c = target(x.m_stmt_name)) record(&x.base, c->depth);
        }

        void visit_Cycle(const ASR::Cycle_t &x) {
            if (const Construct *c = target(x.m_stmt_name)) record(&x.base, c->depth);
        }

        void visit_Return(const ASR::Return_t &x) {
            record(&x.base, 0);
        }

        void visit_GoToTarget(const ASR::GoToTarget_t &x) {
            label_blocks[x.m_id] = blocks;
        }

        void visit_GoTo(const ASR::GoTo_t &x) {
            gotos.push_back({&x.base, {x.m_target_id, blocks}});
        }
};

class CoarrayPrifVisitor : public ASR::CallReplacerOnExpressionsVisitor<CoarrayPrifVisitor> {
    private:
        CoarrayPrifReplacer replacer;
        // Labels made for the end of a named CHANGE TEAM construct. User
        // labels have at most 5 digits, so these start above them.
        int64_t next_change_team_exit_label = 100000;
        ASR::Function_t *current_func = nullptr;
        std::set<const ASR::Block_t*> done_blocks;
        // For each RETURN, EXIT, CYCLE and GO TO that leaves BLOCK constructs,
        // the BLOCKs it leaves, innermost first (see BlockLeaveCollector).
        std::map<const ASR::stmt_t*, std::vector<ASR::Block_t*>> blocks_left;

        void emit_packed_collective(const Location &loc, ASR::expr_t* a,
                const std::function<ASR::stmt_t*(ASR::expr_t*)> &make_call,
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
            LCOMPILERS_ASSERT_MSG(n_dims >= 1, "emit_packed_collective called for non-array")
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

            ASR::stmt_t* call_orig = make_call(a);
            ASR::stmt_t* call_tmp = make_call(tmp_var);

            Vec<ASR::stmt_t*> then_body; then_body.reserve(replacer.al, 5);
            // Localized workaround for lfortran issues #2979 and #21198: pack a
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

        // A CoSum, CoMax or CoMin of an array goes through a contiguous
        // temporary when the array is not contiguous at run time.
        void emit_co_minmaxsum(const Location &loc, const std::string &prif_name,
                ASR::expr_t* a, ASR::expr_t* result_image, ASR::expr_t* stat,
                ASR::expr_t* errmsg, Vec<ASR::stmt_t*> &body) {
            ASR::ttype_t* a_type = ASRUtils::expr_type(a);
            if (ASRUtils::is_array(a_type)
                    && !ASRUtils::is_character(*ASRUtils::extract_type(a_type))) {
                emit_packed_collective(loc, a, [&](ASR::expr_t *arg) {
                    return replacer.prif.make_prif_co_minmaxsum_call(
                        loc, prif_name, arg, result_image, stat, errmsg);
                }, body);
            } else {
                body.push_back(replacer.al, replacer.prif.make_prif_co_minmaxsum_call(
                    loc, prif_name, a, result_image, stat, errmsg));
            }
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

        void visit_Program(const ASR::Program_t &x) {
            ASR::Program_t &xx = const_cast<ASR::Program_t &>(x);
            {
                BlockLeaveCollector collector(blocks_left);
                collector.collect(xx.m_body, xx.n_body);
            }
            ASR::CallReplacerOnExpressionsVisitor<CoarrayPrifVisitor>::visit_Program(x);
        }

        void visit_Function(const ASR::Function_t &x) {
            ASR::Function_t &xx = const_cast<ASR::Function_t &>(x);
            ASR::Function_t *saved_func = current_func;
            current_func = &xx;
            Vec<ASR::stmt_t*> entry; entry.reserve(replacer.al, 1);
            replacer.prif.make_scope_entry_nullify_stmts(xx.base.base.loc, xx.m_symtab, entry);
            replacer.prif.make_dummy_alias_stmts(xx.base.base.loc, &xx, entry);
            if (entry.size() > 0) {
                Vec<ASR::stmt_t*> nb; nb.reserve(replacer.al, xx.n_body + entry.size());
                for (size_t i = 0; i < entry.size(); i++) nb.push_back(replacer.al, entry[i]);
                for (size_t i = 0; i < xx.n_body; i++) nb.push_back(replacer.al, xx.m_body[i]);
                xx.m_body = nb.p;
                xx.n_body = nb.size();
            }
            {
                BlockLeaveCollector collector(blocks_left);
                collector.collect(xx.m_body, xx.n_body);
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
        // associated. The other ways out of the construct (RETURN, EXIT,
        // CYCLE and GO TO) are handled in transform_stmts.
        void visit_Block(const ASR::Block_t &x) {
            if (!done_blocks.insert(&x).second) return;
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
            ASR::CallReplacerOnExpressionsVisitor<CoarrayPrifVisitor>::visit_Block(x);
            bool ends_with_jump = false;
            if (xx.n_body > 0) {
                ASR::stmt_t *last = xx.m_body[xx.n_body - 1];
                if (last->type == ASR::stmtType::Return
                        || last->type == ASR::stmtType::Exit
                        || last->type == ASR::stmtType::Cycle) {
                    // These leave this BLOCK, and its coarrays are
                    // deallocated before them.
                    ends_with_jump = true;
                } else if (last->type == ASR::stmtType::GoTo) {
                    // A GO TO ends the BLOCK only if it leaves it.
                    auto it = blocks_left.find(last);
                    if (it != blocks_left.end()) {
                        for (ASR::Block_t *b : it->second) {
                            if (b == &xx) ends_with_jump = true;
                        }
                    }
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
                } else if (m_body[i]->type == ASR::stmtType::EventPost) {
                    ASR::EventPost_t *x = ASR::down_cast<ASR::EventPost_t>(m_body[i]);
                    replacer.prif.make_prif_event_post_stmts(x->base.base.loc,
                        x->m_event_var, x->m_stat, x->m_errmsg, current_scope, body);
                } else if (m_body[i]->type == ASR::stmtType::EventWait) {
                    ASR::EventWait_t *x = ASR::down_cast<ASR::EventWait_t>(m_body[i]);
                    body.push_back(replacer.al, replacer.prif.make_prif_wait_call(
                        x->base.base.loc, x->m_event_var, x->m_until_count,
                        x->m_stat, x->m_errmsg));
                } else if (m_body[i]->type == ASR::stmtType::NotifyWait) {
                    ASR::NotifyWait_t *x = ASR::down_cast<ASR::NotifyWait_t>(m_body[i]);
                    body.push_back(replacer.al, replacer.prif.make_prif_wait_call(
                        x->base.base.loc, x->m_notify_var, x->m_until_count,
                        x->m_stat, x->m_errmsg, true));
                } else if (m_body[i]->type == ASR::stmtType::FormTeam) {
                    ASR::FormTeam_t *x = ASR::down_cast<ASR::FormTeam_t>(m_body[i]);
                    body.push_back(replacer.al, replacer.prif.make_prif_form_team_call(
                        x->base.base.loc, x->m_team_number, x->m_team, x->m_new_index, x->m_stat, x->m_errmsg));
                } else if (m_body[i]->type == ASR::stmtType::IntrinsicImpureSubroutine) {
                    ASR::IntrinsicImpureSubroutine_t *x = ASR::down_cast<ASR::IntrinsicImpureSubroutine_t>(m_body[i]);
                    std::string intrinsic_name = ASRUtils::get_intrinsic_subroutine_name(x->m_sub_intrinsic_id);
                    if (intrinsic_name == "EventQuery") {
                        replacer.prif.make_prif_event_query_stmts(x->base.base.loc,
                            x->m_args[0], x->m_args[1], x->n_args >= 3 ? x->m_args[2] : nullptr,
                            current_scope, body);
                    } else if (intrinsic_name == "AtomicDefine" || intrinsic_name == "AtomicRef") {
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
                        
                        emit_co_minmaxsum(x->base.base.loc, "prif_co_sum", a, result_image, stat, errmsg, body);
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
                        
                        emit_co_minmaxsum(x->base.base.loc, "prif_co_max", a, result_image, stat, errmsg, body);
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
                             
                        emit_co_minmaxsum(x->base.base.loc, "prif_co_min", a, result_image, stat, errmsg, body);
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
                            emit_packed_collective(x->base.base.loc, a, [&](ASR::expr_t *arg) {
                                return replacer.prif.make_prif_co_broadcast_call(
                                    x->base.base.loc, arg, source_image, stat, errmsg);
                            }, body);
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
                        Vec<ASR::stmt_t*> *pending_copy = replacer.pending;
                        Vec<ASR::stmt_t*> *post_copy = replacer.post;
                        replacer.pending = &body;
                        replacer.post = nullptr;
                        current_expr = &(a->m_value);
                        call_replacer();
                        current_expr = current_expr_copy_1;
                        replacer.pending = pending_copy;
                        replacer.post = post_copy;
                        if (a->m_value && visit_expr_after_replacement) {
                            visit_expr(*a->m_value);
                        }

                        ASR::CoarrayRef_t *coarray_ref = ASR::down_cast<ASR::CoarrayRef_t>(a->m_target);
                        replacer.current_scope = current_scope;
                        replacer.pending = &body;
                        replacer.replace_coarray_ref_subscripts(coarray_ref);
                        replacer.pending = pending_copy;
                        replacer.prif.lower_coindexed_write(a->base.base.loc, coarray_ref,
                            a->m_value, current_scope, body);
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
                        if (replacer.prif.coarray_component_of(x->m_args[j].m_a)) {
                            is_coarray_allocate = true;
                            break;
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
                            bool is_component = replacer.prif.coarray_component_of(a) != nullptr;
                            if (a->type == ASR::exprType::Var) {
                                ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(a)->m_v;
                                if (sym && ASR::is_a<ASR::Variable_t>(*sym)) {
                                    if (ASR::down_cast<ASR::Variable_t>(sym)->n_codims > 0) {
                                        is_co = true;
                                    }
                                }
                            }
                            if (is_component) {
                                is_co = true;
                                if (scalar_init) can_move_init = false;
                                scalar_init = false;
                            }
                            if (is_co) {
                                ASR::dimension_t *dims = x->m_args[j].m_dims;
                                size_t n_dims = x->m_args[j].n_dims;
                                ASR::codimension_t *codims = x->m_args[j].m_codims;
                                size_t n_codims = x->m_args[j].n_codims;
                                Vec<ASR::stmt_t*> alloc_body; alloc_body.reserve(replacer.al, 4);
                                if (is_component) {
                                    replacer.prif.make_allocate_component_coarray_stmts(
                                        x->base.base.loc, a, current_scope, dims, n_dims, codims, n_codims,
                                        x->m_stat, x->m_errmsg, alloc_body, x->m_source);
                                } else {
                                    replacer.prif.make_allocate_coarray_stmts(
                                        x->base.base.loc, a, dims, n_dims, codims, n_codims, x->m_stat, x->m_errmsg, alloc_body, x->m_source);
                                    // Without SOURCE=, the new coarray gets the
                                    // default initialization of its derived type.
                                    Vec<ASR::stmt_t*> init_body; init_body.reserve(replacer.al, 1);
                                    if (!x->m_source && replacer.prif.emit_coarray_default_init(a,
                                            replacer.prif.original_types[ASR::down_cast<ASR::Var_t>(a)->m_v],
                                            current_scope, init_body)) {
                                        needs_sync = true;
                                        replacer.prif.append_unless_error(x->base.base.loc,
                                            x->m_stat, true, init_body, alloc_body);
                                    }
                                }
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
                        if (replacer.prif.coarray_component_of(x->m_vars[j])) {
                            is_coarray_deallocate = true;
                            break;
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
                            if (replacer.prif.coarray_component_of(a)) is_co = true;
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
                } else if (m_body[i]->type == ASR::stmtType::Return
                        || m_body[i]->type == ASR::stmtType::Exit
                        || m_body[i]->type == ASR::stmtType::Cycle
                        || m_body[i]->type == ASR::stmtType::GoTo) {
                    // A jump that leaves BLOCK constructs deallocates their
                    // coarrays first, the innermost BLOCK first.
                    auto left = blocks_left.find(m_body[i]);
                    if (left != blocks_left.end()) {
                        for (ASR::Block_t *blk : left->second) {
                            replacer.prif.make_scope_exit_dealloc_stmts(
                                m_body[i]->base.loc, blk->m_symtab, body);
                        }
                    }
                    // Leaving the procedure deallocates its own coarrays.
                    if (m_body[i]->type == ASR::stmtType::Return && current_func) {
                        replacer.prif.make_scope_exit_dealloc_stmts(
                            m_body[i]->base.loc, current_func->m_symtab, body);
                    }
                    body.push_back(replacer.al, m_body[i]);
                }
                else {
                    body.push_back(replacer.al, m_body[i]);
                }
            }
            Vec<ASR::stmt_t*> *pending_copy = replacer.pending;
            Vec<ASR::stmt_t*> *post_copy = replacer.post;
            Vec<ASR::stmt_t*> lowered; lowered.reserve(replacer.al, body.n);
            for (size_t i=0; i<body.n; i++) {
                Vec<ASR::stmt_t*> pending; pending.reserve(replacer.al, 0);
                Vec<ASR::stmt_t*> post; post.reserve(replacer.al, 0);
                replacer.pending = &pending;
                // What follows a statement with a nested body would run
                // after that body, too late to write back what its head
                // defined.
                replacer.post = has_nested_body(body[i]) ? nullptr : &post;
                visit_stmt(*body[i]);
                for (size_t j = 0; j < pending.size(); j++) {
                    lowered.push_back(replacer.al, pending[j]);
                }
                lowered.push_back(replacer.al, body[i]);
                for (size_t j = 0; j < post.size(); j++) {
                    lowered.push_back(replacer.al, post[j]);
                }
            }
            replacer.pending = pending_copy;
            replacer.post = post_copy;
            m_body = lowered.p;
            n_body = lowered.n;
        }

        static bool has_nested_body(ASR::stmt_t *s) {
            switch (s->type) {
                case ASR::stmtType::If:
                case ASR::stmtType::Select:
                case ASR::stmtType::SelectType:
                case ASR::stmtType::SelectRank:
                case ASR::stmtType::DoLoop:
                case ASR::stmtType::DoConcurrentLoop:
                case ASR::stmtType::WhileLoop:
                case ASR::stmtType::Where:
                case ASR::stmtType::ForAllSingle:
                case ASR::stmtType::AssociateBlockCall:
                case ASR::stmtType::BlockCall:
                    return true;
                default:
                    return false;
            }
        }

        // The condition is evaluated before every iteration, so what it
        // needs cannot be placed before the loop:
        //     do while (c)            do while (.true.)
        //         body         ->         <what c needs>
        //     end do                      if (.not. c) exit
        //                                 body
        //                             end do
        void visit_WhileLoop(const ASR::WhileLoop_t &x) {
            ASR::WhileLoop_t &xx = const_cast<ASR::WhileLoop_t&>(x);
            Vec<ASR::stmt_t*> *pending_copy = replacer.pending;
            Vec<ASR::stmt_t*> test_stmts; test_stmts.reserve(replacer.al, 0);
            replacer.pending = &test_stmts;
            Vec<ASR::stmt_t*> *post_copy = replacer.post;
            replacer.post = nullptr;
            ASR::expr_t **current_expr_copy = current_expr;
            current_expr = &(xx.m_test);
            call_replacer();
            current_expr = current_expr_copy;
            if (xx.m_test) visit_expr(*xx.m_test);
            replacer.pending = pending_copy;
            replacer.post = post_copy;
            transform_stmts(xx.m_body, xx.n_body);
            transform_stmts(xx.m_orelse, xx.n_orelse);
            if (test_stmts.size() == 0) return;
            const Location &loc = xx.m_test->base.loc;
            ASRUtils::ASRBuilder b(replacer.al, loc);
            Vec<ASR::stmt_t*> body; body.reserve(replacer.al, test_stmts.size() + 1 + xx.n_body);
            for (size_t i = 0; i < test_stmts.size(); i++) body.push_back(replacer.al, test_stmts[i]);
            body.push_back(replacer.al, b.If(b.Not(xx.m_test), {
                ASRUtils::STMT(ASR::make_Exit_t(replacer.al, loc, xx.m_name))
            }, {}));
            for (size_t i = 0; i < xx.n_body; i++) body.push_back(replacer.al, xx.m_body[i]);
            xx.m_body = body.p;
            xx.n_body = body.size();
            xx.m_test = b.bool_t(true, ASRUtils::expr_type(xx.m_test));
        }

        // An argument of an intrinsic subroutine may be defined by it (the
        // HARVEST of RANDOM_NUMBER, say), so a coindexed one is written back.
        void visit_IntrinsicImpureSubroutine(const ASR::IntrinsicImpureSubroutine_t &x) {
            for (size_t i = 0; i < x.n_args; i++) {
                if (x.m_args[i] && ASR::is_a<ASR::CoarrayRef_t>(*x.m_args[i]) &&
                        !ASRUtils::IntrinsicImpureSubroutineRegistry::is_intent_in_argument(x, i)) {
                    ASR::CoarrayRef_t *ref = ASR::down_cast<ASR::CoarrayRef_t>(x.m_args[i]);
                    replacer.defined_refs[ref] = CoarrayPrifReplacer::WriteBack::AfterStatement;
                    if (ASRUtils::IntrinsicImpureSubroutineRegistry::is_overwritten_argument(x, i) &&
                            CoarrayPrifReplacer::is_numeric_or_logical(ref->m_type)) {
                        replacer.overwritten_refs.insert(ref);
                    }
                }
            }
            ASR::CallReplacerOnExpressionsVisitor<CoarrayPrifVisitor>::visit_IntrinsicImpureSubroutine(x);
        }

        // An input item is defined by the READ statement.
        void define_input_item(ASR::expr_t *item) {
            ASR::expr_t *e = ASRUtils::get_past_array_physical_cast(item);
            if (ASR::is_a<ASR::CoarrayRef_t>(*e)) {
                replacer.defined_refs[ASR::down_cast<ASR::CoarrayRef_t>(e)] =
                    CoarrayPrifReplacer::WriteBack::AfterStatement;
            }
        }

        void visit_FileRead(const ASR::FileRead_t &x) {
            for (size_t i = 0; i < x.n_values; i++) {
                define_input_item(x.m_values[i]);
            }
            ASR::CallReplacerOnExpressionsVisitor<CoarrayPrifVisitor>::visit_FileRead(x);
        }

        void visit_FileReadItem(const ASR::FileReadItem_t &x) {
            define_input_item(x.m_value);
            ASR::CallReplacerOnExpressionsVisitor<CoarrayPrifVisitor>::visit_FileReadItem(x);
        }

        // A coindexed internal file is defined by the WRITE statement.
        void visit_FileWrite(const ASR::FileWrite_t &x) {
            if (x.m_unit) {
                ASR::expr_t *e = ASRUtils::get_past_array_physical_cast(x.m_unit);
                if (ASR::is_a<ASR::CoarrayRef_t>(*e)) {
                    replacer.defined_refs[ASR::down_cast<ASR::CoarrayRef_t>(e)] =
                        CoarrayPrifReplacer::WriteBack::AfterStatement;
                }
            }
            ASR::CallReplacerOnExpressionsVisitor<CoarrayPrifVisitor>::visit_FileWrite(x);
        }

        void visit_Associate(const ASR::Associate_t &x) {
            ASR::CallReplacerOnExpressionsVisitor<CoarrayPrifVisitor>::visit_Associate(x);
            replacer.prif.record_coarray_pointer(x.m_target, x.m_value);
        }

        void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
            replacer.mark_defined_args(x.m_name, x.m_args, x.n_args, false);
            ASR::CallReplacerOnExpressionsVisitor<CoarrayPrifVisitor>::visit_SubroutineCall(x);
            ASR::SubroutineCall_t &xx = const_cast<ASR::SubroutineCall_t&>(x);
            replacer.prif.append_hidden_call_args(x.base.base.loc, xx.m_name,
                xx.m_args, xx.n_args);
        }

        void visit_FunctionCall(const ASR::FunctionCall_t &x) {
            ASR::CallReplacerOnExpressionsVisitor<CoarrayPrifVisitor>::visit_FunctionCall(x);
            ASR::FunctionCall_t &xx = const_cast<ASR::FunctionCall_t&>(x);
            replacer.prif.append_hidden_call_args(x.base.base.loc, xx.m_name,
                xx.m_args, xx.n_args);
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
        // the construct is left (F2023 9.7.3.2). So does a saved coarray, for
        // its coindexed references.
        void visit_Block(const ASR::Block_t &x) {
            bool needs_companions = false;
            for (auto &item : x.m_symtab->get_scope()) {
                if (!ASR::is_a<ASR::Variable_t>(*item.second)) continue;
                ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(item.second);
                if (var->n_codims > 0 && var->m_intent == ASR::intentType::Local
                        && (var->m_storage == ASR::storage_typeType::Save
                            || ASRUtils::is_allocatable(var->m_type))) {
                    needs_companions = true;
                }
            }
            if (needs_companions) {
                process_scope(x.m_symtab, x.base.base.loc);
            } else {
                ASR::BaseWalkVisitor<CoarrayCompanionVisitor>::visit_Block(x);
            }
        }

        void visit_Struct(const ASR::Struct_t &x) {
            prif.declare_coarray_components(const_cast<ASR::Struct_t*>(&x));
            ASR::BaseWalkVisitor<CoarrayCompanionVisitor>::visit_Struct(x);
        }

        void visit_ChangeTeam(const ASR::ChangeTeam_t &x) {
            prif.declare_coarray_association_companions(x);
            ASR::BaseWalkVisitor<CoarrayCompanionVisitor>::visit_ChangeTeam(x);
        }
};

// An allocatable coarray component became a pointer: so do the references
// to it.
class CoarrayComponentRetypeVisitor : public ASR::BaseWalkVisitor<CoarrayComponentRetypeVisitor> {
    public:
        PRIFInterface &prif;

        CoarrayComponentRetypeVisitor(PRIFInterface &prif_) : prif(prif_) {}

        void visit_StructInstanceMember(const ASR::StructInstanceMember_t &x) {
            ASR::StructInstanceMember_t &xx = const_cast<ASR::StructInstanceMember_t&>(x);
            if (ASR::symbol_t *m = prif.coarray_component_of(&xx.base)) {
                xx.m_type = ASR::down_cast<ASR::Variable_t>(m)->m_type;
            }
            ASR::BaseWalkVisitor<CoarrayComponentRetypeVisitor>::visit_StructInstanceMember(x);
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
            prif.emit_prif_init_call(loc, new_body);
            prif.emit_initial_image_index_init(loc, new_body);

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
            // declares is allocated and bound by a startup initializer.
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
    prif.logical_short_circuit = po.logical_short_circuit;
    // The `lcompilers_prif_*` helpers are defined in every translation unit
    // that needs them, so they must not be exported.
    PassUtils::make_new_tu_functions_private(unit, [&]() {
        // Phase 0: retype all team variables to PRIF's team type
        prif.retype_all_team_variables(unit.base.base.loc);

        // Phase 1: Declare coarray companion variables
        CoarrayCompanionVisitor comp_v(prif);
        comp_v.visit_TranslationUnit(unit);

        CoarrayComponentRetypeVisitor retype_v(prif);
        retype_v.visit_TranslationUnit(unit);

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
