#include <libasr/containers.h>
#include <libasr/exception.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/asr_type_intern_visitor.h>
#include <libasr/utils.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <libasr/pass/intrinsic_array_function_registry.h>
#include <libasr/pass/gpu_loop_utils.h>
#include <libasr/pass/gpu_kernel_abi.h>
#include <libasr/pass/gpu_offload_array_reduction.h>
#include <unordered_map>
#include <unordered_set>
#include <libasr/pass/gpu_offload_rewrite.h>

#include <algorithm>
#include <set>

namespace LCompilers {

namespace ASR {

using ASRUtils::symbol_name;
using ASRUtils::symbol_parent_symtab;
using ASRUtils::typed_expr_type;
using ASRUtils::is_procedure_type;
using ASRUtils::is_struct_like_type;

bool valid_char(char c) {
    if (c >= 'a' && c <= 'z') return true;
    if (c >= 'A' && c <= 'Z') return true;
    if (c >= '0' && c <= '9') return true;
    if (c == '_') return true;
    return false;
}

bool valid_name(const char *s) {
    if (s == nullptr) return false;
    std::string name = s;
    if (name.size() == 0) return false;
    for (size_t i=0; i<name.size(); i++) {
        if (!valid_char(s[i])) return false;
    }
    return true;
}

bool valid_module_dep_name(const char *s) {
    if (s == nullptr) return false;
    std::string name = s;
    auto at = name.find('@');
    if (at == std::string::npos) {
        return valid_name(s);
    }
    return valid_name(name.substr(0, at).c_str())
        && valid_name(name.substr(at + 1).c_str());
}

// Finds the rank of the `select rank` block whose body is `block` and whose
// selector is `selector`; `rank` stays -1 if `block` is not such a block.
class SelectRankBlockFinder : public BaseWalkVisitor<SelectRankBlockFinder>
{
public:
    const ASR::symbol_t *selector;
    const ASR::symbol_t *block;
    int64_t rank = -1;

    SelectRankBlockFinder(const ASR::symbol_t *selector,
        const ASR::symbol_t *block) : selector(selector), block(block) {}

    void visit_SelectRank(const SelectRank_t &x) {
        if (ASR::is_a<ASR::Var_t>(*x.m_selector) &&
                ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(x.m_selector)->m_v) == selector) {
            for (size_t i = 0; i < x.n_body; i++) {
                if (!ASR::is_a<ASR::RankExpr_t>(*x.m_body[i])) {
                    continue;
                }
                ASR::RankExpr_t *rank_expr = ASR::down_cast<ASR::RankExpr_t>(x.m_body[i]);
                for (size_t j = 0; j < rank_expr->n_body; j++) {
                    if (ASR::is_a<ASR::BlockCall_t>(*rank_expr->m_body[j]) &&
                            ASR::down_cast<ASR::BlockCall_t>(
                                rank_expr->m_body[j])->m_m == block &&
                            ASR::is_a<ASR::IntegerConstant_t>(*rank_expr->m_rank)) {
                        int64_t r = -1;
                        if (ASRUtils::extract_int64_from_constant(rank_expr->m_rank, r)) {
                            rank = r;
                        }
                    }
                }
            }
        }
        BaseWalkVisitor<SelectRankBlockFinder>::visit_SelectRank(x);
    }
};

class VerifyVisitor : public BaseWalkVisitor<VerifyVisitor>
{
private:
    // For checking correct parent symbtab relationship
    SymbolTable *current_symtab;
    bool check_external;
    diag::Diagnostics &diagnostics;
    std::string current_name;

    // For checking that all symtabs have a unique ID.
    // We first walk all symtabs, and then we check that everything else
    // points to them (i.e., that nothing points to some symbol table that
    // is not part of this ASR).
    std::map<uint64_t,SymbolTable*> id_symtab_map;
    std::vector<std::string> function_dependencies;
    std::vector<std::string> module_dependencies;
    std::vector<std::string> variable_dependencies;

    std::set<std::pair<uint64_t, std::string>> const_assigned;
    std::unordered_map<const SymbolTable*, std::unordered_set<const StructType_t*>> visited_struct_types;
    // The answers of declares_frame_type. The verifier does not change the
    // ASR, so they hold for the whole verification.
    std::unordered_map<const SymbolTable*, bool> scope_declares_frame_type;

    // checks whether we've visited any `Var`, which isn't a global `Variable`
    bool non_global_symbol_visited;
    bool _is_return_type_string;
    bool _return_var_or_intent_out = false;
    bool _processing_dims = false;
    bool _inside_call = false;
    const ASR::asr_t* _buffer_cast_expr = nullptr;
    const ASR::Variable_t* _buffer_cast_dummy = nullptr;
    ASR::expr_t* _buffer_cast_formal_expr = nullptr;
    bool _inside_array_physical_cast_type = false;
    bool _processing_assumed_rank_array = false;
    bool _processing_unbounded_pointer_array = false;
    // True while the symbols of a template are visited. A named constant of a
    // template whose initializer reads a deferred constant has no compile-time
    // value until the template is instantiated.
    bool _inside_template = false;
    const ASR::expr_t* current_expr {}; // current expression being visited 

public:
    // See ASRVerifyOptions::string_length_arguments.
    bool check_string_length_arguments = false;
    // See ASRVerifyOptions::string_format_array_args.
    bool check_string_format_array_args = false;
    // See ASRVerifyOptions::intrinsic_function.
    bool check_intrinsic_function = false;
    // See ASRVerifyOptions::skip_bodies_defined_elsewhere.
    bool skip_bodies_defined_elsewhere = false;
    // See ASRVerifyOptions::nested_vars.
    bool check_nested_vars = false;
    // The StringFormats whose arguments are the items of a READ statement.
    std::set<const StringFormat_t*> input_formats;

    VerifyVisitor(bool check_external,
        diag::Diagnostics &diagnostics) : check_external{check_external},
        diagnostics{diagnostics}, non_global_symbol_visited{false}, _is_return_type_string{false} {}

    // Requires the condition `cond` to be true. Raise an exception otherwise.
    #define require(cond, error_msg) do { if (!(cond)) ASRUtils::require_impl(false, (error_msg), x.base.base.loc, diagnostics); } while (0);
    #define require_with_loc(cond, error_msg, loc) do { if (!(cond)) ASRUtils::require_impl(false, (error_msg), (loc), diagnostics); } while (0);
    #define require_id(cond, error_code, error_msg) do { if (!(cond)) ASRUtils::require_impl(false, (error_code), (error_msg), x.base.base.loc, diagnostics); } while (0);
    #define require_with_loc_id(cond, error_code, error_msg, loc) do { if (!(cond)) ASRUtils::require_impl(false, (error_code), (error_msg), (loc), diagnostics); } while (0);
    // Type equality uses the expression only to resolve the struct symbol it
    // refers to, which requires dereferencing ExternalSymbol. Before externals
    // are resolved that is not possible, so drop the expression context and
    // let the comparison fall back to a structural one.
    ASR::expr_t* type_context(ASR::expr_t *e) {
        return check_external ? e : nullptr;
    }

    // Returns true if the `symtab_ID` (sym->symtab->parent) is the current
    // symbol table `symtab` or any of its parents *and* if the symbol in the
    // symbol table is equal to `sym`. It returns false otherwise, such as in the
    // case when the symtab is in a different module or if the `sym`'s symbol table
    // does not actually contain it.
    bool symtab_in_scope(const SymbolTable *symtab, const ASR::symbol_t *sym) {
        unsigned int symtab_ID = symbol_parent_symtab(sym)->counter;
        char *sym_name = symbol_name(sym);
        const SymbolTable *s = symtab;
        while (s != nullptr) {
            if (s->counter == symtab_ID) {
                ASR::symbol_t *sym2 = s->get_symbol(sym_name);
                if (sym2) {
                    if (sym2 == sym) {
                        // The symbol table was found and the symbol `sym` is in it
                        return true;
                    } else {
                        diagnostics.message_label("The symbol table was found and the symbol in it shares the name, but is not equal to `sym`",
                        {sym->base.loc}, "failed here", diag::Level::Error, diag::Stage::ASRVerify);
                        return false;
                    }
                } else {
                    diagnostics.message_label("The symbol table was found, but the symbol `sym` is not in it",
                        {sym->base.loc}, "failed here", diag::Level::Error, diag::Stage::ASRVerify);
                    return false;
                }
            }
            s = s->parent;
        }
        diagnostics.message_label("The symbol table was not found in the scope of `symtab`.",
                        {sym->base.loc}, "failed here", diag::Level::Error, diag::Stage::ASRVerify);
        return false;
    }

    // The initializer a Module, a Program or the TranslationUnit names must
    // be a real, argument-less procedure of that owner's own scope, so that a
    // backend can lower the link without searching or guessing. The
    // initializer of a Program is an internal procedure of the program, which
    // the program calls first: after the nested_vars pass, it takes the
    // program's frame when it initializes variables of the program.
    void verify_global_init(const char *global_init, SymbolTable *scope,
            const std::string &owner, const Location &loc) {
        if (global_init == nullptr) return;
        ASR::symbol_t *sym = scope->get_symbol(global_init);
        ASRUtils::require_impl(sym != nullptr,
            owner + "::m_global_init must name a symbol of " + owner +
            "'s own symbol table, but " + std::string(global_init) +
            " is not in it", loc, diagnostics);
        ASRUtils::require_impl(sym != nullptr && ASR::is_a<ASR::Function_t>(*sym),
            owner + "::m_global_init must name a Function", loc, diagnostics);
        ASR::Function_t *fn = ASR::down_cast<ASR::Function_t>(sym);
        bool program_frame = owner == "Program" &&
            fn->n_args == 1 && takes_frame(fn);
        ASRUtils::require_impl((fn->n_args == 0 || program_frame) &&
                fn->m_return_var == nullptr,
            owner + "::m_global_init must name a subroutine taking no "
            "arguments", loc, diagnostics);
    }

    void visit_TranslationUnit(const TranslationUnit_t &x) {
        current_symtab = x.m_symtab;
        require(x.m_symtab != nullptr,
            "The TranslationUnit::m_symtab cannot be nullptr");
        // Interactive evaluation chains one TranslationUnit per cell, each
        // scope parented to the previous cell's, so that later cells see
        // earlier declarations and may shadow them. Outside that, a
        // TranslationUnit is the root and has no parent.
        require(x.m_symtab->parent == nullptr ||
                ASRUtils::is_tu_scope(x.m_symtab->parent),
            "The TranslationUnit::m_symtab->parent must be nullptr or the "
            "symbol table of another TranslationUnit");
        require(id_symtab_map.find(x.m_symtab->counter) == id_symtab_map.end(),
            "TranslationUnit::m_symtab->counter must be unique");
        require(x.m_symtab->asr_owner == (ASR::asr_t*)&x,
            "The TranslationUnit::m_symtab::asr_owner must point to itself");
        require(down_cast2<TranslationUnit_t>(current_symtab->asr_owner)->m_symtab == current_symtab,
            "The asr_owner invariant failed");
        id_symtab_map[x.m_symtab->counter] = x.m_symtab;
        verify_global_init(x.m_global_init, x.m_symtab, "TranslationUnit",
            x.base.base.loc);
        for (auto &a : x.m_symtab->get_scope()) {
            this->visit_symbol(*a.second);
        }
        for (size_t i=0; i<x.n_items; i++) {
            asr_t *item = x.m_items[i];
            require(is_a<stmt_t>(*item) || is_a<expr_t>(*item),
                "TranslationUnit::m_items must be either stmt or expr");
            if (is_a<stmt_t>(*item)) {
                this->visit_stmt(*down_cast<stmt_t>(item));
            } else {
                this->visit_expr(*down_cast<expr_t>(item));
            }
        }
        current_symtab = nullptr;
    }

    void visit_FileInquire(const FileInquire_t &x) {
        for (auto *output : {x.m_iostat, x.m_exist, x.m_opened, x.m_number,
                x.m_named, x.m_name, x.m_access, x.m_sequential, x.m_direct,
                x.m_form, x.m_formatted, x.m_unformatted, x.m_recl, x.m_nextrec,
                x.m_blank, x.m_position, x.m_action, x.m_read, x.m_write,
                x.m_readwrite, x.m_delim, x.m_pad, x.m_flen, x.m_blocksize,
                x.m_convert, x.m_carriagecontrol, x.m_size, x.m_pos, x.m_iolength,
                x.m_decimal, x.m_sign, x.m_encoding, x.m_stream, x.m_iomsg,
                x.m_round, x.m_pending, x.m_asynchronous}) {
            verify_association_definable(output);
        }
        for (size_t i = 0; i < x.n_iolength_vars; i++) {
            verify_io_item_definable(x.m_iolength_vars[i], false);
        }
        if (x.m_size) {
            ASR::ttype_t *type = ASRUtils::expr_type(x.m_size);
            require(ASRUtils::is_integer(*type) && !ASRUtils::is_array(type)
                && ASRUtils::extract_kind_from_ttype_t(type) == 8,
                "FileInquire size must be a scalar integer(8)");
        }
        if (x.m_pos) {
            ASR::ttype_t *type = ASRUtils::expr_type(x.m_pos);
            require(ASRUtils::is_integer(*type) && !ASRUtils::is_array(type)
                && ASRUtils::extract_kind_from_ttype_t(type) == 8,
                "FileInquire pos must be a scalar integer(8)");
        }
        BaseWalkVisitor<VerifyVisitor>::visit_FileInquire(x);
    }

    void visit_Select(const Select_t& x) {
        bool fall_through = false;
        for( size_t i = 0; i < x.n_body; i++ ) {
            if( ASR::is_a<ASR::CaseStmt_t>(*x.m_body[i]) ) {
                ASR::CaseStmt_t* case_stmt_t = ASR::down_cast<ASR::CaseStmt_t>(x.m_body[i]);
                fall_through = fall_through || case_stmt_t->m_fall_through;
            }
        }
        require(fall_through == x.m_enable_fall_through,
            "Select_t::m_enable_fall_through should be " +
            std::to_string(x.m_enable_fall_through));
        BaseWalkVisitor<VerifyVisitor>::visit_Select(x);
    }

    // --------------------------------------------------------
    // symbol instances:

    void visit_Program(const Program_t &x) {
        SymbolTable *parent_symtab = current_symtab;
        current_symtab = x.m_symtab;
        require(x.m_symtab != nullptr,
            "The Program::m_symtab cannot be nullptr");
        require(x.m_symtab->parent == parent_symtab,
            "The Program::m_symtab->parent is not the right parent");
        require(ASRUtils::is_tu_scope(x.m_symtab->parent),
            "The Program::m_symtab's parent must be TranslationUnit");
        require(id_symtab_map.find(x.m_symtab->counter) == id_symtab_map.end(),
            "Program::m_symtab->counter must be unique");
        require(x.m_symtab->asr_owner == (ASR::asr_t*)&x,
            "The X::m_symtab::asr_owner must point to X");
        require(ASRUtils::symbol_symtab(down_cast<symbol_t>(current_symtab->asr_owner)) == current_symtab,
            "The asr_owner invariant failed");
        require(x.m_name, "Program name is required");
        if (x.n_dependencies > 0) {
            require(x.m_dependencies,
            std::string(x.m_name) + "::m_dependencies is required");
        }
        id_symtab_map[x.m_symtab->counter] = x.m_symtab;
        verify_global_init(x.m_global_init, x.m_symtab, "Program",
            x.base.base.loc);
        for (auto &a : x.m_symtab->get_scope()) {
            this->visit_symbol(*a.second);
        }
        for (size_t i=0; i<x.n_body; i++) {
            LCOMPILERS_ASSERT(x.m_body[i]);
            visit_stmt(*x.m_body[i]);
        }
        verify_frames_bound(x.m_symtab, x.m_body, x.n_body);
        current_symtab = parent_symtab;
    }

    // A BLOCK DATA program unit only declares data: what it gives the
    // program are the initial values of its common blocks.
    void visit_BlockData(const BlockData_t &x) {
        SymbolTable *parent_symtab = current_symtab;
        current_symtab = x.m_symtab;
        require(x.m_symtab != nullptr,
            "The BlockData::m_symtab cannot be nullptr");
        require(x.m_symtab->parent == parent_symtab,
            "The BlockData::m_symtab->parent is not the right parent");
        require(ASRUtils::is_tu_scope(x.m_symtab->parent),
            "The BlockData::m_symtab's parent must be TranslationUnit");
        require(id_symtab_map.find(x.m_symtab->counter) == id_symtab_map.end(),
            "BlockData::m_symtab->counter must be unique");
        require(x.m_symtab->asr_owner == (ASR::asr_t*)&x,
            "The X::m_symtab::asr_owner must point to X");
        require(x.m_name, "BlockData name is required");
        verify_unique_dependencies(x.m_dependencies, x.n_dependencies,
            x.m_name, x.base.base.loc);
        id_symtab_map[x.m_symtab->counter] = x.m_symtab;
        for (auto &a : x.m_symtab->get_scope()) {
            require_id(!ASR::is_a<ASR::Function_t>(*a.second),
                "asr.verify.block_data.no_procedure",
                "BlockData '" + std::string(x.m_name) +
                "' cannot contain the procedure '" + a.first + "'");
            this->visit_symbol(*a.second);
        }
        current_symtab = parent_symtab;
    }

    void visit_AssociateBlock(const AssociateBlock_t& x) {
        SymbolTable *parent_symtab = current_symtab;
        current_symtab = x.m_symtab;
        require(x.m_symtab != nullptr,
            "The AssociateBlock::m_symtab cannot be nullptr");
        require(x.m_symtab->parent == parent_symtab,
            "The AssociateBlock::m_symtab->parent is not the right parent");
        require(id_symtab_map.find(x.m_symtab->counter) == id_symtab_map.end(),
            "AssociateBlock::m_symtab->counter must be unique");
        require(x.m_symtab->asr_owner == (ASR::asr_t*)&x,
            "The X::m_symtab::asr_owner must point to X");
        require(ASRUtils::symbol_symtab(down_cast<symbol_t>(current_symtab->asr_owner)) == current_symtab,
            "The asr_owner invariant failed");
        id_symtab_map[x.m_symtab->counter] = x.m_symtab;
        for (auto &a : x.m_symtab->get_scope()) {
            this->visit_symbol(*a.second);
        }
        for (size_t i=0; i<x.n_body; i++) {
            visit_stmt(*x.m_body[i]);
        }
        current_symtab = parent_symtab;
    }

    // A generic name resolves to one of its specific procedures, so every
    // entry has to be something that can be called.
    void verify_specific_procedures(const std::string &what,
            symbol_t **procs, size_t n_procs, const Location &loc) {
        for (size_t i = 0; i < n_procs; i++) {
            require_with_loc_id(procs[i] != nullptr,
                "asr.verify.generic_procedure.specific_is_procedure",
                what + " cannot have a null specific procedure", loc);
            ASR::symbol_t *proc = check_external
                ? ASRUtils::symbol_get_past_external(procs[i]) : procs[i];
            require_with_loc_id(proc != nullptr &&
                    (ASR::is_a<ASR::Function_t>(*proc) ||
                     ASR::is_a<ASR::StructMethodDeclaration_t>(*proc) ||
                     ASR::is_a<ASR::GenericProcedure_t>(*proc) ||
                     ASR::is_a<ASR::ExternalSymbol_t>(*proc)),
                "asr.verify.generic_procedure.specific_is_procedure",
                what + " specific procedure '" +
                std::string(ASRUtils::symbol_name(procs[i])) +
                "' must be a procedure, not " +
                ASRUtils::symbol_type_name(*procs[i]), loc);
        }
    }

    void visit_GenericProcedure(const GenericProcedure_t& x) {
        require(x.m_name != nullptr,
            "GenericProcedure::m_name cannot be nullptr");
        std::string gen_name = x.m_name;
        require(x.m_parent_symtab != nullptr,
            gen_name + "::m_parent_symtab cannot be nullptr");
        verify_specific_procedures("GenericProcedure '" + gen_name + "'",
            x.m_procs, x.n_procs, x.base.base.loc);
    }

    // A namelist group is a list of variables; I/O reads and writes each one
    // by its declared type.
    void visit_Namelist(const Namelist_t& x) {
        require(x.m_group_name != nullptr,
            "Namelist::m_group_name cannot be nullptr");
        for (size_t i = 0; i < x.n_var_list; i++) {
            require(x.m_var_list[i] != nullptr,
                "Namelist '" + std::string(x.m_group_name) +
                "' cannot have a null member");
            ASR::symbol_t *member = check_external
                ? ASRUtils::symbol_get_past_external(x.m_var_list[i])
                : x.m_var_list[i];
            require_id(member != nullptr &&
                    (ASR::is_a<ASR::Variable_t>(*member) ||
                     ASR::is_a<ASR::ExternalSymbol_t>(*member)),
                "asr.verify.namelist.member_is_variable",
                "Namelist '" + std::string(x.m_group_name) + "' member '" +
                std::string(ASRUtils::symbol_name(x.m_var_list[i])) +
                "' must be a variable, not " +
                ASRUtils::symbol_type_name(*x.m_var_list[i]));
        }
    }

    // A common block view lays out storage that its variables share. Each
    // variable it places is a local of the view's own scope that names the
    // view as its common block, so that a backend finds the storage of a
    // variable from the variable and the layout of the storage from the view
    // alone. An association places its variable relative to one placed
    // before it, so the layout is computed in one pass in this order.
    void visit_CommonBlock(const CommonBlock_t &x) {
        require(x.m_name != nullptr,
            "CommonBlock::m_name cannot be nullptr");
        std::string name = std::string(x.m_name);
        std::string view = "CommonBlock '" + name + "'";
        SymbolTable *symtab = x.m_parent_symtab;
        require(symtab != nullptr,
            view + "::m_parent_symtab cannot be nullptr");
        require(symtab->get_symbol(name) == &x.base,
            view + " is not the symbol of its own name in its parent symbol "
            "table");
        require(current_symtab == symtab,
            view + " is not in the symbol table it records as its parent");
        // The global scope of interactive evaluation is a scoping unit too.
        ASR::symbol_t *owner = ASRUtils::get_asr_owner(&x.base);
        require_id((owner != nullptr && (ASR::is_a<ASR::Program_t>(*owner) ||
                ASR::is_a<ASR::Function_t>(*owner) ||
                ASR::is_a<ASR::Module_t>(*owner) ||
                ASR::is_a<ASR::BlockData_t>(*owner))) ||
                (owner == nullptr && symtab->asr_owner != nullptr &&
                    symtab->asr_owner->type == ASR::asrType::unit),
            "asr.verify.common_block.owner",
            view + " must belong to a program, a procedure, a module, a "
            "block data program unit or the global scope");
        require_id(x.m_link_name != nullptr && x.m_link_name[0] != '\0',
            "asr.verify.common_block.link_name",
            view + " must have a link name");
        require_id(x.m_abi == ASR::abiType::Source ||
                x.m_abi == ASR::abiType::BindC,
            "asr.verify.common_block.abi",
            view + " must have the Source or the BindC ABI");
        require_id(x.m_storage == ASR::storage_typeType::Default ||
                x.m_storage == ASR::storage_typeType::Save ||
                x.m_storage == ASR::storage_typeType::Threadprivate,
            "asr.verify.common_block.storage",
            view + " must have Default, Save or Threadprivate storage");
        require_id(x.n_members > 0,
            "asr.verify.common_block.members",
            view + " must have at least one member");
        std::set<const ASR::symbol_t*> placed;
        bool initialized = false;
        auto check_placed = [&](ASR::symbol_t *sym, const std::string &what) {
            require_id(sym != nullptr && ASR::is_a<ASR::Variable_t>(*sym),
                "asr.verify.common_block.member_is_variable",
                view + " " + what + " must be a variable of the same scope" +
                (sym ? ", not " + ASRUtils::symbol_type_name(*sym) : ""));
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
            std::string v_name = std::string(v->m_name);
            require_id(v->m_parent_symtab == symtab &&
                    symtab->get_symbol(v_name) == sym,
                "asr.verify.common_block.member_in_scope",
                view + " " + what + " '" + v_name +
                "' must be a variable of the same scope");
            require_id(v->m_common_block == &x.base,
                "asr.verify.common_block.back_link",
                view + " " + what + " '" + v_name +
                "' must name the view as its common block");
            require_id(placed.insert(sym).second,
                "asr.verify.common_block.unique",
                view + " places '" + v_name + "' more than once");
            initialized = initialized || v->m_symbolic_value != nullptr ||
                v->m_value != nullptr;
        };
        for (size_t i = 0; i < x.n_members; i++) {
            check_placed(x.m_members[i], "member");
        }
        for (size_t i = 0; i < x.n_associations; i++) {
            const ASR::common_association_t &a = x.m_associations[i];
            require_with_loc(a.m_designator != nullptr && a.m_anchor != nullptr,
                view + " association must have a designator and an anchor",
                a.loc);
            int64_t element, character;
            ASR::Variable_t *anchor = ASRUtils::get_storage_designator_offset(
                a.m_anchor, element, character);
            require_with_loc_id(anchor != nullptr &&
                    placed.find(&anchor->base) != placed.end(),
                "asr.verify.common_block.association_anchor",
                view + " association anchor must designate a member or the "
                "variable of an earlier association, with constant subscripts",
                a.loc);
            ASR::Variable_t *designated = ASRUtils::get_storage_designator_offset(
                a.m_designator, element, character);
            require_with_loc_id(designated != nullptr &&
                    &designated->base == a.m_variable,
                "asr.verify.common_block.association_designator",
                view + " association designator must designate its variable, "
                "with constant subscripts", a.loc);
            check_placed(a.m_variable, "association");
            visit_expr(*a.m_designator);
            visit_expr(*a.m_anchor);
        }
        if (x.m_role == ASR::common_block_roleType::Tentative) {
            require_id(!initialized,
                "asr.verify.common_block.role",
                view + " is Tentative, but one of its variables has an "
                "initializer");
        } else if (x.m_role == ASR::common_block_roleType::Initialized) {
            require_id(initialized,
                "asr.verify.common_block.role",
                view + " is Initialized, but none of its variables has an "
                "initializer");
        }
    }

    void visit_CustomOperator(const CustomOperator_t& x) {
        require(x.m_name != nullptr,
            "CustomOperator::m_name cannot be nullptr");
        std::string cus_name = x.m_name;
        require(x.m_parent_symtab != nullptr,
            cus_name + "::m_parent_symtab cannot be nullptr");
        verify_specific_procedures("CustomOperator '" + cus_name + "'",
            x.m_procs, x.n_procs, x.base.base.loc);
    }

    void visit_Block(const Block_t& x) {
        SymbolTable *parent_symtab = current_symtab;
        current_symtab = x.m_symtab;
        require(x.m_symtab != nullptr,
            "The AssociateBlock::m_symtab cannot be nullptr");
        require(x.m_symtab->parent == parent_symtab,
            "The AssociateBlock::m_symtab->parent is not the right parent");
        require(id_symtab_map.find(x.m_symtab->counter) == id_symtab_map.end(),
            "AssociateBlock::m_symtab->counter must be unique");
        require(x.m_symtab->asr_owner == (ASR::asr_t*)&x,
            "The X::m_symtab::asr_owner must point to X");
        require(ASRUtils::symbol_symtab(down_cast<symbol_t>(current_symtab->asr_owner)) == current_symtab,
            "The asr_owner invariant failed");
        id_symtab_map[x.m_symtab->counter] = x.m_symtab;
        for (auto &a : x.m_symtab->get_scope()) {
            if (ASR::is_a<ASR::Function_t>(*a.second)) {
                bool implementation = ASRUtils::get_FunctionType(
                    *ASR::down_cast<ASR::Function_t>(a.second))->m_deftype ==
                        ASR::deftypeType::Implementation;
                if (implementation) {
                    // A pass can implement a local type's binding in its
                    // BLOCK scope, which also makes the local type visible.
                    bool bound_to_local_type = false;
                    for (auto &local : x.m_symtab->get_scope()) {
                        if (!ASR::is_a<ASR::Struct_t>(*local.second)) continue;
                        ASR::Struct_t *type =
                            ASR::down_cast<ASR::Struct_t>(local.second);
                        for (auto &member : type->m_symtab->get_scope()) {
                            if (!ASR::is_a<ASR::StructMethodDeclaration_t>(
                                    *member.second)) continue;
                            auto *binding =
                                ASR::down_cast<ASR::StructMethodDeclaration_t>(
                                    member.second);
                            if (binding->m_proc == a.second) {
                                bound_to_local_type = true;
                                break;
                            }
                        }
                        if (bound_to_local_type) break;
                    }
                    require_with_loc(bound_to_local_type,
                        "The procedure '" + a.first +
                        "' in the scope of a Block may have an implementation "
                        "only when bound to a type declared in that Block",
                        a.second->base.loc);
                }
            }
            this->visit_symbol(*a.second);
        }
        for (size_t i=0; i<x.n_body; i++) {
            visit_stmt(*x.m_body[i]);
        }
        current_symtab = parent_symtab;
    }

    void visit_Requirement(const Requirement_t& x) {
        SymbolTable *parent_symtab = current_symtab;
        current_symtab = x.m_symtab;
        require(x.m_symtab != nullptr,
            "The Requirement::m_symtab cannot be nullptr");
        require(x.m_symtab->parent == parent_symtab,
            "The Requirement::m_symtab->parent is not the right parent");
        require(id_symtab_map.find(x.m_symtab->counter) == id_symtab_map.end(),
            "Requirement::m_symtab->counter must be unique");
        require(x.m_symtab->asr_owner == (ASR::asr_t*)&x,
            "The X::m_symtab::asr_owner must point to X");
        require(ASRUtils::symbol_symtab(down_cast<symbol_t>(current_symtab->asr_owner)) == current_symtab,
            "The asr_owner invariant failed");
        id_symtab_map[x.m_symtab->counter] = x.m_symtab;
        for (auto &a : x.m_symtab->get_scope()) {
            this->visit_symbol(*a.second);
        }
        current_symtab = parent_symtab;
    }

    void visit_Template(const Template_t& x) {
        SymbolTable *parent_symtab = current_symtab;
        current_symtab = x.m_symtab;
        require(x.m_symtab != nullptr,
            "The Requirement::m_symtab cannot be nullptr");
        require(x.m_symtab->parent == parent_symtab,
            "The Requirement::m_symtab->parent is not the right parent");
        require(id_symtab_map.find(x.m_symtab->counter) == id_symtab_map.end(),
            "Requirement::m_symtab->counter must be unique");
        require(x.m_symtab->asr_owner == (ASR::asr_t*)&x,
            "The X::m_symtab::asr_owner must point to X");
        require(ASRUtils::symbol_symtab(down_cast<symbol_t>(current_symtab->asr_owner)) == current_symtab,
            "The asr_owner invariant failed");
        id_symtab_map[x.m_symtab->counter] = x.m_symtab;
        bool inside_template = _inside_template;
        _inside_template = true;
        for (auto &a : x.m_symtab->get_scope()) {
            this->visit_symbol(*a.second);
        }
        _inside_template = inside_template;
        current_symtab = parent_symtab;
    }

    void visit_BlockCall(const BlockCall_t& x) {
        require(x.m_m != nullptr, "Block call made to inexisting block");
        require(symtab_in_scope(current_symtab, x.m_m),
            "Block " + std::string(ASRUtils::symbol_name(x.m_m)) +
            " should resolve in current scope.");
        require_id(ASR::is_a<ASR::Block_t>(*x.m_m),
            "asr.verify.block_call.target_is_block",
            "BlockCall::m_m '" + std::string(ASRUtils::symbol_name(x.m_m)) +
            "' must be a block");
        SymbolTable *parent_symtab = current_symtab;
        ASR::Block_t* block = ASR::down_cast<ASR::Block_t>(x.m_m);
        current_symtab = block->m_symtab;
        for (size_t i=0; i<block->n_body; i++) {
            visit_stmt(*(block->m_body[i]));
        }
        current_symtab = parent_symtab;
    }

    void verify_unique_dependencies(char** m_dependencies,
        size_t n_dependencies, std::string m_name, const Location& loc) {
        // Check if any dependency is duplicated
        // in the dependency list of the function
        std::set<std::string> dependencies_set;
        for( size_t i = 0; i < n_dependencies; i++ ) {
            std::string found_dep = m_dependencies[i];
            require_with_loc(dependencies_set.find(found_dep) == dependencies_set.end(),
                    "Symbol " + found_dep + " is duplicated in the dependency "
                    "list of " + m_name, loc);
            dependencies_set.insert(found_dep);
        }
    }

    void visit_Module(const Module_t &x) {
        module_dependencies.clear();
        module_dependencies.reserve(x.n_dependencies);
        SymbolTable *parent_symtab = current_symtab;
        current_symtab = x.m_symtab;
        require(x.m_symtab != nullptr,
            "The Module::m_symtab cannot be nullptr");
        require(x.m_symtab->parent == parent_symtab,
            "The Module::m_symtab->parent is not the right parent");
        require(ASRUtils::is_tu_scope(x.m_symtab->parent),
            "The Module::m_symtab's parent must be TranslationUnit");
        require(id_symtab_map.find(x.m_symtab->counter) == id_symtab_map.end(),
            "Module::m_symtab->counter must be unique");
        require(x.m_symtab->asr_owner == (ASR::asr_t*)&x,
            "The X::m_symtab::asr_owner must point to X");
        require(x.m_name, "Module name is required");
        require(ASRUtils::symbol_symtab(down_cast<symbol_t>(current_symtab->asr_owner)) == current_symtab,
            "The asr_owner invariant failed");
        id_symtab_map[x.m_symtab->counter] = x.m_symtab;
        verify_global_init(x.m_global_init, x.m_symtab, "Module",
            x.base.base.loc);
        for (auto &a : x.m_symtab->get_scope()) {
            this->visit_symbol(*a.second);
        }

        verify_unique_dependencies(x.m_dependencies, x.n_dependencies,
                                   x.m_name, x.base.base.loc);

        for (size_t i=0; i < x.n_dependencies; i++) {
            require(x.m_dependencies[i] != nullptr,
                "A module dependency must not be a nullptr");
            require(std::string(x.m_dependencies[i]) != "",
                "A module dependency must not be an empty string");
            require(valid_module_dep_name(x.m_dependencies[i]),
                "A module dependency must be a valid string");
        }
        verify_separate_module_procedures(x, parent_symtab);
        for( auto& dep: module_dependencies ) {
            if( dep != x.m_name ) {
                require(present(x.m_dependencies, x.n_dependencies, dep),
                        "Module " + std::string(x.m_name) +
                        " dependencies must contain " + dep +
                        " because a function present in it is getting called in "
                        + std::string(x.m_name) + ".");
            }
        }
        current_symtab = parent_symtab;
    }

    // A submodule supplies the body of a procedure whose interface its
    // ancestor module published. Every caller compiled against that module
    // was checked against the published interface and against nothing else,
    // so the body has to match it.
    void verify_separate_module_procedures(const Module_t &x,
            SymbolTable *tu_scope) {
        if (!check_external || x.m_parent_module == nullptr) return;
        for (auto &item : x.m_symtab->get_scope()) {
            if (!ASR::is_a<ASR::Function_t>(*item.second)) continue;
            ASR::Function_t *impl =
                ASR::down_cast<ASR::Function_t>(item.second);
            if (ASRUtils::get_FunctionType(impl)->m_deftype !=
                    ASR::deftypeType::Implementation) {
                continue;
            }
            ASR::Function_t *declared = declared_module_interface(
                tu_scope, x.m_parent_module, item.first);
            if (declared == nullptr || declared == impl) continue;
            require_conforming(ASRUtils::interface_mismatch(
                    "Module procedure '" + std::string(impl->m_name) +
                    "' implementing the interface in module '" +
                    std::string(x.m_parent_module) + "'",
                    impl, declared, declared->n_args + 1, check_external),
                "asr.verify.module_procedure", x.base.base.loc);
        }
    }

    static bool same_variable(ASR::expr_t *left, ASR::expr_t *right) {
        return left && right && ASR::is_a<ASR::Var_t>(*left) &&
            ASR::is_a<ASR::Var_t>(*right) &&
            ASR::down_cast<ASR::Var_t>(left)->m_v ==
                ASR::down_cast<ASR::Var_t>(right)->m_v;
    }

    static bool same_selector(ASR::expr_t *left, ASR::expr_t *right) {
        if (!left || !right) return false;
        if (same_variable(left, right)) return true;
        if (ASR::is_a<ASR::StructInstanceMember_t>(*left) &&
                ASR::is_a<ASR::StructInstanceMember_t>(*right)) {
            auto *l = ASR::down_cast<ASR::StructInstanceMember_t>(left);
            auto *r = ASR::down_cast<ASR::StructInstanceMember_t>(right);
            return same_selector(l->m_v, r->m_v) &&
                ASRUtils::symbol_get_past_external(l->m_m) ==
                    ASRUtils::symbol_get_past_external(r->m_m);
        }
        return false;
    }

    static bool guard_calls_scope(stmt_t **statements, size_t count,
            const SymbolTable *scope) {
        return count == 1 && statements && ASR::is_a<BlockCall_t>(*statements[0]) &&
            (asr_t*)ASR::down_cast<BlockCall_t>(statements[0])->m_m == scope->asr_owner;
    }

    template <typename MatchGuard>
    static bool find_guarded_select_type(stmt_t **body, size_t n,
            const SymbolTable *scope, MatchGuard &&match_guard) {
        for (size_t i = 0; i < n; i++) {
            stmt_t *s = body[i];
            if (!s) continue;
            if (ASR::is_a<SelectType_t>(*s)) {
                auto *selection = ASR::down_cast<SelectType_t>(s);
                if (match_guard(*selection)) return true;
                for (size_t j = 0; j < selection->n_body; j++) {
                    auto *g = selection->m_body[j];
                    if (ASR::is_a<TypeStmtName_t>(*g)) {
                        auto *tg = ASR::down_cast<TypeStmtName_t>(g);
                        if (find_guarded_select_type(tg->m_body, tg->n_body, scope, match_guard)) return true;
                    } else if (ASR::is_a<TypeStmtType_t>(*g)) {
                        auto *tg = ASR::down_cast<TypeStmtType_t>(g);
                        if (find_guarded_select_type(tg->m_body, tg->n_body, scope, match_guard)) return true;
                    } else if (ASR::is_a<ClassStmt_t>(*g)) {
                        auto *tg = ASR::down_cast<ClassStmt_t>(g);
                        if (find_guarded_select_type(tg->m_body, tg->n_body, scope, match_guard)) return true;
                    }
                }
                if (find_guarded_select_type(selection->m_default, selection->n_default, scope, match_guard)) return true;
            } else if (ASR::is_a<DoLoop_t>(*s)) {
                auto *d = ASR::down_cast<DoLoop_t>(s);
                if (find_guarded_select_type(d->m_body, d->n_body, scope, match_guard)) return true;
                if (find_guarded_select_type(d->m_orelse, d->n_orelse, scope, match_guard)) return true;
            } else if (ASR::is_a<WhileLoop_t>(*s)) {
                auto *w = ASR::down_cast<WhileLoop_t>(s);
                if (find_guarded_select_type(w->m_body, w->n_body, scope, match_guard)) return true;
                if (find_guarded_select_type(w->m_orelse, w->n_orelse, scope, match_guard)) return true;
            } else if (ASR::is_a<If_t>(*s)) {
                auto *f = ASR::down_cast<If_t>(s);
                if (find_guarded_select_type(f->m_body, f->n_body, scope, match_guard)) return true;
                if (find_guarded_select_type(f->m_orelse, f->n_orelse, scope, match_guard)) return true;
            } else if (ASR::is_a<Select_t>(*s)) {
                auto *sel = ASR::down_cast<Select_t>(s);
                for (size_t j = 0; j < sel->n_body; j++) {
                    auto *c = sel->m_body[j];
                    if (ASR::is_a<CaseStmt_t>(*c)) {
                        auto *cs = ASR::down_cast<CaseStmt_t>(c);
                        if (find_guarded_select_type(cs->m_body, cs->n_body, scope, match_guard)) return true;
                    } else if (ASR::is_a<CaseStmt_Range_t>(*c)) {
                        auto *cs = ASR::down_cast<CaseStmt_Range_t>(c);
                        if (find_guarded_select_type(cs->m_body, cs->n_body, scope, match_guard)) return true;
                    }
                }
                if (find_guarded_select_type(sel->m_default, sel->n_default, scope, match_guard)) return true;
            } else if (ASR::is_a<SelectRank_t>(*s)) {
                auto *sr = ASR::down_cast<SelectRank_t>(s);
                for (size_t j = 0; j < sr->n_body; j++) {
                    auto *r = sr->m_body[j];
                    if (ASR::is_a<RankExpr_t>(*r)) {
                        auto *rs = ASR::down_cast<RankExpr_t>(r);
                        if (find_guarded_select_type(rs->m_body, rs->n_body, scope, match_guard)) return true;
                    } else if (ASR::is_a<RankStar_t>(*r)) {
                        auto *rs = ASR::down_cast<RankStar_t>(r);
                        if (find_guarded_select_type(rs->m_body, rs->n_body, scope, match_guard)) return true;
                    }
                }
                if (find_guarded_select_type(sr->m_default, sr->n_default, scope, match_guard)) return true;
            }
        }
        return false;
    }

    static bool enclosing_scope_body(const SymbolTable *scope,
            stmt_t **&body, size_t &n) {
        auto *parent = scope ? scope->parent : nullptr;
        auto *owner = parent ? parent->asr_owner : nullptr;
        if (!owner || !ASR::is_a<symbol_t>(*owner)) return false;
        auto *symbol = ASR::down_cast<symbol_t>(owner);
        if (ASR::is_a<Block_t>(*symbol)) {
            auto *block = ASR::down_cast<Block_t>(symbol);
            body = block->m_body; n = block->n_body;
            return true;
        } else if (ASR::is_a<AssociateBlock_t>(*symbol)) {
            auto *block = ASR::down_cast<AssociateBlock_t>(symbol);
            body = block->m_body; n = block->n_body;
            return true;
        } else if (ASR::is_a<Function_t>(*symbol)) {
            auto *fn = ASR::down_cast<Function_t>(symbol);
            body = fn->m_body; n = fn->n_body;
            return true;
        } else if (ASR::is_a<Program_t>(*symbol)) {
            auto *prog = ASR::down_cast<Program_t>(symbol);
            body = prog->m_body; n = prog->n_body;
            return true;
        }
        return false;
    }

    bool guarded_data_association(const Variable_t &variable, const Cast_t &cast) {
        auto *scope = variable.m_parent_symtab;
        stmt_t **body = nullptr;
        size_t n = 0;
        if (!enclosing_scope_body(scope, body, n)) return false;
        if (!cast.m_dest || !ASR::is_a<Var_t>(*cast.m_dest) ||
                ASR::down_cast<Var_t>(cast.m_dest)->m_v != &variable.base) return false;
        return find_guarded_select_type(body, n, scope, [&](const SelectType_t &selection) {
            if (!same_variable(selection.m_selector, cast.m_arg)) return false;
            for (size_t j = 0; j < selection.n_body; j++) {
                auto *guard = selection.m_body[j];
                symbol_t *declaration = nullptr;
                stmt_t **statements = nullptr;
                size_t count = 0;
                if (ASR::is_a<TypeStmtName_t>(*guard) &&
                        cast.m_kind == cast_kindType::ClassToStruct) {
                    auto *g = ASR::down_cast<TypeStmtName_t>(guard);
                    declaration = g->m_sym; statements = g->m_body; count = g->n_body;
                } else if (ASR::is_a<ClassStmt_t>(*guard) &&
                        cast.m_kind == cast_kindType::ClassToClass) {
                    auto *g = ASR::down_cast<ClassStmt_t>(guard);
                    declaration = g->m_sym; statements = g->m_body; count = g->n_body;
                }
                if (guard_calls_scope(statements, count, scope) &&
                        ASRUtils::symbol_get_past_external(declaration) ==
                            ASRUtils::symbol_get_past_external(variable.m_type_declaration)) return true;
            }
            return false;
        });
    }

    bool guarded_upoly_data_association(const Variable_t &variable, expr_t *value) {
        if (!ASRUtils::is_unlimited_polymorphic_type(variable.m_type)) return false;
        auto *scope = variable.m_parent_symtab;
        stmt_t **body = nullptr;
        size_t n = 0;
        if (!enclosing_scope_body(scope, body, n)) return false;
        return find_guarded_select_type(body, n, scope, [&](const SelectType_t &selection) {
            if (!same_selector(selection.m_selector, value)) return false;
            for (size_t j = 0; j < selection.n_body; j++) {
                auto *guard = selection.m_body[j];
                if (!ASR::is_a<TypeStmtType_t>(*guard)) continue;
                auto *g = ASR::down_cast<TypeStmtType_t>(guard);
                if (guard_calls_scope(g->m_body, g->n_body, scope)) return true;
            }
            return false;
        });
    }

    // Associating a procedure pointer fixes what every later call through it
    // is compiled against, so the procedure has to have the interface the
    // pointer was declared with.
    void visit_Associate(const Associate_t &x) {
        BaseWalkVisitor<VerifyVisitor>::visit_Associate(x);
        if (!check_external || x.m_target == nullptr || x.m_value == nullptr) {
            return;
        }
        if (ASR::is_a<Var_t>(*x.m_target) &&
                ASRUtils::EXPR2VAR(x.m_target)->m_storage == storage_typeType::Association) {
            auto *variable = ASRUtils::EXPR2VAR(x.m_target);
            require_id(variable->m_parent_symtab == current_symtab &&
                    ASRUtils::association_value(*variable) == x.m_value,
                "asr.verify.association.binding",
                "A data association must be bound exactly once in its own construct");
            require_id(ASRUtils::types_equal(variable->m_type,
                    typed_expr_type(x.m_value), x.m_target, x.m_value),
                "asr.verify.association.type",
                "A data association must have the explicit type of its view");
            if (ASR::is_a<Cast_t>(*x.m_value)) {
                require_id(guarded_data_association(*variable,
                        *ASR::down_cast<Cast_t>(x.m_value)),
                    "asr.verify.association.guarded_type",
                    "A narrowed data association requires its matching nominal SELECT TYPE guard");
            } else {
                require_id(ASRUtils::association_variable(x.m_value) ||
                        guarded_upoly_data_association(*variable, x.m_value),
                    "asr.verify.association.source",
                    "A data association must preserve a captured or explicitly inspected view");
            }
            return;
        }
        ASR::ttype_t *target = typed_expr_type(x.m_target);
        ASR::ttype_t *value = typed_expr_type(x.m_value);
        if (target == nullptr || value == nullptr) return;
        // A target that is a section of a pointer gives the bounds of the
        // pointer, with the form recorded in `m_form` (F2018 10.2.2).
        bool pointer_section = false;
        if (ASR::is_a<ASR::ArraySection_t>(*x.m_target)) {
            ASR::ttype_t *pointer_type = typed_expr_type(
                ASR::down_cast<ASR::ArraySection_t>(x.m_target)->m_v);
            pointer_section = pointer_type != nullptr && ASRUtils::is_pointer(pointer_type);
        }
        require_with_loc_id(pointer_section ==
                (x.m_form != ASR::pointer_bounds_formType::NoPointerBounds),
            "asr.verify.associate.pointer_bounds_form",
            "Associate::m_form: an association has pointer bounds if and only "
            "if its target is a section of a pointer", x.base.base.loc);
        if (pointer_section) {
            // A bounds-spec gives only the lower bounds, the upper ones
            // follow from the data target; a bounds-remapping-list gives
            // both. Neither has a stride.
            bool bounds_spec = x.m_form == ASR::pointer_bounds_formType::PointerBoundsSpec;
            ASR::ArraySection_t *section = ASR::down_cast<ASR::ArraySection_t>(x.m_target);
            for (size_t i = 0; i < section->n_args; i++) {
                require_with_loc_id(section->m_args[i].m_left != nullptr &&
                        (section->m_args[i].m_right == nullptr) == bounds_spec &&
                        section->m_args[i].m_step == nullptr,
                    "asr.verify.associate.pointer_bounds_present",
                    "Associate::m_target: a pointer bounds-spec must give the "
                    "lower bound of every dimension and a bounds-remapping-list "
                    "the lower and the upper bound, and neither a stride",
                    x.base.base.loc);
                // F2018 R1035 and R1036
                ASR::expr_t *bounds[2] = {section->m_args[i].m_left,
                    section->m_args[i].m_right};
                for (ASR::expr_t *bound : bounds) {
                    ASR::ttype_t *bound_type = typed_expr_type(bound);
                    if (bound_type == nullptr) continue;
                    require_with_loc_id(!ASRUtils::is_array(bound_type) &&
                            ASRUtils::is_integer(*bound_type),
                        "asr.verify.associate.pointer_bounds_type",
                        "Associate::m_target: a pointer bound must be a "
                        "scalar integer expression", x.base.base.loc);
                }
            }
            require_with_loc_id(!ASR::is_a<ASR::PointerNullConstant_t>(*x.m_value),
                "asr.verify.associate.pointer_bounds_null_target",
                "Associate::m_value: the data target of a pointer with "
                "bounds cannot be null()", x.base.base.loc);
            size_t value_rank = ASRUtils::extract_n_dims_from_ttype(value);
            if (bounds_spec) {
                require_with_loc_id(value_rank == section->n_args,
                    "asr.verify.associate.pointer_bounds_spec_rank",
                    "Associate::m_value: the data target of a pointer "
                    "bounds-spec must have the rank of the pointer",
                    x.base.base.loc);
            } else {
                // Whether a data target of rank greater than one is simply
                // contiguous (F2018 10.2.2.3) is checked by the frontend.
                require_with_loc_id(value_rank >= 1,
                    "asr.verify.associate.pointer_bounds_remapping_target",
                    "Associate::m_value: the data target of a pointer "
                    "bounds-remapping-list must be an array", x.base.base.loc);
            }
            // The data target is an array with the physical type of the
            // section of the pointer (see make_Associate_t_util), so the
            // backend reads its address and shape from its descriptor.
            require_with_loc_id(ASRUtils::extract_physical_type(value) ==
                    ASR::array_physical_typeType::DescriptorArray,
                "asr.verify.associate.pointer_bounds_descriptor_target",
                "Associate::m_value: the data target of a pointer with "
                "bounds must be a descriptor array", x.base.base.loc);
        } else if (!ASR::is_a<ASR::PointerNullConstant_t>(*x.m_value) &&
                ASRUtils::is_array(target) && ASRUtils::is_array(value) &&
                !ASRUtils::is_assumed_rank_array(target) &&
                !ASRUtils::is_assumed_rank_array(value)) {
            require_with_loc_id(
                ASRUtils::extract_n_dims_from_ttype(target) ==
                    ASRUtils::extract_n_dims_from_ttype(value),
                "asr.verify.associate.rank_mismatch",
                "Associate: without pointer bounds remapping, array target "
                "and value must have the same rank",
                x.base.base.loc);
        }
        verify_procedure_interface(value, target,
            "Procedure pointer association", x.base.base.loc);
    }

    // A SELECT TYPE selector must be polymorphic, each TYPE IS / CLASS IS
    // guard must name a derived type compatible with the selector's declared
    // type, and more-specific CLASS IS guards must precede matching ancestors
    // (F2018 11.1.11.3).
    void visit_SelectType(const SelectType_t &x) {
        BaseWalkVisitor<VerifyVisitor>::visit_SelectType(x);
        if (!check_external || x.m_selector == nullptr) return;
        ASR::ttype_t *selector_type = typed_expr_type(x.m_selector);
        require_id(selector_type != nullptr &&
                ASRUtils::is_class_type(ASRUtils::extract_type(selector_type)),
            "asr.verify.select_type.polymorphic",
            "SELECT TYPE selector must be polymorphic");
        for (size_t i = 0; i < x.n_body; i++) {
            ASR::symbol_t *guard = nullptr;
            if (ASR::is_a<ASR::TypeStmtName_t>(*x.m_body[i])) {
                guard = ASR::down_cast<ASR::TypeStmtName_t>(x.m_body[i])->m_sym;
            } else if (ASR::is_a<ASR::ClassStmt_t>(*x.m_body[i])) {
                guard = ASR::down_cast<ASR::ClassStmt_t>(x.m_body[i])->m_sym;
            }
            if (guard == nullptr) continue;
            ASR::symbol_t *concrete = ASRUtils::symbol_get_past_external(guard);
            require_id(concrete != nullptr && ASR::is_a<ASR::Struct_t>(*concrete),
                "asr.verify.select_type.concrete_guard",
                "A type guard must name a derived type");
            require_id(
                dynamic_type_is_compatible(guard, x.m_selector),
                "asr.verify.select_type.guard_extends_selector",
                "The type guard '" +
                std::string(ASRUtils::symbol_name(guard)) +
                "' does not extend the declared type of the selector");
            if (ASR::is_a<ASR::ClassStmt_t>(*x.m_body[i])) {
                for (size_t j = i + 1; j < x.n_body; j++) {
                    if (!ASR::is_a<ASR::ClassStmt_t>(*x.m_body[j])) continue;
                    ASR::symbol_t *later = ASRUtils::symbol_get_past_external(
                        ASR::down_cast<ASR::ClassStmt_t>(x.m_body[j])->m_sym);
                    require_id(later == nullptr || !ASR::is_a<ASR::Struct_t>(*later) ||
                            !struct_is_or_extends(ASR::down_cast<ASR::Struct_t>(later),
                                ASR::down_cast<ASR::Struct_t>(concrete)),
                        "asr.verify.select_type.specificity",
                        "More-specific CLASS IS guards must precede matching ancestors");
                }
            }
        }
    }

    // The derived type of a value or variable designated by `e`, or nullptr
    // when it is not known from `e` alone.
    static ASR::Struct_t* designator_struct(ASR::expr_t *e) {
        while (e != nullptr) {
            if (ASR::is_a<ASR::ArrayItem_t>(*e)) {
                e = ASR::down_cast<ASR::ArrayItem_t>(e)->m_v;
            } else if (ASR::is_a<ASR::ArraySection_t>(*e)) {
                e = ASR::down_cast<ASR::ArraySection_t>(e)->m_v;
            } else if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*e)) {
                e = ASR::down_cast<ASR::ArrayPhysicalCast_t>(e)->m_arg;
            } else {
                break;
            }
        }
        if (e != nullptr && ASR::is_a<ASR::StructConstructor_t>(*e)) {
            ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::StructConstructor_t>(e)->m_dt_sym);
            return (sym != nullptr && ASR::is_a<ASR::Struct_t>(*sym))
                ? ASR::down_cast<ASR::Struct_t>(sym) : nullptr;
        }
        return declared_struct(e);
    }

    // Intrinsic assignment copies a value of a derived type only into a
    // variable of the same type, unless the variable is polymorphic. A value
    // stored into a variable of another type is read with that type's
    // layout.
    void verify_struct_assignment(const Assignment_t &x,
            ASR::ttype_t *target_type, ASR::ttype_t *value_type) {
        ASR::ttype_t *value_elem = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable_pointer(value_type));
        ASR::ttype_t *target_elem = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable_pointer(target_type));
        if (!ASR::is_a<ASR::StructType_t>(*value_elem)
                || ASRUtils::is_class_type(value_elem)) {
            return;
        }
        if (!ASR::is_a<ASR::StructType_t>(*target_elem)) {
            require_with_loc_id(false,
                "asr.verify.assignment.struct_value_matches_target",
                "Assignment of a derived-type value to a target of type " +
                    ASRUtils::get_type_code(target_type),
                x.m_value->base.loc);
            return;
        }
        if (ASRUtils::is_class_type(target_elem)) {
            return;
        }
        ASR::Struct_t *target_struct = designator_struct(x.m_target);
        ASR::Struct_t *value_struct = designator_struct(x.m_value);
        if (target_struct == nullptr || value_struct == nullptr
                || target_struct == value_struct) {
            return;
        }
        // Two sequence or BIND(C) types of the same name and components are
        // the same type.
        bool same_type = std::string(target_struct->m_name) == value_struct->m_name
            && ASRUtils::is_derived_type_similar(target_struct, value_struct);
        require_with_loc_id(same_type,
            "asr.verify.assignment.struct_value_matches_target",
            "Assignment of a value of derived type '" +
                std::string(value_struct->m_name) +
                "' to a target of derived type '" +
                std::string(target_struct->m_name) + "'",
            x.m_value->base.loc);
    }

    void visit_Assignment(const Assignment_t& x) {
        ASR::expr_t* target = x.m_target;
        auto *association = ASRUtils::association_variable(target);
        require_id(!association || association->m_intent != intentType::In,
            "asr.verify.association.definable",
            "A read-only construct association cannot appear in a variable definition context");
        if( ASR::is_a<ASR::Var_t>(*target) ) {
            ASR::Var_t* target_Var = ASR::down_cast<ASR::Var_t>(target);
            bool is_target_const = false;
            ASR::ttype_t* target_type = nullptr;
            ASR::symbol_t* target_sym = ASRUtils::symbol_get_past_external(target_Var->m_v);
            if( target_sym && ASR::is_a<ASR::Variable_t>(*target_sym) ) {
                ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(target_sym);
                require(var->m_intent != ASR::intentType::In
                        || ASRUtils::is_pointer(var->m_type),
                    "Assignment target `"
                    + std::string(var->m_name) + "` with intent `IN` not allowed");
                target_type = var->m_type;
                is_target_const = var->m_storage == ASR::storage_typeType::Parameter;
            }
            if( is_target_const ) {
                std::string variable_name = ASRUtils::symbol_name(target_Var->m_v);
                require(const_assigned.find(std::make_pair(current_symtab->counter,
                    variable_name)) == const_assigned.end(),
                    "Assignment target with " + ASRUtils::type_to_str_python_expr(target_type, target)
                    + " cannot be re-assigned.");
                const_assigned.insert(std::make_pair(current_symtab->counter, variable_name));
            }
        }
        // A defined assignment is lowered to a call in `m_overloaded`, so its
        // target and value types are unrelated by design.
        ASR::ttype_t *assign_target_type = typed_expr_type(x.m_target);
        ASR::ttype_t *assign_value_type = typed_expr_type(x.m_value);
        if (!diagnostics.has_error() && x.m_overloaded == nullptr
                && assign_target_type && assign_value_type
                && !is_procedure_type(assign_target_type)
                && !is_procedure_type(assign_value_type)
                && !is_struct_like_type(assign_target_type)
                && !is_struct_like_type(assign_value_type)) {
            require_with_loc_id(
                ASRUtils::check_equal_type(
                    assign_target_type, assign_value_type,
                    type_context(x.m_target), type_context(x.m_value)),
                "asr.verify.assignment.value_type_matches_target",
                "Assignment value type " +
                    ASRUtils::get_type_code(assign_value_type) +
                    " does not match target type " +
                    ASRUtils::get_type_code(assign_target_type),
                x.m_value->base.loc);
        }
        // The types of a move assignment are checked with its operands below.
        if (check_external && !diagnostics.has_error() && x.m_overloaded == nullptr
                && !x.m_move_allocation
                && assign_target_type && assign_value_type) {
            verify_struct_assignment(x, assign_target_type, assign_value_type);
        }
        // it's possible that the target is an external symbol, and during
        // initial deserialization pass, so we don't do the below verification
        if ( check_external && x.m_realloc_lhs ) {
            ASR::expr_t* a_target = x.m_target;
            bool is_allocatable = ASRUtils::is_allocatable(a_target);
            if ( !is_allocatable && ASR::is_a<ASR::ArrayPhysicalCast_t>(*a_target) ) {
                is_allocatable = ASRUtils::is_allocatable(
                    ASRUtils::get_past_array_physical_cast(a_target));
            }
            if ( ASR::is_a<ASR::StructInstanceMember_t>(*a_target) ) {
                ASR::StructInstanceMember_t* a_target_struct = ASR::down_cast<ASR::StructInstanceMember_t>(a_target);
                is_allocatable |= ASRUtils::is_allocatable(a_target_struct->m_v);
            }
            require_id(is_allocatable,
                "asr.verify.assignment.realloc_lhs_requires_allocatable",
                "Reallocation of non allocatable variable is not allowed");
        }
        require_id(!x.m_new_target || (!x.m_move_allocation &&
                x.m_overloaded == nullptr),
            "asr.verify.assignment.new_target_is_copied",
            "An assignment that defines a new target copies the value: it "
            "is neither a move assignment nor a defined assignment");
        require_id(!x.m_new_allocation || (!x.m_new_target &&
                !x.m_move_allocation && x.m_overloaded == nullptr),
            "asr.verify.assignment.new_allocation_is_intrinsic",
            "An assignment to a target allocated for it is an intrinsic "
            "assignment: it is neither a move, a defined assignment, nor "
            "the definition of a new target");
        require_id(!x.m_new_allocation ||
                ASRUtils::is_allocatable(ASRUtils::expr_type(x.m_target)),
            "asr.verify.assignment.new_allocation_is_allocatable",
            "An assignment to a target allocated for it requires an "
            "allocatable target");
        if (x.m_move_allocation) {
            require_id(ASRUtils::is_move_allocation_pair(x.m_target, x.m_value),
                "asr.verify.assignment.move_allocatable_operands",
                "Move assignment target and value must both be allocatable "
                "arrays, or both be allocatable noncharacter scalars with a "
                "target type compatible with the value");
        }
        BaseWalkVisitor<VerifyVisitor>::visit_Assignment(x);
    }

    void visit_ReAlloc(const ReAlloc_t &x) {
        require_id(x.n_args == 1,
            "asr.verify.realloc.one_object",
            "ReAlloc must reallocate exactly one object");
        ASR::ttype_t* shape_differs_type = ASRUtils::expr_type(x.m_shape_differs);
        require_id(shape_differs_type != nullptr &&
                ASR::is_a<ASR::Logical_t>(*shape_differs_type),
            "asr.verify.realloc.shape_differs_type",
            "ReAlloc::m_shape_differs must be a scalar logical");
        BaseWalkVisitor<VerifyVisitor>::visit_ReAlloc(x);
    }

    void visit_StructMethodDeclaration(const StructMethodDeclaration_t &x) {
        require(x.m_name != nullptr,
            "The StructMethodDeclaration::m_name cannot be nullptr");
        require(x.m_proc != nullptr,
            "The StructMethodDeclaration::m_proc cannot be nullptr");
        require(x.m_proc_name != nullptr,
            "The StructMethodDeclaration::m_proc_name cannot be nullptr");

        SymbolTable *symtab = x.m_parent_symtab;
        require(symtab != nullptr,
            "StructMethodDeclaration::m_parent_symtab cannot be nullptr");
        require(symtab->get_symbol(std::string(x.m_name)) != nullptr,
            "StructMethodDeclaration '" + std::string(x.m_name) + "' not found in parent_symtab symbol table");
        symbol_t *symtab_sym = symtab->get_symbol(std::string(x.m_name));
        const symbol_t *current_sym = &x.base;
        require(symtab_sym == current_sym,
            "StructMethodDeclaration's parent symbol table does not point to it");
        require(id_symtab_map.find(symtab->counter) != id_symtab_map.end(),
            "StructMethodDeclaration::m_parent_symtab must be present in the ASR ("
                + std::string(x.m_name) + ")");

        // A binding names a procedure. It may name it through an
        // ExternalSymbol, and a generic binding names a GenericProcedure
        // whose specifics carry the signatures, so only a Function has an
        // argument list to look at here.
        ASR::symbol_t *proc_sym = check_external
            ? ASRUtils::symbol_get_past_external(x.m_proc) : x.m_proc;
        require_id(proc_sym != nullptr &&
                (ASR::is_a<ASR::Function_t>(*proc_sym) ||
                 ASR::is_a<ASR::GenericProcedure_t>(*proc_sym) ||
                 ASR::is_a<ASR::StructMethodDeclaration_t>(*proc_sym) ||
                 ASR::is_a<ASR::ExternalSymbol_t>(*proc_sym)),
            "asr.verify.struct_method.proc_is_procedure",
            "StructMethodDeclaration::m_proc of '" + std::string(x.m_name) +
            "' must be a procedure, not " +
            ASRUtils::symbol_type_name(*x.m_proc));
        if (!ASR::is_a<ASR::Function_t>(*proc_sym)) {
            return;
        }
        ASR::Function_t* x_m_proc = ASR::down_cast<ASR::Function_t>(proc_sym);
        if( x.m_self_argument ) {
            bool arg_found = false;
            std::string self_arg_name = std::string(x.m_self_argument);
            for( size_t i = 0; i < x_m_proc->n_args; i++ ) {
                std::string arg_name = std::string(ASRUtils::symbol_name(
                    ASR::down_cast<ASR::Var_t>(x_m_proc->m_args[i])->m_v));
                if( self_arg_name == arg_name ) {
                    arg_found = true;
                    break ;
                }
            }
            require(arg_found, self_arg_name + " must be present in " +
                    std::string(x.m_name) + " procedures.");
        }
        verify_binding_override(x, x_m_proc);
    }

    // Raises the mismatch `m` as a verifier error under `prefix`.
    void require_conforming(const ASRUtils::InterfaceMismatch &m,
            const std::string &prefix, const Location &loc) {
        require_with_loc_id(!m.mismatch, prefix + "." + m.code, m.message, loc);
    }

    void verify_binding_override(const StructMethodDeclaration_t &x,
            ASR::Function_t *proc) {
        if (!check_external) return;
        ASR::StructMethodDeclaration_t *base_decl =
            ASRUtils::overridden_binding(x);
        if (base_decl == nullptr) return;
        ASR::symbol_t *base_sym =
            ASRUtils::symbol_get_past_external(base_decl->m_proc);
        if (base_sym == nullptr || !ASR::is_a<ASR::Function_t>(*base_sym)) {
            return;
        }
        std::string what = "Type bound procedure '" + std::string(x.m_name) +
            "' overriding '" +
            std::string(ASR::down_cast<ASR::Function_t>(base_sym)->m_name) +
            "'";
        require_conforming(
            ASRUtils::binding_override_mismatch(x, proc, what, check_external),
            "asr.verify.binding_override", x.base.base.loc);
    }

    // A procedure's dummy variables and its result variable are declared by
    // the procedure itself. One that resolves in an enclosing scope instead
    // is a host variable the procedure would then write through as if it
    // owned it. A dummy procedure is exempt: it names the procedure symbol
    // itself, which lives where that procedure was declared.
    void require_own_symbol(ASR::expr_t *e, const std::string &owner,
            const std::string &what) {
        if (e == nullptr || !ASR::is_a<ASR::Var_t>(*e)) return;
        ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(e)->m_v;
        if (sym == nullptr || !ASR::is_a<ASR::Variable_t>(*sym)) return;
        require_with_loc_id(
            ASRUtils::symbol_parent_symtab(sym) == current_symtab,
            "asr.verify.function.argument_declared_locally",
            "The " + what + " of '" + owner + "', '" +
            std::string(ASRUtils::symbol_name(sym)) +
            "', is not declared in it",
            e->base.loc);
    }

    // An elemental procedure is defined on scalars and applied elementwise,
    // which is what lets a caller pass arrays of any shape to it. A dummy
    // argument that is itself an array leaves that rewrite with no shape to
    // agree on.
    void verify_elemental_arguments(const Function_t &x) {
        if (!ASRUtils::get_FunctionType(x)->m_elemental) return;
        for (size_t i = 0; i < x.n_args; i++) {
            ASR::ttype_t *type = typed_expr_type(x.m_args[i]);
            if (type == nullptr) continue;
            require_id(!ASRUtils::is_array(type),
                "asr.verify.function.elemental_arguments_scalar",
                "Elemental procedure '" + std::string(x.m_name) +
                "' declares argument " + std::to_string(i + 1) +
                " as an array");
        }
    }

    static ASR::memory_spaceType array_memory_space(ASR::ttype_t *type) {
        ASR::ttype_t *base =
            ASRUtils::type_get_past_allocatable_pointer(type);
        if (ASR::is_a<ASR::Array_t>(*base)) {
            return ASR::down_cast<ASR::Array_t>(base)->m_memory_space;
        }
        return ASR::memory_spaceType::Global;
    }

    // Whether a scope belongs to code the host runs, which has one flat
    // memory and so knows only the Global space. Everything device_partition
    // did not take is host code, the clones the memory space pass makes for
    // the device included.
    static bool is_host_only_scope(SymbolTable *symtab) {
        while (symtab) {
            ASR::asr_t *owner = symtab->asr_owner;
            if (owner && ASR::is_a<ASR::symbol_t>(*owner)) {
                ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>(owner);
                if (ASRUtils::runs_on_device(sym)) return false;
            }
            symtab = symtab->parent;
        }
        return true;
    }

    // The memory space of an array is part of a routine's interface, so the
    // signature and the dummy it describes have to name the same one. A code
    // generator that qualifies a parameter from one and indexes it from the
    // other would otherwise read the wrong memory.
    void verify_argument_memory_spaces(const Function_t &x) {
        ASR::FunctionType_t *ftype = ASRUtils::get_FunctionType(x);
        for (size_t i = 0; i < x.n_args && i < ftype->n_arg_types; i++) {
            if (!ASR::is_a<ASR::Var_t>(*x.m_args[i])) continue;
            ASR::symbol_t *arg_sym =
                ASR::down_cast<ASR::Var_t>(x.m_args[i])->m_v;
            if (!arg_sym || !ASR::is_a<ASR::Variable_t>(*arg_sym)) continue;
            ASR::ttype_t *declared =
                ASR::down_cast<ASR::Variable_t>(arg_sym)->m_type;
            if (!declared || !ftype->m_arg_types[i]) continue;
            if (!ASRUtils::is_array(declared) ||
                    !ASRUtils::is_array(ftype->m_arg_types[i])) {
                continue;
            }
            require(array_memory_space(declared)
                        == array_memory_space(ftype->m_arg_types[i]),
                "Argument " + std::to_string(i + 1) + " of `"
                    + std::string(x.m_name) + "` is declared in a different "
                    "memory space than its signature gives it");
        }
    }

    // An assumed-length or deferred-length character scalar dummy, or an
    // assumed-length explicit-shape or assumed-size character array dummy,
    // of a BIND(C) procedure is passed as a C descriptor, which carries its
    // length, so its characters are not plain C characters of length 1.
    void verify_bindc_string_descriptor_dummies(const Function_t &x) {
        ASR::FunctionType_t *ftype = ASRUtils::get_FunctionType(x);
        for (size_t i = 0; i < x.n_args; i++) {
            if (!ASR::is_a<ASR::Var_t>(*x.m_args[i])) continue;
            ASR::symbol_t *arg_sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(x.m_args[i])->m_v);
            if (!arg_sym) {
                require(!check_external,
                    "Argument " + std::to_string(i + 1) + " of `"
                        + std::string(x.m_name)
                        + "` references an unresolved external symbol");
                continue;
            }
            if (!ASR::is_a<ASR::Variable_t>(*arg_sym)) continue;
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(arg_sym);
            if (!ASRUtils::is_bindc_string_dummy_with_descriptor(*ftype, *v)) {
                continue;
            }
            require_with_loc(ASRUtils::get_string_type(v->m_type)
                    ->m_physical_type == ASR::DescriptorString,
                "Assumed-length or deferred-length character dummy `" +
                std::string(v->m_name) +
                "` of bind(c) procedure `" + std::string(x.m_name) +
                "` must have string physical type \"DescriptorString\"",
                x.m_args[i]->base.loc);
        }
    }

    // The number of character dummies of `fn` that are passed with a hidden
    // length (ASRUtils::is_string_dummy_with_hidden_length). Their hidden
    // lengths are its last that many dummies.
    static size_t count_hidden_string_lengths(const Function_t &fn) {
        size_t n = 0;
        for (size_t i = 0; i < fn.n_args; i++) {
            if (ASRUtils::is_string_dummy_with_hidden_length(fn, fn.m_args[i])) {
                n++;
            }
        }
        return n;
    }

    // A template is only compiled once it is instantiated, and the
    // string_length_arguments pass leaves it alone.
    static bool is_in_template(SymbolTable *symtab) {
        for (; symtab != nullptr; symtab = symtab->parent) {
            ASR::asr_t *owner = symtab->asr_owner;
            if (owner && ASR::is_a<ASR::symbol_t>(*owner) &&
                    (ASR::is_a<ASR::Template_t>(*ASR::down_cast<ASR::symbol_t>(owner)) ||
                     ASR::is_a<ASR::Requirement_t>(*ASR::down_cast<ASR::symbol_t>(owner)))) {
                return true;
            }
        }
        return false;
    }

    static bool is_hidden_string_length_type(ASR::ttype_t *t) {
        return t != nullptr && ASR::is_a<ASR::Integer_t>(*t) &&
            ASR::down_cast<ASR::Integer_t>(t)->m_kind == 8;
    }

    // After the string_length_arguments pass, each character dummy passed
    // with a hidden length has it: the n-th one, in the order of the
    // dummies, is the n-th of the `integer(8), value, intent(in)` dummies
    // that end the argument list.
    void verify_hidden_string_lengths(const Function_t &x) {
        size_t n_hidden = count_hidden_string_lengths(x);
        if (n_hidden == 0 || is_in_template(x.m_symtab)) return;
        std::string func_name = x.m_name;
        require_id(x.n_args >= 2 * n_hidden,
            "asr.verify.function.hidden_string_length_missing",
            "Function '" + func_name + "' has " + std::to_string(n_hidden) +
            " character dummies passed with a hidden length, but not as many "
            "hidden length dummies");
        size_t first_hidden = x.n_args - n_hidden;
        size_t j = first_hidden;
        for (size_t i = 0; i < x.n_args; i++) {
            if (!ASRUtils::is_string_dummy_with_hidden_length(x, x.m_args[i])) {
                continue;
            }
            require_id(i < first_hidden,
                "asr.verify.function.hidden_string_length_missing",
                "Function '" + func_name + "': the hidden length dummies "
                "must follow all character dummies");
            ASR::symbol_t *hidden = ASR::is_a<ASR::Var_t>(*x.m_args[j])
                ? ASR::down_cast<ASR::Var_t>(x.m_args[j])->m_v : nullptr;
            ASR::Variable_t *hidden_var = hidden && ASR::is_a<ASR::Variable_t>(*hidden)
                ? ASR::down_cast<ASR::Variable_t>(hidden) : nullptr;
            require_with_loc_id(hidden_var != nullptr &&
                    is_hidden_string_length_type(hidden_var->m_type) &&
                    hidden_var->m_value_attr &&
                    hidden_var->m_intent == ASR::intentType::In &&
                    hidden_var->m_presence == ASR::presenceType::Required,
                "asr.verify.function.hidden_string_length_missing",
                "Function '" + func_name + "': dummy " + std::to_string(j + 1) +
                " must be the hidden `integer(8), value, intent(in)` length of "
                "character dummy " + std::to_string(i + 1),
                x.m_args[i]->base.loc);
            ASR::String_t *str = ASRUtils::get_string_type(
                ASRUtils::expr_type(x.m_args[i]));
            require_with_loc_id(str->m_len_kind !=
                    ASR::string_length_kindType::AssumedLength,
                "asr.verify.function.hidden_string_length_missing",
                "Function '" + func_name + "': assumed-length character dummy " +
                std::to_string(i + 1) + " must take its length from its hidden "
                "length dummy",
                x.m_args[i]->base.loc);
            j++;
        }
    }

    // After the string_length_arguments pass, a call passes the hidden length
    // of each character argument that has one.
    template <typename T>
    void verify_hidden_string_length_actuals(const T &x) {
        ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_name);
        if (s && ASR::is_a<ASR::StructMethodDeclaration_t>(*s)) {
            s = ASR::down_cast<ASR::StructMethodDeclaration_t>(s)->m_proc;
        } else if (s && ASR::is_a<ASR::Variable_t>(*s)) {
            s = ASR::down_cast<ASR::Variable_t>(s)->m_type_declaration;
        }
        if (s) s = ASRUtils::symbol_get_past_external(s);
        if (s == nullptr || !ASR::is_a<ASR::Function_t>(*s)) return;
        ASR::Function_t *fn = ASR::down_cast<ASR::Function_t>(s);
        size_t n_hidden = count_hidden_string_lengths(*fn);
        if (n_hidden == 0 || is_in_template(current_symtab)) return;
        require_id(x.n_args == fn->n_args,
            "asr.verify.call.hidden_string_length_missing",
            "Call to '" + std::string(fn->m_name) + "' must pass the hidden "
            "length of each of its " + std::to_string(n_hidden) +
            " character arguments");
        for (size_t i = fn->n_args - n_hidden; i < x.n_args; i++) {
            require_with_loc_id(x.m_args[i].m_value != nullptr &&
                    is_hidden_string_length_type(
                        ASRUtils::expr_type(x.m_args[i].m_value)),
                "asr.verify.call.hidden_string_length_missing",
                "Call to '" + std::string(fn->m_name) + "': argument " +
                std::to_string(i + 1) + " must be the `integer(8)` length of "
                "a character argument",
                x.m_args[i].loc);
        }
    }

    static bool is_symtab_inside(const SymbolTable *st,
            const SymbolTable *root) {
        while (st != nullptr) {
            if (st == root) return true;
            st = st->parent;
        }
        return false;
    }

    static bool is_mutable_nonlocal(const ASR::Variable_t *v,
            const SymbolTable *fn_symtab) {
        if (v->m_storage == ASR::storage_typeType::Parameter) {
            return false;
        }
        return !is_symtab_inside(v->m_parent_symtab, fn_symtab) ||
            v->m_storage == ASR::storage_typeType::Save ||
            v->m_storage == ASR::storage_typeType::Threadprivate ||
            v->m_common_block != nullptr;
    }

    static const ASR::Var_t *unwrap_assignment_root_var(const ASR::expr_t *e) {
        while (e != nullptr) {
            switch (e->type) {
                case ASR::exprType::Var:
                    return ASR::down_cast<ASR::Var_t>(e);
                case ASR::exprType::ArrayItem:
                    e = ASR::down_cast<ASR::ArrayItem_t>(e)->m_v;
                    break;
                case ASR::exprType::ArraySection:
                    e = ASR::down_cast<ASR::ArraySection_t>(e)->m_v;
                    break;
                case ASR::exprType::ArrayPhysicalCast:
                    e = ASR::down_cast<ASR::ArrayPhysicalCast_t>(e)->m_arg;
                    break;
                case ASR::exprType::BufferCast:
                    e = ASR::down_cast<ASR::BufferCast_t>(e)->m_arg;
                    break;
                case ASR::exprType::StructInstanceMember:
                    e = ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_v;
                    break;
                case ASR::exprType::UnionInstanceMember:
                    e = ASR::down_cast<ASR::UnionInstanceMember_t>(e)->m_v;
                    break;
                case ASR::exprType::StringSection:
                    e = ASR::down_cast<ASR::StringSection_t>(e)->m_arg;
                    break;
                case ASR::exprType::StringItem:
                    e = ASR::down_cast<ASR::StringItem_t>(e)->m_arg;
                    break;
                case ASR::exprType::ComplexRe:
                    e = ASR::down_cast<ASR::ComplexRe_t>(e)->m_arg;
                    break;
                case ASR::exprType::ComplexIm:
                    e = ASR::down_cast<ASR::ComplexIm_t>(e)->m_arg;
                    break;
                default:
                    return nullptr;
            }
        }
        return nullptr;
    }

    void verify_purity_symtab(const SymbolTable *st, const std::string &func_name) {
        if (st == nullptr) return;
        for (auto &item : st->get_scope()) {
            if (ASR::is_a<ASR::Variable_t>(*item.second)) {
                ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(item.second);
                require_with_loc_id(
                    v->m_storage != ASR::storage_typeType::Save &&
                    v->m_storage != ASR::storage_typeType::Threadprivate &&
                    v->m_common_block == nullptr,
                    "asr.verify.function.purity_persistent_var",
                    "Function '" + func_name + "' marked deterministic or "
                    "side_effect_free cannot contain SAVE, THREADPRIVATE, or "
                    "COMMON variable '" + std::string(v->m_name) + "'",
                    v->base.base.loc);
            } else if (ASR::is_a<ASR::Block_t>(*item.second)) {
                verify_purity_symtab(
                    ASR::down_cast<ASR::Block_t>(item.second)->m_symtab,
                    func_name);
            } else if (ASR::is_a<ASR::AssociateBlock_t>(*item.second)) {
                verify_purity_symtab(
                    ASR::down_cast<ASR::AssociateBlock_t>(item.second)->m_symtab,
                    func_name);
            }
        }
    }

    void verify_purity_flags(const Function_t &x) {
        if (!x.m_deterministic && !x.m_side_effect_free) return;
        if (ASRUtils::is_defined_elsewhere(x) || x.n_body == 0) return;
        if (is_in_template(x.m_symtab)) return;
        ASR::FunctionType_t *ftype = ASRUtils::get_FunctionType(x);
        if (ftype->m_deftype != ASR::deftypeType::Implementation ||
                ftype->m_abi != ASR::abiType::Source) {
            return;
        }
        std::string func_name = x.m_name;
        verify_purity_symtab(x.m_symtab, func_name);

        struct PurityVerifier : ASRUtils::BlockBodyWalkVisitor<PurityVerifier> {
            VerifyVisitor &verifier;
            const Function_t &fn;
            std::string func_name;
            PurityVerifier(VerifyVisitor &v, const Function_t &f)
                : verifier(v), fn(f), func_name(f.m_name) {}

            void fail_stmt(const Location &loc, const char *kind) {
                ASRUtils::require_impl(false,
                    "asr.verify.function.purity_forbidden_stmt",
                    "Function '" + func_name + "' marked deterministic or "
                    "side_effect_free cannot contain " + std::string(kind),
                    loc, verifier.diagnostics);
            }

            void visit_Print(const ASR::Print_t &s) { fail_stmt(s.base.base.loc, "Print"); }
            void visit_FileOpen(const ASR::FileOpen_t &s) { fail_stmt(s.base.base.loc, "FileOpen"); }
            void visit_FileClose(const ASR::FileClose_t &s) { fail_stmt(s.base.base.loc, "FileClose"); }
            void visit_FileRead(const ASR::FileRead_t &s) { fail_stmt(s.base.base.loc, "FileRead"); }
            void visit_FileReadItem(const ASR::FileReadItem_t &s) { fail_stmt(s.base.base.loc, "FileReadItem"); }
            void visit_FileWrite(const ASR::FileWrite_t &s) { fail_stmt(s.base.base.loc, "FileWrite"); }
            void visit_FileBackspace(const ASR::FileBackspace_t &s) { fail_stmt(s.base.base.loc, "FileBackspace"); }
            void visit_FileRewind(const ASR::FileRewind_t &s) { fail_stmt(s.base.base.loc, "FileRewind"); }
            void visit_FileEndfile(const ASR::FileEndfile_t &s) { fail_stmt(s.base.base.loc, "FileEndfile"); }
            void visit_FileInquire(const ASR::FileInquire_t &s) { fail_stmt(s.base.base.loc, "FileInquire"); }
            void visit_Flush(const ASR::Flush_t &s) { fail_stmt(s.base.base.loc, "Flush"); }
            void visit_Stop(const ASR::Stop_t &s) { fail_stmt(s.base.base.loc, "Stop"); }

            void visit_ArraySize(const ASR::ArraySize_t &s) {
                if (s.m_value != nullptr) return;
                BlockBodyWalkVisitor::visit_ArraySize(s);
            }
            void visit_ArrayBound(const ASR::ArrayBound_t &s) {
                if (s.m_value != nullptr) return;
                BlockBodyWalkVisitor::visit_ArrayBound(s);
            }
            void visit_StringLen(const ASR::StringLen_t &s) {
                if (s.m_value != nullptr) return;
                BlockBodyWalkVisitor::visit_StringLen(s);
            }

            void visit_Var(const ASR::Var_t &s) {
                if (!fn.m_deterministic) return;
                ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(s.m_v);
                if (sym && ASR::is_a<ASR::Variable_t>(*sym)) {
                    ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
                    if (is_mutable_nonlocal(v, fn.m_symtab)) {
                        ASRUtils::require_impl(false,
                            "asr.verify.function.deterministic_nonlocal_var",
                            "Function '" + func_name + "' marked deterministic "
                            "cannot reference mutable non-local variable '" +
                            std::string(v->m_name) + "'",
                            s.base.base.loc, verifier.diagnostics);
                    }
                }
            }

            void visit_Assignment(const ASR::Assignment_t &s) {
                if (fn.m_side_effect_free) {
                    if (const ASR::Var_t *rv = unwrap_assignment_root_var(s.m_target)) {
                        ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(rv->m_v);
                        if (sym && ASR::is_a<ASR::Variable_t>(*sym)) {
                            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
                            if (is_mutable_nonlocal(v, fn.m_symtab)) {
                                ASRUtils::require_impl(false,
                                    "asr.verify.function.side_effect_free_nonlocal_write",
                                    "Function '" + func_name + "' marked side_effect_free "
                                    "cannot assign to mutable non-local variable '" +
                                    std::string(v->m_name) + "'",
                                    s.base.base.loc, verifier.diagnostics);
                            }
                        }
                    }
                }
                BlockBodyWalkVisitor::visit_Assignment(s);
            }
        };

        PurityVerifier pv(*this, x);
        for (size_t i = 0; i < x.n_body; i++) {
            pv.visit_stmt(*x.m_body[i]);
        }
    }

    void visit_Function(const Function_t &x) {
        bool check_intrinsic_function_copy = check_intrinsic_function;
        bool skip_body = skip_bodies_defined_elsewhere
                && ASRUtils::is_defined_elsewhere(x);
        if (skip_body) {
            check_intrinsic_function = false;
        }
        std::vector<std::string> function_dependencies_copy = function_dependencies;
        function_dependencies.clear();
        function_dependencies.reserve(x.n_dependencies);
        SymbolTable *parent_symtab = current_symtab;
        current_symtab = x.m_symtab;
        require(x.m_symtab != nullptr,
            "The Function::m_symtab cannot be nullptr");
        require(x.m_symtab->parent == parent_symtab,
            "The Function::m_symtab->parent is not the right parent");
        require(x.m_symtab->asr_owner == (ASR::asr_t*)&x,
            "The X::m_symtab::asr_owner must point to X");
        require(id_symtab_map.find(x.m_symtab->counter) == id_symtab_map.end(),
            "Function::m_symtab->counter must be unique");
        require(ASRUtils::symbol_symtab(down_cast<symbol_t>(current_symtab->asr_owner)) == current_symtab,
            "The asr_owner invariant failed");
        require(x.m_name, "Function name is required");
        std::string func_name = x.m_name;
        require(x.m_function_signature,
                    "Type signature is required for `" + func_name + "`");
        id_symtab_map[x.m_symtab->counter] = x.m_symtab;
        if (!skip_body) {
            for (auto &a : x.m_symtab->get_scope()) {
                LCOMPILERS_ASSERT(a.second);
                this->visit_symbol(*a.second);
            }
        }
        visit_ttype(*x.m_function_signature);
        for (size_t i=0; i<x.n_args; i++) {
            LCOMPILERS_ASSERT(x.m_args[i]);
            require_own_symbol(x.m_args[i], func_name,
                "dummy argument " + std::to_string(i + 1));
            if (skip_body && ASR::is_a<ASR::Var_t>(*x.m_args[i])) {
                ASR::symbol_t *arg_sym = ASR::down_cast<ASR::Var_t>(x.m_args[i])->m_v;
                if (arg_sym != nullptr && ASRUtils::symbol_parent_symtab(arg_sym) == current_symtab) {
                    this->visit_symbol(*arg_sym);
                }
            }
            visit_expr(*x.m_args[i]);
        }
        if (!skip_body) {
            for (size_t i=0; i<x.n_body; i++) {
                LCOMPILERS_ASSERT(x.m_body[i]);
                visit_stmt(*x.m_body[i]);
            }
        }
        if (x.m_return_var) {
            require_own_symbol(x.m_return_var, func_name, "result variable");
            if (skip_body && ASR::is_a<ASR::Var_t>(*x.m_return_var)) {
                ASR::symbol_t *ret_sym = ASR::down_cast<ASR::Var_t>(x.m_return_var)->m_v;
                if (ret_sym != nullptr && ASRUtils::symbol_parent_symtab(ret_sym) == current_symtab) {
                    this->visit_symbol(*ret_sym);
                }
            }
            visit_expr(*x.m_return_var);
        }
        // A function has a result variable, which code generators lower its
        // result from, so that it agrees with its procedure type.
        require(ASR::is_a<ASR::FunctionType_t>(*x.m_function_signature) && (
                (ASR::down_cast<ASR::FunctionType_t>(x.m_function_signature)
                    ->m_return_var_type == nullptr) == (x.m_return_var == nullptr)),
            "The function '" + func_name + "' must have a result variable "
            "exactly when its type has a result type");

        verify_unique_dependencies(x.m_dependencies, x.n_dependencies,
                                   x.m_name, x.base.base.loc);
        verify_elemental_arguments(x);
        verify_argument_memory_spaces(x);
        verify_bindc_string_descriptor_dummies(x);
        if (!skip_body) {
            verify_frames_bound(x.m_symtab, x.m_body, x.n_body);
            verify_purity_flags(x);
        }
        if (check_string_length_arguments) verify_hidden_string_lengths(x);
        if (x.m_gpu) verify_gpu_kernel_layout(x);
        require_id(!x.m_interface_body
                || ASRUtils::get_FunctionType(x)->m_deftype
                        == ASR::deftypeType::Interface,
            "asr.verify.function.interface_body_is_interface",
            "the interface body facts of function '" + std::string(x.m_name)
            + "' require an interface");

        // Get the x parent symtab.
        SymbolTable *x_parent_symtab = x.m_symtab->parent;

        // Dependencies of the function should be from function's parent symbol table.
        for( size_t i = 0; i < x.n_dependencies; i++ ) {
            std::string found_dep = x.m_dependencies[i];

            // Get the symbol of the found_dep.
            ASR::symbol_t* dep_sym = x_parent_symtab->resolve_symbol(found_dep);

            require(dep_sym != nullptr,
                            "Dependency " + found_dep +  " is inside symbol table " + std::string(x.m_name));
        }
        if (!skip_body) {
            // Check if there are unnecessary dependencies
            // present in the dependency list of the function
            for( size_t i = 0; i < x.n_dependencies; i++ ) {
                std::string found_dep = x.m_dependencies[i];
                require(std::find(function_dependencies.begin(), function_dependencies.end(), found_dep) != function_dependencies.end(),
                        "Function " + std::string(x.m_name) + " doesn't depend on " + found_dep +
                        " but is found in its dependency list.");
            }

            // Check if all the dependencies found are
            // present in the dependency list of the function
            for( auto& found_dep: function_dependencies ) {
                require(present(x.m_dependencies, x.n_dependencies, found_dep),
                        "Function " + std::string(x.m_name) + " depends on " + found_dep +
                        " but isn't found in its dependency list.");
            }
        }

        ASR::FunctionType_t *function_type =
            ASRUtils::get_FunctionType(x);
        require(function_type->n_arg_types == x.n_args,
            "Number of argument types in FunctionType must be exactly same as "
            "number of arguments in the function");
        if (ASRUtils::is_bare_implicit_interface(x)) {
            require_id(x.n_args == 0,
                "asr.verify.function.implicit_interface_has_no_args",
                "Function '" + func_name + "' has deftype ImplicitInterface, "
                "so it must have no dummy arguments");
            require_id(x.n_body == 0,
                "asr.verify.function.implicit_interface_has_no_body",
                "Function '" + func_name + "' has deftype ImplicitInterface, "
                "so it must have no body");
            require_id(function_type->m_abi == ASR::abiType::Source
                    || function_type->m_abi == ASR::abiType::ExternalUndefined,
                "asr.verify.function.implicit_interface_is_source",
                "Function '" + func_name + "' has deftype ImplicitInterface, "
                "so its abi must be Source or ExternalUndefined");
        }
        if (!diagnostics.has_error()) {
            for (size_t i = 0; i < x.n_args; i++) {
                ASR::ttype_t *argument_type =
                    typed_expr_type(x.m_args[i]);
                if (argument_type == nullptr
                        || is_procedure_type(argument_type)
                        || is_procedure_type(
                            function_type->m_arg_types[i])
                        || is_struct_like_type(argument_type)
                        || is_struct_like_type(
                            function_type->m_arg_types[i])) {
                    continue;
                }
                require_with_loc_id(
                    ASRUtils::check_equal_type(
                        function_type->m_arg_types[i], argument_type,
                        nullptr, type_context(x.m_args[i])),
                    "asr.verify.function.argument_type_matches_signature",
                    "Function argument type " +
                        ASRUtils::get_type_code(argument_type) +
                        " does not match signature type " +
                        ASRUtils::get_type_code(
                            function_type->m_arg_types[i]),
                    x.m_args[i]->base.loc);
            }

            // An implicit interface is synthesised from a bare `external`
            // declaration, so its signature carries an assumed return type
            // that no return variable corresponds to.
            bool is_implementation = function_type->m_deftype
                == ASR::deftypeType::Implementation;
            bool signature_has_return =
                function_type->m_return_var_type != nullptr;
            bool function_has_return = x.m_return_var != nullptr;
            if (is_implementation) {
                require_id(
                    signature_has_return == function_has_return,
                    "asr.verify.function.return_presence_matches_signature",
                    "Function return variable presence does not match "
                    "signature");
            }
            ASR::ttype_t *return_type =
                signature_has_return
                    ? typed_expr_type(x.m_return_var) : nullptr;
            if (return_type && !is_procedure_type(return_type)
                    && !is_procedure_type(
                        function_type->m_return_var_type)
                    && !is_struct_like_type(return_type)
                    && !is_struct_like_type(
                        function_type->m_return_var_type)) {
                require_with_loc_id(
                    ASRUtils::check_equal_type(
                        function_type->m_return_var_type, return_type,
                        nullptr, type_context(x.m_return_var)),
                    "asr.verify.function.return_type_matches_signature",
                    "Function return type " +
                        ASRUtils::get_type_code(return_type) +
                        " does not match signature type " +
                        ASRUtils::get_type_code(
                            function_type->m_return_var_type),
                    x.m_return_var->base.loc);
            }
        }

        visit_ttype(*x.m_function_signature);
        current_symtab = parent_symtab;
        function_dependencies = function_dependencies_copy;
        check_intrinsic_function = check_intrinsic_function_copy;
    }

    template <typename T>
    void visit_UserDefinedType(const T &x) {
        SymbolTable *parent_symtab = current_symtab;
        current_symtab = x.m_symtab;
        require(x.m_name != nullptr,
            "The Struct::m_name cannot be nullptr");
        require(x.m_symtab != nullptr,
            "The Struct::m_symtab cannot be nullptr");
        require(x.m_symtab->parent == parent_symtab,
            "The Struct::m_symtab->parent is not the right parent");
        require(x.m_symtab->asr_owner == (ASR::asr_t*)&x,
            "The X::m_symtab::asr_owner must point to X");
        require(id_symtab_map.find(x.m_symtab->counter) == id_symtab_map.end(),
            "Struct::m_symtab->counter must be unique");
        require(ASRUtils::symbol_symtab(down_cast<symbol_t>(current_symtab->asr_owner)) == current_symtab,
            "The asr_owner invariant failed");
        id_symtab_map[x.m_symtab->counter] = x.m_symtab;
        // A member name is how the rest of the compiler finds the member's
        // declaration, and every lookup of one that is not there has to
        // invent an answer.
        for (size_t i = 0; i < x.n_members; i++) {
            require_id(x.m_symtab->get_symbol(std::string(x.m_members[i]))
                    != nullptr,
                "asr.verify.user_defined_type.member_is_declared",
                "'" + std::string(x.m_name) + "' lists the member '" +
                std::string(x.m_members[i]) + "', which it does not declare");
        }
        std::vector<std::string> struct_dependencies;
        for (auto &a : x.m_symtab->get_scope()) {
            this->visit_symbol(*a.second);
            if( ASR::is_a<ASR::StructMethodDeclaration_t>(*a.second) ||
                ASR::is_a<ASR::GenericProcedure_t>(*a.second) ||
                ASR::is_a<ASR::Struct_t>(*a.second) ||
                ASR::is_a<ASR::Union_t>(*a.second) ||
                ASR::is_a<ASR::ExternalSymbol_t>(*a.second) ||
                ASR::is_a<ASR::CustomOperator_t>(*a.second) ) {
                continue ;
            }
            if ( ASR::is_a<ASR::Variable_t>(*a.second) ) {
                ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(a.second);
                if ( var->m_type_declaration ) {
                    struct_dependencies.push_back(
                        std::string(ASRUtils::symbol_name(var->m_type_declaration)));
                }
            }
            // TODO: Uncomment the following line
            // ASR::ttype_t* var_type = ASRUtils::extract_type(ASRUtils::symbol_type(a.second));
            ASR::ttype_t* var_type = ASRUtils::type_get_past_pointer(ASRUtils::symbol_type(a.second));
            char* aggregate_type_name = nullptr;
            ASR::symbol_t* sym = nullptr;
            if( ASR::is_a<ASR::EnumType_t>(*var_type) ) {
                sym = ASR::down_cast<ASR::EnumType_t>(var_type)->m_enum_type;
                aggregate_type_name = ASRUtils::symbol_name(sym);
            }
            if( aggregate_type_name && ASRUtils::symbol_parent_symtab(sym) != current_symtab ) {
                struct_dependencies.push_back(std::string(aggregate_type_name));
                require(present(x.m_dependencies, x.n_dependencies, std::string(aggregate_type_name)),
                    std::string(x.m_name) + " depends on " + std::string(aggregate_type_name)
                    + " but it isn't found in its dependency list.");
            }
        }
        for( size_t i = 0; i < x.n_dependencies; i++ ) {
            require(std::find(struct_dependencies.begin(), struct_dependencies.end(),
                    std::string(x.m_dependencies[i])) != struct_dependencies.end(),
                std::string(x.m_dependencies[i]) + " is not a dependency of " + std::string(x.m_name)
                + " but it is present in its dependency list.");
        }

        verify_unique_dependencies(x.m_dependencies, x.n_dependencies,
                                   x.m_name, x.base.base.loc);
        current_symtab = parent_symtab;
    }

    // `class(*)`, and the assumed-type temporaries the array passes build
    // from it, resolve to a type that is polymorphic by construction.
    static bool declares_unlimited_polymorphic(ASR::Struct_t *s) {
        if (s->m_struct_signature == nullptr) return false;
        if (!ASR::is_a<ASR::StructType_t>(*s->m_struct_signature)) return false;
        return ASR::down_cast<ASR::StructType_t>(
            s->m_struct_signature)->m_is_unlimited_polymorphic;
    }

    // A final subroutine is called by the compiler, never by the program, so
    // there is no call site to check it against. It takes exactly one
    // argument, the entity being finalized, and returns nothing.
    void verify_final_procedures(const Struct_t &x) {
        if (!check_external || x.m_symtab->parent == nullptr) return;
        for (size_t i = 0; i < x.n_member_functions; i++) {
            ASR::symbol_t *sym =
                x.m_symtab->parent->resolve_symbol(x.m_member_functions[i]);
            if (sym == nullptr) continue;
            sym = ASRUtils::symbol_get_past_external(sym);
            if (sym == nullptr || !ASR::is_a<ASR::Function_t>(*sym)) continue;
            ASR::Function_t *final_proc = ASR::down_cast<ASR::Function_t>(sym);
            std::string which = "Final procedure '" +
                std::string(x.m_member_functions[i]) + "' of '" +
                std::string(x.m_name) + "'";
            require_id(final_proc->m_return_var == nullptr,
                "asr.verify.struct.final_procedure_signature",
                which + " must be a subroutine");
            require_id(final_proc->n_args == 1,
                "asr.verify.struct.final_procedure_signature",
                which + " must take exactly one argument, not " +
                std::to_string(final_proc->n_args));
        }
    }

    // A deferred binding promises that every concrete type in the hierarchy
    // supplies a body for it. A type that is not abstract and never overrides
    // one leaves the dispatch table with a hole nothing fills, which is a
    // call through a null slot rather than a diagnostic.
    void verify_deferred_bindings(const Struct_t &x) {
        if (!check_external || x.m_is_abstract) return;
        ASR::Struct_t *type = const_cast<ASR::Struct_t*>(&x);
        std::set<const ASR::Struct_t*> seen;
        const ASR::Struct_t *s = &x;
        while (s != nullptr) {
            if (!seen.insert(s).second) return;
            for (auto &item : s->m_symtab->get_scope()) {
                if (!ASR::is_a<ASR::StructMethodDeclaration_t>(*item.second)) {
                    continue;
                }
                ASR::StructMethodDeclaration_t *binding =
                    ASR::down_cast<ASR::StructMethodDeclaration_t>(
                        item.second);
                if (!binding->m_is_deferred) continue;
                // The binding in effect for `x` is the nearest one that is or
                // overrides this deferred binding; a binding that only shares
                // its name overrides nothing.
                ASR::StructMethodDeclaration_t *in_effect =
                    ASRUtils::type_bound_specific_binding(item.second, type);
                require_id(in_effect != nullptr && !in_effect->m_is_deferred,
                    "asr.verify.struct.deferred_binding_overridden",
                    "'" + std::string(x.m_name) + "' is not abstract but "
                    "does not override the deferred type bound procedure '" +
                    item.first + "'");
            }
            ASR::symbol_t *parent = s->m_parent == nullptr ? nullptr
                : ASRUtils::symbol_get_past_external(s->m_parent);
            s = (parent != nullptr && ASR::is_a<ASR::Struct_t>(*parent))
                ? ASR::down_cast<ASR::Struct_t>(parent) : nullptr;
        }
    }

    // A derived type extends another derived type and nothing else. Every
    // member lookup, every dispatch and every layout decision walks this
    // chain, so a parent that is not a type is followed straight into the
    // wrong node.
    void visit_Struct(const Struct_t& x) {
        if (x.m_parent != nullptr) {
            ASR::symbol_t *parent = check_external
                ? ASRUtils::symbol_get_past_external(x.m_parent) : x.m_parent;
            // A sequence type fixes its storage layout, which is what makes
            // it usable across a COMMON block or a BIND(C) boundary; adding
            // an extension's components to it would move what the other side
            // of that boundary already agreed on.
            require_id(!x.m_is_sequence,
                "asr.verify.struct.sequence_type_not_extended",
                "'" + std::string(x.m_name) +
                "' is a sequence type, so it cannot extend another type");
            if (parent != nullptr && ASR::is_a<ASR::Struct_t>(*parent)) {
                require_id(
                    !ASR::down_cast<ASR::Struct_t>(parent)->m_is_sequence,
                    "asr.verify.struct.sequence_type_not_extended",
                    "'" + std::string(x.m_name) + "' extends '" +
                    std::string(ASR::down_cast<ASR::Struct_t>(parent)->m_name)
                    + "', which is a sequence type");
            }
            require_id(parent != nullptr &&
                    (ASR::is_a<ASR::Struct_t>(*parent) ||
                     ASR::is_a<ASR::ExternalSymbol_t>(*parent)),
                "asr.verify.struct.parent_is_struct",
                "Struct::m_parent of '" + std::string(x.m_name) +
                "' must be a derived type, not " +
                ASRUtils::symbol_type_name(*x.m_parent));
            require_id(symtab_in_scope(current_symtab, x.m_parent),
                "asr.verify.struct.parent_in_scope",
                "Struct::m_parent of '" + std::string(x.m_name) +
                "' cannot point outside of its symbol table");
        }
        // A kind specialization names the type it was made from, which is
        // not a specialization itself.
        if (x.m_kind_template != nullptr) {
            ASR::symbol_t *kind_template = check_external
                ? ASRUtils::symbol_get_past_external(x.m_kind_template)
                : x.m_kind_template;
            require_id(kind_template != nullptr &&
                    ((ASR::is_a<ASR::Struct_t>(*kind_template) &&
                      ASR::down_cast<ASR::Struct_t>(
                        kind_template)->m_kind_template == nullptr) ||
                     ASR::is_a<ASR::ExternalSymbol_t>(*kind_template)),
                "asr.verify.struct.kind_template_is_struct",
                "Struct::m_kind_template of '" + std::string(x.m_name) +
                "' must be a derived type that is not a kind specialization");
            require_id(symtab_in_scope(current_symtab, x.m_kind_template),
                "asr.verify.struct.kind_template_in_scope",
                "Struct::m_kind_template of '" + std::string(x.m_name) +
                "' cannot point outside of its symbol table");
        }
        verify_deferred_bindings(x);
        verify_final_procedures(x);
        visit_UserDefinedType(x);
        // The signature is the type of an instance of this type, which is not
        // polymorphic: a backend lays an instance out from it, and a
        // `class(t)` is a separate StructType of the same members.
        require_id(x.m_struct_signature != nullptr &&
                ASR::is_a<ASR::StructType_t>(*x.m_struct_signature) &&
                ASR::down_cast<ASR::StructType_t>(x.m_struct_signature)->m_is_cstruct,
            "asr.verify.struct.signature_is_instance_type",
            "Struct::m_struct_signature of '" + std::string(x.m_name) +
            "' must be the StructType of an instance of the type, which is not polymorphic");
        if( !x.m_alignment ) {
            return ;
        }
        ASR::expr_t* aligned_expr_value = ASRUtils::expr_value(x.m_alignment);
        std::string msg = "Alignment should always evaluate to a constant expressions.";
        require(aligned_expr_value, msg);
        int64_t alignment_int = 0;
        require(ASRUtils::extract_value(aligned_expr_value, alignment_int), msg);
        require(alignment_int != 0 && (alignment_int & (alignment_int - 1)) == 0,
                "Alignment " + std::to_string(alignment_int) +
                " is not a positive power of 2.");
    }

    void visit_Enum(const Enum_t& x) {
        visit_UserDefinedType(x);
        require(x.m_type != nullptr,
            "The common type of EnumType cannot be nullptr. " +
            std::string(x.m_name) + " doesn't seem to follow this rule.");
        ASR::ttype_t* common_type = x.m_type;
        std::map<int64_t, int64_t> value2count;
        for( auto itr: x.m_symtab->get_scope() ) {
            ASR::Variable_t* itr_var = ASR::down_cast<ASR::Variable_t>(itr.second);
            require(itr_var->m_symbolic_value != nullptr,
                "All members of EnumType must have their values to be set. " +
                std::string(itr_var->m_name) + " doesn't seem to follow this rule in "
                + std::string(x.m_name) + " EnumType.");
            require(ASRUtils::check_equal_type(itr_var->m_type, common_type, nullptr, nullptr),
                "All members of EnumType must the same type. " +
                std::string(itr_var->m_name) + " doesn't seem to follow this rule in " +
                std::string(x.m_name) + " EnumType.");
            ASR::expr_t* value = ASRUtils::expr_value(itr_var->m_symbolic_value);
            int64_t value_int64 = -1;
            ASRUtils::extract_value(value, value_int64);
            if( value2count.find(value_int64) == value2count.end() ) {
                value2count[value_int64] = 0;
            }
            value2count[value_int64] += 1;
        }

        bool is_enumtype_correct = false;
        bool is_enum_integer = ASR::is_a<ASR::Integer_t>(*x.m_type);
        if( x.m_enum_value_type == ASR::enumtypeType::IntegerConsecutiveFromZero ) {
            is_enumtype_correct = (is_enum_integer &&
                                   (value2count.find(0) != value2count.end()) &&
                                   (value2count.size() == x.n_members));
            int64_t prev = -1;
            if( is_enumtype_correct ) {
                for( auto enum_value: value2count ) {
                    if( enum_value.first - prev != 1 ) {
                        is_enumtype_correct = false;
                        break ;
                    }
                    prev = enum_value.first;
                }
            }
        } else if( x.m_enum_value_type == ASR::enumtypeType::IntegerNotUnique ) {
            is_enumtype_correct = is_enum_integer && (value2count.size() != x.n_members);
        } else if( x.m_enum_value_type == ASR::enumtypeType::IntegerUnique ) {
            is_enumtype_correct = is_enum_integer && (value2count.size() == x.n_members);
        } else if( x.m_enum_value_type == ASR::enumtypeType::NonInteger ) {
            is_enumtype_correct = !is_enum_integer;
        }
        require(is_enumtype_correct, "Properties of enum value members don't match correspond "
                                     "to Enum::m_enum_value_type");
    }

    void visit_Union(const Union_t& x) {
        visit_UserDefinedType(x);
    }

    void visit_ScopedVariableAttribute(const ScopedVariableAttribute_t &x) {
        require(x.m_parent_symtab == current_symtab,
            "scoped attribute must belong to its declaring scope");
        require(x.m_is_volatile || x.m_is_asynchronous,
            "scoped attribute must specify volatile or asynchronous");
        require(x.m_variable != nullptr,
            "scoped attribute must reference a variable");
        require(symtab_in_scope(current_symtab, x.m_variable),
            "scoped attribute's variable must be visible in its scope");
        // Module files are verified before their externals are resolved.
        if (!check_external && is_a<ExternalSymbol_t>(*x.m_variable)) return;
        symbol_t *symbol = ASRUtils::symbol_get_past_external(x.m_variable);
        require(symbol != nullptr,
            "scoped attribute's variable must be resolved");
        require(is_a<Variable_t>(*symbol),
            "scoped attribute must reference a variable entity");
        require(ASRUtils::symbol_parent_symtab(symbol) != current_symtab,
            "local attributes must be recorded on the local variable");
    }

    void visit_Variable(const Variable_t &x) {
        if (x.m_ignore_tkr != nullptr) {
            require(ASRUtils::is_arg_dummy(x.m_intent),
                "ignore_tkr may only appear on a dummy argument");
            require(!x.m_value_attr,
                "ignore_tkr dummy argument cannot have the value attribute");
            require(x.m_ignore_tkr->m_type || x.m_ignore_tkr->m_kind ||
                    x.m_ignore_tkr->m_rank || x.m_ignore_tkr->m_device ||
                    x.m_ignore_tkr->m_contiguous,
                "ignore_tkr must have at least one flag enabled");
            if (x.m_ignore_tkr->m_type || x.m_ignore_tkr->m_kind || x.m_ignore_tkr->m_rank) {
                require(!ASRUtils::is_allocatable(x.m_type) &&
                        !ASRUtils::is_pointer(x.m_type) &&
                        x.n_codims == 0,
                    "ignore_tkr(t/k/r) dummy argument cannot be allocatable, pointer, or coarray");
                asr_t *owner = x.m_parent_symtab->asr_owner;
                if (owner != nullptr && is_a<symbol_t>(*owner) &&
                        is_a<Function_t>(*down_cast<symbol_t>(owner))) {
                    const ASR::FunctionType_t* ft = ASRUtils::get_FunctionType(
                        down_cast<Function_t>(down_cast<symbol_t>(owner)));
                    require(!ASRUtils::is_bindc_string_dummy_with_descriptor(*ft, x),
                        "ignore_tkr(t/k/r) dummy argument cannot be a bind(C) assumed-length character descriptor dummy");
                }
            }
            if (x.m_ignore_tkr->m_rank) {
                require(!ASRUtils::is_descriptor_dummy_for_ignore_tkr(&x),
                    "ignore_tkr(r) cannot appear on an assumed-shape or assumed-rank descriptor dummy");
            }
        }
        if (x.m_storage == storage_typeType::ResultArgument) {
            asr_t *owner = x.m_parent_symtab->asr_owner;
            require(is_a<symbol_t>(*owner) &&
                is_a<Function_t>(*down_cast<symbol_t>(owner)),
                "result argument must belong to a procedure");
            auto *function = down_cast<Function_t>(down_cast<symbol_t>(owner));
            require(function->m_return_var == nullptr &&
                ASRUtils::is_dummy_argument(*function, &x.base) &&
                (x.m_intent == intentType::Out || x.m_intent == intentType::InOut),
                "result argument must be an output dummy of a lowered function");
        }
        if (x.m_storage == storage_typeType::Association) {
            auto *value = ASRUtils::association_value(x);
            require_id(x.m_type && !ASRUtils::is_array(x.m_type) &&
                    !ASRUtils::is_pointer(x.m_type) && !ASRUtils::is_allocatable(x.m_type) &&
                    (ASR::is_a<StructType_t>(*x.m_type) ||
                     ASR::is_a<Integer_t>(*x.m_type) || ASR::is_a<Real_t>(*x.m_type) ||
                     ASR::is_a<Complex_t>(*x.m_type) || ASR::is_a<Logical_t>(*x.m_type) ||
                     ASR::is_a<String_t>(*x.m_type) || ASR::is_a<CPtr_t>(*x.m_type)) &&
                    (x.m_intent == intentType::Local || x.m_intent == intentType::In) &&
                    x.m_presence == presenceType::Required && !x.m_symbolic_value &&
                    !x.m_value && !x.m_value_attr && !x.n_codims && value,
                "asr.verify.association.storage",
                "A data association is a once-bound scalar construct local, not an owner or pointer");
            require_id(!check_external || ASRUtils::association_is_definable(value) ||
                    x.m_intent == intentType::In,
                "asr.verify.association.definable",
                "A data association must preserve its selector's nondefinability");
            require_id(!check_external || !x.m_target_attr || ASRUtils::association_has_target(value),
                "asr.verify.association.target",
                "A data association cannot acquire TARGET from a selector without TARGET or POINTER");
        }
        if (x.m_storage == storage_typeType::TemporaryValue) {
            asr_t *owner = x.m_parent_symtab->asr_owner;
            bool valid_owner = owner != nullptr && (
                owner->type == asrType::unit ||
                (is_a<symbol_t>(*owner) && (
                    is_a<Function_t>(*down_cast<symbol_t>(owner)) ||
                    is_a<Program_t>(*down_cast<symbol_t>(owner)) ||
                    is_a<Block_t>(*down_cast<symbol_t>(owner)) ||
                    is_a<AssociateBlock_t>(*down_cast<symbol_t>(owner)))));
            require_id(valid_owner,
                "asr.verify.variable.temporary_value.owner",
                "temporary value variable must belong to a program, procedure, "
                "block, associate block, or global scope");
            require_id(x.m_intent == intentType::Local &&
                    x.m_symbolic_value == nullptr &&
                    x.m_value == nullptr &&
                    x.m_common_block == nullptr &&
                    x.n_codims == 0,
                "asr.verify.variable.temporary_value",
                "temporary value variable must be a plain local without an initializer");
        }
        std::string current_name_copy = current_name;
        current_name = x.m_name;
        variable_dependencies.clear();
        ASR::symbol_t *var_host = enclosing_procedure(current_symtab);
        if (check_nested_vars ||
                (var_host != nullptr &&
                 declares_frame_type(ASRUtils::symbol_symtab(var_host)))) {
            verify_no_frame_call_in_declaration(x);
        }
        // An assumed-size dummy `a(n, *)` has no extent in its last
        // dimension, so it is passed as its data alone, never as a
        // descriptor of the actual argument. Only a polymorphic dummy needs
        // a descriptor, for the dynamic type. A rank one `a(*)` has the
        // same dimensions as `a(:)`, so only its physical type tells them
        // apart and it cannot be checked here.
        if (x.m_type && ASRUtils::is_arg_dummy(x.m_intent) &&
                ASR::is_a<ASR::Array_t>(*x.m_type) &&
                !ASRUtils::is_class_type(ASRUtils::type_get_past_array(x.m_type))) {
            ASR::Array_t* array = ASR::down_cast<ASR::Array_t>(x.m_type);
            bool assumed_size = array->n_dims >= 2 &&
                array->m_dims[array->n_dims - 1].m_length == nullptr;
            for (size_t i = 0; i + 1 < array->n_dims; i++) {
                assumed_size = assumed_size && array->m_dims[i].m_length != nullptr;
            }
            require_id(!assumed_size ||
                array->m_physical_type != ASR::DescriptorArray,
                "asr.verify.variable.assumed_size_descriptor",
                "assumed-size dummy argument '" + std::string(x.m_name) +
                    "' must not have physical type \"DescriptorArray\"")
        }
        // A compile time value is stored into the variable's own storage,
        // so a value whose type disagrees with the declaration produces a
        // store LLVM rejects. The frontend casts such initializers; a graph
        // from another producer may not have.
        for (ASR::expr_t *initial : {x.m_symbolic_value, x.m_value}) {
            ASR::ttype_t *initial_type = typed_expr_type(initial);
            if (diagnostics.has_error() || initial_type == nullptr
                    || x.m_type == nullptr) {
                continue;
            }
            bool scalar_struct_initializer =
                ASR::is_a<ASR::StructConstant_t>(*initial)
                || ASR::is_a<ASR::StructConstructor_t>(*initial);
            if (ASRUtils::is_array(x.m_type)
                    && !ASRUtils::is_array(initial_type)
                    && ASR::is_a<ASR::StructType_t>(
                        *ASRUtils::type_get_past_array(x.m_type))
                    && scalar_struct_initializer) {
                require_id(false,
                    "asr.verify.variable.array_struct_initializer_is_array",
                    "Variable '" + std::string(x.m_name) +
                        "' is an array of derived type, so its initializer "
                        "must be an array expression");
            }
            ASR::ttype_t *declared = ASRUtils::type_get_past_array(
                ASRUtils::type_get_past_allocatable_pointer(x.m_type));
            ASR::ttype_t *actual = ASRUtils::type_get_past_array(
                ASRUtils::type_get_past_allocatable_pointer(initial_type));
            // A character initializer is padded or truncated to the
            // declared length, so the two legitimately differ. A kind at or
            // above the parameterized derived type sentinel is a type
            // parameter rather than a storage size, and a parameterized type
            // carries it on the declaration or on the initializer depending
            // on where it has been substituted, so it is not comparable.
            if (is_struct_like_type(declared) || is_procedure_type(declared)
                    || is_struct_like_type(actual) || is_procedure_type(actual)
                    || ASR::is_a<ASR::String_t>(*declared)
                    || ASRUtils::extract_kind_from_ttype_t(declared) >= 1000
                    || ASRUtils::extract_kind_from_ttype_t(actual) >= 1000) {
                continue;
            }
            require_id(
                ASRUtils::check_equal_type(
                    declared, actual, nullptr, nullptr),
                "asr.verify.variable.initializer_type_matches",
                "Variable '" + std::string(x.m_name) + "' initializer type " +
                    ASRUtils::get_type_code(actual) +
                    " does not match declared type " +
                    ASRUtils::get_type_code(declared));
        }
        SymbolTable *symtab = x.m_parent_symtab;
        require(symtab != nullptr,
            "Variable::m_parent_symtab cannot be nullptr");
        require(symtab->get_symbol(std::string(x.m_name)) != nullptr,
            "Variable '" + std::string(x.m_name) + "' not found in parent_symtab symbol table");
        symbol_t *symtab_sym = symtab->get_symbol(std::string(x.m_name));
        const symbol_t *current_sym = &x.base;
        require(symtab_sym == current_sym,
            "Variable's parent symbol table does not point to it");
        require(current_symtab == symtab,
            "Variable's parent-symbolTable and actuall parent symbolTable don't match (Maybe inserted from another symbolTable)");
        require(id_symtab_map.find(symtab->counter) != id_symtab_map.end(),
            "Variable::m_parent_symtab must be present in the ASR ("
                + std::string(x.m_name) + ")");
        if (x.m_type && ASRUtils::is_array(x.m_type)) {
            require(array_memory_space(x.m_type)
                        == ASR::memory_spaceType::Global
                    || !is_host_only_scope(symtab),
                "Variable '" + std::string(x.m_name) + "' is host code, so "
                "its array cannot live in a device memory space");
        }

        ASR::asr_t* asr_owner = symtab->asr_owner;
        bool is_module = false, is_struct = false;
        if( ASR::is_a<ASR::symbol_t>(*asr_owner)) {
            ASR::symbol_t* asr_owner_sym = ASR::down_cast<ASR::symbol_t>(asr_owner);
            if (ASR::is_a<ASR::Module_t>(*asr_owner_sym)) {
                is_module = true;
            }
            if (ASR::is_a<ASR::Struct_t>(*asr_owner_sym)) {
                is_struct = true;
            }
        }
        // Classifying an initializer looks through ExternalSymbol, which is
        // possible only once external symbols are resolved (a module file
        // is verified with check_external=false before that), so the check
        // runs then.
        if( check_external && symtab->parent != nullptr &&
            !is_module && !is_struct) {
            // For now restrict this check only to variables which are present
            // inside symbols which have a body.
            ASR::ArrayConstructor_t *array_construct = nullptr;
            if (x.m_symbolic_value && ASR::is_a<ASR::ArrayConstructor_t>(*x.m_symbolic_value)) {
                array_construct = ASR::down_cast<ASR::ArrayConstructor_t>(x.m_symbolic_value);
            }

            if (array_construct && array_construct->n_args > 0) {
                for (size_t j = 0; j < array_construct->n_args; j++) {
                    // An element is constant, or has a folded constant value,
                    // as for `is_value_constant` of the array constructor.
                    ASR::expr_t *element = array_construct->m_args[j];
                    require( (x.m_symbolic_value == nullptr && x.m_value == nullptr) ||
                            (x.m_symbolic_value != nullptr && x.m_value != nullptr) ||
                            (x.m_symbolic_value != nullptr && (ASRUtils::is_value_constant(element) ||
                                ASRUtils::is_value_constant(ASRUtils::expr_value(element)))) ||
                            (_inside_template && x.m_storage == ASR::storage_typeType::Parameter &&
                                ASRUtils::reads_valueless_parameter(x.m_symbolic_value)),
                            "Initialisation of " + std::string(x.m_name) +
                            " must reduce to a compile time constant.");
                }
            } else {
                require( (x.m_symbolic_value == nullptr && x.m_value == nullptr) ||
                        (x.m_symbolic_value != nullptr && x.m_value != nullptr) ||
                        (x.m_symbolic_value != nullptr && ASRUtils::is_value_constant(x.m_symbolic_value)) ||
                        ASRUtils::is_entry_initialized_local(x) ||
                        ASRUtils::is_host_associated(x) ||
                        (_inside_template && x.m_storage == ASR::storage_typeType::Parameter &&
                            ASRUtils::reads_valueless_parameter(x.m_symbolic_value)),
                        "Initialisation of " + std::string(x.m_name) +
                        " must reduce to a compile time constant.");
                if (ASRUtils::is_entry_initialized_local(x)) {
                    const Variable_t* undefined = ASRUtils::undefined_local_on_entry(
                        x.m_symbolic_value, x.m_parent_symtab);
                    require(undefined == nullptr,
                        "The initializer of " + std::string(x.m_name) +
                        ", evaluated on entry, references the local " +
                        (undefined ? std::string(undefined->m_name) : "") +
                        ", which is not defined on entry");
                }
            }
        }
        if(ASRUtils::is_character(*x.m_type)){
            String_t* str = down_cast<String_t>(ASRUtils::extract_type(x.m_type));
            require(str->m_len_kind != ASR::ImplicitLength,
                "Variable symbol of string type can't have a length of kind \"ImplicitLength\"")
            if(str->m_len_kind == ASR::DeferredLength){
                /* 
                    String type Varaible + DeferredLength ==> Must be allocatable or pointer(atleast for Fortran frontend)
                    String type Expressions + DeferredLength ==> Dont' have to be allocatable or pointer.
                */ 
                require(ASRUtils::is_allocatable(x.m_type) || ASRUtils::is_pointer(x.m_type) ,
                    "Variable of string type with length kind \"DeferredLength\" must be allocatable OR pointer");
            }
            if(x.m_abi == abiType::BindC && 
                x.m_intent != ASR::Local /*Input OR Output*/){
                if(ASRUtils::is_string_only(x.m_type) && 
                    str->m_physical_type == CChar){ // Exclude array of strings
                    if(str->m_len_kind != ASR::DeferredLength
                            && str->m_len_kind != ASR::AssumedLength){
                        require(str->m_len_kind == ASR::ExpressionLength, 
                            "Cbind character variable that isn't local must have length kind \"ExpressionLength\"");
                        if (check_external || ASR::is_a<ASR::IntegerConstant_t>(*str->m_len)) {
                            int64_t len = 0; ASRUtils::extract_value(str->m_len, len);
                            require(len == 1,
                                "Cbind character variable that isn't local must have length 1");
                        }
                    }
                }
            }
            if(str->m_physical_type == ASR::CChar){
                require(x.m_intent != ASR::Local,
                    "CChar-string-physical type shouldn't be used with local variables");
            }
            if(str->m_len_kind == ASR::AssumedLength && 
                x.m_storage !=ASR::Parameter &&
                !ASRUtils::is_host_associated(x) &&
                !ASRUtils::is_pointer(x.m_type) /*Tolerate pointer*/){
                require(x.m_intent != ASR::Local,
                    "AssumedLength-string variable should be a dummy variable (intent IN or OUT or INOUT) or a function return variable.");
            }
        }
        std::unordered_set<const StructType_t*> saved_visited_struct_types;
        saved_visited_struct_types.swap(visited_struct_types[current_symtab]);
        if (x.m_symbolic_value)
            visit_expr(*x.m_symbolic_value);
        if (x.m_value)
             visit_expr(*x.m_value);
        _return_var_or_intent_out = x.m_intent == ASR::intentType::Out ||
                                    x.m_intent == ASR::intentType::InOut ||
                                    x.m_intent == ASR::intentType::ReturnVar;
        if (is_struct) {
            visit_member_type(*x.m_type);
        } else {
            visit_ttype(*x.m_type);
        }
        _return_var_or_intent_out = false;

        for (size_t i = 0; i < x.n_codims; i++) {
            if (x.m_codims[i].m_start) {
                visit_expr(*x.m_codims[i].m_start);
            }
            if (x.m_codims[i].m_end) {
                visit_expr(*x.m_codims[i].m_end);
            }
        }
        visited_struct_types[current_symtab].swap(saved_visited_struct_types);

        verify_unique_dependencies(x.m_dependencies, x.n_dependencies,
                                   x.m_name, x.base.base.loc);

        // Verify dependencies
        for( size_t i = 0; i < x.n_dependencies; i++ ) {
            require(std::find(
                variable_dependencies.begin(),
                variable_dependencies.end(),
                std::string(x.m_dependencies[i])
            ) != variable_dependencies.end(),
                "Variable " + std::string(x.m_name) + " doesn't depend on " +
                std::string(x.m_dependencies[i]) + " but is found in its dependency list.");
        }

        for( size_t i = 0; i < variable_dependencies.size(); i++ ) {
            require(present(x.m_dependencies, x.n_dependencies, variable_dependencies[i]),
                "Variable " + std::string(x.m_name) + " depends on " +
                std::string(variable_dependencies[i]) + " but isn't found in its dependency list.");
        }
        if ( ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(x.m_type)) ) {
            require(x.m_type_declaration != nullptr,
                "Variable " + std::string(x.m_name) + " of type StructType must have a type declaration.");
        }
        // The declared type of a variable is what the backend asks for its
        // layout, and a procedure pointer names the procedure it points at.
        // Anything else is a symbol the backend cannot make a type from.
        if (x.m_type_declaration != nullptr) {
            ASR::symbol_t *decl = check_external
                ? ASRUtils::symbol_get_past_external(x.m_type_declaration)
                : x.m_type_declaration;
            require_id(decl != nullptr &&
                    (ASR::is_a<ASR::Struct_t>(*decl) ||
                     ASR::is_a<ASR::Enum_t>(*decl) ||
                     ASR::is_a<ASR::Union_t>(*decl) ||
                     ASR::is_a<ASR::Function_t>(*decl) ||
                     ASR::is_a<ASR::Variable_t>(*decl) ||
                     ASR::is_a<ASR::ExternalSymbol_t>(*decl)),
                "asr.verify.variable.type_declaration_is_type",
                "Variable '" + std::string(x.m_name) +
                "' declares its type with " +
                ASRUtils::symbol_type_name(*x.m_type_declaration) +
                ", which does not name a type or a procedure");
            // An unresolved ExternalSymbol says nothing about what it names,
            // so what it declares can only be checked once it resolves.
            bool declares_a_type = decl == nullptr ||
                ASR::is_a<ASR::ExternalSymbol_t>(*decl) ||
                ASR::is_a<ASR::Struct_t>(*decl) ||
                ASR::is_a<ASR::Enum_t>(*decl) ||
                ASR::is_a<ASR::Union_t>(*decl);
            bool needs_a_type = ASR::is_a<ASR::StructType_t>(
                    *ASRUtils::extract_type(x.m_type)) ||
                ASRUtils::is_class_type(ASRUtils::extract_type(x.m_type));
            require_id(!needs_a_type || declares_a_type,
                "asr.verify.variable.type_declaration_is_type",
                "Variable '" + std::string(x.m_name) +
                "' has a derived type but declares it with " +
                ASRUtils::symbol_type_name(*x.m_type_declaration));
            // Whatever scope the named symbol belongs to must still hold it.
            // A pass that drops a procedure, or the import of one, that it
            // thought unused leaves the variable naming a symbol no lookup
            // can reach any more.
            SymbolTable *owner =
                ASRUtils::symbol_parent_symtab(x.m_type_declaration);
            require_id(owner != nullptr &&
                    owner->get_symbol(std::string(ASRUtils::symbol_name(
                        x.m_type_declaration))) == x.m_type_declaration,
                "asr.verify.variable.type_declaration_resolves",
                "Variable '" + std::string(x.m_name) +
                "' declares its type with '" +
                std::string(ASRUtils::symbol_name(x.m_type_declaration)) +
                "', which its own scope no longer holds");
            // An abstract type exists to be extended, never to be an entity
            // of its own: it may have deferred bindings with no body, so a
            // non-polymorphic entity of that type has no dispatch target.
            if (decl != nullptr && ASR::is_a<ASR::Struct_t>(*decl) &&
                    ASR::down_cast<ASR::Struct_t>(decl)->m_is_abstract &&
                    !declares_unlimited_polymorphic(
                        ASR::down_cast<ASR::Struct_t>(decl))) {
                // A member of Reference type refers to a variable of the
                // referenced type.
                ASR::ttype_t *declared = ASRUtils::is_reference(x.m_type)
                    ? ASR::down_cast<ASR::Reference_t>(x.m_type)->m_type : x.m_type;
                require_id(ASRUtils::is_class_type(
                        ASRUtils::extract_type(declared)),
                    "asr.verify.variable.abstract_type_not_instantiated",
                    "Variable '" + std::string(x.m_name) +
                    "' has the abstract type '" +
                    std::string(ASR::down_cast<ASR::Struct_t>(decl)->m_name) +
                    "', which only a polymorphic entity may have");
            }
            require_id(
                symtab_in_scope(current_symtab, x.m_type_declaration),
                "asr.verify.variable.type_declaration_in_scope",
                "Variable '" + std::string(x.m_name) +
                "' declares its type with '" +
                std::string(ASRUtils::symbol_name(x.m_type_declaration)) +
                "', which is not in scope");
        }

        // Verify pass_attr and self_argument consistency
        bool is_proc_pointer = ASRUtils::is_symbol_procedure_variable(
            const_cast<ASR::symbol_t*>(&x.base));
        bool is_struct_member = is_struct;
        if (x.m_pass_attr == ASR::pass_attrType::Pass ||
            x.m_pass_attr == ASR::pass_attrType::NoPass) {
            require(is_proc_pointer && is_struct_member,
                "Variable '" + std::string(x.m_name) +
                "' has Pass/NoPass but is not a procedure pointer component of a struct.");
        }
        if (x.m_pass_attr == ASR::pass_attrType::NotMethod) {
            require(x.m_self_argument == nullptr,
                "Variable '" + std::string(x.m_name) +
                "' has pass_attr=NotMethod but self_argument is set.");
        }
        if (x.m_pass_attr == ASR::pass_attrType::NoPass) {
            require(x.m_self_argument == nullptr,
                "Variable '" + std::string(x.m_name) +
                "' has pass_attr=NoPass but self_argument is set.");
        }
        if (x.m_common_block != nullptr) {
            verify_common_block_variable(x);
        }
        if (ASRUtils::is_reference(x.m_type)) {
            verify_reference_member(x);
        }
        if (ASRUtils::is_host_associated(x)) {
            verify_host_associated_variable(x);
        }

        current_name = current_name_copy;
    }

    // A member of Reference type holds the address of a variable of the
    // referenced type. A derived type is laid out from its declaration.
    void verify_reference_member(const Variable_t &x) {
        ASR::ttype_t *referenced = ASR::down_cast<ASR::Reference_t>(x.m_type)->m_type;
        require_id(x.m_symbolic_value == nullptr && x.m_value == nullptr,
            "asr.verify.reference.member_initializer",
            "the reference member '" + std::string(x.m_name) +
            "' cannot have an initial value");
        if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(referenced))) {
            require_id(x.m_type_declaration != nullptr,
                "asr.verify.reference.member_type_declaration",
                "the reference member '" + std::string(x.m_name) +
                "' references a derived type, so it must declare it");
        }
    }

    // A HostAssociated variable denotes the variable that its symbolic_value
    // designates through the frame dummy argument of its own procedure, or in
    // a thunk of a procedure value the frame slot of its host, and it is bound
    // when the procedure is entered. The messages are built only when a check
    // fails: there is one such variable per host entity that each internal
    // procedure uses.
    void verify_host_associated_variable(const Variable_t &x) {
        auto var = [&x]() {
            return "the host associated variable '" + std::string(x.m_name) + "'";
        };
        if (!(x.m_intent == ASR::intentType::Local &&
                x.m_value == nullptr && x.m_common_block == nullptr &&
                x.n_codims == 0)) {
            require_id(false, "asr.verify.host_associated.local",
                var() + " must be a local variable without a value, a common "
                "block or codimensions");
        }
        ASR::asr_t *owner = x.m_parent_symtab->asr_owner;
        ASR::Function_t *procedure = nullptr;
        if (ASR::is_a<ASR::symbol_t>(*owner) && ASR::is_a<ASR::Function_t>(
                *ASR::down_cast<ASR::symbol_t>(owner))) {
            procedure = ASR::down_cast<ASR::Function_t>(
                ASR::down_cast<ASR::symbol_t>(owner));
        }
        if (procedure == nullptr) {
            require_id(false, "asr.verify.host_associated.procedure",
                var() + " must be declared by a procedure");
            return;
        }
        for (size_t i = 0; i < procedure->n_args; i++) {
            if (ASR::is_a<ASR::Var_t>(*procedure->m_args[i]) &&
                    ASR::down_cast<ASR::Var_t>(procedure->m_args[i])->m_v
                        == &x.base) {
                require_id(false, "asr.verify.host_associated.not_argument",
                    var() + " cannot be a dummy argument");
            }
        }
        ASR::StructInstanceMember_t *designator = nullptr;
        if (x.m_symbolic_value != nullptr &&
                ASR::is_a<ASR::StructInstanceMember_t>(*x.m_symbolic_value)) {
            designator = ASR::down_cast<ASR::StructInstanceMember_t>(
                x.m_symbolic_value);
        }
        // The frame is a variable, or an element of the frame slots of the
        // thunk pools of the host: `slots(i)%p`
        ASR::expr_t *frame_designator = designator != nullptr &&
            ASRUtils::get_reference_member(*designator) != nullptr
            ? designator->m_v : nullptr;
        if (frame_designator != nullptr &&
                ASR::is_a<ASR::StructInstanceMember_t>(*frame_designator)) {
            ASR::expr_t *slot = ASR::down_cast<ASR::StructInstanceMember_t>(
                frame_designator)->m_v;
            frame_designator = ASR::is_a<ASR::ArrayItem_t>(*slot)
                ? ASR::down_cast<ASR::ArrayItem_t>(slot)->m_v : nullptr;
        }
        ASR::symbol_t *frame = frame_designator != nullptr &&
            ASR::is_a<ASR::Var_t>(*frame_designator)
            ? ASR::down_cast<ASR::Var_t>(frame_designator)->m_v : nullptr;
        bool frame_is_dummy = false;
        for (size_t i = 0; frame != nullptr && i < procedure->n_args; i++) {
            frame_is_dummy = frame_is_dummy ||
                (ASR::is_a<ASR::Var_t>(*procedure->m_args[i]) &&
                 ASR::down_cast<ASR::Var_t>(procedure->m_args[i])->m_v == frame);
        }
        bool frame_is_host_slot = frame != nullptr &&
            ASR::is_a<ASR::Variable_t>(*frame) &&
            ASRUtils::is_frame_slot(*ASR::down_cast<ASR::Variable_t>(frame)) &&
            ASRUtils::symbol_parent_symtab(frame) == procedure->m_symtab->parent;
        if (!frame_is_dummy && !frame_is_host_slot) {
            require_id(false, "asr.verify.host_associated.designator",
                var() + " must be bound to a reference member of a dummy "
                "argument of its own procedure, or of the frame slot of its "
                "host");
            return;
        }
        // It has the type of the variable that the member references
        ASR::ttype_t *referenced = ASR::down_cast<ASR::Reference_t>(
            ASRUtils::get_reference_member(*designator)->m_type)->m_type;
        if (!same_variable_type(x.m_type, referenced, nullptr, nullptr)) {
            require_id(false, "asr.verify.host_associated.type",
                var() + " has type " +
                ASRUtils::type_to_str_python_symbol(x.m_type, nullptr) +
                ", but the reference member it is bound to references " +
                ASRUtils::type_to_str_python_symbol(referenced, nullptr));
        }
    }

    // A Reference is the type of a member of a derived type, and of nothing
    // else: not of a variable, an expression or a part of another type.
    void visit_member_type(const ttype_t &t) {
        if (ASR::is_a<ASR::Reference_t>(t)) {
            visit_ttype(*ASR::down_cast<ASR::Reference_t>(&t)->m_type);
        } else {
            visit_ttype(t);
        }
    }

    void visit_Reference(const Reference_t &x) {
        require_id(false, "asr.verify.reference.member_only",
            "a reference type can only be the type of a member of a "
            "derived type");
        visit_ttype(*x.m_type);
    }

    // The type of a designator agrees with the type of the variable it is
    // referenced as in everything that fixes the representation of that
    // variable.
    static bool same_variable_type(ASR::ttype_t *a, ASR::ttype_t *b,
            ASR::expr_t *a_expr, ASR::expr_t *b_expr) {
        if (ASRUtils::is_allocatable(a) != ASRUtils::is_allocatable(b) ||
                ASRUtils::is_pointer(a) != ASRUtils::is_pointer(b) ||
                ASRUtils::is_array(a) != ASRUtils::is_array(b) ||
                ASRUtils::is_class_type(ASRUtils::extract_type(a)) !=
                    ASRUtils::is_class_type(ASRUtils::extract_type(b))) {
            return false;
        }
        if (ASRUtils::is_array(a) &&
                (ASRUtils::extract_n_dims_from_ttype(a) !=
                    ASRUtils::extract_n_dims_from_ttype(b) ||
                 ASRUtils::extract_physical_type(a) !=
                    ASRUtils::extract_physical_type(b))) {
            return false;
        }
        return ASRUtils::types_equal(a, b, a_expr, b_expr, false);
    }

    // A FrameAddress names a frame entry: an internal procedure, visible
    // here, whose last dummy argument is a type(c_ptr) value dummy, through
    // which it takes its frame. The nested_vars pass replaces it.
    void visit_FrameAddress(const FrameAddress_t &x) {
        BaseWalkVisitor<VerifyVisitor>::visit_FrameAddress(x);
        ASR::symbol_t *proc_host = enclosing_procedure(
            ASRUtils::symbol_parent_symtab(x.m_procedure));
        bool host_lowered = check_nested_vars ||
            (proc_host != nullptr &&
             declares_frame_type(ASRUtils::symbol_symtab(proc_host)));
        require_id(!host_lowered,
            "asr.verify.nested_vars.frame_address",
            "the address of the frame of '" + std::string(
                ASRUtils::symbol_name(x.m_procedure)) + "' remains after the "
            "nested_vars pass");
        require_id(symtab_in_scope(current_symtab, x.m_procedure),
            "asr.verify.frame_address.scope",
            "the procedure '" + std::string(ASRUtils::symbol_name(
                x.m_procedure)) + "' of a frame address is not visible here");
        require_id(x.m_type != nullptr && ASR::is_a<ASR::CPtr_t>(*x.m_type) &&
            x.m_value == nullptr, "asr.verify.frame_address.type",
            "a frame address must be a type(c_ptr) without a value");
        require_id(ASRUtils::is_frame_entry(x.m_procedure),
            "asr.verify.frame_address.procedure",
            "the procedure '" + std::string(ASRUtils::symbol_name(
                x.m_procedure)) + "' of a frame address must be an internal "
            "procedure whose last dummy argument is a type(c_ptr) value");
    }

    void visit_BindReference(const BindReference_t &x) {
        BaseWalkVisitor<VerifyVisitor>::visit_BindReference(x);
        if (diagnostics.has_error()) {
            return;
        }
        ASR::Variable_t *member = nullptr;
        if (ASR::is_a<ASR::StructInstanceMember_t>(*x.m_reference)) {
            member = ASRUtils::get_reference_member(
                *ASR::down_cast<ASR::StructInstanceMember_t>(x.m_reference));
        }
        require_id(member != nullptr,
            "asr.verify.bind_reference.target",
            "a reference can only be bound to a member of reference type");
        bool designator = false;
        if (ASR::is_a<ASR::Var_t>(*x.m_variable)) {
            designator = ASR::is_a<ASR::Variable_t>(*ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(x.m_variable)->m_v));
        } else if (ASR::is_a<ASR::StructInstanceMember_t>(*x.m_variable)) {
            designator = ASRUtils::get_reference_member(
                *ASR::down_cast<ASR::StructInstanceMember_t>(x.m_variable)) != nullptr;
        }
        require_id(designator,
            "asr.verify.bind_reference.variable",
            "a reference must refer to a variable or to the variable a "
            "reference member refers to");
        if (member == nullptr || !designator) {
            return;
        }
        ASR::ttype_t *referenced =
            ASR::down_cast<ASR::Reference_t>(member->m_type)->m_type;
        // The message is built only when the check fails
        if (!same_variable_type(ASRUtils::expr_type(x.m_reference),
                ASRUtils::expr_type(x.m_variable), x.m_reference, x.m_variable) ||
                !same_variable_type(referenced, ASRUtils::expr_type(x.m_variable),
                    nullptr, nullptr)) {
            require_id(false, "asr.verify.bind_reference.type",
                "the variable bound to the reference member '" +
                std::string(member->m_name) + "' has type " +
                ASRUtils::type_to_str_python_symbol(ASRUtils::expr_type(x.m_variable), nullptr) +
                ", but the member references " +
                ASRUtils::type_to_str_python_symbol(referenced, nullptr));
        }
    }

    // A variable in a common block has no storage of its own: the block's
    // view of its own scope places it, and nothing about the variable may
    // ask for storage elsewhere or of a size known only at run time.
    void verify_common_block_variable(const Variable_t &x) {
        std::string var = "Variable '" + std::string(x.m_name) + "'";
        require_id(ASR::is_a<ASR::CommonBlock_t>(*x.m_common_block),
            "asr.verify.variable.common_block",
            var + " names " + ASRUtils::symbol_type_name(*x.m_common_block) +
            " as its common block");
        ASR::CommonBlock_t *block =
            ASR::down_cast<ASR::CommonBlock_t>(x.m_common_block);
        require_id(block->m_parent_symtab == x.m_parent_symtab &&
                x.m_parent_symtab->get_symbol(std::string(block->m_name)) ==
                    x.m_common_block,
            "asr.verify.variable.common_block",
            var + " must be in a common block view of its own scope");
        bool placed = false;
        for (size_t i = 0; i < block->n_members && !placed; i++) {
            placed = block->m_members[i] == &x.base;
        }
        for (size_t i = 0; i < block->n_associations && !placed; i++) {
            placed = block->m_associations[i].m_variable == &x.base;
        }
        require_id(placed,
            "asr.verify.variable.common_block",
            var + " is not placed by the common block view it names");
        require_id(x.m_intent == ASR::intentType::Local &&
                (x.m_storage == ASR::storage_typeType::Default ||
                 x.m_storage == ASR::storage_typeType::Save) &&
                x.m_abi == ASR::abiType::Source &&
                x.m_bindc_name == nullptr &&
                x.n_codims == 0 &&
                !ASRUtils::is_allocatable(x.m_type),
            "asr.verify.variable.common_block_storage",
            var + " is in a common block, so it cannot be a dummy argument, "
            "a result, a named constant, a coarray, allocatable, "
            "threadprivate or bound to a name of its own");
        if (ASRUtils::is_pointer(x.m_type)) {
            return;
        }
        require_id(!ASRUtils::is_array(x.m_type) ||
                ASRUtils::is_fixed_size_array(x.m_type),
            "asr.verify.variable.common_block_size",
            var + " is in a common block, so its shape must be constant");
        if (ASRUtils::is_character(*x.m_type)) {
            int64_t length;
            require_id(ASRUtils::extract_value(ASRUtils::expr_value(
                    ASRUtils::get_string_type(x.m_type)->m_len), length),
                "asr.verify.variable.common_block_size",
                var + " is in a common block, so its length must be "
                "constant");
        }
        ASR::ttype_t *element = ASRUtils::type_get_past_array(x.m_type);
        if (ASR::is_a<ASR::StructType_t>(*element)) {
            require_id(x.m_type_declaration != nullptr,
                "asr.verify.variable.common_block_sequence",
                var + " is in a common block, so its derived type must "
                "be declared");
            // An unresolved ExternalSymbol says nothing about the type yet.
            ASR::symbol_t *decl = check_external
                ? ASRUtils::symbol_get_past_external(x.m_type_declaration)
                : x.m_type_declaration;
            require_id(ASR::is_a<ASR::ExternalSymbol_t>(*decl) ||
                    (ASR::is_a<ASR::Struct_t>(*decl) &&
                     (ASR::down_cast<ASR::Struct_t>(decl)->m_is_sequence ||
                      ASR::down_cast<ASR::Struct_t>(decl)->m_abi ==
                        ASR::abiType::BindC)),
                "asr.verify.variable.common_block_sequence",
                var + " is in a common block, so its derived type must "
                "have the SEQUENCE or the BIND(C) attribute");
        }
    }

    void visit_expr(const expr_t &b){
        const ASR::expr_t* expr_tmp = current_expr;
        current_expr = &b;
        BaseWalkVisitor<VerifyVisitor>::visit_expr(b);
        current_expr = expr_tmp;
    }
    
    void visit_ExternalSymbol(const ExternalSymbol_t &x) {
        if (check_external) {
            require(x.m_external != nullptr,
                "ExternalSymbol::m_external cannot be nullptr");
            require(!is_a<ExternalSymbol_t>(*x.m_external),
                "ExternalSymbol::m_external cannot be an ExternalSymbol");
            char *orig_name = symbol_name(x.m_external);
            require(std::string(x.m_original_name) == std::string(orig_name),
                "ExternalSymbol::m_original_name must match external->m_name");
            ASR::Module_t *m = ASRUtils::get_sym_module(x.m_external);
            ASR::Struct_t* sm = nullptr;
            ASR::Enum_t* em = nullptr;
            ASR::Union_t* um = nullptr;
            ASR::Function_t* fm = nullptr;
            bool is_valid_owner = false;
            is_valid_owner = m != nullptr && ((ASR::symbol_t*) m == ASRUtils::get_asr_owner(x.m_external));
            std::string asr_owner_name = "";
            if( !is_valid_owner ) {
                ASR::symbol_t* asr_owner_sym = ASRUtils::get_asr_owner(x.m_external);
                // A symbol owned by the global scope, such as a program, has
                // no owning symbol at all. Nothing can import it, so reject it
                // here rather than dereferencing the null owner below.
                require_id(asr_owner_sym != nullptr,
                    "asr.verify.external_symbol.owner_is_importable",
                    "ExternalSymbol::m_external '" + std::string(x.m_name) +
                    "' is owned by the global scope, which cannot be imported "
                    "from");
                is_valid_owner = (ASR::is_a<ASR::Struct_t>(*asr_owner_sym) ||
                                  ASR::is_a<ASR::Enum_t>(*asr_owner_sym) ||
                                  ASR::is_a<ASR::Function_t>(*asr_owner_sym) ||
                                  ASR::is_a<ASR::Union_t>(*asr_owner_sym));
                if( ASR::is_a<ASR::Struct_t>(*asr_owner_sym) ) {
                    sm = ASR::down_cast<ASR::Struct_t>(asr_owner_sym);
                    asr_owner_name = sm->m_name;
                } else if( ASR::is_a<ASR::Enum_t>(*asr_owner_sym) ) {
                    em = ASR::down_cast<ASR::Enum_t>(asr_owner_sym);
                    asr_owner_name = em->m_name;
                } else if( ASR::is_a<ASR::Union_t>(*asr_owner_sym) ) {
                    um = ASR::down_cast<ASR::Union_t>(asr_owner_sym);
                    asr_owner_name = um->m_name;
                } else if( ASR::is_a<ASR::Function_t>(*asr_owner_sym) ) {
                    fm = ASR::down_cast<ASR::Function_t>(asr_owner_sym);
                    asr_owner_name = fm->m_name;
                }
            } else {
                asr_owner_name = m->m_name;
            }
            std::string x_m_module_name = x.m_module_name;
            if( current_symtab->resolve_symbol(x.m_module_name) ) {
                x_m_module_name = ASRUtils::symbol_name(
                    ASRUtils::symbol_get_past_external(
                        current_symtab->resolve_symbol(x.m_module_name)));
            }
            require(is_valid_owner,
                "ExternalSymbol::m_external '" + std::string(x.m_name) + "' is not in a module or struct type, owner: " +
                x_m_module_name);
            // m_module_name can be either the direct owner or the
            // top-level module when scope_names provides the path.
            bool name_matches = (x_m_module_name == asr_owner_name);
            if (!name_matches && m != nullptr && x.n_scope_names > 0) {
                name_matches = (x_m_module_name == std::string(m->m_name));
            }
            // When the direct owner is a Struct, m_module_name refers
            // to the enclosing Module, not the Struct itself. Walk up
            // to the parent Module to verify the match.
            if (!name_matches && sm != nullptr) {
                ASR::symbol_t* struct_parent = ASRUtils::get_asr_owner((ASR::symbol_t*)sm);
                if (struct_parent != nullptr && ASR::is_a<ASR::Module_t>(*struct_parent)) {
                    ASR::Module_t* parent_mod = ASR::down_cast<ASR::Module_t>(struct_parent);
                    if (x_m_module_name == std::string(parent_mod->m_name)) {
                        name_matches = true;
                        m = parent_mod;
                    }
                }
            }
            require(name_matches,
                "ExternalSymbol::m_module_name `" + x_m_module_name
                + "` must match external's module name `" + asr_owner_name + "`");
            ASR::symbol_t *s = nullptr;
            if( m != nullptr && ((ASR::symbol_t*) m == ASRUtils::get_asr_owner(x.m_external)) ) {
                s = m->m_symtab->find_scoped_symbol(x.m_original_name, x.n_scope_names, x.m_scope_names);
            } else if( m != nullptr && x.n_scope_names > 0
                       && x_m_module_name == std::string(m->m_name) ) {
                // m_module_name refers to the top-level module and
                // scope_names encodes the path to the nested owner.
                s = m->m_symtab->find_scoped_symbol(x.m_original_name, x.n_scope_names, x.m_scope_names);
            } else if( sm ) {
                s = sm->m_symtab->resolve_symbol(std::string(x.m_original_name));
            } else if( em ) {
                s = em->m_symtab->resolve_symbol(std::string(x.m_original_name));
            } else if( fm ) {
                s = fm->m_symtab->resolve_symbol(std::string(x.m_original_name));
            } else if( um ) {
                s = um->m_symtab->resolve_symbol(std::string(x.m_original_name));
            }
            require(s != nullptr,
                "ExternalSymbol::m_original_name ('"
                + std::string(x.m_original_name)
                + "') + scope_names not found in a module '"
                + asr_owner_name + "'");
            require(s == x.m_external,
                std::string("ExternalSymbol::m_name + scope_names found but not equal to m_external, ") +
                "original_name " + std::string(x.m_original_name) + ".");
        }
    }

    // --------------------------------------------------------
    // nodes that have symbol in their fields:

    void visit_Var(const Var_t &x) {
        require(x.m_v != nullptr,
            "Var_t::m_v cannot be nullptr");
        std::string x_mv_name = ASRUtils::symbol_name(x.m_v);
        ASR::symbol_t *s = x.m_v;
        if (check_external) {
            s = ASRUtils::symbol_get_past_external(x.m_v);
        }

        // Allow any variable that is either external, is not defined in this scope,
        // or is not a function argument (e.g., COMMON variables used as dimension bounds)
        // to pass FunctionType verification.
        // When check_external is false (e.g. during modfile deserialization),
        // s is not dereferenced past ExternalSymbol, so we must also accept
        // ExternalSymbol directly — its target cannot be verified yet.
        if (is_a<ASR::ExternalSymbol_t>(*x.m_v)) {
            non_global_symbol_visited = false;
        } else if (is_a<ASR::Variable_t>(*s) &&
            (_is_return_type_string && !current_symtab->get_symbol(x_mv_name))) {
            non_global_symbol_visited = false;
        } else if (is_a<ASR::Variable_t>(*s) && current_symtab &&
                   ASR::is_a<ASR::symbol_t>(*current_symtab->asr_owner) &&
                   ASR::is_a<ASR::Function_t>(*(ASR::symbol_t*)current_symtab->asr_owner)) {
            // Check if this variable is a function argument — only those should
            // have been replaced by FunctionParam and thus trigger an error
            ASR::Function_t* func = ASR::down_cast2<ASR::Function_t>(current_symtab->asr_owner);
            bool is_arg = false;
            for (size_t i = 0; i < func->n_args; i++) {
                if (ASR::is_a<ASR::Var_t>(*func->m_args[i]) &&
                    ASR::down_cast<ASR::Var_t>(func->m_args[i])->m_v == x.m_v) {
                    is_arg = true;
                    break;
                }
            }
            non_global_symbol_visited = is_arg;
        } else {
            non_global_symbol_visited = true;
        }
        _is_return_type_string = false;

        require(is_a<Variable_t>(*s) || is_a<Function_t>(*s)
                || is_a<ASR::Enum_t>(*s) || is_a<ASR::ExternalSymbol_t>(*s) || is_a<ASR::Struct_t>(*s),
            "Var_t::m_v " + x_mv_name + " does not point to a Variable_t, " \
            "Function_t, or Enum_t (possibly behind ExternalSymbol_t)");
        require(symtab_in_scope(current_symtab, x.m_v),
            "Var::m_v `" + x_mv_name + "` cannot point outside of its symbol table");
        if ( x_mv_name != current_name ) {
            variable_dependencies.push_back(x_mv_name);
        }
        verify_not_host_variable(x);
    }

    // Whether `scope`, or a scope nested in it, declares the type of a frame,
    // which only the nested_vars pass makes (see ASRVerifyOptions::nested_vars).
    // The answer is kept for each scope: this is asked for every variable.
    bool declares_frame_type(SymbolTable *scope) {
        if (scope == nullptr) {
            return false;
        }
        auto known = scope_declares_frame_type.find(scope);
        if (known != scope_declares_frame_type.end()) {
            return known->second;
        }
        bool found = false;
        for (auto &item: scope->get_scope()) {
            if (ASR::is_a<ASR::ExternalSymbol_t>(*item.second)) {
                continue;
            }
            if (ASRUtils::is_frame_type(item.second) ||
                    declares_frame_type(ASRUtils::symbol_symtab(item.second))) {
                found = true;
                break;
            }
        }
        scope_declares_frame_type[scope] = found;
        return found;
    }

    // The procedure or main program whose scope `scope` is, or is nested in
    // through BLOCK, ASSOCIATE and derived type scopes.
    static ASR::symbol_t *enclosing_procedure(SymbolTable *scope) {
        for (; scope != nullptr; scope = scope->parent) {
            if (scope->asr_owner != nullptr &&
                    ASR::is_a<ASR::symbol_t>(*scope->asr_owner)) {
                ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(
                    scope->asr_owner);
                if (ASR::is_a<ASR::Function_t>(*owner) ||
                        ASR::is_a<ASR::Program_t>(*owner)) {
                    return owner;
                }
            }
        }
        return nullptr;
    }

    // See ASRVerifyOptions::nested_vars. An interface body does not access
    // its host: an expression in it is only ever evaluated in the scope
    // that calls through it.
    void verify_not_host_variable(const Var_t &x) {
        if (!ASR::is_a<ASR::Variable_t>(*x.m_v)) {
            return;
        }
        ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(x.m_v);
        // Constants, variables that nested_vars leaves out of the frame and
        // the frame slot of a host, which is static storage that its thunks
        // and the procedures that make procedure values read directly
        if (v->m_storage == ASR::storage_typeType::Parameter ||
                !ASRUtils::is_reached_through_host_frame(*v) ||
                ASRUtils::is_frame_slot(*v)) {
            return;
        }
        ASR::symbol_t *owner = enclosing_procedure(v->m_parent_symtab);
        ASR::symbol_t *here = enclosing_procedure(current_symtab);
        if (owner == nullptr || here == nullptr || owner == here ||
                (ASR::is_a<ASR::Function_t>(*here) &&
                 ASRUtils::get_FunctionType(ASR::down_cast<ASR::Function_t>(
                    here))->m_deftype != ASR::deftypeType::Implementation)) {
            return;
        }
        if (!check_nested_vars &&
                !declares_frame_type(ASRUtils::symbol_symtab(owner))) {
            return;
        }
        // A template is not code: only its instantiations are
        for (SymbolTable *scope = current_symtab; scope != nullptr;
                scope = scope->parent) {
            if (scope->asr_owner != nullptr &&
                    ASR::is_a<ASR::symbol_t>(*scope->asr_owner) &&
                    ASR::is_a<ASR::Template_t>(*ASR::down_cast<ASR::symbol_t>(
                        scope->asr_owner))) {
                return;
            }
        }
        // A procedure defined in another translation unit is lowered there
        for (ASR::symbol_t *p = here; p != nullptr;
                p = enclosing_procedure(ASRUtils::symbol_parent_symtab(p))) {
            if (ASR::is_a<ASR::Function_t>(*p) && ASRUtils::get_FunctionType(
                    ASR::down_cast<ASR::Function_t>(p))->m_abi ==
                        ASR::abiType::ExternalUndefined) {
                return;
            }
        }
        require_id(false, "asr.verify.nested_vars.host_variable",
            "the variable '" + std::string(v->m_name) + "' of '" +
            std::string(ASRUtils::symbol_name(owner)) + "' is referenced "
            "directly by '" + std::string(ASRUtils::symbol_name(here)) +
            "' after the nested_vars pass, instead of through its frame");
    }

    // Whether a procedure takes the frame of its host (see nested_vars): a
    // dummy argument of a frame type.
    static bool takes_frame(ASR::Function_t *f) {
        for (size_t i = 0; i < f->n_args; i++) {
            ASR::ttype_t *t = ASRUtils::expr_type(f->m_args[i]);
            if (t == nullptr || !ASR::is_a<ASR::StructType_t>(*t) ||
                    !ASR::is_a<ASR::Var_t>(*f->m_args[i])) {
                continue;
            }
            ASR::symbol_t *arg = ASR::down_cast<ASR::Var_t>(f->m_args[i])->m_v;
            if (ASR::is_a<ASR::Variable_t>(*arg) && ASRUtils::is_frame_type(
                    ASR::down_cast<ASR::Variable_t>(arg)->m_type_declaration)) {
                return true;
            }
        }
        return false;
    }

    // The calls in a declaration of a host to its internal procedures that
    // take its frame
    class FrameCallInDeclaration: public BaseWalkVisitor<FrameCallInDeclaration> {
    public:
        SymbolTable *host;
        ASR::symbol_t *found = nullptr;

        FrameCallInDeclaration(SymbolTable *host_): host(host_) {}

        void visit_FunctionCall(const FunctionCall_t &x) {
            ASR::symbol_t *f = ASRUtils::symbol_get_past_external(x.m_name);
            if (ASR::is_a<ASR::Function_t>(*f) &&
                    ASRUtils::symbol_parent_symtab(f) == host &&
                    takes_frame(ASR::down_cast<ASR::Function_t>(f))) {
                found = f;
            }
            BaseWalkVisitor<FrameCallInDeclaration>::visit_FunctionCall(x);
        }

        // The interface of a procedure variable is not evaluated by its
        // declaration: a bound or length in it is evaluated by a call
        // through the variable
        void visit_FunctionType(const FunctionType_t &/*x*/) {}
    };

    // See ASRVerifyOptions::nested_vars.
    void verify_no_frame_call_in_declaration(const Variable_t &x) {
        ASR::symbol_t *owner = x.m_parent_symtab->asr_owner != nullptr &&
            ASR::is_a<ASR::symbol_t>(*x.m_parent_symtab->asr_owner)
            ? ASR::down_cast<ASR::symbol_t>(x.m_parent_symtab->asr_owner) : nullptr;
        if (owner == nullptr || !(ASR::is_a<ASR::Function_t>(*owner) ||
                ASR::is_a<ASR::Program_t>(*owner))) {
            return;
        }
        FrameCallInDeclaration calls(x.m_parent_symtab);
        calls.visit_ttype(*x.m_type);
        if (x.m_symbolic_value != nullptr) {
            calls.visit_expr(*x.m_symbolic_value);
        }
        if (x.m_value != nullptr) {
            calls.visit_expr(*x.m_value);
        }
        require_id(calls.found == nullptr,
            "asr.verify.nested_vars.frame_call_in_declaration",
            "the declaration of '" + std::string(x.m_name) + "' calls the "
            "internal procedure '" + (calls.found ? std::string(
                ASRUtils::symbol_name(calls.found)) : std::string()) +
            "', which takes the frame of its host, before the frame is bound");
    }

    // The frame type of `e` when it designates a frame (see nested_vars):
    // the frame object or the frame dummy of a procedure, or a frame slot
    // that points at a frame; nullptr otherwise.
    static ASR::symbol_t *frame_type_of(ASR::expr_t *e) {
        ASR::symbol_t *s = nullptr;
        if (ASR::is_a<ASR::Var_t>(*e)) {
            s = ASR::down_cast<ASR::Var_t>(e)->m_v;
        } else if (ASR::is_a<ASR::StructInstanceMember_t>(*e)) {
            s = ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_m;
        }
        s = s != nullptr ? ASRUtils::symbol_get_past_external(s) : nullptr;
        ASR::ttype_t *t = ASRUtils::expr_type(e);
        if (s == nullptr || !ASR::is_a<ASR::Variable_t>(*s) || t == nullptr ||
                !ASR::is_a<ASR::StructType_t>(*ASRUtils::type_get_past_pointer(t))) {
            return nullptr;
        }
        ASR::symbol_t *decl = ASR::down_cast<ASR::Variable_t>(s)->m_type_declaration;
        return ASRUtils::is_frame_type(decl)
            ? ASRUtils::symbol_get_past_external(decl) : nullptr;
    }

    // A procedure that takes the frame of its host (see nested_vars) is
    // always passed a frame of that type: a call has no other way to give
    // it the variables of the host.
    template <typename T>
    void verify_frame_actuals(const T &x) {
        ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_name);
        if (s == nullptr || !ASR::is_a<ASR::Function_t>(*s) || _inside_template) {
            return;
        }
        ASR::Function_t *fn = ASR::down_cast<ASR::Function_t>(s);
        for (size_t i = 0; i < fn->n_args; i++) {
            if (!ASR::is_a<ASR::Var_t>(*fn->m_args[i])) {
                continue;
            }
            ASR::symbol_t *arg = ASR::down_cast<ASR::Var_t>(fn->m_args[i])->m_v;
            if (!ASR::is_a<ASR::Variable_t>(*arg)) {
                continue;
            }
            ASR::Variable_t *dummy = ASR::down_cast<ASR::Variable_t>(arg);
            if (dummy->m_type == nullptr ||
                    !ASR::is_a<ASR::StructType_t>(*dummy->m_type) ||
                    !ASRUtils::is_frame_type(dummy->m_type_declaration)) {
                continue;
            }
            ASR::symbol_t *type = ASRUtils::symbol_get_past_external(
                dummy->m_type_declaration);
            ASR::expr_t *actual = i < x.n_args ? x.m_args[i].m_value : nullptr;
            // In an interface, a dummy argument is a FunctionParam, whose
            // type is all that tells which dummy it is
            bool frame = actual != nullptr &&
                (ASR::is_a<ASR::FunctionParam_t>(*actual)
                    ? ASRUtils::types_equal(ASRUtils::expr_type(actual),
                        dummy->m_type, nullptr, nullptr, false)
                    : frame_type_of(actual) == type);
            if (!frame) {
                require_id(false, "asr.verify.call.frame_argument",
                    "the call to '" + std::string(fn->m_name) + "' must "
                    "pass a frame of type '" +
                    std::string(ASRUtils::symbol_name(type)) + "' as its "
                    "argument '" + std::string(dummy->m_name) + "'");
            }
        }
    }

    // The statements that use a frame object, also in the BLOCK constructs
    // they enter
    class FrameUse: public BaseWalkVisitor<FrameUse> {
    public:
        ASR::symbol_t *frame;
        bool found = false;

        FrameUse(ASR::symbol_t *frame_): frame(frame_) {}

        void visit_Var(const Var_t &x) {
            found = found || x.m_v == frame;
        }

        void visit_BlockCall(const BlockCall_t &x) {
            if (ASR::is_a<ASR::Block_t>(*x.m_m)) {
                ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(x.m_m);
                for (size_t i = 0; i < block->n_body; i++) {
                    visit_stmt(*block->m_body[i]);
                }
            }
        }
    };

    // Removes the members of `frame` that `body` binds from `unbound`, in
    // order, and reports a use of the frame while one is left. A BLOCK
    // construct that the body enters is part of it.
    void verify_frame_bound(ASR::symbol_t *frame, ASR::stmt_t **body,
            size_t n_body, std::vector<std::string> &unbound) {
        for (size_t i = 0; i < n_body && !unbound.empty(); i++) {
            ASR::stmt_t *stmt = body[i];
            if (ASR::is_a<ASR::BlockCall_t>(*stmt) && ASR::is_a<ASR::Block_t>(
                    *ASR::down_cast<ASR::BlockCall_t>(stmt)->m_m)) {
                ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(
                    ASR::down_cast<ASR::BlockCall_t>(stmt)->m_m);
                verify_frame_bound(frame, block->m_body, block->n_body, unbound);
                continue;
            }
            if (ASR::is_a<ASR::BindReference_t>(*stmt)) {
                ASR::expr_t *ref = ASR::down_cast<ASR::BindReference_t>(
                    stmt)->m_reference;
                if (ASR::is_a<ASR::StructInstanceMember_t>(*ref)) {
                    ASR::StructInstanceMember_t *m =
                        ASR::down_cast<ASR::StructInstanceMember_t>(ref);
                    ASR::Variable_t *member =
                        ASRUtils::get_reference_member(*m);
                    if (member != nullptr && ASR::is_a<ASR::Var_t>(*m->m_v) &&
                            ASR::down_cast<ASR::Var_t>(m->m_v)->m_v == frame) {
                        unbound.erase(std::remove(unbound.begin(),
                            unbound.end(), std::string(member->m_name)),
                            unbound.end());
                        continue;
                    }
                }
            }
            FrameUse use(frame);
            use.visit_stmt(*stmt);
            if (use.found) {
                require_with_loc_id(false, "asr.verify.frame.member_unbound",
                    "the frame '" + std::string(ASRUtils::symbol_name(frame)) +
                    "' is used before its member '" + unbound.front() +
                    "' is bound", stmt->base.loc);
            }
        }
    }

    // The frame object of a host (see nested_vars) is a local object of a
    // frame type. Its host binds each of its reference members at the start
    // of its body, or of a BLOCK construct that its body enters, before the
    // frame is used: passed to a procedure, read through a member or pointed
    // at by a frame slot. A member that is not bound refers to no variable.
    void verify_frames_bound(SymbolTable *scope, ASR::stmt_t **body,
            size_t n_body) {
        for (auto &item: scope->get_scope()) {
            if (!ASR::is_a<ASR::Variable_t>(*item.second)) {
                continue;
            }
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(item.second);
            if (v->m_intent != ASR::intentType::Local ||
                    ASRUtils::is_host_associated(*v) || v->m_type == nullptr ||
                    !ASR::is_a<ASR::StructType_t>(*v->m_type) ||
                    !ASRUtils::is_frame_type(v->m_type_declaration)) {
                continue;
            }
            ASR::Struct_t *type = ASR::down_cast<ASR::Struct_t>(
                ASRUtils::symbol_get_past_external(v->m_type_declaration));
            std::vector<std::string> unbound;
            for (size_t i = 0; i < type->n_members; i++) {
                ASR::symbol_t *m = type->m_symtab->get_symbol(type->m_members[i]);
                if (m != nullptr && ASR::is_a<ASR::Variable_t>(*m) &&
                        ASRUtils::is_reference(
                            ASR::down_cast<ASR::Variable_t>(m)->m_type)) {
                    unbound.push_back(type->m_members[i]);
                }
            }
            verify_frame_bound(item.second, body, n_body, unbound);
        }
    }

    template <typename T>
    void verify_association_deallocation(const T &x) {
        for (size_t i = 0; i < x.n_vars; i++) {
            auto *association = ASRUtils::association_variable(x.m_vars[i]);
            require_id(!association || (association->m_intent != intentType::In &&
                    !ASR::is_a<Var_t>(*x.m_vars[i])),
                "asr.verify.association.deallocate",
                "A data association owns no storage and cannot deallocate a read-only subobject");
        }
    }

    void visit_ImplicitDeallocate(const ImplicitDeallocate_t &x) {
        verify_association_deallocation(x);
        // TODO: check that every allocated variable is deallocated.
        BaseWalkVisitor::visit_ImplicitDeallocate(x);
    }

    void visit_PointerAssociated(const PointerAssociated_t &x) {
        require_id(!x.m_ptr || !ASR::is_a<Var_t>(*x.m_ptr) ||
                !ASRUtils::association_variable(x.m_ptr),
            "asr.verify.association.pointer_attribute",
            "A construct association is not a pointer inquiry's POINTER argument");
        require_id(!check_external || !ASRUtils::association_variable(x.m_tgt) ||
                ASRUtils::is_valid_pointer_assignment_target(x.m_tgt),
            "asr.verify.association.target",
            "An association used as a pointer target must retain TARGET");
        BaseWalkVisitor::visit_PointerAssociated(x);
    }

    void visit_Nullify(const Nullify_t &x) {
        for (size_t i = 0; i < x.n_vars; i++) {
            auto *association = ASRUtils::association_variable(x.m_vars[i]);
            require_id(!association || (!ASR::is_a<Var_t>(*x.m_vars[i]) &&
                    association->m_intent != intentType::In),
                "asr.verify.association.pointer_attribute",
                "A construct association is not a pointer and cannot nullify a read-only subobject");
        }
        BaseWalkVisitor::visit_Nullify(x);
    }

    void check_var_external(const ASR::expr_t &x) {
        if (ASR::is_a<ASR::Var_t>(x)) {
            ASR::symbol_t *s = ((ASR::Var_t*)&x)->m_v;
            if (ASR::is_a<ASR::ExternalSymbol_t>(*s)) {
                ASR::ExternalSymbol_t *e = ASR::down_cast<ASR::ExternalSymbol_t>(s);
                ASRUtils::require_impl(e->m_external, "m_external cannot be null here",
                        x.base.loc, diagnostics);
            }
        }
    }

    template <typename T>
    void handle_ArrayItemSection(const T &x) {
        visit_expr(*x.m_v);
        for (size_t i=0; i<x.n_args; i++) {
            if( x.m_args[i].m_step != nullptr ) {
                require_with_loc(x.m_args[i].m_left != nullptr &&
                                 x.m_args[i].m_right != nullptr,
                    "Sliced dimension should always have lower and "
                    "upper bounds present.", x.base.base.loc);
            }
            visit_array_index(x.m_args[i]);
        }
        require(x.m_type != nullptr,
            "ArrayItemSection::m_type cannot be nullptr");
        visit_ttype(*x.m_type);
        if (check_external) {
            check_var_external(*x.m_v);
            int n_dims = ASRUtils::extract_n_dims_from_ttype(
                    ASRUtils::expr_type(x.m_v));
            if (ASR::is_a<ASR::String_t>(*x.m_type) && n_dims == 0) {
                // TODO: This seems like a bug, we should not use ArrayItem with
                // strings but StringItem. For now we ignore it, but we should
                // fix it
            } else {
                require(n_dims > 0,
                    "The variable in ArrayItem must be an array, not a scalar");
            }
        }
        if (x.m_value) {
            visit_expr(*x.m_value);
        }
    }

    void visit_ArrayItem(const ArrayItem_t &x) {
        if (x.m_type != nullptr) {
            require_id(!ASRUtils::is_allocatable(x.m_type) &&
                !ASRUtils::is_pointer(x.m_type),
                "asr.verify.array_item.allocatable_or_pointer",
                "ArrayItem::m_type must not be Allocatable or Pointer");
        }
        require_id(!x.m_in_bounds || !ASRUtils::is_array(x.m_type),
            "asr.verify.array_item.in_bounds_array",
            "only a reference to a single element can be known to be in bounds");
        if( check_external ) {
            // Selecting an element of an array component of an array, as in
            // `w%u(2)`, reads one element of the component out of every
            // element of the base, so the reference is an array shaped like
            // that base even though every subscript is scalar.
            ASR::expr_t *shape_base = ASRUtils::struct_base_lending_shape(
                const_cast<ArrayItem_t*>(&x));
            if( ASRUtils::is_array_indexed_with_array_indices(x.m_args, x.n_args) ) {
                require(ASRUtils::is_array(x.m_type),
                    "ArrayItem::m_type with array indices must be an array.")
            } else if( shape_base != nullptr ) {
                size_t base_rank = ASRUtils::extract_n_dims_from_ttype(
                    ASRUtils::expr_type(shape_base));
                require_id(ASRUtils::is_array(x.m_type),
                    "asr.verify.array_item.array_base",
                    "selecting an element of a component of an array is an "
                    "array, but its type is not an array");
                if (ASRUtils::is_array(x.m_type)) {
                    require_id(
                        (size_t) ASRUtils::extract_n_dims_from_ttype(x.m_type)
                            == base_rank,
                        "asr.verify.array_item.array_base_rank",
                        "selecting an element of a component of an array of "
                        "rank " + std::to_string(base_rank) + " has rank " +
                        std::to_string(
                            ASRUtils::extract_n_dims_from_ttype(x.m_type)));
                }
            } else {
                require(!ASRUtils::is_array(x.m_type),
                    "ArrayItem::m_type cannot be array.")
            }
        }
        // An ArrayItem carries the type of the element it selects, and the
        // backend stores through a pointer derived from that type. If it
        // disagrees with the array's own element type the store is malformed
        // and LLVM rejects the module it produces.
        ASR::ttype_t *array_type = typed_expr_type(x.m_v);
        if (!diagnostics.has_error() && array_type != nullptr
                && x.m_type != nullptr) {
            ASR::ttype_t *element = ASRUtils::type_get_past_array(
                ASRUtils::type_get_past_allocatable_pointer(array_type));
            ASR::ttype_t *declared = ASRUtils::type_get_past_array(
                ASRUtils::type_get_past_allocatable_pointer(x.m_type));
            if (!is_struct_like_type(element) && !is_procedure_type(element)
                    && !is_struct_like_type(declared)
                    && !is_procedure_type(declared)) {
                require_id(
                    ASRUtils::check_equal_type(
                        element, declared, nullptr, nullptr),
                    "asr.verify.array_item.type_matches_element",
                    "ArrayItem type " + ASRUtils::get_type_code(declared) +
                        " does not match array element type " +
                        ASRUtils::get_type_code(element));
            }
        }
        handle_ArrayItemSection(x);
    }

    void visit_CoarrayRef(const CoarrayRef_t &x) {
        if (check_external) {
            for (size_t i = 0; i < x.n_coindices; i++) {
                ASR::coarray_index_t ci = x.m_coindices[i];
                if (ci.m_star == ASR::codimension_typeType::CodimensionStar) {
                    require(ci.m_index == nullptr, "coarray_index_t with star must have nullptr index");
                    require(i == x.n_coindices-1, "coarray_index_t with star may only appear in the final codimension");
                } else {
                    require(ci.m_index != nullptr, "coarray_index_t without star must have a valid index");
                }
            }
        }
        if (x.m_notify) {
            require(!ASR::is_a<ASR::CoarrayRef_t>(*x.m_notify),
                "The NOTIFY= variable of a CoarrayRef must not be coindexed");
        }
        BaseWalkVisitor<VerifyVisitor>::visit_CoarrayRef(x);
    }

    void visit_ArrayReshape(const ArrayReshape_t& x) {
        if (x.m_result) {
            ASR::ttype_t* result_type = ASRUtils::expr_type(x.m_result);
            require_id(x.m_value == nullptr && x.m_pad == nullptr,
                "asr.verify.reshape.runtime_result",
                "RESHAPE scratch storage requires a runtime value without PAD");
            require_id(ASR::is_a<ASR::Var_t>(*x.m_result) &&
                    ASRUtils::is_allocatable(result_type) &&
                    ASRUtils::is_array(result_type) &&
                    ASRUtils::extract_physical_type(result_type) ==
                        ASR::array_physical_typeType::DescriptorArray,
                "asr.verify.reshape.result_storage",
                "RESHAPE scratch storage must be an allocatable descriptor array variable");
            ASR::symbol_t* result_symbol = ASR::down_cast<ASR::Var_t>(x.m_result)->m_v;
            require_id(ASRUtils::EXPR2VAR(x.m_result)->m_intent == ASR::intentType::Local &&
                    !ASRUtils::expr_references_symbol(x.m_array, result_symbol),
                "asr.verify.reshape.independent_result",
                "RESHAPE scratch storage must be local and independent of the source");
            require_id(ASRUtils::extract_n_dims_from_ttype(result_type) ==
                    ASRUtils::extract_n_dims_from_ttype(x.m_type) &&
                    ASRUtils::check_equal_type(ASRUtils::extract_type(result_type),
                        ASRUtils::extract_type(x.m_type), x.m_result,
                        const_cast<ASR::expr_t*>(&x.base)),
                "asr.verify.reshape.result_type",
                "RESHAPE scratch storage must have the result's rank and element type");
            require_id(ASRUtils::is_integer(*x.m_type) || ASRUtils::is_real(*x.m_type) ||
                    ASRUtils::is_complex(*x.m_type) || ASRUtils::is_logical(*x.m_type),
                "asr.verify.reshape.result_elements",
                "RESHAPE scratch storage requires numeric or logical elements");
        }
        BaseWalkVisitor<VerifyVisitor>::visit_ArrayReshape(x);
    }

    void visit_ArraySize(const ArraySize_t& x) {
        if (check_external) {
            require(ASRUtils::is_array(ASRUtils::expr_type(x.m_v)),
                "ArraySize::m_v must be an array");
        }
        verify_dimension_argument("ArraySize", x.m_v, x.m_dim,
            x.base.base.loc);
        BaseWalkVisitor<VerifyVisitor>::visit_ArraySize(x);
    }

    void visit_DebugCheckArrayBounds(const ASR::DebugCheckArrayBounds_t& x) {
        if (check_external) {
            require(ASRUtils::is_array(ASRUtils::expr_type(x.m_target)), "DebugCheckArrayBounds::m_target must have an Array type");

            require(x.n_components > 0, "DebugCheckArrayBounds::n_components should be greater than 0");
            require(!x.m_scalar_rhs || x.n_checks == 0,
                "DebugCheckArrayBounds with scalar_rhs must not have extent checks");
            for (size_t i = 0; i < x.n_components; i++) {
                require(ASR::is_a<ASR::Var_t>(*x.m_components[i]) ||
                        ASR::is_a<ASR::ArrayPhysicalCast_t>(*x.m_components[i]) ||
                        ASR::is_a<ASR::StructInstanceMember_t>(*x.m_components[i]) ||
                        ASR::is_a<ASR::BitCast_t>(*x.m_components[i]) ||
                        ASR::is_a<ASR::ArrayConstant_t>(*x.m_components[i]) ||
                        ASR::is_a<ASR::ArrayConstructor_t>(*x.m_components[i]) ||
                        (ASR::is_a<ASR::ArraySection_t>(*x.m_components[i]) &&
                         !ASRUtils::is_array_indexed_with_array_indices(
                            ASR::down_cast<ASR::ArraySection_t>(x.m_components[i]))),
                        "DebugCheckArrayBounds::m_components element must be Var, ArrayPhysicalCast, StructInstanceMember, BitCast, ArrayConstant, ArrayConstructor, or ArraySection without vector subscripts");
                if (ASR::is_a<ASR::ArrayConstructor_t>(*x.m_components[i])) {
                    ASR::dimension_t* m_dims = nullptr;
                    size_t n_dims = ASRUtils::extract_dimensions_from_ttype(
                        ASRUtils::expr_type(x.m_components[i]), m_dims);
                    require(n_dims == 1 && m_dims[0].m_length != nullptr &&
                        ASRUtils::is_integer(*ASRUtils::expr_type(m_dims[0].m_length)) &&
                        ASRUtils::extract_kind_from_ttype_t(
                            ASRUtils::expr_type(m_dims[0].m_length)) == 4,
                        "DebugCheckArrayBounds::m_components ArrayConstructor must have its integer(4) size in its type");
                }

                require(ASRUtils::is_array(ASRUtils::expr_type(x.m_components[i])), "DebugCheckArrayBounds::m_components element must have an Array type");
            }
            for (size_t i = 0; i < x.n_checks; i++) {
                const ASR::array_extent_check_t &check = x.m_checks[i];
                bool arrays_exist = 0 <= check.m_left && check.m_left < check.m_right &&
                    check.m_right <= (int64_t) x.n_components;
                require_id(arrays_exist,
                    "asr.verify.debug_check_array_bounds.check_arrays",
                    "a shape check must compare the target or an operand with a later operand");
                if (!arrays_exist) {
                    continue;
                }
                ASR::expr_t* left = check.m_left == 0 ? x.m_target
                    : x.m_components[check.m_left - 1];
                ASR::expr_t* right = x.m_components[check.m_right - 1];
                int64_t rank = std::min(
                    ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(left)),
                    ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(right)));
                require_id(1 <= check.m_dim && check.m_dim <= rank,
                    "asr.verify.debug_check_array_bounds.check_dimension",
                    "a shape check must compare a dimension of both arrays");
                for (ASR::expr_t* extent : {check.m_left_extent, check.m_right_extent}) {
                    ASR::ttype_t* extent_type = ASRUtils::expr_type(extent);
                    require_with_loc_id(ASRUtils::is_integer(*extent_type) &&
                        !ASRUtils::is_array(extent_type) &&
                        ASRUtils::extract_kind_from_ttype_t(extent_type) == 4,
                        "asr.verify.debug_check_array_bounds.check_extent_type",
                        "the extents a shape check compares must be scalar integer(4)",
                        extent->base.loc);
                }
            }
        }
        BaseWalkVisitor<VerifyVisitor>::visit_DebugCheckArrayBounds(x);
    }

    void visit_ArraySection(const ArraySection_t &x) {
        require(
            ASR::is_a<ASR::Array_t>(*x.m_type),
            "ArrayItemSection::m_type can only be an Array"
        );
        handle_ArrayItemSection(x);
    }

    // Get the Struct symbol from a dt expression (for method calls).
    // Returns nullptr if the struct cannot be determined.
    ASR::symbol_t* get_struct_from_dt_expr(ASR::expr_t* dt) {
        ASR::ttype_t* dt_type = ASRUtils::expr_type(dt);
        dt_type = ASRUtils::type_get_past_pointer(dt_type);
        dt_type = ASRUtils::type_get_past_allocatable(dt_type);
        if (ASR::is_a<ASR::Array_t>(*dt_type)) {
            dt_type = ASR::down_cast<ASR::Array_t>(dt_type)->m_type;
        }
        if (!ASR::is_a<ASR::StructType_t>(*dt_type)) {
            return nullptr;
        }
        // StructType doesn't directly reference the Struct symbol.
        // Get it from the variable's type_declaration.
        if (ASR::is_a<ASR::Var_t>(*dt)) {
            ASR::symbol_t* v = ASR::down_cast<ASR::Var_t>(dt)->m_v;
            v = ASRUtils::symbol_get_past_external(v);
            if (ASR::is_a<ASR::Variable_t>(*v)) {
                ASR::symbol_t* decl = ASR::down_cast<ASR::Variable_t>(v)->m_type_declaration;
                if (decl) return ASRUtils::symbol_get_past_external(decl);
            }
        } else if (ASR::is_a<ASR::StructInstanceMember_t>(*dt)) {
            ASR::StructInstanceMember_t* sim = ASR::down_cast<ASR::StructInstanceMember_t>(dt);
            ASR::symbol_t* m = ASRUtils::symbol_get_past_external(sim->m_m);
            if (ASR::is_a<ASR::Variable_t>(*m)) {
                ASR::symbol_t* decl = ASR::down_cast<ASR::Variable_t>(m)->m_type_declaration;
                if (decl) return ASRUtils::symbol_get_past_external(decl);
            }
        }
        return nullptr;
    }

    // Check if method_name exists in the struct's symtab (walking parent chain).
    bool struct_has_member(ASR::Struct_t* struct_type, const std::string& method_name) {
        ASR::Struct_t* current = struct_type;
        std::set<ASR::Struct_t*> seen;
        while (current) {
            if (!seen.insert(current).second) {
                break;
            }
            if (current->m_symtab->get_symbol(method_name) != nullptr) {
                return true;
            }
            if (current->m_parent) {
                ASR::symbol_t* parent = ASRUtils::symbol_get_past_external(current->m_parent);
                if (ASR::is_a<ASR::Struct_t>(*parent)) {
                    current = ASR::down_cast<ASR::Struct_t>(parent);
                } else {
                    break;
                }
            } else {
                break;
            }
        }
        return false;
    }

    // True when `candidate` is `ancestor` or extends it.
    static bool struct_is_or_extends(ASR::Struct_t *candidate,
            ASR::Struct_t *ancestor) {
        std::set<ASR::Struct_t*> seen;
        while (candidate != nullptr) {
            if (candidate == ancestor) return true;
            if (!seen.insert(candidate).second) return false;
            ASR::symbol_t *parent = candidate->m_parent == nullptr ? nullptr
                : ASRUtils::symbol_get_past_external(candidate->m_parent);
            candidate = (parent != nullptr && ASR::is_a<ASR::Struct_t>(*parent))
                ? ASR::down_cast<ASR::Struct_t>(parent) : nullptr;
        }
        return false;
    }

    // The derived type an expression was declared with, or nullptr when it
    // was not declared with one.
    static ASR::Struct_t* declared_struct(ASR::expr_t *e) {
        if (e == nullptr) return nullptr;
        ASR::symbol_t *sym = nullptr;
        if (ASR::is_a<ASR::Var_t>(*e)) {
            sym = ASR::down_cast<ASR::Var_t>(e)->m_v;
        } else if (ASR::is_a<ASR::StructInstanceMember_t>(*e)) {
            sym = ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_m;
        }
        if (sym == nullptr) return nullptr;
        sym = ASRUtils::symbol_get_past_external(sym);
        if (sym == nullptr || !ASR::is_a<ASR::Variable_t>(*sym)) return nullptr;
        ASR::symbol_t *decl =
            ASR::down_cast<ASR::Variable_t>(sym)->m_type_declaration;
        if (decl == nullptr) return nullptr;
        decl = ASRUtils::symbol_get_past_external(decl);
        if (decl == nullptr || !ASR::is_a<ASR::Struct_t>(*decl)) return nullptr;
        return ASR::down_cast<ASR::Struct_t>(decl);
    }

    // A dynamic type is reachable through a declared one only if it is that
    // type or extends it. Unknown on either side means no opinion.
    bool dynamic_type_is_compatible(ASR::symbol_t *dynamic,
            ASR::expr_t *declared_by) {
        if (!check_external || dynamic == nullptr) return true;
        ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(dynamic);
        if (sym == nullptr || !ASR::is_a<ASR::Struct_t>(*sym)) return true;
        ASR::Struct_t *declared = declared_struct(declared_by);
        if (declared == nullptr) return true;
        // An unlimited polymorphic entity may hold any type at all, so no
        // guard or dynamic type is out of reach through it.
        if (declares_unlimited_polymorphic(declared)) return true;
        return struct_is_or_extends(
            ASR::down_cast<ASR::Struct_t>(sym), declared);
    }

    // Verify that the method being called is actually a member of the struct
    // that dt points to.
    template <typename T>
    void verify_dt_member(const T& x) {
        ASR::symbol_t* struct_sym = get_struct_from_dt_expr(x.m_dt);
        if (!struct_sym) return;
        if (!ASR::is_a<ASR::Struct_t>(*struct_sym)) return;
        ASR::Struct_t* struct_type = ASR::down_cast<ASR::Struct_t>(struct_sym);

        // Get the method name as it appears in the struct's symtab.
        // x.m_name may be an ExternalSymbol; we need the original name
        // in the struct's scope.
        std::string method_name;
        if (ASR::is_a<ASR::ExternalSymbol_t>(*x.m_name)) {
            ASR::ExternalSymbol_t* ext = ASR::down_cast<ASR::ExternalSymbol_t>(x.m_name);
            method_name = ext->m_original_name;
        } else {
            method_name = ASRUtils::symbol_name(x.m_name);
        }

        require(struct_has_member(struct_type, method_name),
            "Method '" + method_name + "' not found in struct '" +
            std::string(struct_type->m_name) + "' (or its parents).");
    }

    // A component reference names a component of the type it is read from.
    // One that names a component of some other type sends the backend
    // looking for a field the type does not have.
    void visit_StructInstanceMember(const StructInstanceMember_t &x) {
        BaseWalkVisitor<VerifyVisitor>::visit_StructInstanceMember(x);
        if (x.m_m == nullptr || x.m_v == nullptr || diagnostics.has_error()) {
            return;
        }
        verify_struct_member_shape(x);
        verify_reference_designator(x);
        if (!check_external || diagnostics.has_error()) {
            return;
        }
        ASR::symbol_t *struct_sym = get_struct_from_dt_expr(x.m_v);
        if (struct_sym == nullptr || !ASR::is_a<ASR::Struct_t>(*struct_sym)) {
            return;
        }
        std::string member_name = ASR::is_a<ASR::ExternalSymbol_t>(*x.m_m)
            ? std::string(ASR::down_cast<ASR::ExternalSymbol_t>(
                  x.m_m)->m_original_name)
            : std::string(ASRUtils::symbol_name(x.m_m));
        ASR::Struct_t *struct_type = ASR::down_cast<ASR::Struct_t>(struct_sym);
        ASR::symbol_t *resolved_m = ASRUtils::symbol_get_past_external(x.m_m);
        bool belongs_to_struct = false;
        if (resolved_m != nullptr) {
            if (ASR::is_a<ASR::Struct_t>(*resolved_m)) {
                // An extended type has an implicit parent component named
                // after the type it extends, and that component is the parent
                // type's symbol rather than an entry in this type's scope.
                ASR::Struct_t *parent_struct =
                    ASR::down_cast<ASR::Struct_t>(resolved_m);
                belongs_to_struct = parent_struct != struct_type &&
                    struct_is_or_extends(struct_type, parent_struct);
            } else {
                ASR::symbol_t *m_owner = ASRUtils::get_asr_owner(resolved_m);
                belongs_to_struct = m_owner != nullptr &&
                    ASR::is_a<ASR::Struct_t>(*m_owner) &&
                    struct_is_or_extends(
                        struct_type, ASR::down_cast<ASR::Struct_t>(m_owner));
            }
        }
        require_id(belongs_to_struct,
            "asr.verify.struct_member.belongs_to_struct",
            "'" + std::string(struct_type->m_name) +
            "' has no member named '" + member_name + "'");
    }

    // A member of Reference type designates the variable it refers to, which
    // has the referenced type, and a frame is never an array.
    void verify_reference_designator(const StructInstanceMember_t &x) {
        ASR::Variable_t *member = ASRUtils::get_reference_member(x);
        if (member == nullptr || x.m_type == nullptr) {
            return;
        }
        require_id(!ASRUtils::is_array(ASRUtils::expr_type(x.m_v)),
            "asr.verify.reference.scalar_base",
            "the reference member '" + std::string(member->m_name) +
            "' cannot be read from an array");
        ASR::ttype_t *referenced =
            ASR::down_cast<ASR::Reference_t>(member->m_type)->m_type;
        require_id(same_variable_type(x.m_type, referenced, nullptr, nullptr),
            "asr.verify.reference.designator_type",
            "the reference member '" + std::string(member->m_name) +
            "' designates a variable of type " +
            ASRUtils::type_to_str_python_symbol(referenced, nullptr) +
            ", but its type is " + ASRUtils::type_to_str_python_symbol(x.m_type, nullptr));
    }

    // Reading a scalar component of an array base yields an array of the
    // base's shape. A reference left with the component's scalar declared
    // type is malformed ASR that survives semantics and only fails much
    // later, deep inside a pass or the backend (issue #13296).
    void verify_struct_member_shape(const StructInstanceMember_t &x) {
        ASR::symbol_t *member_sym = ASRUtils::symbol_get_past_external(x.m_m);
        if (member_sym == nullptr || !ASR::is_a<ASR::Variable_t>(*member_sym)) {
            return;
        }
        ASR::ttype_t *member_type =
            ASR::down_cast<ASR::Variable_t>(member_sym)->m_type;
        ASR::ttype_t *base_type = ASRUtils::expr_type(x.m_v);
        if (member_type == nullptr || base_type == nullptr ||
                x.m_type == nullptr) {
            return;
        }
        if (!ASRUtils::is_array(base_type) || ASRUtils::is_array(member_type)) {
            return;
        }
        // A `pointer` or `allocatable` component read from an array base
        // denotes an array of indirections, which this type representation
        // cannot express. Fortran forbids such a reference (C919) and
        // LFortran does not diagnose it yet, so the scalar declared type is
        // what survives semantics. Do not claim it is malformed until there
        // is a type that could replace it.
        if (ASR::is_a<ASR::Allocatable_t>(*member_type) ||
                ASR::is_a<ASR::Pointer_t>(*member_type)) {
            return;
        }
        // A zero-size base has no element to read, so the reference denotes
        // nothing and its shape is not observable. A scalar structure
        // constructor for such a component is deliberately left unspread
        // for that reason, which leaves the component's own scalar type in
        // place. That is degenerate, not malformed.
        if (ASRUtils::get_fixed_size_of_array(base_type) == 0) {
            return;
        }
        require_id(ASRUtils::is_array(x.m_type),
            "asr.verify.struct_member.array_base",
            "reading component '" + std::string(ASRUtils::symbol_name(x.m_m)) +
            "' of an array is an array, but its type is not an array");
        if (!ASRUtils::is_array(x.m_type)) {
            return;
        }
        require_id(ASRUtils::extract_n_dims_from_ttype(x.m_type) ==
                ASRUtils::extract_n_dims_from_ttype(base_type),
            "asr.verify.struct_member.array_base_rank",
            "reading component '" + std::string(ASRUtils::symbol_name(x.m_m)) +
            "' of an array of rank " +
            std::to_string(ASRUtils::extract_n_dims_from_ttype(base_type)) +
            " has rank " +
            std::to_string(ASRUtils::extract_n_dims_from_ttype(x.m_type)));
    }

    static ASR::FunctionType_t* as_procedure_type(ASR::ttype_t *t) {
        if (t == nullptr) return nullptr;
        ASR::ttype_t *t2 = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable_pointer(t));
        if (!ASR::is_a<ASR::FunctionType_t>(*t2)) return nullptr;
        return ASR::down_cast<ASR::FunctionType_t>(t2);
    }

    // A dummy procedure declares the interface the caller must satisfy. The
    // actual procedure is called through that interface, so a disagreement
    // is an indirect call with the wrong signature -- the one thing a
    // dummy procedure exists to rule out.
    void verify_procedure_interface(ASR::ttype_t *actual_type,
            ASR::ttype_t *formal_type, const std::string &which,
            const Location &loc) {
        ASR::FunctionType_t *actual = as_procedure_type(actual_type);
        ASR::FunctionType_t *formal = as_procedure_type(formal_type);
        if (actual == nullptr || formal == nullptr) return;
        // An ImplicitInterface declaration constrains nothing: its argument
        // list is unknown. `procedure()` and `procedure(), pointer` still
        // have empty arg_types and deftype Interface, so they also skip until
        // they have their own ASR state. A genuine zero-argument Interface
        // shares that empty shape and still skips for the same reason.
        auto unconstrained = [](ASR::FunctionType_t *t) {
            return t->m_deftype == ASR::deftypeType::ImplicitInterface
                || t->n_arg_types == 0;
        };
        if (unconstrained(actual) || unconstrained(formal)) return;
        require_with_loc_id(
            (actual->m_return_var_type == nullptr) ==
                (formal->m_return_var_type == nullptr),
            "asr.verify.call.procedure_argument_matches_formal",
            which + " must be a " + std::string(
                formal->m_return_var_type == nullptr
                    ? "subroutine" : "function"),
            loc);
        require_with_loc_id(actual->n_arg_types == formal->n_arg_types,
            "asr.verify.call.procedure_argument_matches_formal",
            which + " must take " + std::to_string(formal->n_arg_types) +
            " arguments, not " + std::to_string(actual->n_arg_types), loc);
        for (size_t i = 0; i < actual->n_arg_types; i++) {
            ASR::ttype_t *a = actual->m_arg_types[i];
            ASR::ttype_t *f = formal->m_arg_types[i];
            if (is_struct_like_type(a) || is_struct_like_type(f) ||
                    is_procedure_type(a) || is_procedure_type(f)) {
                continue;
            }
            require_with_loc_id(
                ASRUtils::check_equal_type(a, f, nullptr, nullptr),
                "asr.verify.call.procedure_argument_matches_formal",
                which + " argument " + std::to_string(i + 1) +
                " must have type " + ASRUtils::get_type_code(f) + ", not " +
                ASRUtils::get_type_code(a), loc);
        }
        if (actual->m_return_var_type != nullptr &&
                formal->m_return_var_type != nullptr &&
                !is_struct_like_type(actual->m_return_var_type) &&
                !is_struct_like_type(formal->m_return_var_type)) {
            require_with_loc_id(
                ASRUtils::check_equal_type(actual->m_return_var_type,
                    formal->m_return_var_type, nullptr, nullptr),
                "asr.verify.call.procedure_argument_matches_formal",
                which + " must return " +
                ASRUtils::get_type_code(formal->m_return_var_type) +
                ", not " +
                ASRUtils::get_type_code(actual->m_return_var_type), loc);
        }
    }

    // True if the call `x` is made through a procedure value: `m_dt` is that
    // procedure (e.g. the procedure pointer component `a(i)%f`) cast to the
    // interface `m_name`, not a passed object.
    template <typename T>
    bool is_call_through_procedure_value(const T& x) {
        if (x.m_dt == nullptr || !ASR::is_a<ASR::FunctionPointerCast_t>(*x.m_dt)) {
            return false;
        }
        require(ASR::down_cast<ASR::FunctionPointerCast_t>(x.m_dt)->m_to == x.m_name,
            "A call whose dt is a FunctionPointerCast must name the interface "
            "the cast is to");
        return true;
    }

    template <typename T>
    void verify_args(const T& x) {
        ASR::symbol_t* func_sym = ASRUtils::symbol_get_past_external(x.m_name);
        ASR::Function_t* func = nullptr;
        bool is_method = (x.m_dt != nullptr) && !is_call_through_procedure_value(x);
        bool nopass = false;
        if (func_sym && ASR::is_a<ASR::StructMethodDeclaration_t>(*func_sym)) {
            ASR::StructMethodDeclaration_t* method = ASR::down_cast<ASR::StructMethodDeclaration_t>(func_sym);
            require(is_method,
                "StructMethodDeclaration '" + std::string(method->m_name) +
                "' called without dt (not as a method).");
            ASR::symbol_t *proc = check_external
                ? ASRUtils::symbol_get_past_external(method->m_proc) : method->m_proc;
            if (proc && ASR::is_a<ASR::Function_t>(*proc)) {
                func = ASR::down_cast<ASR::Function_t>(proc);
                nopass = method->m_is_nopass;
            }
        } else if (func_sym && ASR::is_a<ASR::Function_t>(*func_sym)) {
            func = ASR::down_cast<ASR::Function_t>(func_sym);
        } else if (func_sym && ASR::is_a<ASR::Variable_t>(*func_sym)) {
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(func_sym);
            if (var->m_type_declaration) {
                auto *interface_symbol = ASRUtils::symbol_get_past_external(var->m_type_declaration);
                // Module loading verifies local structure before resolving imports.
                if (check_external || interface_symbol) {
                    require_id(interface_symbol && ASR::is_a<Function_t>(*interface_symbol),
                        "asr.verify.call.procedure_interface",
                        "A procedure variable call requires a declared function interface");
                    auto *declared = ASR::down_cast<Function_t>(interface_symbol);
                    if (!ASRUtils::is_bare_implicit_interface(*declared)) func = declared;
                }
            }
            if (is_method) {
                require(var->m_pass_attr != ASR::pass_attrType::NotMethod,
                    "Call with dt!=nullptr targets Variable '" +
                    std::string(var->m_name) +
                    "' with pass_attr=NotMethod.");
                nopass = (var->m_pass_attr == ASR::pass_attrType::NoPass);
            } else {
                require(var->m_pass_attr == ASR::pass_attrType::NotMethod,
                    "Variable '" + std::string(var->m_name) +
                    "' with pass_attr=Pass/NoPass called without dt (not as a method).");
            }
        }

        // Verify that a method call's target is actually a member of the
        // struct that dt points to.
        if (is_method && check_external) {
            verify_dt_member(x);
        }

        // Verify self argument is explicit for method calls with PASS
        if (is_method && !nopass && func) {
            size_t pass_idx = ASRUtils::get_pass_arg_index(x.m_name);
            require(x.n_args > pass_idx && x.m_args[pass_idx].m_value != nullptr,
                "Method call with PASS must supply its passed-object argument.");
        }

        if (func) {
            require(x.n_args <= func->n_args,
                "More actual arguments than formal arguments in call. "
                "call n_args=" + std::to_string(x.n_args) +
                " func n_args=" + std::to_string(func->n_args) +
                " func=" + std::string(func->m_name));

            for (size_t i = 0; i < x.n_args; i++) {
                require(i < func->n_args,
                    "More actual arguments than formal arguments in call.");
                require(ASR::is_a<ASR::Var_t>(*func->m_args[i]),
                    "Function argument must be a Var.");
                ASR::symbol_t* arg_sym = ASR::down_cast<ASR::Var_t>(func->m_args[i])->m_v;
                if (!ASR::is_a<ASR::Variable_t>(*arg_sym)) {
                    continue;
                }
                ASR::Variable_t* callee_param = ASR::down_cast<ASR::Variable_t>(arg_sym);
                auto *actual = x.m_args[i].m_value;
                auto *association = ASRUtils::association_variable(actual);
                require_id(!association || association->m_intent != intentType::In ||
                        (callee_param->m_intent != intentType::Out &&
                         callee_param->m_intent != intentType::InOut),
                    "asr.verify.association.definable",
                    "A read-only data association cannot be a defining actual argument");
                require_id(!association || !ASR::is_a<Var_t>(*actual) ||
                        (!ASRUtils::is_allocatable(callee_param->m_type) &&
                         (!ASRUtils::is_pointer(callee_param->m_type) ||
                          callee_param->m_intent == intentType::In)),
                    "asr.verify.association.actual_attributes",
                    "A data association is neither an allocation slot nor a defining pointer slot");

                // Skip detailed checks for self argument (args[0] in method calls)
                if (i == 0 && is_method && !nopass) {
                    continue;
                }

                ASR::expr_t* passed_arg_expr = x.m_args[i].m_value;

                if (passed_arg_expr == nullptr) {
                    // A template is never compiled: the nested_vars pass
                    // gives the frame dummy to the internal procedures of
                    // a host, its instances, but not to its definition.
                    if (callee_param->m_presence != ASR::presenceType::Optional &&
                            !_inside_template) {
                        require(false, "Required argument " +
                                    std::string(callee_param->m_name) +
                                    " cannot be nullptr.");
                    }
                    continue;
                }

                ASR::ttype_t *actual_type =
                    typed_expr_type(passed_arg_expr);
                ASR::ttype_t *formal_type = callee_param->m_type;
                // Derived type arguments are skipped for the same reason
                // as in the signature check above, and this also covers a
                // polymorphic argument passed as a pointer or allocatable,
                // whose type only looks like a plain struct once those
                // wrappers are stripped.
                bool struct_argument = is_struct_like_type(actual_type)
                    || is_struct_like_type(formal_type);
                bool procedure_argument = is_procedure_type(actual_type)
                    || is_procedure_type(formal_type);
                if (procedure_argument) {
                    verify_procedure_interface(
                        actual_type, formal_type,
                        "Procedure argument '" +
                        std::string(callee_param->m_name) + "'",
                        passed_arg_expr->base.loc);
                }
                // A type-bound call is checked like any other: only its
                // passed-object dummy argument is special, and the loop has
                // already skipped that one.
                if (actual_type && !diagnostics.has_error() &&
                        !ASRUtils::is_intrinsic_symbol(x.m_name) &&
                        !struct_argument &&
                        !procedure_argument) {
                    // These three describe how the implementation receives
                    // its arguments. With --implicit-interface the frontend
                    // infers an interface from one call site rather than
                    // reading a declared one, and ASR cannot yet tell the two
                    // apart, so they are only applied where the procedure
                    // itself is in hand.
                    bool callee_is_defined =
                        ASRUtils::get_FunctionType(func)->m_deftype ==
                            ASR::deftypeType::Implementation;
                    // check_equal_type strips Allocatable and Pointer.
                    // An allocatable or pointer dummy requires an actual
                    // of the same wrapper; the other direction is valid
                    // Fortran (an allocatable actual may be passed to a
                    // nonallocatable dummy). A scalar actual for an array
                    // dummy (or the converse) is invalid, except for
                    // assumed-rank and elemental. Sequence association can
                    // pass a 2-D actual to a 1-D dummy, so ranks of two
                    // arrays need not match.
                    if (callee_is_defined &&
                            ASRUtils::is_allocatable(formal_type)) {
                        require_with_loc_id(
                            ASRUtils::is_allocatable(actual_type),
                            "asr.verify.call.actual_allocatable_matches_formal",
                            "Actual argument type " +
                                ASRUtils::get_type_code(actual_type) +
                                " is not allocatable, but the dummy is " +
                                ASRUtils::get_type_code(formal_type),
                            passed_arg_expr->base.loc);
                    }
                    // A pointer dummy takes a pointer actual, except when it
                    // is INTENT(IN): that one may also take any valid target
                    // for it, and becomes associated with the actual.
                    if (callee_is_defined &&
                            ASRUtils::is_pointer(formal_type) &&
                            callee_param->m_intent != ASR::intentType::In) {
                        require_with_loc_id(
                            ASRUtils::is_pointer(actual_type),
                            "asr.verify.call.actual_pointer_matches_formal",
                            "Actual argument type " +
                                ASRUtils::get_type_code(actual_type) +
                                " is not a pointer, but the dummy is " +
                                ASRUtils::get_type_code(formal_type),
                            passed_arg_expr->base.loc);
                    }
                    bool formal_assumed_rank = ASRUtils::is_array(formal_type)
                        && ASRUtils::extract_physical_type(formal_type)
                            == ASR::array_physical_typeType::AssumedRankArray;
                    bool elemental = ASRUtils::get_FunctionType(func)
                        ->m_elemental;
                    if (callee_is_defined && !formal_assumed_rank &&
                            !elemental) {
                        bool actual_is_array =
                            ASRUtils::is_array(actual_type);
                        bool formal_is_array =
                            ASRUtils::is_array(formal_type);
                        // Sequence association: an explicit-shape or
                        // assumed-size dummy may be given an array element,
                        // which is a scalar, and then covers the actual's
                        // array from that element on. No other dummy may:
                        // an assumed-shape one takes its extents from the
                        // actual, and an allocatable or pointer one carries
                        // the actual's own storage.
                        bool formal_takes_element = false;
                        if (formal_is_array && !actual_is_array &&
                                !ASRUtils::is_allocatable(formal_type) &&
                                !ASRUtils::is_pointer(formal_type)) {
                            ASR::Array_t *formal_array =
                                ASR::down_cast<ASR::Array_t>(formal_type);
                            // Assumed size: the last extent is the caller's.
                            formal_takes_element =
                                formal_array->m_physical_type ==
                                    ASR::array_physical_typeType::PointerArray ||
                                formal_array->m_physical_type ==
                                    ASR::array_physical_typeType::UnboundedPointerArray;
                            for (size_t d = 0; d < formal_array->n_dims; d++) {
                                // Explicit shape: the dummy states its own.
                                if (formal_array->m_dims[d].m_length
                                        != nullptr) {
                                    formal_takes_element = true;
                                    break;
                                }
                            }
                        }
                        require_with_loc_id(
                            actual_is_array == formal_is_array ||
                                formal_takes_element,
                            "asr.verify.call.actual_rank_matches_formal",
                            "Actual argument type " +
                                ASRUtils::get_type_code(actual_type) +
                                " does not match formal argument rank of "
                                "type " +
                                ASRUtils::get_type_code(formal_type),
                            passed_arg_expr->base.loc);
                    }
                    require_with_loc_id(
                        ASRUtils::check_equal_type(
                            actual_type, formal_type,
                            type_context(passed_arg_expr),
                            type_context(func->m_args[i])),
                        "asr.verify.call.actual_type_matches_formal",
                        "Actual argument type " +
                            ASRUtils::get_type_code(actual_type) +
                            " does not match formal argument type " +
                            ASRUtils::get_type_code(formal_type),
                        passed_arg_expr->base.loc);
                }

                if (check_external &&
                    !ASR::is_a<ASR::FunctionType_t>(*callee_param->m_type) &&
                    (callee_param->m_intent == ASR::intentType::Out ||
                     callee_param->m_intent == ASR::intentType::InOut)) {
                    require_with_loc(ASRUtils::is_modifiable_actual_argument_expr(passed_arg_expr),
                        "Non-variable expression in variable definition context "
                        "(actual argument to INTENT = OUT/INOUT)",
                        passed_arg_expr->base.loc);

                    ASR::expr_t* unwrapped_arg = ASRUtils::get_past_physical_casts(
                        ASRUtils::get_past_buffer_cast(passed_arg_expr));
                    if (unwrapped_arg && ASR::is_a<ASR::Var_t>(*unwrapped_arg)) {
                        ASR::symbol_t* passed_sym = ASR::down_cast<ASR::Var_t>(unwrapped_arg)->m_v;
                        if (ASR::is_a<ASR::Variable_t>(*passed_sym)) {
                            ASR::Variable_t* passed_var = ASR::down_cast<ASR::Variable_t>(passed_sym);
                            require_with_loc(
                                !ASRUtils::is_intent_in_passed_to_modifying_dummy(
                                    passed_var, callee_param),
                                "Argument `" + std::string(passed_var->m_name) +
                                "` with intent(in) passed to a dummy argument with modifying intent",
                                passed_arg_expr->base.loc
                            );
                        }
                    }
                }
            }

            for (size_t i = x.n_args; i < func->n_args; i++) {
                require(ASR::is_a<ASR::Var_t>(*func->m_args[i]),
                    "Function argument must be a Var.");
                ASR::symbol_t* arg_sym = ASR::down_cast<ASR::Var_t>(func->m_args[i])->m_v;
                if (ASR::is_a<ASR::Variable_t>(*arg_sym)) {
                    ASR::Variable_t* callee_param = ASR::down_cast<ASR::Variable_t>(arg_sym);
                    // A template is never compiled: the nested_vars pass
                    // gives the frame dummy to the internal procedures of
                    // a host, its instances, but not to its definition.
                    if (callee_param->m_presence != ASR::presenceType::Optional &&
                            !_inside_template) {
                        require(false, "Required argument " +
                                    std::string(callee_param->m_name) +
                                    " cannot be nullptr.");
                    }
                }
            }
        }

        bool _inside_call_copy = _inside_call;
        _inside_call = true;
        for (size_t i=0; i<x.n_args; i++) {
            if( x.m_args[i].m_value ) {
                const ASR::asr_t* prev_bc_expr = _buffer_cast_expr;
                const ASR::Variable_t* prev_bc_dummy = _buffer_cast_dummy;
                ASR::expr_t* prev_bc_formal_expr = _buffer_cast_formal_expr;
                _buffer_cast_expr = nullptr;
                _buffer_cast_dummy = nullptr;
                _buffer_cast_formal_expr = nullptr;
                if (func && i < func->n_args && ASR::is_a<ASR::Var_t>(*func->m_args[i])) {
                    ASR::symbol_t* arg_sym = ASR::down_cast<ASR::Var_t>(func->m_args[i])->m_v;
                    if (ASR::is_a<ASR::Variable_t>(*arg_sym)) {
                        _buffer_cast_expr = &x.m_args[i].m_value->base;
                        _buffer_cast_dummy = ASR::down_cast<ASR::Variable_t>(arg_sym);
                        _buffer_cast_formal_expr = func->m_args[i];
                    }
                }
                visit_expr(*(x.m_args[i].m_value));
                _buffer_cast_expr = prev_bc_expr;
                _buffer_cast_dummy = prev_bc_dummy;
                _buffer_cast_formal_expr = prev_bc_formal_expr;
            }
        }
        _inside_call = _inside_call_copy;
    }

    void visit_BufferCast(const ASR::BufferCast_t& x) {
        require(x.m_arg != nullptr, "BufferCast arg cannot be nullptr");
        require(x.m_type != nullptr, "BufferCast type cannot be nullptr");
        require(x.m_value == nullptr, "BufferCast value must be nullptr");
        require(_inside_call, "BufferCast may only appear as a call argument");
        require(!ASR::is_a<ASR::BufferCast_t>(*x.m_arg),
            "BufferCast cannot wrap another BufferCast");
        require(!ASRUtils::is_allocatable(x.m_type) && !ASRUtils::is_pointer(x.m_type),
            "BufferCast target type cannot be allocatable or pointer");
        struct HasFunctionParamInType : public BaseWalkVisitor<HasFunctionParamInType> {
            bool found = false;
            void visit_FunctionParam(const ASR::FunctionParam_t&) { found = true; }
        };
        HasFunctionParamInType fp_checker;
        fp_checker.visit_ttype(*x.m_type);
        require(!fp_checker.found,
            "BufferCast target type must not contain unresolved FunctionParam");
        if (check_external) {
            require(&x.base.base == _buffer_cast_expr &&
                    _buffer_cast_dummy != nullptr &&
                    _buffer_cast_dummy->m_ignore_tkr != nullptr,
                "BufferCast may only appear as a direct top-level call argument for an ignore_tkr dummy");
            const ASR::ignore_tkr_t& tkr = *_buffer_cast_dummy->m_ignore_tkr;
            require(tkr.m_type || tkr.m_kind || tkr.m_rank,
                "BufferCast requires ignore_tkr type, kind, or rank relaxation on dummy");
            ASR::ttype_t* arg_full_type = ASRUtils::expr_type(x.m_arg);
            require(ASRUtils::check_ignore_tkr_type_match(
                    arg_full_type, x.m_type, tkr,
                    type_context(x.m_arg), type_context(_buffer_cast_formal_expr)),
                "BufferCast argument type is incompatible with formal type under ignore_tkr");
            ASR::ttype_t* arg_t = ASRUtils::type_get_past_allocatable_pointer(arg_full_type);
            bool formal_is_desc = ASRUtils::is_descriptor_dummy_for_ignore_tkr(_buffer_cast_dummy);
            if (formal_is_desc) {
                if (ASRUtils::is_array(arg_t)) {
                    ASR::array_physical_typeType pt = ASR::down_cast<ASR::Array_t>(arg_t)->m_physical_type;
                    require(pt == ASR::DescriptorArray || pt == ASR::AssumedRankArray,
                        "BufferCast array argument for descriptor dummy must be a descriptor array");
                    if (!tkr.m_rank && !ASRUtils::is_assumed_rank_array(x.m_type)) {
                        require(ASRUtils::extract_n_dims_from_ttype(arg_t) ==
                                ASRUtils::extract_n_dims_from_ttype(x.m_type),
                            "BufferCast descriptor argument rank must match formal rank when rank is not ignored");
                    }
                } else {
                    require(ASRUtils::is_assumed_rank_array(x.m_type),
                        "BufferCast scalar argument cannot target a non-assumed-rank descriptor dummy");
                    if (ASRUtils::is_character(*arg_t)) {
                        require(ASRUtils::get_string_type(arg_t)->m_physical_type == ASR::DescriptorString,
                            "BufferCast scalar character argument for descriptor dummy must be DescriptorString");
                    }
                }
            } else {
                if (ASRUtils::is_array(arg_t)) {
                    ASR::array_physical_typeType pt = ASR::down_cast<ASR::Array_t>(arg_t)->m_physical_type;
                    require(pt != ASR::DescriptorArray && pt != ASR::FixedSizeArray &&
                            pt != ASR::AssumedRankArray && pt != ASR::SIMDArray,
                        "BufferCast array argument for non-descriptor dummy must be physically normalized");
                }
                if (!ASRUtils::is_array(arg_t) && ASRUtils::is_character(*arg_t)) {
                    require(ASRUtils::get_string_type(arg_t)->m_physical_type != ASR::DescriptorString,
                        "BufferCast scalar character argument must be physically normalized to CChar");
                }
            }
        }
        const ASR::asr_t* prev_bc_expr = _buffer_cast_expr;
        const ASR::Variable_t* prev_bc_dummy = _buffer_cast_dummy;
        ASR::expr_t* prev_bc_formal_expr = _buffer_cast_formal_expr;
        _buffer_cast_expr = nullptr;
        _buffer_cast_dummy = nullptr;
        _buffer_cast_formal_expr = nullptr;
        BaseWalkVisitor<VerifyVisitor>::visit_BufferCast(x);
        _buffer_cast_expr = prev_bc_expr;
        _buffer_cast_dummy = prev_bc_dummy;
        _buffer_cast_formal_expr = prev_bc_formal_expr;
    }

    void visit_BitCast(const ASR::BitCast_t& x) {
        BaseWalkVisitor<VerifyVisitor>::visit_BitCast(x);
        require(!ASR::is_a<ASR::Pointer_t>(*x.m_type) &&
                !ASR::is_a<ASR::Allocatable_t>(*x.m_type),
            "BitCast result type must not be Pointer or Allocatable");
    }

    void visit_ArrayPhysicalCast(const ASR::ArrayPhysicalCast_t& x) {
        BaseWalkVisitor<VerifyVisitor>::visit_ArrayPhysicalCast(x);
        if( x.m_old != ASR::array_physical_typeType::DescriptorArray ) {
            require(x.m_new != x.m_old, "ArrayPhysicalCast is redundant, "
                "the old physical type and new physical type must be different.");
        }
        if(check_external){
            // Corner case, the rank(0) view of an assumed-rank array. Inside
            // a `rank (n)` block of `select rank`, uses of the selector are
            // wrapped in a cast with old = AssumedRankArray and new =
            // DescriptorArray, whose type is a rank n array. For `rank (0)`
            // the selector is a scalar, so the type is the scalar element
            // type, while new stays DescriptorArray: the scalar is read
            // through the data pointer of the assumed-rank descriptor. A
            // scalar has no physical type, so instead of comparing new with
            // the type, new is required to be DescriptorArray in this case.
            // It is recognized by old = AssumedRankArray and a type that is
            // not an array (`ASRUtils::is_array`).
            bool is_rank0_scalar = (x.m_old == ASR::array_physical_typeType::AssumedRankArray
                                    && !ASRUtils::is_array(x.m_type));
            if (is_rank0_scalar) {
                require(x.m_new == ASR::array_physical_typeType::DescriptorArray,
                    "the rank(0) cast of an assumed-rank array must have "
                    "DescriptorArray as its new physical type");
            } else {
                require(x.m_new == ASRUtils::extract_physical_type(x.m_type),
                    "Destination physical type conflicts with the physical type of target");
            }
            require(x.m_old == ASRUtils::extract_physical_type(ASRUtils::expr_type(x.m_arg)),
                "Old physical type conflicts with the physical type of argument " + std::to_string(x.m_old)
                + " " + std::to_string(ASRUtils::extract_physical_type(ASRUtils::expr_type(x.m_arg))));
            bool _inside_array_physical_cast_type_copy = _inside_array_physical_cast_type;
            _inside_array_physical_cast_type = true;
            bool _processing_assumed_rank_array_copy = _processing_assumed_rank_array;
            bool _processing_unbounded_pointer_array_copy = _processing_unbounded_pointer_array;
            if (x.m_old == ASR::array_physical_typeType::AssumedRankArray) {
                _processing_assumed_rank_array = true;
            }
            if (x.m_old == ASR::array_physical_typeType::UnboundedPointerArray ||
                    x.m_new == ASR::array_physical_typeType::UnboundedPointerArray) {
                // An UnboundedPointerArray has no extent, so neither does a
                // cast from or to one (as from the PointerArray of an
                // assumed-size dummy of a bind(c) procedure)
                _processing_unbounded_pointer_array = true;
            }
            visit_ttype(*x.m_type);
            _processing_assumed_rank_array = _processing_assumed_rank_array_copy;
            _processing_unbounded_pointer_array = _processing_unbounded_pointer_array_copy;
            _inside_array_physical_cast_type = _inside_array_physical_cast_type_copy;
        }
    }

    // A launch and the kernel it launches are made together, and the passes
    // between the two rewrite both: what one of them does to a kernel dummy
    // it has to do to the argument the launch passes in that position. The
    // launch is laid out argument by argument against the kernel's own
    // dummies, so the two lists have to stay the same length, and each dummy
    // has to be a variable to read that layout from.
    void verify_gpu_kernel_launch_signature(const GpuKernelLaunch_t &x,
            const ASR::Function_t &kernel) {
        std::string kernel_name(kernel.m_name);
        require_id(x.n_args == kernel.n_args,
            "asr.verify.gpu_kernel_launch.argument_count",
            "GpuKernelLaunch passes " + std::to_string(x.n_args) +
                " arguments to kernel '" + kernel_name + "', which declares " +
                std::to_string(kernel.n_args));
        for (size_t i = 0; i < x.n_args; i++) {
            std::string at = "GpuKernelLaunch argument " +
                std::to_string(i + 1) + " of '" + kernel_name + "'";
            require_id(x.m_args[i].m_value != nullptr,
                "asr.verify.gpu_kernel_launch.argument_present",
                at + " is absent; a kernel launch has no optional argument");
            ASR::symbol_t *dummy = nullptr;
            if (ASR::is_a<ASR::Var_t>(*kernel.m_args[i])) {
                dummy = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(kernel.m_args[i])->m_v);
            }
            require_id(dummy && ASR::is_a<ASR::Variable_t>(*dummy),
                "asr.verify.gpu_kernel_launch.dummy_is_a_variable",
                "the kernel dummy for " + at + " is not a variable");
            verify_gpu_kernel_launch_argument(x, at, x.m_args[i].m_value,
                ASR::down_cast<ASR::Variable_t>(dummy));
        }
    }

    // The block of bytes the host hands over for an argument is the one the
    // device reads for the dummy in that position, so the two have to
    // describe the same value. Not the same type: a kernel dummy carries the
    // data and not the descriptor, so it drops the allocatable or pointer
    // wrapper the argument may have, and the passes between the launch and
    // its expansion give the two sides different array physical types and put
    // the kernel's own arrays in a device address space. What is left, and
    // what the layout is read from, is the element type, its kind and the
    // rank.
    void verify_gpu_kernel_launch_argument(const GpuKernelLaunch_t &x,
            const std::string &at, ASR::expr_t *arg,
            ASR::Variable_t *dummy) {
        ASR::ttype_t *arg_type = ASRUtils::expr_type(arg);
        ASR::ttype_t *arg_element = ASRUtils::extract_type(arg_type);
        ASR::ttype_t *dummy_element = ASRUtils::extract_type(dummy->m_type);
        std::string mismatch = at + " is " +
            ASRUtils::type_to_str_fortran_symbol(arg_element,
                ASR::is_a<ASR::StructType_t>(*arg_element)
                    ? ASRUtils::get_struct_sym_from_struct_expr(arg)
                    : nullptr, true) +
            ", but the dummy '" + std::string(dummy->m_name) +
            "' the device reads it as is " +
            ASRUtils::type_to_str_fortran_symbol(dummy_element,
                dummy->m_type_declaration, true);
        require_id(arg_element->type == dummy_element->type,
            "asr.verify.gpu_kernel_launch.argument_element_type", mismatch);
        require_id(ASRUtils::extract_kind_from_ttype_t(arg_element) ==
                ASRUtils::extract_kind_from_ttype_t(dummy_element),
            "asr.verify.gpu_kernel_launch.argument_element_kind", mismatch);
        require_id(ASRUtils::extract_n_dims_from_ttype(arg_type) ==
                ASRUtils::extract_n_dims_from_ttype(dummy->m_type),
            "asr.verify.gpu_kernel_launch.argument_rank",
            at + " has rank " +
                std::to_string(ASRUtils::extract_n_dims_from_ttype(arg_type)) +
                ", but the dummy '" + std::string(dummy->m_name) +
                "' the device reads it as has rank " +
                std::to_string(ASRUtils::extract_n_dims_from_ttype(
                    dummy->m_type)));
        require_id(ASRUtils::is_class_type(arg_element) ==
                ASRUtils::is_class_type(dummy_element),
            "asr.verify.gpu_kernel_launch.argument_polymorphism", mismatch);
        if (ASRUtils::is_class_type(arg_element)) {
            verify_gpu_kernel_launch_class_argument(x, at, arg, arg_type);
        }
    }

    // A polymorphic argument is represented by a class container -- a type
    // descriptor beside a pointer to the data -- while the kernel is
    // generated against the declared type, so the launch hands the kernel a
    // copy of the declared type's own components rather than the container
    // itself. A container the launch cannot make that copy of would be
    // uploaded as it stands and read as the declared type, which is the
    // descriptor read as data: an unlimited polymorphic argument has no
    // declared type to copy, an array of a polymorphic type has one container
    // per element, and a declared type the launch cannot look up has no
    // components to copy. `gpu_offload` keeps such a loop on the host rather
    // than launching it, and that is what is required here.
    void verify_gpu_kernel_launch_class_argument(const GpuKernelLaunch_t &x,
            const std::string &at, ASR::expr_t *arg, ASR::ttype_t *arg_type) {
        require_id(!ASRUtils::is_unlimited_polymorphic_type(arg_type),
            "asr.verify.gpu_kernel_launch.unlimited_polymorphic_argument",
            at + " is unlimited polymorphic, which has no declared type for "
                "the device to read it as");
        require_id(!ASRUtils::is_array(arg_type),
            "asr.verify.gpu_kernel_launch.polymorphic_array_argument",
            at + " is an array of a polymorphic type, which the device would "
                "read as an array of class containers");
        ASR::symbol_t *struct_sym = ASRUtils::symbol_get_past_external(
            ASRUtils::get_struct_sym_from_struct_expr(arg));
        require_id(struct_sym && ASR::is_a<ASR::Struct_t>(*struct_sym),
            "asr.verify.gpu_kernel_launch.polymorphic_declared_type",
            at + " is polymorphic and its declared type is not known, so the "
                "device has no layout to read it as");
    }

    void verify_gpu_kernel_layout(const Function_t &x) {
        const Function_t &kernel = x;
        require_id(ASRUtils::is_device_kernel(&kernel.base),
            "asr.verify.gpu_layout.kernel",
            "only a kernel may own a GPU launch layout");
        const auto &layout = *kernel.m_gpu;
        std::set<ASR::symbol_t*> device_functions;
        for (size_t i = 0; i < layout.n_device_functions; i++) {
            ASR::symbol_t *procedure = layout.m_device_functions[i];
            require_id(procedure && ASR::is_a<ASR::Function_t>(*procedure) &&
                    ASRUtils::runs_on_device(
                        *ASR::down_cast<ASR::Function_t>(procedure)) &&
                    device_functions.insert(procedure).second,
                "asr.verify.gpu_layout.device_function",
                "the GPU call graph must contain distinct device procedures");
            const auto *function = ASR::down_cast<ASR::Function_t>(procedure);
            for (auto *callee : ASRUtils::get_called_functions(function->m_body,
                    function->n_body, true)) {
                require_id(device_functions.count(&callee->base) != 0,
                    "asr.verify.gpu_layout.device_call_order",
                    "GPU callees must precede their callers in the device call graph");
            }
        }
        for (auto *callee : ASRUtils::get_called_functions(kernel.m_body,
                kernel.n_body, true)) {
            require_id(device_functions.count(&callee->base) != 0,
                "asr.verify.gpu_layout.device_call",
                "every kernel callee must belong to the verified device call graph");
        }
        require_id(layout.m_source_argument_count >= 0 &&
                (size_t)layout.m_source_argument_count <= kernel.n_args,
            "asr.verify.gpu_layout.source_arguments",
            "GPU layout has an invalid source argument count");
        std::set<ASR::symbol_t*> bound;
        size_t offset_count = 0;
        auto verify_argument = [&](const gpu_kernel_argument_t &arg,
                bool buffer) {
            require_id(arg.m_argument_index >= 0 &&
                    (size_t)arg.m_argument_index < kernel.n_args,
                "asr.verify.gpu_layout.argument_index",
                "GPU layout argument index is outside the kernel signature");
            require_id(ASR::is_a<ASR::Var_t>(
                    *kernel.m_args[arg.m_argument_index]) &&
                    ASR::down_cast<ASR::Var_t>(
                        kernel.m_args[arg.m_argument_index])->m_v ==
                        arg.m_variable,
                "asr.verify.gpu_layout.argument_identity",
                "GPU layout must refer to the kernel dummy in its argument slot");
            require_id(arg.m_type != nullptr,
                "asr.verify.gpu_layout.argument_type",
                "GPU layout argument must have an explicit element type");
            if (arg.m_kind == gpu_argument_kindType::GpuPackedOffset) {
                require_id(!buffer && layout.m_packed &&
                        arg.m_dimension >= 0 &&
                        (size_t)arg.m_dimension < layout.n_buffers,
                    "asr.verify.gpu_layout.packed_offset",
                    "GPU packed offset must identify a buffer in a packed layout");
                offset_count++;
            } else if (arg.m_kind == gpu_argument_kindType::GpuArrayExtent) {
                require_id(!buffer && arg.m_dimension >= 0 &&
                        arg.m_dimension < ASRUtils::extract_n_dims_from_ttype(
                            ASRUtils::symbol_type(arg.m_variable)),
                    "asr.verify.gpu_layout.array_dimension",
                    "GPU array extent must identify a dimension of its argument");
            } else if (!arg.m_member) {
                require_id(buffer
                        ? (arg.m_kind == gpu_argument_kindType::GpuArray ||
                           arg.m_kind == gpu_argument_kindType::GpuStruct ||
                           arg.m_kind == gpu_argument_kindType::GpuClass)
                        : arg.m_kind == gpu_argument_kindType::GpuScalar,
                    "asr.verify.gpu_layout.argument_role",
                    "a primary GPU binding must have an array, struct, class or scalar role");
                require_id(bound.insert(arg.m_variable).second,
                    "asr.verify.gpu_layout.duplicate_argument",
                    "a GPU argument may have only one primary binding");
                bool array = ASRUtils::is_array(
                    ASRUtils::symbol_type(arg.m_variable));
                bool structure = ASR::is_a<ASR::StructType_t>(
                    *ASRUtils::extract_type(ASRUtils::symbol_type(arg.m_variable)));
                require_id(buffer == (array || structure),
                    "asr.verify.gpu_layout.argument_storage",
                    "GPU arrays and derived types must have buffer bindings");
                if (buffer) {
                    bool polymorphic = ASRUtils::is_class_type(
                        ASRUtils::extract_type(ASRUtils::symbol_type(arg.m_variable)));
                    require_id(array
                            ? arg.m_kind == gpu_argument_kindType::GpuArray
                            : arg.m_kind == (polymorphic
                                ? gpu_argument_kindType::GpuClass
                                : gpu_argument_kindType::GpuStruct),
                        "asr.verify.gpu_layout.buffer_role",
                        "a GPU buffer role must match its declared argument representation");
                }
            } else {
                require_id(buffer && ASR::is_a<ASR::Variable_t>(*arg.m_member) &&
                        (arg.m_kind == gpu_argument_kindType::GpuMemberData ||
                         arg.m_kind == gpu_argument_kindType::GpuMemberOffsets ||
                         arg.m_kind == gpu_argument_kindType::GpuMemberSizes),
                    "asr.verify.gpu_layout.member_binding",
                    "a GPU component buffer must have a component and a buffer role");
                auto *variable = ASR::down_cast<ASR::Variable_t>(arg.m_variable);
                ASR::symbol_t *declaration = ASRUtils::symbol_get_past_external(
                    variable->m_type_declaration);
                require_id(ASRUtils::is_array(variable->m_type) && declaration &&
                        ASR::is_a<ASR::Struct_t>(*declaration),
                    "asr.verify.gpu_layout.member_owner",
                    "a GPU component buffer must belong to a declared derived-type array");
                bool found = false;
                for (auto &member : ASRUtils::collect_allocatable_array_members(
                        ASR::down_cast<ASR::Struct_t>(declaration))) {
                    found |= &member.second->base == arg.m_member;
                }
                require_id(found, "asr.verify.gpu_layout.member_identity",
                    "a GPU component binding must refer to a member of its argument's type");
            }
        };
        for (size_t i = 0; i < layout.n_buffers; i++) {
            verify_argument(layout.m_buffers[i], true);
        }
        for (size_t i = 0; i < layout.n_scalars; i++) {
            verify_argument(layout.m_scalars[i], false);
        }
        require_id(bound.size() == kernel.n_args,
            "asr.verify.gpu_layout.complete_arguments",
            "every kernel dummy must have a GPU layout binding");
        require_id(offset_count == (layout.m_packed ? layout.n_buffers : 0),
            "asr.verify.gpu_layout.complete_offsets",
            "a packed GPU layout must have one offset per buffer");

        struct ExtentVariables : ASR::BaseWalkVisitor<ExtentVariables> {
            std::set<ASR::symbol_t*> variables;
            std::vector<std::string> calls;
            bool host_evaluable = true;
            void visit_expr(const ASR::expr_t &expression) {
                switch (expression.type) {
                    case ASR::exprType::IntegerConstant:
                    case ASR::exprType::LogicalConstant:
                    case ASR::exprType::Var:
                    case ASR::exprType::IntegerBinOp:
                    case ASR::exprType::IntegerUnaryMinus:
                    case ASR::exprType::IntegerCompare:
                    case ASR::exprType::IfExp:
                    case ASR::exprType::Cast:
                    case ASR::exprType::ArraySize:
                    case ASR::exprType::ArrayBound:
                    case ASR::exprType::ArrayItem:
                    case ASR::exprType::ArrayPhysicalCast:
                    case ASR::exprType::StructInstanceMember:
                    // An extent that changes from thread to thread is
                    // written over the thread index; the host evaluates it
                    // for every thread of the launch.
                    case ASR::exprType::GpuThreadIndex:
                    case ASR::exprType::GpuBlockIndex:
                    case ASR::exprType::GpuBlockSize:
                        ASR::BaseWalkVisitor<ExtentVariables>::visit_expr(expression);
                        break;
                    // max(0, n), the extent of an explicit-shape array.
                    case ASR::exprType::IntrinsicElementalFunction:
                        if (ASRUtils::is_intrinsic_max(
                                (const ASR::IntrinsicElementalFunction_t &)
                                    expression)) {
                            ASR::BaseWalkVisitor<ExtentVariables>::visit_expr(
                                expression);
                        } else {
                            host_evaluable = false;
                        }
                        break;
                    // A function without side effects, which the host
                    // calls before the launch.
                    case ASR::exprType::FunctionCall: {
                        const ASR::FunctionCall_t &call =
                            (const ASR::FunctionCall_t &)expression;
                        ASR::symbol_t *callee =
                            ASRUtils::symbol_get_past_external(call.m_name);
                        if (callee == nullptr ||
                                !ASR::is_a<ASR::Function_t>(*callee)) {
                            host_evaluable = false;
                            break;
                        }
                        if (!ASRUtils::is_side_effect_free_function(
                                *ASR::down_cast<ASR::Function_t>(callee))) {
                            host_evaluable = false;
                            break;
                        }
                        calls.push_back(ASRUtils::symbol_name(call.m_name));
                        ASR::BaseWalkVisitor<ExtentVariables>::visit_expr(expression);
                        break;
                    }
                    default: host_evaluable = false;
                }
            }
            void visit_Var(const ASR::Var_t &x) {
                variables.insert(ASRUtils::symbol_get_past_external(x.m_v));
            }
            void visit_ttype(const ASR::ttype_t &) {}
        };
        std::set<ASR::symbol_t*> source_arguments;
        for (int64_t i = 0; i < layout.m_source_argument_count; i++) {
            source_arguments.insert(
                ASR::down_cast<ASR::Var_t>(kernel.m_args[i])->m_v);
        }
        std::set<ASR::symbol_t*> workspaces, extent_parameters;
        std::map<ASR::symbol_t*, ASR::expr_t*> allocation_parameters;
        std::set<ASR::symbol_t*> address_taken;
        bool guarded_workspace = false;
        for (size_t i = 0; i < layout.n_workspaces; i++) {
            guarded_workspace |= layout.m_workspaces[i].m_allocation_if != nullptr;
        }
        if (guarded_workspace) {
            SymbolTable *root = kernel.m_symtab;
            while (root->parent) root = root->parent;
            require_id(ASRUtils::is_tu_scope(root),
                "asr.verify.gpu_layout.allocation_scope",
                "a guarded GPU workspace must have its complete program context");
            gpu_collect_address_taken(
                *ASR::down_cast2<ASR::TranslationUnit_t>(root->asr_owner),
                address_taken);
        }
        int64_t slot = (layout.m_packed ? 1 : layout.n_buffers) +
            (layout.n_scalars > 0);
        for (size_t i = 0; i < layout.n_workspaces; i++) {
            const auto &workspace = layout.m_workspaces[i];
            require_id(workspace.m_variable &&
                    ASR::is_a<ASR::Variable_t>(*workspace.m_variable) &&
                    workspaces.insert(workspace.m_variable).second,
                "asr.verify.gpu_layout.workspace_identity",
                "a GPU workspace must identify a distinct local variable");
            require_id(workspace.n_dims == (size_t)
                    ASRUtils::extract_n_dims_from_ttype(
                        ASRUtils::symbol_type(workspace.m_variable)),
                "asr.verify.gpu_layout.workspace_rank",
                "GPU workspace dimensions must match the local array rank");
            require_id(workspace.m_buffer_index == slot++,
                "asr.verify.gpu_layout.workspace_slot",
                "GPU workspace slots must follow the argument buffers");
            require_id(workspace.m_element_size ==
                    ASRUtils::extract_kind_from_ttype_t(ASRUtils::extract_type(
                        ASRUtils::symbol_type(workspace.m_variable))),
                "asr.verify.gpu_layout.workspace_element_size",
                "GPU workspace element size must match its array element kind");
            require_id((workspace.m_allocation_if != nullptr) ==
                    (workspace.m_allocation_parameter != nullptr),
                "asr.verify.gpu_layout.allocation_pair",
                "a GPU workspace allocation condition must have a captured parameter");
            if (workspace.m_allocation_if) {
                auto *condition = workspace.m_allocation_if;
                auto *parameter = workspace.m_allocation_parameter;
                require_id(ASRUtils::is_logical(*ASRUtils::expr_type(condition)) &&
                        gpu_uniform_workspace_condition(condition,
                            source_arguments, kernel.m_symtab, address_taken),
                    "asr.verify.gpu_layout.allocation_uniform",
                    "a GPU workspace allocation condition must be a stable uniform logical");
                require_id(bound.count(parameter) && !source_arguments.count(parameter) &&
                        !extent_parameters.count(parameter) &&
                        ASRUtils::check_equal_type(ASRUtils::symbol_type(parameter),
                            ASRUtils::expr_type(condition), nullptr, nullptr),
                    "asr.verify.gpu_layout.allocation_parameter",
                    "a GPU allocation condition must have a generated logical parameter");
                auto inserted = allocation_parameters.emplace(parameter, condition);
                require_id(inserted.second || gpu_same_workspace_condition(
                        inserted.first->second, condition),
                    "asr.verify.gpu_layout.allocation_capture",
                    "a shared GPU allocation parameter must capture the same condition");
                auto changed = gpu_symbols_changed_in(kernel.m_body, kernel.n_body);
                std::set<ASR::symbol_t*> refs;
                gpu_collect_value_symbols(condition, refs);
                refs.insert(parameter);
                for (auto *symbol : refs) {
                    require_id(!gpu_writes_symbol(*changed, symbol),
                        "asr.verify.gpu_layout.allocation_stable",
                        "a GPU allocation condition must not change in the kernel");
                }
                auto guards = gpu_workspace_data_guards(kernel, workspace.m_variable);
                bool dominated = false;
                for (const auto &guard : guards) {
                    bool negated;
                    auto *test = gpu_workspace_condition(guard.branch->m_test, negated);
                    bool matches = guard.on_true == workspace.m_allocation_on_true &&
                        ASR::is_a<ASR::Var_t>(*test) &&
                        ASR::down_cast<ASR::Var_t>(test)->m_v == parameter;
                    if (!matches) continue;
                    dominated = true;
                    for (auto *scope : guard.use_scopes) {
                        require_id(gpu_uniform_workspace_condition(condition,
                                source_arguments, scope, address_taken),
                            "asr.verify.gpu_layout.allocation_uniform",
                            "GPU allocation condition reads must respect use-site attributes");
                    }
                    for (const auto &site : guard.sites) {
                        require_id(gpu_uniform_workspace_condition(condition,
                                source_arguments, site.scope, address_taken),
                            "asr.verify.gpu_layout.allocation_uniform",
                            "GPU allocation conditions must respect every branch scope");
                    }
                }
                require_id(dominated &&
                        !gpu_may_be_aliased(workspace.m_variable, address_taken),
                    "asr.verify.gpu_layout.allocation_dominance",
                    "every GPU workspace data use must be guarded by its captured condition");
            }
            for (size_t d = 0; d < workspace.n_dims; d++) {
                const auto &dim = workspace.m_dims[d];
                require_id(dim.m_extent && ASRUtils::is_integer(
                        *ASRUtils::expr_type(dim.m_extent)) &&
                        !ASRUtils::is_array(ASRUtils::expr_type(dim.m_extent)),
                    "asr.verify.gpu_layout.workspace_extent",
                    "a GPU workspace extent must be an integer scalar expression");
                ExtentVariables refs;
                refs.visit_expr(*dim.m_extent);
                // The kernel depends on what its layout calls.
                function_dependencies.insert(function_dependencies.end(),
                    refs.calls.begin(), refs.calls.end());
                require_id(refs.host_evaluable,
                    "asr.verify.gpu_layout.host_evaluable_expression",
                    "a GPU workspace extent must contain only host-evaluable operations");
                for (ASR::symbol_t *symbol : refs.variables) {
                    require_id(source_arguments.count(symbol) != 0,
                        "asr.verify.gpu_layout.host_evaluable_extent",
                        "a GPU workspace extent may reference only source kernel arguments");
                }
                if (dim.m_parameter) {
                    require_id(bound.count(dim.m_parameter) &&
                            !source_arguments.count(dim.m_parameter) &&
                            !allocation_parameters.count(dim.m_parameter) &&
                            extent_parameters.insert(dim.m_parameter).second,
                        "asr.verify.gpu_layout.extent_parameter",
                        "a runtime GPU extent must have a distinct generated kernel parameter");
                    require_id(ASRUtils::check_equal_type(
                            ASRUtils::symbol_type(dim.m_parameter),
                            ASRUtils::expr_type(dim.m_extent), nullptr, nullptr),
                        "asr.verify.gpu_layout.extent_parameter_type",
                        "a GPU extent parameter must preserve the extent expression type");
                } else {
                    require_id(ASRUtils::expr_value(dim.m_extent) != nullptr,
                        "asr.verify.gpu_layout.constant_extent",
                        "a GPU extent without a parameter must be constant");
                }
            }
        }
        // The parameter giving the lanes of an iteration, when there is
        // one, follows the extent parameters: it is the last one.
        if (layout.m_lanes) {
            require_id(kernel.n_args > 0 && ASR::is_a<ASR::Var_t>(
                    *kernel.m_args[kernel.n_args - 1]) &&
                    ASR::down_cast<ASR::Var_t>(kernel.m_args[kernel.n_args - 1])
                        ->m_v == layout.m_lanes &&
                    bound.count(layout.m_lanes) &&
                    ASRUtils::is_integer(*ASRUtils::symbol_type(
                        layout.m_lanes)),
                "asr.verify.gpu_layout.lanes",
                "the lanes of a GPU kernel must be its last parameter, an "
                "integer scalar");
        }
        require_id(extent_parameters.size() + layout.m_source_argument_count
                + allocation_parameters.size()
                + (layout.m_lanes ? 1 : 0) == kernel.n_args,
            "asr.verify.gpu_layout.complete_extent_parameters",
            "every generated GPU parameter must belong to a workspace dimension or condition");
    }

    void visit_GpuKernelLaunch(const GpuKernelLaunch_t &x) {
        require_id(ASRUtils::is_device_kernel(x.m_kernel),
            "asr.verify.gpu_kernel_launch.kernel_runs_on_device",
            "GpuKernelLaunch::m_kernel '" +
                std::string(ASRUtils::symbol_name(x.m_kernel)) +
                "' must be a function that runs on the device");
        verify_gpu_kernel_launch_signature(x,
            *ASR::down_cast<ASR::Function_t>(x.m_kernel));
        const auto &kernel = *ASR::down_cast<ASR::Function_t>(x.m_kernel);
        if (kernel.m_gpu) {
            std::set<ASR::symbol_t*> actual_arguments, address_taken;
            for (int64_t i = 0; i < kernel.m_gpu->m_source_argument_count; i++) {
                gpu_collect_value_symbols(x.m_args[i].m_value, actual_arguments);
            }
            bool guarded = false;
            for (size_t w = 0; w < kernel.m_gpu->n_workspaces; w++) {
                guarded |= kernel.m_gpu->m_workspaces[w].m_allocation_if != nullptr;
            }
            if (guarded) {
                SymbolTable *root = current_symtab;
                while (root->parent) root = root->parent;
                gpu_collect_address_taken(
                    *ASR::down_cast2<ASR::TranslationUnit_t>(root->asr_owner),
                    address_taken);
                Allocator allocator(1024 * 1024);
                for (size_t w = 0; w < kernel.m_gpu->n_workspaces; w++) {
                    auto *condition = kernel.m_gpu->m_workspaces[w].m_allocation_if;
                    if (!condition) continue;
                    auto *bound = gpu_bind_kernel_expression(allocator, kernel,
                        x.m_args, kernel.m_gpu->m_source_argument_count, condition);
                    require_id(bound && gpu_uniform_workspace_condition(bound,
                            actual_arguments, current_symtab, address_taken),
                        "asr.verify.gpu_kernel_launch.allocation_binding",
                        "every GPU launch must bind a safe uniform allocation condition");
                }
            }
        }
        require_id(x.m_component_fit == nullptr ||
                ASR::is_a<ASR::Block_t>(*x.m_component_fit),
            "asr.verify.gpu_kernel_launch.component_fit_is_block",
            "GpuKernelLaunch::m_component_fit must be a Block");
        for (size_t i = 0; i < x.n_scratch; i++) {
            const ASR::gpu_scratch_buffer_t &scratch = x.m_scratch[i];
            bool in_range = scratch.m_argument_index >= 0 &&
                (size_t)scratch.m_argument_index < x.n_args;
            require_id(in_range,
                "asr.verify.gpu_kernel_launch.scratch_argument",
                "a GpuKernelLaunch scratch buffer must name an argument of "
                "the launch");
            if (!in_range) continue;
            ASR::expr_t *actual =
                x.m_args[scratch.m_argument_index].m_value;
            require_id(actual != nullptr &&
                    ASR::is_a<ASR::Var_t>(*actual) &&
                    ASRUtils::is_allocatable(ASRUtils::expr_type(actual)) &&
                    ASRUtils::is_array(ASRUtils::expr_type(actual)),
                "asr.verify.gpu_kernel_launch.scratch_actual",
                "the actual argument of a GpuKernelLaunch scratch buffer "
                "must be an allocatable array variable");
            require_id(ASRUtils::is_integer(*ASRUtils::expr_type(
                    scratch.m_size)) && (scratch.m_read_back == nullptr ||
                    ASRUtils::is_integer(*ASRUtils::expr_type(
                        scratch.m_read_back))),
                "asr.verify.gpu_kernel_launch.scratch_size",
                "the size and read-back count of a GpuKernelLaunch scratch "
                "buffer must be integers");
        }
        require_id(x.n_overwritten == x.n_overwritten_if,
            "asr.verify.gpu_kernel_launch.overwritten_count",
            "a GpuKernelLaunch must give one condition per overwritten array");
        for (size_t i = 0; i < x.n_overwritten && i < x.n_overwritten_if;
                i++) {
            require_id(ASRUtils::is_array(ASRUtils::expr_type(
                    x.m_overwritten[i])),
                "asr.verify.gpu_kernel_launch.overwritten_array",
                "an overwritten buffer of a GpuKernelLaunch must be an "
                "array");
            ASR::ttype_t *condition = ASRUtils::expr_type(
                x.m_overwritten_if[i]);
            require_id(ASRUtils::is_logical(*condition) &&
                    !ASRUtils::is_array(condition),
                "asr.verify.gpu_kernel_launch.overwritten_condition",
                "the condition of an overwritten buffer of a GpuKernelLaunch "
                "must be a scalar logical");
        }
        verify_gpu_kernel_launch_chunks(x,
            *ASR::down_cast<ASR::Function_t>(x.m_kernel));
        BaseWalkVisitor<VerifyVisitor>::visit_GpuKernelLaunch(x);
    }

    // The dimensions a launch may split into chunks (gpu_launch_dimension):
    // the bound parameters of each are scalar integer parameters of the
    // kernel, and the product of the constant extents of the dimensions a
    // chunk covers whole is positive exactly when there are dimensions to
    // split. The chunks of a launch count its iterations; one whose kernel
    // runs several threads per iteration (lanes) starts that many threads
    // per iteration of each chunk. The flag that tells the kernel whether
    // it runs the first chunk is a scalar integer parameter too, distinct
    // from the bound parameters, and only a launch that may run in chunks
    // has one.
    void verify_gpu_kernel_launch_chunks(const GpuKernelLaunch_t &x,
            const ASR::Function_t &kernel) {
        auto is_integer_parameter = [&](ASR::symbol_t *parameter) {
            for (size_t i = 0; i < kernel.n_args; i++) {
                if (!ASR::is_a<ASR::Var_t>(*kernel.m_args[i])
                        || ASR::down_cast<ASR::Var_t>(
                            kernel.m_args[i])->m_v != parameter) {
                    continue;
                }
                ASR::ttype_t *type = ASRUtils::symbol_type(parameter);
                return ASRUtils::is_integer(*type)
                    && !ASRUtils::is_array(type);
            }
            return false;
        };
        for (size_t i = 0; i < x.n_chunk_dimensions; i++) {
            const ASR::gpu_launch_dimension_t &dim = x.m_chunk_dimensions[i];
            require_id(is_integer_parameter(dim.m_start_parameter)
                    && is_integer_parameter(dim.m_end_parameter),
                "asr.verify.gpu_kernel_launch.chunk_parameter_kind",
                "the bound parameters of a GpuKernelLaunch chunk dimension "
                "must be scalar integer parameters of its kernel");
        }
        require_id(x.n_chunk_dimensions == 0
                ? x.m_chunk_fixed_iterations == 0
                : x.m_chunk_fixed_iterations > 0,
            "asr.verify.gpu_kernel_launch.chunk_fixed_iterations",
            "a GpuKernelLaunch with chunk dimensions must have positive "
            "chunk_fixed_iterations, and one without must have 0");
        if (x.m_first_chunk_parameter != nullptr) {
            require_id(x.n_chunk_dimensions > 0,
                "asr.verify.gpu_kernel_launch.first_chunk_without_chunks",
                "only a GpuKernelLaunch with chunk dimensions can have a "
                "first chunk parameter");
            require_id(is_integer_parameter(x.m_first_chunk_parameter),
                "asr.verify.gpu_kernel_launch.first_chunk_parameter_kind",
                "the first chunk parameter of a GpuKernelLaunch must be a "
                "scalar integer parameter of its kernel");
            bool is_bound = false;
            for (size_t i = 0; i < x.n_chunk_dimensions; i++) {
                const ASR::gpu_launch_dimension_t &dim =
                    x.m_chunk_dimensions[i];
                is_bound = is_bound
                    || x.m_first_chunk_parameter == dim.m_start_parameter
                    || x.m_first_chunk_parameter == dim.m_end_parameter;
            }
            require_id(!is_bound,
                "asr.verify.gpu_kernel_launch.first_chunk_bound_parameter",
                "the first chunk parameter of a GpuKernelLaunch cannot be a "
                "bound parameter of one of its chunk dimensions");
        }
    }

    // The procedure whose code `scope` belongs to, past the BLOCK and
    // ASSOCIATE constructs in it, or nullptr.
    static const ASR::Function_t* enclosing_function(SymbolTable *scope) {
        while (scope != nullptr && scope->asr_owner != nullptr &&
                scope->asr_owner->type == ASR::asrType::symbol) {
            ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(
                scope->asr_owner);
            if (ASR::is_a<ASR::Function_t>(*owner)) {
                return ASR::down_cast<ASR::Function_t>(owner);
            }
            if (!ASR::is_a<ASR::Block_t>(*owner) &&
                    !ASR::is_a<ASR::AssociateBlock_t>(*owner)) {
                return nullptr;
            }
            scope = scope->parent;
        }
        return nullptr;
    }

    // A device heap allocation takes its elements with an atomic add to
    // the next free element of an arena, an element of the integer(4)
    // heap state, and gets the old value back. Only device code has one.
    void visit_GpuAtomicFetchAdd(const GpuAtomicFetchAdd_t &x) {
        const ASR::Function_t *fn = enclosing_function(current_symtab);
        require_id(fn != nullptr && ASRUtils::is_device_only_function(*fn),
            "asr.verify.gpu_atomic_fetch_add.device_code",
            "GpuAtomicFetchAdd is only allowed in device code");
        ASR::expr_t *target = ASRUtils::get_past_array_physical_cast(
            x.m_target);
        require_id(ASR::is_a<ASR::ArrayItem_t>(*target),
            "asr.verify.gpu_atomic_fetch_add.target_array_element",
            "GpuAtomicFetchAdd::m_target must be an element of an array");
        auto is_int4 = [](ASR::ttype_t *t) {
            return t != nullptr && ASR::is_a<ASR::Integer_t>(*t) &&
                ASR::down_cast<ASR::Integer_t>(t)->m_kind == 4;
        };
        require_id(is_int4(ASRUtils::expr_type(x.m_target)),
            "asr.verify.gpu_atomic_fetch_add.target_type",
            "GpuAtomicFetchAdd::m_target must be an integer(4) scalar");
        require_id(is_int4(ASRUtils::expr_type(x.m_increment)),
            "asr.verify.gpu_atomic_fetch_add.increment_type",
            "GpuAtomicFetchAdd::m_increment must be an integer(4) scalar");
        require_id(is_int4(x.m_type),
            "asr.verify.gpu_atomic_fetch_add.result_type",
            "GpuAtomicFetchAdd::m_type must be integer(4), the type of "
            "its target");
        require_id(x.m_value == nullptr,
            "asr.verify.gpu_atomic_fetch_add.value",
            "GpuAtomicFetchAdd has no compile-time value");
        BaseWalkVisitor<VerifyVisitor>::visit_GpuAtomicFetchAdd(x);
    }

    // The combination of a reduction of elements of arrays on the device
    // (gpu_offload_array_reduction.h): only device code has one, every item
    // combines a contribution into an element of its type, an integer or a
    // real of kind 4 or 8, with an operation the device combines, and the
    // scratch buffer is an integer(8) array.
    void visit_GpuReduceCombine(const GpuReduceCombine_t &x) {
        const ASR::Function_t *fn = enclosing_function(current_symtab);
        require_id(fn != nullptr && ASRUtils::is_device_only_function(*fn),
            "asr.verify.gpu_reduce_combine.device_code",
            "GpuReduceCombine is only allowed in device code");
        for (size_t i = 0; i < x.n_items; i++) {
            const ASR::gpu_reduce_item_t &item = x.m_items[i];
            require_id(ASR::is_a<ASR::ArrayItem_t>(
                    *ASRUtils::get_past_array_physical_cast(item.m_target)),
                "asr.verify.gpu_reduce_combine.target",
                "GpuReduceCombine item target must be an element of an "
                "array");
            ASR::ttype_t *t = ASRUtils::expr_type(item.m_target);
            int kind = ASRUtils::extract_kind_from_ttype_t(t);
            require_id((ASRUtils::is_integer(*t) || ASRUtils::is_real(*t))
                    && (kind == 4 || kind == 8)
                    && ASRUtils::check_equal_type(t,
                        ASRUtils::expr_type(item.m_value), item.m_target,
                        item.m_value),
                "asr.verify.gpu_reduce_combine.type",
                "GpuReduceCombine item must be an integer or a real of kind "
                "4 or 8, and its value of the same type");
            require_id(item.m_initial == nullptr
                    || (ASRUtils::expr_value(item.m_initial) != nullptr
                        && ASRUtils::check_equal_type(t,
                            ASRUtils::expr_type(item.m_initial),
                            item.m_target, item.m_initial)),
                "asr.verify.gpu_reduce_combine.initial",
                "GpuReduceCombine item initial value must be a constant of "
                "the type of its target");
            require_id(item.m_op == ASR::reduction_opType::ReduceAdd
                    || item.m_op == ASR::reduction_opType::ReduceMul
                    || item.m_op == ASR::reduction_opType::ReduceMIN
                    || item.m_op == ASR::reduction_opType::ReduceMAX,
                "asr.verify.gpu_reduce_combine.op",
                "GpuReduceCombine item must add, multiply, or take the "
                "minimum or the maximum");
        }
        require_id(x.m_first == nullptr
                || ASRUtils::is_integer(*ASRUtils::expr_type(x.m_first)),
            "asr.verify.gpu_reduce_combine.first",
            "GpuReduceCombine::m_first must be an integer");
        require_id(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_threads)),
            "asr.verify.gpu_reduce_combine.threads",
            "GpuReduceCombine::m_threads must be an integer");
        // The items not combined with atomic updates go through the scratch
        // buffer.
        bool needs_scratch = false;
        for (size_t i = 0; i < x.n_items; i++) {
            needs_scratch = needs_scratch
                || !gpu_reduce_item_atomic(x.m_items[i]);
        }
        require_id(needs_scratch == (x.m_scratch != nullptr),
            "asr.verify.gpu_reduce_combine.scratch",
            "GpuReduceCombine::m_scratch is present exactly when an item is "
            "not combined with atomic updates");
        if (x.m_scratch != nullptr) {
            ASR::ttype_t *scratch = ASRUtils::expr_type(x.m_scratch);
            require_id(ASR::is_a<ASR::Var_t>(*x.m_scratch)
                    && ASRUtils::is_array(scratch)
                    && ASRUtils::extract_n_dims_from_ttype(scratch) == 1
                    && ASRUtils::is_integer(*ASRUtils::extract_type(scratch))
                    && ASRUtils::extract_kind_from_ttype_t(scratch) == 8,
                "asr.verify.gpu_reduce_combine.scratch",
                "GpuReduceCombine::m_scratch must be an integer(8) array");
        }
        BaseWalkVisitor<VerifyVisitor>::visit_GpuReduceCombine(x);
    }

    // The lanes of an iteration exist only in a kernel laid out to run
    // each iteration on several of them (gpu_vector_lanes.cpp).
    bool in_kernel_with_lanes() {
        const ASR::Function_t *fn = enclosing_function(current_symtab);
        return fn != nullptr && fn->m_gpu != nullptr
            && fn->m_gpu->m_lanes != nullptr;
    }
    void visit_GpuLaneBarrier(const GpuLaneBarrier_t &x) {
        require_id(in_kernel_with_lanes(), "asr.verify.gpu_lanes.kernel",
            "GpuLaneBarrier is only allowed in a GPU kernel with lanes");
        BaseWalkVisitor<VerifyVisitor>::visit_GpuLaneBarrier(x);
    }
    void visit_GpuLaneIndex(const GpuLaneIndex_t &x) {
        require_id(in_kernel_with_lanes(), "asr.verify.gpu_lanes.kernel",
            "GpuLaneIndex is only allowed in a GPU kernel with lanes");
        require_id(ASRUtils::is_integer(*x.m_type) && x.m_value == nullptr,
            "asr.verify.gpu_lanes.index",
            "GpuLaneIndex must be an integer without a compile-time value");
        BaseWalkVisitor<VerifyVisitor>::visit_GpuLaneIndex(x);
    }
    void visit_GpuLaneBroadcast(const GpuLaneBroadcast_t &x) {
        require_id(in_kernel_with_lanes(), "asr.verify.gpu_lanes.kernel",
            "GpuLaneBroadcast is only allowed in a GPU kernel with lanes");
        ASR::ttype_t *t = ASRUtils::expr_type(x.m_arg);
        require_id(!ASRUtils::is_array(t) && (ASRUtils::is_integer(*t)
                || ASRUtils::is_real(*t) || ASRUtils::is_logical(*t))
                && ASRUtils::check_equal_type(t, x.m_type, nullptr, nullptr)
                && x.m_value == nullptr,
            "asr.verify.gpu_lanes.broadcast",
            "GpuLaneBroadcast must broadcast an integer, real or logical "
            "scalar of its own type");
        BaseWalkVisitor<VerifyVisitor>::visit_GpuLaneBroadcast(x);
    }

    // In a kernel with lanes, the lanes of an iteration combine what they
    // hold; in a kernel without, the 32 threads of a warp do (the threads
    // of a reduction share a slot per warp, gpu_offload.cpp).
    void visit_GpuLaneReduce(const GpuLaneReduce_t &x) {
        const ASR::Function_t *fn = enclosing_function(current_symtab);
        require_id(fn != nullptr && ASRUtils::get_exec_space(*fn)
                == ASR::exec_spaceType::Kernel,
            "asr.verify.gpu_lanes.kernel",
            "GpuLaneReduce is only allowed in a GPU kernel");
        ASR::ttype_t *t = ASRUtils::expr_type(x.m_arg);
        require_id(!ASRUtils::is_array(t) && (ASRUtils::is_integer(*t)
                || ASRUtils::is_real(*t))
                && ASRUtils::check_equal_type(t, x.m_type, nullptr, nullptr)
                && (x.m_op == ASR::reduction_opType::ReduceAdd
                    || x.m_op == ASR::reduction_opType::ReduceMul
                    || x.m_op == ASR::reduction_opType::ReduceMIN
                    || x.m_op == ASR::reduction_opType::ReduceMAX)
                && x.m_value == nullptr && x.m_width >= 0 && x.m_width <= 32
                && (x.m_width & (x.m_width - 1)) == 0,
            "asr.verify.gpu_lanes.reduce",
            "GpuLaneReduce must combine an integer or real scalar of its own "
            "type with +, *, min or max, over the lanes of the iteration or "
            "groups of a power of two of them up to 32");
        BaseWalkVisitor<VerifyVisitor>::visit_GpuLaneReduce(x);
    }
    // Records the function and module dependencies that a call to
    // `name` as a subroutine introduces in the current scope.
    void record_subroutine_call_dependencies(ASR::symbol_t *name) {
        ASR::symbol_t* asr_owner_sym = nullptr;
        if(current_symtab->asr_owner &&  ASR::is_a<ASR::symbol_t>(*current_symtab->asr_owner) ) {
            asr_owner_sym = ASR::down_cast<ASR::symbol_t>(current_symtab->asr_owner);
        }

        SymbolTable* temp_scope = current_symtab;

        if (asr_owner_sym &&
            !ASR::is_a<ASR::ExternalSymbol_t>(*name) &&
            !ASR::is_a<ASR::Variable_t>(*name)) {
            while (temp_scope->parent && temp_scope->asr_owner &&
                   ASR::is_a<ASR::symbol_t>(*temp_scope->asr_owner)) {
                ASR::symbol_t* temp_owner_sym =
                    ASR::down_cast<ASR::symbol_t>(temp_scope->asr_owner);
                if (!ASR::is_a<ASR::AssociateBlock_t>(*temp_owner_sym) &&
                    !ASR::is_a<ASR::Block_t>(*temp_owner_sym)) {
                    break;
                }
                temp_scope = temp_scope->parent;
            }
            if (!ASRUtils::is_scope_between(ASRUtils::symbol_parent_symtab(name),
                    current_symtab, temp_scope)) {
                function_dependencies.push_back(std::string(ASRUtils::symbol_name(name)));
            }
        }

        if( ASR::is_a<ASR::ExternalSymbol_t>(*name) ) {
            ASR::ExternalSymbol_t* ext_name = ASR::down_cast<ASR::ExternalSymbol_t>(name);
            if( ext_name->m_external && ASR::is_a<ASR::Module_t>(*ASRUtils::get_asr_owner(ext_name->m_external)) ) {
                module_dependencies.push_back(std::string(ext_name->m_module_name));
            }
        }
    }

    void visit_SubroutineCall(const SubroutineCall_t &x) {
        require(symtab_in_scope(current_symtab, x.m_name),
            "SubroutineCall::m_name '" + std::string(symbol_name(x.m_name)) + "' cannot point outside of its symbol table");
        if (check_external) {
            ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_name);
            if (ASR::is_a<ASR::Variable_t>(*s)) {
                ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(s);
                require(v->m_type_declaration && ASR::is_a<ASR::Function_t>(*ASRUtils::symbol_get_past_external(v->m_type_declaration)),
                    "SubroutineCall::m_name '" + std::string(symbol_name(x.m_name)) + "' is a Variable, but does not point to Function");
                require(ASR::is_a<ASR::FunctionType_t>(*ASRUtils::type_get_past_pointer(v->m_type)),
                    "SubroutineCall::m_name '" + std::string(symbol_name(x.m_name)) + "' is a Variable, but the type is not FunctionType");
            } else {
                require(ASR::is_a<ASR::Function_t>(*s) ||
                        ASR::is_a<ASR::StructMethodDeclaration_t>(*s),
                    "SubroutineCall::m_name '" + std::string(symbol_name(x.m_name)) + "' must be a Function or StructMethodDeclaration.");
                require(!ASR::is_a<ASR::Function_t>(*s) ||
                        !ASRUtils::is_bare_implicit_interface(*ASR::down_cast<ASR::Function_t>(s)),
                    "SubroutineCall::m_name '" + std::string(symbol_name(x.m_name)) + "' was declared external with no interface; the call must reference the signature inferred at this call site.");
            }
            // A CALL statement discards no result, because a procedure
            // invoked by one has none to discard.
            ASR::symbol_t *called = s;
            if (ASR::is_a<ASR::StructMethodDeclaration_t>(*called)) {
                called = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::StructMethodDeclaration_t>(
                        called)->m_proc);
            }
            if (called != nullptr && ASR::is_a<ASR::Function_t>(*called)) {
                require_id(ASR::down_cast<ASR::Function_t>(
                        called)->m_return_var == nullptr,
                    "asr.verify.call.subroutine_returns_nothing",
                    "SubroutineCall::m_name '" +
                    std::string(symbol_name(x.m_name)) +
                    "' returns a value, so it cannot be called as a "
                    "subroutine");
            }
        }

        record_subroutine_call_dependencies(x.m_name);

        verify_args(x);
        verify_frame_actuals(x);
        if (check_string_length_arguments) verify_hidden_string_length_actuals(x);
    }

    void visit_AssociateBlockCall(const AssociateBlockCall_t &x) {
        require(symtab_in_scope(current_symtab, x.m_m),
            "AssociateBlockCall::m_name '" + std::string(symbol_name(x.m_m)) +
                "' cannot point outside of its symbol table");
        require_id(ASR::is_a<ASR::AssociateBlock_t>(*x.m_m),
            "asr.verify.associate_block_call.target_is_associate_block",
            "AssociateBlockCall::m_m '" + std::string(symbol_name(x.m_m)) +
            "' must be an associate block");
    }

    ASR::symbol_t *get_parent_type_dt(ASR::symbol_t *dt) {
        ASR::symbol_t *parent = nullptr;
        switch (dt->type) {
            case (ASR::symbolType::Struct): {
                dt = ASRUtils::symbol_get_past_external(dt);
                ASR::Struct_t* der_type = ASR::down_cast<ASR::Struct_t>(dt);
                parent = der_type->m_parent;
                break;
            }
            default :
                require_with_loc(false,
                    "m_dt::m_v::m_type must point to a StructType type",
                    dt->base.loc);
        }
        return parent;
    }

    void visit_PointerNullConstant(const PointerNullConstant_t& x) {
        require(x.m_type != nullptr, "null() must have a type");
        visit_ttype(*x.m_type);
        if ( x.m_var_expr != nullptr ) {
            visit_expr(*x.m_var_expr);
        }
    }

    void visit_IntegerConstant(const IntegerConstant_t& x) {
        if (x.m_type != nullptr && ASRUtils::is_integer(*x.m_type) &&
                ASRUtils::extract_kind_from_ttype_t(x.m_type) == 16) {
            require(ASRUtils::int128_constant_unpack(x.m_n) != nullptr,
                "an integer(16) IntegerConstant must point to a 128-bit payload");
        }
        BaseWalkVisitor<VerifyVisitor>::visit_IntegerConstant(x);
    }

    // Whether `v` is the value of a real(4) number, as the constants of kind 4
    // hold: a result computed in double must be rounded before it is stored.
    static bool is_real4_value(double v) {
        return std::isnan(v) || ASRUtils::round_to_kind_double(v, 4) == v;
    }

    void visit_RealConstant(const RealConstant_t& x) {
        require(ASRUtils::extract_kind_from_ttype_t(x.m_type) != 4 ||
                is_real4_value(x.m_r),
            "the value of a real(4) RealConstant must be rounded to real(4)");
        BaseWalkVisitor<VerifyVisitor>::visit_RealConstant(x);
    }

    void visit_ComplexConstant(const ComplexConstant_t& x) {
        require(ASRUtils::is_complex(*x.m_type),
            "ComplexConstant::m_type must be a complex type");
        require(!ASRUtils::is_array(x.m_type),
            "ComplexConstant::m_type must not be an array");
        if (ASRUtils::complex_constant_is_r16(&x)) {
            require(ASRUtils::real_constant_unpack_r16(x.m_re) != nullptr &&
                    ASRUtils::real_constant_unpack_r16(x.m_im) != nullptr,
                "the parts of a complex(16) ComplexConstant must point to "
                "binary128 values");
        }
        require(ASRUtils::extract_kind_from_ttype_t(x.m_type) != 4 ||
                (is_real4_value(x.m_re) && is_real4_value(x.m_im)),
            "the parts of a complex(4) ComplexConstant must be rounded to "
            "real(4)");
        BaseWalkVisitor<VerifyVisitor>::visit_ComplexConstant(x);
    }

    void visit_ComplexConstructor(const ComplexConstructor_t& x) {
        if (x.m_value != nullptr) {
            // A complex(10) constant is a ComplexConstructor from two
            // real(10) constants, as a ComplexConstant holds no x87 parts.
            require(ASR::is_a<ASR::ComplexConstant_t>(*x.m_value) ||
                    (ASRUtils::extract_kind_from_ttype_t(x.m_type) == 10 &&
                     ASR::is_a<ASR::ComplexConstructor_t>(*x.m_value)),
                "ComplexConstructor::m_value must be a ComplexConstant");
        }
        BaseWalkVisitor<VerifyVisitor>::visit_ComplexConstructor(x);
    }

    void visit_FunctionType(const FunctionType_t& x) {

        #define verify_nonscoped_ttype(ttype) non_global_symbol_visited = false; \
            visit_ttype(*ttype); \
            require(non_global_symbol_visited == false, \
                    "ASR::ttype_t in ASR::FunctionType" \
                    " cannot be tied to a scope."); \

        _is_return_type_string = false;
        if (x.m_return_var_type) {
            _is_return_type_string = ASRUtils::is_character(*x.m_return_var_type);
        }

        for( size_t i = 0; i < x.n_arg_types; i++ ) {
            verify_nonscoped_ttype(x.m_arg_types[i]);
        }
        if( x.m_return_var_type ) {
            verify_nonscoped_ttype(x.m_return_var_type);
        }
        require_id(x.m_deftype != ASR::deftypeType::ImplicitInterface ||
                x.n_arg_types == 0,
            "asr.verify.function_type.implicit_interface_has_no_arg_types",
            "a procedure type with an implicit interface must not list "
            "argument types");
    }

    // A FunctionPointerCast views a procedure through another procedure type:
    // either an interface symbol `to` whose signature is the cast's type, or,
    // without `to`, the opaque procedure type.
    void visit_FunctionPointerCast(const FunctionPointerCast_t &x) {
        BaseWalkVisitor<VerifyVisitor>::visit_FunctionPointerCast(x);
        require_id(ASR::is_a<ASR::FunctionType_t>(*x.m_type),
            "asr.verify.function_pointer_cast.type_is_procedure",
            "FunctionPointerCast type must be a procedure type");
        // The argument's type can only be taken once ExternalSymbols are
        // resolved: while a modfile is loaded the argument can be a
        // use-associated procedure of a module that is not loaded yet.
        if (check_external) {
            require_id(as_procedure_type(ASRUtils::expr_type(x.m_arg)) != nullptr,
                "asr.verify.function_pointer_cast.arg_is_procedure",
                "FunctionPointerCast argument must be a procedure");
        }
        if (x.m_to == nullptr) {
            require_id(ASRUtils::is_opaque_procedure_type(x.m_type),
                "asr.verify.function_pointer_cast.no_interface_is_opaque",
                "FunctionPointerCast without an interface must cast to the "
                "opaque procedure type");
            return;
        }
        require(symtab_in_scope(current_symtab, x.m_to),
            "FunctionPointerCast::m_to '" + std::string(symbol_name(x.m_to)) +
            "' cannot point outside of its symbol table");
        if (!check_external) return;
        ASR::symbol_t *to = ASRUtils::symbol_get_past_external(x.m_to);
        require_id(ASR::is_a<ASR::Function_t>(*to),
            "asr.verify.function_pointer_cast.interface_is_function",
            "FunctionPointerCast interface must be a procedure");
        if (!ASR::is_a<ASR::Function_t>(*to) ||
                !ASR::is_a<ASR::FunctionType_t>(*x.m_type)) {
            return;
        }
        ASR::Function_t *to_fn = ASR::down_cast<ASR::Function_t>(to);
        require_id(!ASRUtils::is_bare_implicit_interface(*to_fn),
            "asr.verify.function_pointer_cast.interface_is_explicit",
            "FunctionPointerCast interface '" + std::string(to_fn->m_name) +
            "' must be explicit");
        require_id(ASR::down_cast<ASR::FunctionType_t>(x.m_type)->n_arg_types
                == to_fn->n_args,
            "asr.verify.function_pointer_cast.type_matches_interface",
            "FunctionPointerCast type must have the arguments of interface '" +
            std::string(to_fn->m_name) + "'");
    }

    // A `storage_size` with a compile-time value is a TypeInquiry. Only that
    // of a character whose length is not a compile-time constant stays an
    // IntrinsicElementalFunction, which the intrinsic_function pass lowers
    // to the length of the character in bits.
    void verify_storage_size(const ASR::IntrinsicElementalFunction_t& x) {
        require_id(x.n_args == 1,
            "asr.verify.storage_size.one_argument",
            "StorageSize must have exactly one argument");
        if (x.n_args != 1) return;
        ASR::ttype_t* arg_type = ASRUtils::extract_type(
            ASRUtils::expr_type(x.m_args[0]));
        bool is_poly = ASRUtils::is_class_type(arg_type);
        require_id(ASR::is_a<ASR::String_t>(*arg_type) || is_poly,
            "asr.verify.storage_size.character_argument",
            "StorageSize without a compile-time value must have a character "
            "argument; any other storage_size is a TypeInquiry");
        require_id(ASR::is_a<ASR::Integer_t>(*x.m_type),
            "asr.verify.storage_size.scalar_integer_result",
            "StorageSize must have a scalar integer type");
        if (!is_poly) {
            require_id(!check_intrinsic_function,
                "asr.verify.storage_size.lowered",
                "StorageSize must be lowered by the intrinsic_function pass");
        }
    }

    void visit_IntrinsicElementalFunction(const ASR::IntrinsicElementalFunction_t& x) {
        if( !check_external ) {
            BaseWalkVisitor<VerifyVisitor>::visit_IntrinsicElementalFunction(x);
            return ;
        }
        ASRUtils::verify_function verify_ = ASRUtils::IntrinsicElementalFunctionRegistry
            ::get_verify_function(x.m_intrinsic_id);
        LCOMPILERS_ASSERT(verify_ != nullptr);
        verify_(x, diagnostics);
        if (x.m_intrinsic_id == static_cast<int64_t>(
                ASRUtils::IntrinsicElementalFunctions::StorageSize)) {
            verify_storage_size(x);
        }
        bool _inside_call_copy = _inside_call;
        _inside_call = true;
        BaseWalkVisitor<VerifyVisitor>::visit_IntrinsicElementalFunction(x);
        _inside_call = _inside_call_copy;
    }

    void visit_IntrinsicImpureFunction(const ASR::IntrinsicImpureFunction_t& x) {
        if (check_external) {
            ASRUtils::verify_impure_function verify_ = ASRUtils::IntrinsicImpureFunctionRegistry
                ::get_verify_function(x.m_impure_intrinsic_id);
            if (verify_) {
                verify_(x, diagnostics);
            }
        }
        BaseWalkVisitor<VerifyVisitor>::visit_IntrinsicImpureFunction(x);
    }

    void visit_IntrinsicArrayFunction(const ASR::IntrinsicArrayFunction_t& x) {
        if( !check_external ) {
            BaseWalkVisitor<VerifyVisitor>::visit_IntrinsicArrayFunction(x);
            return ;
        }
        ASRUtils::verify_array_function verify_ = ASRUtils::IntrinsicArrayFunctionRegistry
            ::get_verify_function(x.m_arr_intrinsic_id);
        LCOMPILERS_ASSERT(verify_ != nullptr);
        verify_(x, diagnostics);
        bool _inside_call_copy = _inside_call;
        _inside_call = true;
        BaseWalkVisitor<VerifyVisitor>::visit_IntrinsicArrayFunction(x);
        _inside_call = _inside_call_copy;
    }

    void visit_FunctionCall(const FunctionCall_t &x) {
        require(x.m_name,
            "FunctionCall::m_name must be present");
        variable_dependencies.push_back(std::string(ASRUtils::symbol_name(x.m_name)));
        if (x.m_dt) {
            visit_expr(*x.m_dt);
        }
        ASR::symbol_t* asr_owner_sym = nullptr;
        if(current_symtab->asr_owner &&  ASR::is_a<ASR::symbol_t>(*current_symtab->asr_owner) ) {
            asr_owner_sym = ASR::down_cast<ASR::symbol_t>(current_symtab->asr_owner);
        }

        SymbolTable* temp_scope = current_symtab;

        if (asr_owner_sym &&
            !ASR::is_a<ASR::ExternalSymbol_t>(*x.m_name) &&
            !ASR::is_a<ASR::Variable_t>(*x.m_name)) {
            while (temp_scope->parent && temp_scope->asr_owner &&
                   ASR::is_a<ASR::symbol_t>(*temp_scope->asr_owner)) {
                ASR::symbol_t* temp_owner_sym =
                    ASR::down_cast<ASR::symbol_t>(temp_scope->asr_owner);
                if (!ASR::is_a<ASR::AssociateBlock_t>(*temp_owner_sym) &&
                    !ASR::is_a<ASR::Block_t>(*temp_owner_sym)) {
                    break;
                }
                temp_scope = temp_scope->parent;
            }
            if (!ASRUtils::is_scope_between(ASRUtils::symbol_parent_symtab(x.m_name),
                    current_symtab, temp_scope)) {
                function_dependencies.push_back(std::string(ASRUtils::symbol_name(x.m_name)));
            }
        }
        if (_return_var_or_intent_out  && _processing_dims &&
            temp_scope->get_counter() != ASRUtils::symbol_parent_symtab(x.m_name)->get_counter() &&
            !ASR::is_a<ASR::ExternalSymbol_t>(*x.m_name)) {
            function_dependencies.push_back(std::string(ASRUtils::symbol_name(x.m_name)));
        }

        if( ASR::is_a<ASR::ExternalSymbol_t>(*x.m_name) ) {
            ASR::ExternalSymbol_t* x_m_name = ASR::down_cast<ASR::ExternalSymbol_t>(x.m_name);
            if( x_m_name->m_external && ASR::is_a<ASR::Module_t>(*ASRUtils::get_asr_owner(x_m_name->m_external)) ) {
                module_dependencies.push_back(std::string(x_m_name->m_module_name));
            }
        }

        require(symtab_in_scope(current_symtab, x.m_name),
            "FunctionCall::m_name `" + std::string(symbol_name(x.m_name)) +
            "` cannot point outside of its symbol table");
        // Check both `name` and `orig_name` that `orig_name` points
        // to GenericProcedure (if applicable), both external and non
        // external
        const ASR::symbol_t *fn = ASRUtils::symbol_get_past_external(x.m_name);
        if (check_external) {
            require(ASR::is_a<ASR::Function_t>(*fn) ||
                    (ASR::is_a<ASR::Variable_t>(*fn) &&
                    ASR::is_a<ASR::FunctionType_t>(*ASRUtils::type_get_past_pointer(ASRUtils::symbol_type(fn)))) ||
                    ASR::is_a<ASR::StructMethodDeclaration_t>(*fn),
                "FunctionCall::m_name must be a Function or Variable with FunctionType");
        }

        if( fn && ASR::is_a<ASR::Function_t>(*fn) ) {
            ASR::Function_t* fn_ = ASR::down_cast<ASR::Function_t>(fn);
            require(fn_->m_return_var != nullptr,
                    "FunctionCall::m_name " + std::string(fn_->m_name) +
                    " must be returning a non-void value.");
            require(!ASRUtils::is_bare_implicit_interface(*fn_),
                    "FunctionCall::m_name " + std::string(fn_->m_name) +
                    " was declared external with no interface; the call must"
                    " reference the signature inferred at this call site.");
            // The call site's result type is what the surrounding expression
            // was typed against; the callee's is what the call actually
            // produces. Where they disagree, the two disagree about the call.
            ASR::ttype_t *returned = typed_expr_type(fn_->m_return_var);
            if (returned != nullptr && x.m_type != nullptr &&
                    !ASRUtils::is_intrinsic_symbol(x.m_name) &&
                    !is_struct_like_type(returned) &&
                    !is_struct_like_type(x.m_type) &&
                    !is_procedure_type(returned) &&
                    !is_procedure_type(x.m_type)) {
                require_id(ASRUtils::check_equal_type(x.m_type, returned,
                        nullptr, type_context(fn_->m_return_var)),
                    "asr.verify.call.result_type_matches_callee",
                    "FunctionCall to '" + std::string(fn_->m_name) +
                    "' has type " + ASRUtils::get_type_code(x.m_type) +
                    ", but the function returns " +
                    ASRUtils::get_type_code(returned));
            }
        }
        verify_args(x);
        verify_frame_actuals(x);
        if (check_string_length_arguments) verify_hidden_string_length_actuals(x);
        visit_ttype(*x.m_type);
    }

    // An interned type is shared by every expression and symbol of that
    // type, so changing it in place would change all of them.
    void visit_ttype(const ttype_t &x) {
        if (x.intern_id != 0 && static_cast<uint32_t>(
                ASR::ttype_intern_hash(&x)) != x.intern_hash) {
            require_with_loc(false,
                "an interned type was changed after it was interned",
                x.base.loc);
        }
        BaseWalkVisitor<VerifyVisitor>::visit_ttype(x);
    }

    void visit_TypeParameter(const TypeParameter_t &x) {
        if (_inside_template) return;
        for (auto *scope = current_symtab; scope; scope = scope->parent) {
            if (scope->asr_owner && ASR::is_a<ASR::symbol_t>(*scope->asr_owner) &&
                    ASR::is_a<ASR::Requirement_t>(
                        *ASR::down_cast<ASR::symbol_t>(scope->asr_owner))) return;
        }
        for (auto *scope = current_symtab; scope; scope = scope->parent) {
            if (!scope->asr_owner || !ASR::is_a<ASR::symbol_t>(*scope->asr_owner)) continue;
            auto *owner = ASR::down_cast<ASR::symbol_t>(scope->asr_owner);
            require_id(!ASR::is_a<ASR::Program_t>(*owner),
                "asr.verify.type_parameter.concrete_executable",
                "A concrete executable cannot contain an unresolved type parameter");
            if (ASR::is_a<ASR::Function_t>(*owner)) {
                require_id(ASRUtils::get_FunctionType(owner)->m_deftype !=
                        ASR::deftypeType::Implementation,
                    "asr.verify.type_parameter.concrete_executable",
                    "A concrete executable cannot contain an unresolved type parameter");
                return;
            }
        }
    }

    void visit_StructType(const StructType_t& x) {
        if (!visited_struct_types[current_symtab].insert(&x).second) {
            return;
        }
        for (size_t i = 0; i < x.n_data_member_types; i++) {
            visit_member_type(*x.m_data_member_types[i]);
        }
    }

    void visit_ArrayConstructor(const ArrayConstructor_t& x) {
        require(ASRUtils::is_array(x.m_type),
            "Type of ArrayConstructor must be an array");
        if (x.m_struct_var != nullptr) {
            require(ASR::is_a<ASR::Var_t>(*x.m_struct_var),
                "ArrayConstructor::m_struct_vars must be nullptr or var to struct symbol");
        }
        // Every element ends up in one array, so they all have to be the
        // element type the constructor claims. A pass that lowers the
        // constructor builds an assignment per element and asserts on the
        // first one whose type does not match, rather than diagnosing it.
        ASR::ttype_t *element = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable_pointer(x.m_type));
        if (element != nullptr && !diagnostics.has_error() &&
                !is_struct_like_type(element) && !is_procedure_type(element)) {
            for (size_t i = 0; i < x.n_args; i++) {
                ASR::ttype_t *arg = typed_expr_type(x.m_args[i]);
                if (arg == nullptr || ASRUtils::is_array(arg)) continue;
                if (is_struct_like_type(arg) || is_procedure_type(arg)) {
                    continue;
                }
                require_with_loc_id(
                    ASRUtils::check_equal_type(arg, element, nullptr, nullptr),
                    "asr.verify.array_constructor.element_type_matches",
                    "ArrayConstructor element " + std::to_string(i + 1) +
                    " has type " + ASRUtils::get_type_code(arg) +
                    ", but the constructor builds an array of " +
                    ASRUtils::get_type_code(element),
                    x.m_args[i]->base.loc);
            }
        }
        BaseWalkVisitor<VerifyVisitor>::visit_ArrayConstructor(x);
    }

    // The number of dummies of `fn`, without the hidden lengths that the
    // string_length_arguments pass adds after them.
    static size_t explicit_dummy_count(const Function_t &fn) {
        size_t n_hidden = count_hidden_string_lengths(fn);
        if (n_hidden == 0 || fn.n_args < n_hidden) {
            return fn.n_args;
        }
        for (size_t i = fn.n_args - n_hidden; i < fn.n_args; i++) {
            if (!ASR::is_a<ASR::Var_t>(*fn.m_args[i])) {
                return fn.n_args;
            }
            ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(fn.m_args[i])->m_v);
            if (!ASR::is_a<ASR::Variable_t>(*sym) ||
                    !ASR::down_cast<ASR::Variable_t>(sym)->m_value_attr ||
                    !is_hidden_string_length_type(
                        ASR::down_cast<ASR::Variable_t>(sym)->m_type)) {
                return fn.n_args;
            }
        }
        return fn.n_args - n_hidden;
    }

    // The Function a defined output procedure or its callback resolves to:
    // a type-bound procedure is reached through its declaration.
    static ASR::Function_t *dtio_function(ASR::symbol_t *sym) {
        ASR::symbol_t *s = ASRUtils::symbol_get_past_external(sym);
        if (s != nullptr && ASR::is_a<ASR::StructMethodDeclaration_t>(*s)) {
            s = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::StructMethodDeclaration_t>(s)->m_proc);
        }
        if (s == nullptr || !ASR::is_a<ASR::Function_t>(*s)) return nullptr;
        return ASR::down_cast<ASR::Function_t>(s);
    }

    void visit_StringFormat(const StringFormat_t& x) {
        require(x.m_kind != ASR::string_format_kindType::FormatFortranLeadingBlank
                || x.m_fmt == nullptr,
            "StringFormat::m_fmt must be nil for FormatFortranLeadingBlank");
        require(x.n_dtio_bindings == 0
                || x.m_kind == ASR::string_format_kindType::FormatFortran
                || x.m_kind == ASR::string_format_kindType::FormatFortranLeadingBlank,
            "StringFormat::m_dtio_bindings must be empty unless the format kind is FormatFortran or FormatFortranLeadingBlank");
        if (x.m_dtio_unit) {
            require(x.n_dtio_bindings > 0,
                "StringFormat::m_dtio_unit must be nil when m_dtio_bindings is empty");
            // A use-associated unit has no type until its module is
            // resolved.
            bool unit_type_known = check_external ||
                !ASR::is_a<ASR::Var_t>(*x.m_dtio_unit) ||
                !ASR::is_a<ASR::ExternalSymbol_t>(
                    *ASR::down_cast<ASR::Var_t>(x.m_dtio_unit)->m_v);
            if (unit_type_known) {
                require(ASRUtils::is_integer(*ASRUtils::expr_type(x.m_dtio_unit))
                        && !ASRUtils::is_array(ASRUtils::expr_type(x.m_dtio_unit)),
                    "StringFormat::m_dtio_unit must be an integer scalar");
            }
            require(ASR::is_a<ASR::Var_t>(*x.m_dtio_unit)
                    || ASR::is_a<ASR::IntegerConstant_t>(*x.m_dtio_unit),
                "StringFormat::m_dtio_unit must be a Var or an IntegerConstant");
        }
        for (size_t i = 0; i < x.n_dtio_bindings; i++) {
            const ASR::dtio_binding_t &b = x.m_dtio_bindings[i];
            require_with_loc(b.m_type_declaration != nullptr && b.m_procedure != nullptr,
                "StringFormat::m_dtio_bindings entries must have a type declaration and a procedure",
                b.loc);
            if (b.m_type_declaration == nullptr || b.m_procedure == nullptr) continue;
            require_with_loc(symtab_in_scope(current_symtab, b.m_procedure),
                "StringFormat::m_dtio_bindings procedure '" +
                    std::string(symbol_name(b.m_procedure)) +
                    "' cannot point outside of its symbol table",
                b.loc);
            if (b.m_callback) {
                require_with_loc(symtab_in_scope(current_symtab, b.m_callback),
                    "StringFormat::m_dtio_bindings callback '" +
                        std::string(symbol_name(b.m_callback)) +
                        "' cannot point outside of its symbol table",
                    b.loc);
            }
            if (check_external) {
                ASR::symbol_t *type_decl = ASRUtils::symbol_get_past_external(
                    b.m_type_declaration);
                require_with_loc(type_decl != nullptr && ASR::is_a<ASR::Struct_t>(*type_decl),
                    "StringFormat::m_dtio_bindings type declaration must be a Struct",
                    b.loc);
                ASR::symbol_t *proc = ASRUtils::symbol_get_past_external(b.m_procedure);
                require_with_loc(proc != nullptr && (ASR::is_a<ASR::Function_t>(*proc)
                        || ASR::is_a<ASR::StructMethodDeclaration_t>(*proc)),
                    "StringFormat::m_dtio_bindings procedure '" +
                        std::string(symbol_name(b.m_procedure)) +
                        "' must be a Function or StructMethodDeclaration",
                    b.loc);
                ASR::Function_t *proc_fn = dtio_function(b.m_procedure);
                require_with_loc(proc_fn != nullptr
                        && explicit_dummy_count(*proc_fn) == 6
                        && proc_fn->m_return_var == nullptr,
                    "StringFormat::m_dtio_bindings procedure '" +
                        std::string(symbol_name(b.m_procedure)) +
                        "' must be a subroutine with six dummy arguments",
                    b.loc);
                if (b.m_callback) {
                    ASR::symbol_t *cb = ASRUtils::symbol_get_past_external(b.m_callback);
                    require_with_loc(cb != nullptr && ASR::is_a<ASR::Function_t>(*cb)
                            && explicit_dummy_count(*ASR::down_cast<ASR::Function_t>(cb)) == 7
                            && ASR::down_cast<ASR::Function_t>(cb)->m_return_var == nullptr,
                        "StringFormat::m_dtio_bindings callback '" +
                            std::string(symbol_name(b.m_callback)) +
                            "' must be a subroutine with seven dummy arguments",
                        b.loc);
                }
                for (size_t j = 0; j < i; j++) {
                    const ASR::dtio_binding_t &prev = x.m_dtio_bindings[j];
                    require_with_loc(prev.m_type_declaration == nullptr
                            || ASRUtils::symbol_get_past_external(prev.m_type_declaration) != type_decl
                            || prev.m_polymorphic != b.m_polymorphic,
                        "StringFormat::m_dtio_bindings has two entries for the same type declaration and polymorphism",
                        b.loc);
                }
            }
            record_subroutine_call_dependencies(b.m_procedure);
        }
        if (check_string_format_array_args) {
            if (x.m_fmt) verify_string_format_array_arg(x.m_fmt);
            for (size_t i = 0; i < x.n_args && !input_formats.count(&x); i++) {
                verify_string_format_array_arg(x.m_args[i]);
            }
        }
        BaseWalkVisitor<VerifyVisitor>::visit_StringFormat(x);
    }

    // After the string_format_array_args pass, the array items of an output
    // statement, and an internal file that is an array, are contiguous data
    // too. An array item of an input statement is defined in place: it is
    // contiguous data, or it is transferred element by element through its
    // descriptor when it is not contiguous by construction. An implied DO
    // loop transfers its items one element at a time.
    void verify_transfer_arrays(ASR::expr_t* unit, ASR::expr_t** values,
            size_t n_values, bool input) {
        if (unit) {
            verify_contiguous_array_data(unit, "data_transfer.internal_file",
                "an internal file that is an array");
        }
        for (size_t i = 0; i < n_values; i++) {
            if (ASR::is_a<ASR::ImpliedDoLoop_t>(*values[i])) continue;
            if (input && ASR::is_a<ASR::StringFormat_t>(*values[i])) {
                ASR::StringFormat_t* sf = ASR::down_cast<ASR::StringFormat_t>(values[i]);
                input_formats.insert(sf);
                verify_transfer_arrays(nullptr, sf->m_args, sf->n_args, input);
                continue;
            }
            ASR::ttype_t* type = ASRUtils::expr_type(values[i]);
            if (input && ASRUtils::is_array(type) && !ASRUtils::is_allocatable(type)) {
                ASR::array_physical_typeType phys = ASRUtils::extract_physical_type(type);
                if (phys == ASR::array_physical_typeType::DescriptorArray ||
                        phys == ASR::array_physical_typeType::AssumedRankArray) {
                    continue;
                }
            }
            verify_contiguous_array_data(values[i], "data_transfer.array_item",
                "an array item of a data transfer statement");
        }
    }

    void verify_association_definable(expr_t *value) {
        auto *association = ASRUtils::association_variable(value);
        if (association) {
            require_with_loc_id(association->m_intent != intentType::In,
                "asr.verify.association.definable",
                "A read-only construct association cannot appear in a variable definition context",
                value->base.loc);
        }
    }

    void verify_io_item_definable(expr_t *item, bool input) {
        if (!item) return;
        if (ASR::is_a<ImpliedDoLoop_t>(*item)) {
            auto *loop = ASR::down_cast<ImpliedDoLoop_t>(item);
            verify_association_definable(loop->m_var);
            for (size_t i = 0; i < loop->n_values; i++) {
                verify_io_item_definable(loop->m_values[i], input);
            }
        } else if (!input && ASR::is_a<StringFormat_t>(*item)) {
            auto *format = ASR::down_cast<StringFormat_t>(item);
            for (size_t i = 0; i < format->n_args; i++) {
                verify_io_item_definable(format->m_args[i], false);
            }
        } else if (input) {
            verify_association_definable(item);
        }
    }

    void visit_FileWrite(const FileWrite_t& x) {
        for (auto *output : {x.m_iostat, x.m_iomsg, x.m_id}) {
            verify_association_definable(output);
        }
        auto *unit_type = typed_expr_type(x.m_unit);
        if (unit_type && ASRUtils::is_character(*unit_type)) verify_association_definable(x.m_unit);
        for (size_t i = 0; i < x.n_values; i++) verify_io_item_definable(x.m_values[i], false);
        // Formatted output writes derived-type items with defined output
        // through StringFormat::m_dtio_bindings; m_overloaded is only for
        // unformatted output.
        require(!x.m_is_formatted || x.m_overloaded == nullptr,
            "FileWrite::m_overloaded must be nil for formatted output");
        require(x.m_overloaded == nullptr || x.n_values == 0,
            "FileWrite::m_values must be empty when m_overloaded is set");
        // Unformatted output has no record terminator. On an unformatted
        // FileWrite, `end` can only be the empty string: the statement writes
        // a part of a record that a later FileWrite to the same unit
        // completes.
        require(x.m_is_formatted || x.m_end == nullptr ||
            (is_a<StringConstant_t>(*x.m_end) &&
                down_cast<StringConstant_t>(x.m_end)->m_s[0] == '\0'),
            "FileWrite::m_end of unformatted output must be nil or an empty "
            "StringConstant");
        require(x.m_overloaded != nullptr || x.m_iostat == nullptr ||
            ASRUtils::extract_kind_from_ttype_t(
                ASRUtils::type_get_past_pointer(
                    ASRUtils::expr_type(x.m_iostat))) == 4,
            "FileWrite::m_iostat for non-overloaded output must be integer(4)");
        if (check_string_format_array_args && !x.m_overloaded && !x.m_nml) {
            verify_transfer_arrays(x.m_unit, x.m_values, x.n_values, false);
        }
        BaseWalkVisitor<VerifyVisitor>::visit_FileWrite(x);
    }

    void visit_FileRead(const FileRead_t& x) {
        require(x.m_overloaded == nullptr || x.n_values == 0,
            "FileRead::m_values must be empty when m_overloaded is set");
        require(x.n_body == 0 || (x.n_values == 0 && x.m_overloaded == nullptr
                && x.m_nml == nullptr),
            "FileRead::m_body must be the only input list of the statement");
        for (auto *output : {x.m_iostat, x.m_iomsg, x.m_size, x.m_id}) {
            verify_association_definable(output);
        }
        for (size_t i = 0; i < x.n_values; i++) verify_io_item_definable(x.m_values[i], true);
        if (x.m_nml && check_external) {
            auto *group = ASRUtils::symbol_get_past_external(x.m_nml);
            require(group && ASR::is_a<Namelist_t>(*group), "FileRead requires a namelist group");
            auto *namelist = ASR::down_cast<Namelist_t>(group);
            for (size_t i = 0; i < namelist->n_var_list; i++) {
                auto *variable = ASRUtils::get_variable_from_symbol(
                    ASRUtils::symbol_get_past_external(namelist->m_var_list[i]));
                require_id(!variable || variable->m_storage != storage_typeType::Association ||
                        variable->m_intent != intentType::In,
                    "asr.verify.association.definable",
                    "A read-only construct association cannot be a namelist input item");
            }
        }
        if (check_string_format_array_args && !x.m_overloaded && !x.m_nml) {
            verify_transfer_arrays(x.m_unit, x.m_values, x.n_values, true);
        }
        bool inside_read_body_copy = inside_read_body;
        inside_read_body = x.n_body > 0;
        BaseWalkVisitor<VerifyVisitor>::visit_FileRead(x);
        inside_read_body = inside_read_body_copy;
    }

    bool inside_read_body = false;

    void visit_FileReadItem(const FileReadItem_t& x) {
        require(inside_read_body, "FileReadItem must be in the body of a FileRead");
        verify_io_item_definable(x.m_value, true);
        require((x.m_last == nullptr) == (x.m_count == nullptr) &&
                (x.m_count == nullptr || (ASR::is_a<ASR::ArrayItem_t>(*x.m_value) &&
                    ASR::is_a<ASR::ArrayItem_t>(*x.m_last))),
            "FileReadItem::m_count needs the first and the last array element");
        if (check_string_format_array_args) {
            ASR::expr_t* value = x.m_value;
            verify_transfer_arrays(nullptr, &value, 1, true);
        }
        BaseWalkVisitor<VerifyVisitor>::visit_FileReadItem(x);
    }

    void visit_FileOpen(const FileOpen_t &x) {
        verify_association_definable(x.m_iostat);
        verify_association_definable(x.m_iomsg);
        BaseWalkVisitor<VerifyVisitor>::visit_FileOpen(x);
    }

    void visit_FileClose(const FileClose_t &x) {
        verify_association_definable(x.m_iostat);
        verify_association_definable(x.m_iomsg);
        BaseWalkVisitor<VerifyVisitor>::visit_FileClose(x);
    }

    void visit_FileBackspace(const FileBackspace_t &x) {
        verify_association_definable(x.m_iostat);
        verify_association_definable(x.m_iomsg);
        BaseWalkVisitor<VerifyVisitor>::visit_FileBackspace(x);
    }

    void visit_FileRewind(const FileRewind_t &x) {
        verify_association_definable(x.m_iostat);
        verify_association_definable(x.m_iomsg);
        BaseWalkVisitor<VerifyVisitor>::visit_FileRewind(x);
    }

    void visit_FileEndfile(const FileEndfile_t &x) {
        verify_association_definable(x.m_iostat);
        verify_association_definable(x.m_iomsg);
        BaseWalkVisitor<VerifyVisitor>::visit_FileEndfile(x);
    }

    void visit_Flush(const Flush_t &x) {
        require(!x.m_ignore_unconnected
                || (!x.m_err && !x.m_iomsg && !x.m_iostat),
            "Flush::m_ignore_unconnected excludes m_err, m_iomsg and m_iostat");
        verify_association_definable(x.m_iostat);
        verify_association_definable(x.m_iomsg);
        BaseWalkVisitor<VerifyVisitor>::visit_Flush(x);
    }

    // After the string_format_array_args pass, an array that a StringFormat
    // formats is its contiguous data, with all its dimensions.
    void verify_string_format_array_arg(ASR::expr_t* arg) {
        verify_contiguous_array_data(arg, "string_format.array_argument",
            "an array argument of StringFormat");
    }

    void verify_contiguous_array_data(ASR::expr_t* arg, const std::string& id,
            const std::string& what) {
        ASR::ttype_t* type = ASRUtils::expr_type(arg);
        if (!ASRUtils::is_array(type)) return;
        require_with_loc_id(ASRUtils::extract_physical_type(type) ==
                ASR::array_physical_typeType::PointerArray,
            "asr.verify." + id + "_not_pointer_array",
            what + " must be a PointerArray after the "
            "string_format_array_args pass", arg->base.loc);
        ASR::dimension_t* dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, dims);
        for (size_t i = 0; i < n_dims; i++) {
            require_with_loc_id(dims[i].m_start != nullptr && dims[i].m_length != nullptr,
                "asr.verify." + id + "_dimension_missing",
                what + " must have all its dimensions after the "
                "string_format_array_args pass", arg->base.loc);
        }
    }

    void visit_ArrayConstant(const ArrayConstant_t& x) {
        require(ASRUtils::is_array(x.m_type),
            "Type of ArrayConstant must be an array");

        ASR::ttype_t* inner = ASRUtils::type_get_past_array(x.m_type);
        if (ASRUtils::is_character(*inner)) {
            int64_t len;
            require(ASRUtils::extract_value(ASR::down_cast<ASR::String_t>(inner)->m_len, len), "Constant array of strings should have constant string length");
        }
        int64_t n_data = ASRUtils::get_ArrayConstant_data_size(x.m_type);
        require(n_data == x.m_n_data, "ArrayConstant::m_n_data must match the byte size of the array");
        visit_ttype(*x.m_type);
    }

    void visit_dimension(const dimension_t &x) {
        if (_inside_array_physical_cast_type && !_inside_call
                && !_processing_assumed_rank_array
                && !_processing_unbounded_pointer_array) {
            require_with_loc(x.m_length != nullptr && x.m_start != nullptr,
                    "Dimensions in ArrayPhysicalCast must be present if not inside a call",
                    x.loc);
        }
        // Reset the flag before visiting dimension expressions so that
        // nested types (e.g. the selector's allocatable array type
        // referenced by ArrayBound/ArraySize nodes) are not subject
        // to the ArrayPhysicalCast dimension check.
        bool _inside_array_physical_cast_type_copy = _inside_array_physical_cast_type;
        _inside_array_physical_cast_type = false;
        if (x.m_start) {
            if(check_external){
                require_with_loc(ASRUtils::is_integer(
                    *ASRUtils::expr_type(x.m_start)),
                    "Start dimension must be a signed integer", x.loc);
            }
            visit_expr(*x.m_start);
        }

        if (x.m_length) {
            if(check_external){
                require_with_loc(ASRUtils::is_integer(
                    *ASRUtils::expr_type(x.m_length)),
                    "Length dimension must be a signed integer", x.loc);
            }
            visit_expr(*x.m_length);
        }
        _inside_array_physical_cast_type = _inside_array_physical_cast_type_copy;
    }

    void visit_Integer(const Integer_t &x) {
        if (diagnostics.has_error()) return;
        require_id(
            x.m_kind == 1 || x.m_kind == 2 ||
            x.m_kind == 4 || x.m_kind == 8 || x.m_kind == 16 ||
            x.m_kind >= 1000,
            "asr.verify.type.integer_kind_supported",
            "Integer kind " + std::to_string(x.m_kind) +
                " is not supported");
    }

    void visit_UnsignedInteger(const UnsignedInteger_t &x) {
        if (diagnostics.has_error()) return;
        require_id(
            x.m_kind == 1 || x.m_kind == 2 ||
            x.m_kind == 4 || x.m_kind == 8 || x.m_kind >= 1000,
            "asr.verify.type.unsigned_integer_kind_supported",
            "UnsignedInteger kind " + std::to_string(x.m_kind) +
                " is not supported");
    }

    void visit_Real(const Real_t &x) {
        if (diagnostics.has_error()) return;
        require_id(
            x.m_kind == 4 || x.m_kind == 8 || x.m_kind == 10 ||
                x.m_kind == 16 || x.m_kind >= 1000,
            "asr.verify.type.real_kind_supported",
            "Real kind " + std::to_string(x.m_kind) +
                " is not supported");
    }

    void visit_Complex(const Complex_t &x) {
        if (diagnostics.has_error()) return;
        require_id(
            x.m_kind == 4 || x.m_kind == 8 || x.m_kind == 10 ||
                x.m_kind == 16 || x.m_kind >= 1000,
            "asr.verify.type.complex_kind_supported",
            "Complex kind " + std::to_string(x.m_kind) +
                " is not supported");
    }

    void visit_Logical(const Logical_t &x) {
        if (diagnostics.has_error()) return;
        require_id(
            x.m_kind == 1 || x.m_kind == 2 ||
            x.m_kind == 4 || x.m_kind == 8 || x.m_kind >= 1000,
            "asr.verify.type.logical_kind_supported",
            "Logical kind " + std::to_string(x.m_kind) +
                " is not supported");
    }

    // An assumed rank array has no shape of its own: its rank is only known
    // from the `select rank` block that selects it. An operation on one has
    // no result shape, so the frontend must first pin the rank down with an
    // ArrayPhysicalCast away from AssumedRankArray. Reaching an operation
    // without that cast means the rank was never resolved, and every later
    // stage reads the operand as rank 0.
    void verify_operand_not_assumed_rank(const char *name,
            const char *position, ASR::ttype_t *type, const Location &loc) {
        if (type == nullptr) return;
        require_with_loc_id(
            !ASRUtils::is_assumed_rank_array(type),
            "asr.verify.operation.operand_not_assumed_rank",
            std::string(name) + " " + position + " is an assumed rank "
                "array, which has no known rank; it must be cast to a "
                "descriptor array first",
            loc);
    }

    // An operation combines two operands of one type into a result of that
    // type, and a comparison combines two operands of one type into a
    // logical. The frontend guarantees this by inserting explicit Cast
    // nodes, so a disagreement means the graph came from somewhere that did
    // not, and the backend must not paper over it: LLVM rejects the module
    // it produces from such a node. Array shape is not compared, since an
    // elemental operation legitimately mixes ranks.
    void verify_binary_operands(const char *name, ASR::expr_t *left,
            ASR::expr_t *right, ASR::ttype_t *result, bool is_compare,
            const Location &loc) {
        if (diagnostics.has_error()) return;
        ASR::ttype_t *left_type = typed_expr_type(left);
        ASR::ttype_t *right_type = typed_expr_type(right);
        if (left_type == nullptr || right_type == nullptr) return;
        verify_operand_not_assumed_rank(name, "left operand", left_type, loc);
        verify_operand_not_assumed_rank(name, "right operand", right_type, loc);
        if (diagnostics.has_error()) return;
        if (is_procedure_type(left_type) || is_procedure_type(right_type)
                || is_struct_like_type(left_type)
                || is_struct_like_type(right_type)) {
            return;
        }
        ASR::ttype_t *left_scalar = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable_pointer(left_type));
        ASR::ttype_t *right_scalar = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable_pointer(right_type));
        // Only a kind disagreement inside one type family is checked. The
        // frontend still emits a few operations whose operands differ in
        // family, such as a real minus an integer, and the backend converts
        // those; a kind disagreement is what it cannot lower.
        if (left_scalar->type != right_scalar->type) return;
        require_with_loc_id(
            ASRUtils::check_equal_type(
                left_scalar, right_scalar, nullptr, nullptr),
            "asr.verify.binary_op.operand_types_match",
            std::string(name) + " operand types " +
                ASRUtils::get_type_code(left_scalar) + " and " +
                ASRUtils::get_type_code(right_scalar) + " do not match",
            loc);
        if (is_compare || result == nullptr) return;
        ASR::ttype_t *result_scalar = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable_pointer(result));
        if (left_scalar->type != result_scalar->type) return;
        require_with_loc_id(
            ASRUtils::check_equal_type(
                left_scalar, result_scalar, nullptr, nullptr),
            "asr.verify.binary_op.result_type_matches_operands",
            std::string(name) + " result type " +
                ASRUtils::get_type_code(result_scalar) +
                " does not match operand type " +
                ASRUtils::get_type_code(left_scalar),
            loc);
    }

    void visit_IntegerBinOp(const IntegerBinOp_t &x) {
        verify_binary_operands("IntegerBinOp", x.m_left, x.m_right, x.m_type,
            false, x.base.base.loc);
        BaseWalkVisitor<VerifyVisitor>::visit_IntegerBinOp(x);
    }

    void visit_UnsignedIntegerBinOp(const UnsignedIntegerBinOp_t &x) {
        verify_binary_operands("UnsignedIntegerBinOp", x.m_left, x.m_right, x.m_type,
            false, x.base.base.loc);
        BaseWalkVisitor<VerifyVisitor>::visit_UnsignedIntegerBinOp(x);
    }

    void visit_RealBinOp(const RealBinOp_t &x) {
        verify_binary_operands("RealBinOp", x.m_left, x.m_right, x.m_type,
            false, x.base.base.loc);
        BaseWalkVisitor<VerifyVisitor>::visit_RealBinOp(x);
    }

    void visit_ComplexBinOp(const ComplexBinOp_t &x) {
        verify_binary_operands("ComplexBinOp", x.m_left, x.m_right, x.m_type,
            false, x.base.base.loc);
        BaseWalkVisitor<VerifyVisitor>::visit_ComplexBinOp(x);
    }

    void visit_LogicalBinOp(const LogicalBinOp_t &x) {
        verify_binary_operands("LogicalBinOp", x.m_left, x.m_right, x.m_type,
            false, x.base.base.loc);
        BaseWalkVisitor<VerifyVisitor>::visit_LogicalBinOp(x);
    }

    void visit_IntegerCompare(const IntegerCompare_t &x) {
        verify_binary_operands("IntegerCompare", x.m_left, x.m_right, x.m_type,
            true, x.base.base.loc);
        BaseWalkVisitor<VerifyVisitor>::visit_IntegerCompare(x);
    }

    void visit_UnsignedIntegerCompare(const UnsignedIntegerCompare_t &x) {
        verify_binary_operands("UnsignedIntegerCompare", x.m_left, x.m_right, x.m_type,
            true, x.base.base.loc);
        BaseWalkVisitor<VerifyVisitor>::visit_UnsignedIntegerCompare(x);
    }

    void visit_RealCompare(const RealCompare_t &x) {
        verify_binary_operands("RealCompare", x.m_left, x.m_right, x.m_type,
            true, x.base.base.loc);
        BaseWalkVisitor<VerifyVisitor>::visit_RealCompare(x);
    }

    void visit_ComplexCompare(const ComplexCompare_t &x) {
        verify_binary_operands("ComplexCompare", x.m_left, x.m_right, x.m_type,
            true, x.base.base.loc);
        BaseWalkVisitor<VerifyVisitor>::visit_ComplexCompare(x);
    }

    void visit_LogicalCompare(const LogicalCompare_t &x) {
        verify_binary_operands("LogicalCompare", x.m_left, x.m_right, x.m_type,
            true, x.base.base.loc);
        BaseWalkVisitor<VerifyVisitor>::visit_LogicalCompare(x);
    }

    void verify_unary_operand(const char *name, ASR::expr_t *arg,
            const Location &loc) {
        if (diagnostics.has_error()) return;
        verify_operand_not_assumed_rank(name, "argument",
            typed_expr_type(arg), loc);
    }

    void visit_IntegerUnaryMinus(const IntegerUnaryMinus_t &x) {
        verify_unary_operand("IntegerUnaryMinus", x.m_arg, x.base.base.loc);
        BaseWalkVisitor<VerifyVisitor>::visit_IntegerUnaryMinus(x);
    }

    void visit_UnsignedIntegerUnaryMinus(const UnsignedIntegerUnaryMinus_t &x) {
        verify_unary_operand("UnsignedIntegerUnaryMinus", x.m_arg,
            x.base.base.loc);
        BaseWalkVisitor<VerifyVisitor>::visit_UnsignedIntegerUnaryMinus(x);
    }

    void visit_RealUnaryMinus(const RealUnaryMinus_t &x) {
        verify_unary_operand("RealUnaryMinus", x.m_arg, x.base.base.loc);
        BaseWalkVisitor<VerifyVisitor>::visit_RealUnaryMinus(x);
    }

    void visit_ComplexUnaryMinus(const ComplexUnaryMinus_t &x) {
        verify_unary_operand("ComplexUnaryMinus", x.m_arg, x.base.base.loc);
        BaseWalkVisitor<VerifyVisitor>::visit_ComplexUnaryMinus(x);
    }

    template <typename T>
    void verify_complex_part(const T &x, const std::string &node_name) {
        if (ASRUtils::is_array(x.m_type)) {
            ASR::ttype_t* arg_type = ASRUtils::expr_type(x.m_arg);
            require_with_loc(ASRUtils::is_array(arg_type),
                node_name + " with array result type must have an array argument",
                x.base.base.loc);
            require_with_loc(
                ASRUtils::extract_physical_type(x.m_type) ==
                    ASR::array_physical_typeType::DescriptorArray,
                node_name + " with array result type must have DescriptorArray physical type",
                x.base.base.loc);
            require_with_loc(
                ASRUtils::extract_physical_type(arg_type) ==
                    ASR::array_physical_typeType::DescriptorArray,
                node_name + " with array result type must have a DescriptorArray argument",
                x.base.base.loc);
        }
    }

    void visit_ComplexRe(const ComplexRe_t &x) {
        verify_complex_part(x, "ComplexRe");
        BaseWalkVisitor<VerifyVisitor>::visit_ComplexRe(x);
    }

    void visit_ComplexIm(const ComplexIm_t &x) {
        verify_complex_part(x, "ComplexIm");
        BaseWalkVisitor<VerifyVisitor>::visit_ComplexIm(x);
    }

    // A StructConstructor's arguments fill the type's members in
    // declaration order, parent members first, and a later pass lowers it
    // into one assignment per member. A type that disagrees with its member
    // therefore surfaces as a broken assignment inside that pass rather than
    // here, so it is checked up front. The pass also indexes the member list
    // positionally, so a count mismatch is a memory error waiting to happen.
    //
    // A StructConstant is lowered directly by the backends, which read each
    // argument as a value of its member, so its arguments must also have
    // the member's rank and shape. A StructConstructor's arguments are
    // assigned, so a scalar argument may still fill an array member.
    void verify_struct_constructor_arguments(const char *node,
            const std::string &id, ASR::symbol_t *dt_sym,
            const ASR::call_arg_t *args, size_t n_args, bool is_constant,
            const Location &loc) {
        ASR::symbol_t *struct_sym = dt_sym == nullptr
            ? nullptr : ASRUtils::symbol_get_past_external(dt_sym);
        if (diagnostics.has_error() || struct_sym == nullptr
                || !ASR::is_a<ASR::Struct_t>(*struct_sym)) {
            return;
        }
        std::vector<ASR::Struct_t*> chain;
        std::set<ASR::Struct_t*> seen;
        ASR::Struct_t *struct_type =
            ASR::down_cast<ASR::Struct_t>(struct_sym);
        while (struct_type != nullptr) {
            require_with_loc_id(seen.insert(struct_type).second,
                id + ".parent_chain_acyclic",
                std::string(node) + " type '" +
                    std::string(struct_type->m_name) +
                    "' has a cyclic parent chain", loc);
            chain.push_back(struct_type);
            if (struct_type->m_parent == nullptr) break;
            ASR::symbol_t *parent = ASRUtils::symbol_get_past_external(
                struct_type->m_parent);
            if (parent == nullptr) {
                // The parent is an external symbol that is not resolved
                // yet (a module file is verified with check_external=false
                // before fix_external_symbols runs), so the inherited
                // members cannot be counted here; the check runs again
                // once external symbols are resolved.
                return;
            }
            if (!ASR::is_a<ASR::Struct_t>(*parent)) {
                break;
            }
            struct_type = ASR::down_cast<ASR::Struct_t>(parent);
        }
        std::vector<ASR::symbol_t*> members;
        for (auto it = chain.rbegin(); it != chain.rend(); it++) {
            for (size_t i = 0; i < (*it)->n_members; i++) {
                members.push_back(
                    (*it)->m_symtab->get_symbol((*it)->m_members[i]));
            }
        }
        require_with_loc_id(members.size() == n_args,
            id + ".argument_count",
            std::string(node) + " has " + std::to_string(n_args) +
                " arguments but the type has " +
                std::to_string(members.size()) + " members", loc);
        if (members.size() != n_args) {
            return;
        }
        for (size_t i = 0; i < n_args; i++) {
            ASR::ttype_t *actual = typed_expr_type(args[i].m_value);
            if (actual == nullptr || members[i] == nullptr
                    || !ASR::is_a<ASR::Variable_t>(*members[i])) {
                continue;
            }
            ASR::ttype_t *declared =
                ASR::down_cast<ASR::Variable_t>(members[i])->m_type;
            if (declared == nullptr) continue;
            std::string member_name = ASRUtils::symbol_name(members[i]);
            const Location &arg_loc = args[i].m_value->base.loc;
            ASR::ttype_t *member_scalar =
                ASRUtils::type_get_past_array(
                    ASRUtils::type_get_past_allocatable_pointer(declared));
            ASR::ttype_t *actual_scalar =
                ASRUtils::type_get_past_array(
                    ASRUtils::type_get_past_allocatable_pointer(actual));
            if (ASR::is_a<ASR::PointerNullConstant_t>(*args[i].m_value)) {
                // A null() argument has the type of its member, so it is a
                // derived type or procedure exactly when the member is.
                require_with_loc_id(
                    is_struct_like_type(member_scalar)
                        == is_struct_like_type(actual_scalar)
                    && is_procedure_type(member_scalar)
                        == is_procedure_type(actual_scalar),
                    id + ".null_argument_type_matches_member",
                    "null() argument type does not match member '" +
                        member_name + "'",
                    arg_loc);
                continue;
            }
            if (is_struct_like_type(member_scalar)
                    || is_procedure_type(member_scalar)
                    || is_struct_like_type(actual_scalar)
                    || is_procedure_type(actual_scalar)) {
                continue;
            }
            require_with_loc_id(
                ASRUtils::check_equal_type(
                    member_scalar, actual_scalar, nullptr, nullptr),
                id + ".argument_type_matches_member",
                std::string(node) + " argument type " +
                    ASRUtils::get_type_code(actual_scalar) +
                    " does not match member '" + member_name +
                    "' of type " + ASRUtils::get_type_code(member_scalar),
                arg_loc);
            if (is_constant && ASR::is_a<ASR::String_t>(*member_scalar)
                    && ASR::is_a<ASR::String_t>(*actual_scalar)) {
                ASR::expr_t *member_len_expr =
                    ASR::down_cast<ASR::String_t>(member_scalar)->m_len;
                ASR::expr_t *actual_len_expr =
                    ASR::down_cast<ASR::String_t>(actual_scalar)->m_len;
                int64_t member_len = 0, actual_len = 0;
                if (member_len_expr != nullptr && actual_len_expr != nullptr
                        && ASRUtils::extract_value(
                            ASRUtils::expr_value(member_len_expr), member_len)
                        && ASRUtils::extract_value(
                            ASRUtils::expr_value(actual_len_expr), actual_len)) {
                    require_with_loc_id(member_len == actual_len,
                        id + ".argument_length_matches_member",
                        std::string(node) + " argument of length " +
                            std::to_string(actual_len) +
                            " does not match member '" + member_name +
                            "' of length " + std::to_string(member_len),
                        arg_loc);
                }
            }
            size_t member_rank = ASRUtils::extract_n_dims_from_ttype(declared);
            size_t actual_rank = ASRUtils::extract_n_dims_from_ttype(actual);
            require_with_loc_id(member_rank == actual_rank
                    || (!is_constant && actual_rank == 0),
                id + ".argument_rank_matches_member",
                std::string(node) + " argument of rank " +
                    std::to_string(actual_rank) + " does not match member '" +
                    member_name + "' of rank " + std::to_string(member_rank),
                arg_loc);
            if (is_constant && member_rank == actual_rank && member_rank > 0) {
                ASR::dimension_t *member_dims = nullptr, *actual_dims = nullptr;
                ASRUtils::extract_dimensions_from_ttype(declared, member_dims);
                ASRUtils::extract_dimensions_from_ttype(actual, actual_dims);
                for (size_t d = 0; d < member_rank; d++) {
                    int64_t member_length = 0, actual_length = 0;
                    if (member_dims[d].m_length == nullptr
                            || actual_dims[d].m_length == nullptr
                            || !ASRUtils::extract_value(ASRUtils::expr_value(
                                member_dims[d].m_length), member_length)
                            || !ASRUtils::extract_value(ASRUtils::expr_value(
                                actual_dims[d].m_length), actual_length)) {
                        continue;
                    }
                    require_with_loc_id(member_length == actual_length,
                        id + ".argument_shape_matches_member",
                        std::string(node) + " argument extent " +
                            std::to_string(actual_length) + " in dimension " +
                            std::to_string(d + 1) + " does not match member '" +
                            member_name + "' extent " +
                            std::to_string(member_length),
                        arg_loc);
                }
            }
        }
    }

    void visit_StructConstructor(const StructConstructor_t &x) {
        verify_struct_constructor_arguments("StructConstructor",
            "asr.verify.struct_constructor", x.m_dt_sym, x.m_args, x.n_args,
            false, x.base.base.loc);
        BaseWalkVisitor<VerifyVisitor>::visit_StructConstructor(x);
    }

    // A type parameter of a parameterized derived type, whose value is
    // known only once the type is instantiated
    bool is_struct_type_parameter(ASR::expr_t *arg) {
        if (!ASR::is_a<ASR::Var_t>(*arg)) return false;
        ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::Var_t>(arg)->m_v);
        if (sym == nullptr || !ASR::is_a<ASR::Variable_t>(*sym)) return false;
        ASR::asr_t *owner =
            ASR::down_cast<ASR::Variable_t>(sym)->m_parent_symtab->asr_owner;
        return owner != nullptr && ASR::is_a<ASR::symbol_t>(*owner)
            && ASR::is_a<ASR::Struct_t>(*ASR::down_cast<ASR::symbol_t>(owner));
    }

    // The backends emit a StructConstant as static data, so each argument
    // must be a constant: a literal, a named constant, or a structure
    // constructor of constants. A variable, such as a temporary created by
    // a pass, cannot be part of static data.
    bool is_struct_constant_argument(ASR::expr_t *arg) {
        if (ASRUtils::is_value_constant(arg)
                || ASRUtils::is_value_constant(ASRUtils::expr_value(arg))
                || is_struct_type_parameter(arg)) {
            return true;
        }
        if (ASR::is_a<ASR::Var_t>(*arg)) {
            ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(arg)->m_v);
            return sym != nullptr && ASR::is_a<ASR::Variable_t>(*sym)
                && ASR::down_cast<ASR::Variable_t>(sym)->m_storage
                    == ASR::storage_typeType::Parameter;
        }
        if (ASR::is_a<ASR::StructConstructor_t>(*arg)) {
            ASR::StructConstructor_t *sc =
                ASR::down_cast<ASR::StructConstructor_t>(arg);
            for (size_t i = 0; i < sc->n_args; i++) {
                if (sc->m_args[i].m_value != nullptr
                        && !is_struct_constant_argument(sc->m_args[i].m_value)) {
                    return false;
                }
            }
            return true;
        }
        return false;
    }

    void visit_StructConstant(const StructConstant_t &x) {
        // Classifying an argument looks through ExternalSymbol, which is
        // possible only once external symbols are resolved (a module file
        // is verified with check_external=false before that), so the check
        // runs then.
        if (check_external) {
            for (size_t i = 0; i < x.n_args; i++) {
                if (x.m_args[i].m_value == nullptr) continue;
                require_with_loc_id(
                    is_struct_constant_argument(x.m_args[i].m_value),
                    "asr.verify.struct_constant.argument_is_constant",
                    "StructConstant argument " + std::to_string(i + 1)
                        + " is not a constant",
                    x.m_args[i].m_value->base.loc);
            }
        }
        verify_struct_constructor_arguments("StructConstant",
            "asr.verify.struct_constant", x.m_dt_sym, x.m_args, x.n_args,
            true, x.base.base.loc);
        BaseWalkVisitor<VerifyVisitor>::visit_StructConstant(x);
    }

    // `dim` selects one of the array's dimensions, so a constant outside
    // 1..rank is invalid. The pass that folds these intrinsics indexes
    // `dims[dim - 1]` directly, so an out of range constant reads outside the
    // dimension array and crashes the compiler rather than diagnosing it.
    void verify_dimension_argument(const char *name, ASR::expr_t *array,
            ASR::expr_t *dim, const Location &loc) {
        if (diagnostics.has_error()
                || array == nullptr || dim == nullptr) {
            return;
        }
        // Only a literal dimension over a plain variable is checked. The
        // rank of a general expression, such as the result of `spread`, is
        // not reliably known before the array passes run, and a dimension
        // that is merely constant foldable is not worth guessing at here.
        if (!ASR::is_a<ASR::IntegerConstant_t>(*dim)) return;
        if (!ASR::is_a<ASR::Var_t>(*array)) return;
        ASR::ttype_t *array_type = typed_expr_type(array);
        if (array_type == nullptr) return;
        int rank = ASRUtils::extract_n_dims_from_ttype(array_type);
        if (rank <= 0) return;
        int64_t value = 0;
        if (!ASRUtils::extract_int64_from_constant(dim, value)) {
            require_with_loc_id(
                false,
                "asr.verify.array_dimension.dim_within_rank",
                std::string(name) + " dimension is out of range for an array of rank " +
                    std::to_string(rank),
                loc);
            return;
        }
        require_with_loc_id(
            value >= 1 && value <= rank,
            "asr.verify.array_dimension.dim_within_rank",
            std::string(name) + " dimension " + std::to_string(value) +
                " is out of range for an array of rank " +
                std::to_string(rank),
            loc);
    }

    void visit_ArrayBound(const ArrayBound_t &x) {
        verify_dimension_argument("ArrayBound", x.m_v, x.m_dim,
            x.base.base.loc);
        BaseWalkVisitor<VerifyVisitor>::visit_ArrayBound(x);
    }

    void visit_Array(const Array_t& x) {
        require(!ASR::is_a<ASR::Allocatable_t>(*x.m_type),
            "Allocatable cannot be inside array");
        bool _inside_array_physical_cast_type_copy = _inside_array_physical_cast_type;
        _inside_array_physical_cast_type = false;
        visit_ttype(*x.m_type);
        _inside_array_physical_cast_type = _inside_array_physical_cast_type_copy;
        if (x.m_physical_type == ASR::array_physical_typeType::AssumedRankArray) {
            require(x.n_dims == 0, "Assumed-rank arrays must have 0 dimensions");
            return ;
        }
        require(x.n_dims != 0, "Array type cannot have 0 dimensions.")
        require(!ASR::is_a<ASR::Array_t>(*x.m_type), "Array type cannot be nested.")
        // A "StringArraySinglePointer" array is a flat buffer of C characters,
        // so it can only hold strings.
        require(x.m_physical_type != ASR::StringArraySinglePointer ||
            ASRUtils::is_character(*x.m_type),
            "Array with physical type \"StringArraySinglePointer\" must have"
            " a string element type")
        if(ASRUtils::is_character(*x.m_type)){
            require(x.m_physical_type != ASR::FixedSizeArray,
                "Array of strings' physical type shouldn't be \"FixedSizeArray\"")
            // A "StringArraySinglePointer" array is one flat character buffer,
            // so its elements are plain C characters. Pairing it with
            // "DescriptorString" elements describes two different layouts at
            // once, and leaves every consumer to pick one on its own.
            if(x.m_physical_type == ASR::StringArraySinglePointer){
                ASR::String_t* str = ASR::down_cast<ASR::String_t>(
                    ASRUtils::extract_type(x.m_type));
                require(str->m_physical_type == ASR::CChar,
                    "Array of strings with physical type"
                    " \"StringArraySinglePointer\" must have string physical"
                    " type \"CChar\", not \"DescriptorString\"")
            }
            // A descriptor-backed array holds its elements' length in the
            // descriptor, which plain C characters cannot carry.
            if(x.m_physical_type == ASR::DescriptorArray ||
                    x.m_physical_type == ASR::AssumedRankArray){
                ASR::String_t* str = ASR::down_cast<ASR::String_t>(
                    ASRUtils::extract_type(x.m_type));
                require(str->m_physical_type == ASR::DescriptorString,
                    "Array of strings with physical type \"DescriptorArray\""
                    " or \"AssumedRankArray\" must have string physical type"
                    " \"DescriptorString\", not \"CChar\"")
            }
        }
        if(ASRUtils::is_class_type(x.m_type)){
            require(x.m_physical_type != ASR::FixedSizeArray,
                "Array of classes can't be of physical type \"FixedSizeArray\"")
        }
        // A "FixedSizeArray" is stored inline, so its bounds must be known
        // at compile time. The deferred constants of a template have no
        // value until the template is instantiated.
        if (x.m_physical_type == ASR::FixedSizeArray && check_external &&
                !_inside_template) {
            bool constant_dims = true;
            for (size_t i = 0; i < x.n_dims; i++) {
                int64_t value = 0;
                for (ASR::expr_t* bound : {x.m_dims[i].m_start, x.m_dims[i].m_length}) {
                    if (bound == nullptr || !ASRUtils::extract_value(
                            ASRUtils::expr_value(bound), value)) {
                        constant_dims = false;
                    }
                }
            }
            require_id(constant_dims,
                "asr.verify.array.fixed_size_constant_dims",
                "an array with physical type \"FixedSizeArray\" must have"
                " compile-time constant lower bounds and extents")
        }
        _processing_dims = true;
        for (size_t i = 0; i < x.n_dims; i++) {
            visit_dimension(x.m_dims[i]);
        }
        _processing_dims = false;
    }

    // An allocatable or pointer array of unknown rank is an assumed-rank
    // descriptor.
    static bool is_descriptor(const ASR::Array_t* array) {
        return array->m_physical_type == ASR::DescriptorArray ||
            array->m_physical_type == ASR::AssumedRankArray;
    }

    void visit_Pointer(const Pointer_t &x) {
        require(!ASR::is_a<ASR::Allocatable_t>(*x.m_type),
            "Pointer type conflicts with Allocatable type");
        // Pointer association changes the bounds and the strides at run
        // time, so only a descriptor can hold them.
        if (ASR::is_a<ASR::Array_t>(*x.m_type)) {
            require_id(is_descriptor(ASR::down_cast<ASR::Array_t>(x.m_type)),
                "asr.verify.pointer.array_descriptor",
                "a pointer array must have physical type \"DescriptorArray\"")
        }
        if( ASR::is_a<ASR::Array_t>(*x.m_type) ) {
            ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(x.m_type);
            for (size_t i = 0; i < array_t->n_dims; i++) {
                require(array_t->m_dims[i].m_length == nullptr,
                        "Array type in pointer must have deferred shape");
            }
        }
        visit_ttype(*x.m_type);
    }

    void visit_Allocatable(const Allocatable_t &x) {
        require(!ASR::is_a<ASR::Pointer_t>(*x.m_type) &&
                !ASR::is_a<ASR::Allocatable_t>(*x.m_type),
            "Allocatable type conflicts with Pointer type");
        // Allocation sets the bounds at run time, so only a descriptor can
        // hold them.
        if (ASR::is_a<ASR::Array_t>(*x.m_type)) {
            require_id(is_descriptor(ASR::down_cast<ASR::Array_t>(x.m_type)),
                "asr.verify.allocatable.array_descriptor",
                "an allocatable array must have physical type \"DescriptorArray\"")
        }
        ASR::dimension_t* m_dims = nullptr;
        size_t n_dims = ASRUtils::extract_dimensions_from_ttype(x.m_type, m_dims);
        for( size_t i = 0; i < n_dims; i++ ) {
            require(m_dims[i].m_length == nullptr,
                "Length of allocatable should be deferred (empty).");
        }
        visit_ttype(*x.m_type);
    }

    void visit_String(const String_t &x){
/*Check the character kind*/
        // A kind of 1000 or more is the placeholder of a kind type parameter
        // in the template of a parameterized derived type.
        require(ASRUtils::is_supported_character_kind(x.m_kind) || x.m_kind >= 1000,
            "String kind must be 1 or 4, found " + std::to_string(x.m_kind));
/*General Check on the length*/ 
        // The length may reference an ExternalSymbol, which cannot be
        // dereferenced before externals are resolved (e.g. during modfile
        // deserialization), so only check it when check_external is set.
        if(x.m_len && check_external){
            require(ASR::is_a<ASR::Integer_t>(*ASRUtils::type_get_past_pointer(
                ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(x.m_len)))),
                "String length must be of type INTEGER,"
                "found " +
                ASRUtils::type_to_str_fortran_expr(ASRUtils::expr_type(x.m_len), x.m_len));
        }
// Check Positive Length
        if(x.m_len && check_external && ASRUtils::is_value_constant(x.m_len)){
            int64_t len{};
            ASRUtils::is_value_constant(x.m_len, len);
            require(len >= 0,
                "String length must be length >= 0\nCurrent length is -> " + std::to_string(len));
        }
/*Check Valid String type state based on the physical type*/
        if (x.m_physical_type == DescriptorString ||
            x.m_physical_type == CChar){
            std::string type_as_str = (x.m_physical_type == DescriptorString) ? "\"DescriptorString\"" : "\"CChar\"";
            if(x.m_len){
                require(x.m_len_kind == ExpressionLength,
                    "String of physical type " +
                    type_as_str +
                    " + existing length => must have length kind of \"ExpressionLength\".")
            } else {
                require(x.m_len_kind == AssumedLength ||
                        x.m_len_kind == DeferredLength ||
                        x.m_len_kind == ImplicitLength,
                    "String of physical type " +
                    type_as_str +
                    " + non-existing length => must have length kind of"
                    " \"AssumedLength\" OR \"DeferredLength\" OR \"ImplicitLength\".")
            }
        } else {
            throw LCompilersException("PhysicalType not checked (Probably a new physical type).");
        }
/*Check if implicitLength is used correctly*/
        if(x.m_len_kind == ASR::ImplicitLength){
            require(current_expr && ASR::is_a<ASR::StringPhysicalCast_t>(*current_expr),
                "Implicit length kind must appear in StringPhysicalCast expression.");
        }
        BaseWalkVisitor<VerifyVisitor>::visit_String(x);
    }
    void visit_StringPhysicalCast(const StringPhysicalCast_t &x){
        require(x.m_type, "x.m_type cannot be nullptr");
        ASR::ttype_t* cast_type = ASRUtils::type_get_past_allocatable(x.m_type);
        require(ASR::is_a<ASR::String_t>(*cast_type), "StringPhysicalCast should be of string type");
        ASR::String_t* str = ASR::down_cast<ASR::String_t>(cast_type);
        require(ASRUtils::is_string_only(ASRUtils::expr_type(x.m_arg)),
            "StringPhysicalCast argument must be a string");
        require(x.m_old == ASRUtils::get_string_type(
                ASRUtils::expr_type(x.m_arg))->m_physical_type,
            "StringPhysicalCast old physical type must match its argument");
        require(x.m_new == str->m_physical_type,
            "StringPhysicalCast new physical type must match its result");
        require(!str->m_len,
            "StringPhysicalCast return type shouldn't have length "
            "(Length should be implicit).")
        require(str->m_len_kind == ImplicitLength,
            "StringPhysicalCast expression should have length kind of \"ImplicitLength\".")
        BaseWalkVisitor<VerifyVisitor>::visit_StringPhysicalCast(x);
    }
    void visit_IfExp(const IfExp_t &x) {
        // Fortran 2023 conditional expression (10.1.2.3) and compiler
        // generated selections both land here. The condition selects one of
        // two arms at run time, so it must be a scalar logical, and both arms
        // must be usable as the result.
        ASR::ttype_t *test_type = typed_expr_type(x.m_test);
        if (test_type != nullptr) {
            require(ASRUtils::is_logical(*test_type),
                "IfExp condition must be logical");
            require(ASRUtils::extract_n_dims_from_ttype(test_type) == 0,
                "IfExp condition must be a scalar");
        }
        ASR::ttype_t *body_type = typed_expr_type(x.m_body);
        ASR::ttype_t *orelse_type = typed_expr_type(x.m_orelse);
        if (body_type != nullptr && orelse_type != nullptr
                && !is_procedure_type(body_type)
                && !is_procedure_type(orelse_type)
                && !is_struct_like_type(body_type)
                && !is_struct_like_type(orelse_type)) {
            require(ASRUtils::check_equal_type(body_type, orelse_type,
                    x.m_body, x.m_orelse),
                "IfExp arms must have the same type and kind, found "
                + ASRUtils::type_to_str_fortran_expr(body_type, x.m_body)
                + " and " + ASRUtils::type_to_str_fortran_expr(orelse_type,
                    x.m_orelse));
            require(ASRUtils::extract_n_dims_from_ttype(body_type)
                    == ASRUtils::extract_n_dims_from_ttype(orelse_type),
                "IfExp arms must have the same rank");
            require(ASRUtils::extract_n_dims_from_ttype(body_type)
                    == ASRUtils::extract_n_dims_from_ttype(x.m_type),
                "IfExp result must have the same rank as its arms");
        }
        BaseWalkVisitor<VerifyVisitor>::visit_IfExp(x);
    }

    void visit_StringSection(const StringSection_t &x){
        require(x.m_start, "StringSection start member must be provided")
        require(x.m_end, "StringSection end member must be provided")
        require(x.m_step, "StringSection step member must be provided")
        // A substring of an array of strings, such as a component of an
        // array of derived-type objects, is an array of the same rank.
        require(ASR::is_a<ASR::String_t>(*ASRUtils::type_get_past_array(x.m_type)),
            "StringSection return type must be a string")
        // x.m_arg may reference an ExternalSymbol, which cannot be
        // dereferenced before externals are resolved (e.g. during modfile
        // deserialization), so only check its rank when check_external is set.
        if (check_external) {
            require(ASRUtils::extract_n_dims_from_ttype(x.m_type) ==
                    ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(x.m_arg)),
                "StringSection must have the rank of its string")
        }
        require(x.m_value == nullptr || ASRUtils::is_array(x.m_type) ||
                !ASRUtils::is_array(ASRUtils::expr_type(x.m_value)),
            "a scalar StringSection must not have an array as its value")
        require(ASRUtils::get_string_type(x.m_type)->m_len, "StringSection's string-return node must have length expression (NOT nullptr)")
        BaseWalkVisitor<VerifyVisitor>::visit_StringSection(x);
    }


    // True for an assumed-rank selector inside its `rank (0)` block, where it
    // is a scalar. The innermost `select rank` block of the selector decides.
    // Inside a procedure, only `Block` (`block` and the blocks of `select
    // rank` and `select type`) and `AssociateBlock` (`associate`) own a
    // scope, so the walk stops at any other owner.
    bool is_rank_zero_selector(ASR::expr_t *expr) {
        if (!ASR::is_a<ASR::Var_t>(*expr) ||
                !ASRUtils::is_assumed_rank_array(ASRUtils::expr_type(expr))) {
            return false;
        }
        ASR::symbol_t *selector = ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::Var_t>(expr)->m_v);
        for (SymbolTable *s = current_symtab; s && s->parent && s->asr_owner &&
                ASR::is_a<ASR::symbol_t>(*s->asr_owner); s = s->parent) {
            ASR::symbol_t *block = ASR::down_cast<ASR::symbol_t>(s->asr_owner);
            if (ASR::is_a<ASR::AssociateBlock_t>(*block)) {
                continue;
            }
            if (!ASR::is_a<ASR::Block_t>(*block) || !s->parent->asr_owner ||
                    !ASR::is_a<ASR::symbol_t>(*s->parent->asr_owner)) {
                return false;
            }
            ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(s->parent->asr_owner);
            ASR::stmt_t **body = nullptr;
            size_t n_body = 0;
            if (ASR::is_a<ASR::Function_t>(*owner)) {
                body = ASR::down_cast<ASR::Function_t>(owner)->m_body;
                n_body = ASR::down_cast<ASR::Function_t>(owner)->n_body;
            } else if (ASR::is_a<ASR::Program_t>(*owner)) {
                body = ASR::down_cast<ASR::Program_t>(owner)->m_body;
                n_body = ASR::down_cast<ASR::Program_t>(owner)->n_body;
            } else if (ASR::is_a<ASR::Block_t>(*owner)) {
                body = ASR::down_cast<ASR::Block_t>(owner)->m_body;
                n_body = ASR::down_cast<ASR::Block_t>(owner)->n_body;
            } else if (ASR::is_a<ASR::AssociateBlock_t>(*owner)) {
                body = ASR::down_cast<ASR::AssociateBlock_t>(owner)->m_body;
                n_body = ASR::down_cast<ASR::AssociateBlock_t>(owner)->n_body;
            }
            SelectRankBlockFinder finder(selector, block);
            for (size_t i = 0; i < n_body; i++) {
                finder.visit_stmt(*body[i]);
            }
            if (finder.rank != -1) {
                return finder.rank == 0;
            }
        }
        return false;
    }

    void visit_Allocate(const Allocate_t &x) {
        if(check_external){
            for( size_t i = 0; i < x.n_args; i++ ) {
                auto *association = ASRUtils::association_variable(x.m_args[i].m_a);
                require_id(!association || association->m_intent != intentType::In,
                    "asr.verify.association.definable",
                    "A read-only data association cannot allocate a subobject");
                require(ASR::is_a<ASR::Allocatable_t>(*ASRUtils::expr_type(x.m_args[i].m_a)) ||
                        ASR::is_a<ASR::Pointer_t>(*ASRUtils::expr_type(x.m_args[i].m_a)),
                    "Allocate should only be called with  Allocatable or Pointer type inputs, found " +
                    std::string(ASRUtils::get_type_code(ASRUtils::expr_type(x.m_args[i].m_a))));
                ASR::ttype_t* alloc_arg_type = x.m_args[i].m_type;
                if ( alloc_arg_type && ASRUtils::is_struct(*alloc_arg_type) && x.m_args[i].m_sym_subclass != nullptr) {
                    require(ASR::is_a<ASR::Struct_t>(*ASRUtils::symbol_get_past_external(x.m_args[i].m_sym_subclass)),
                        "Allocate::m_sym_subclass must point to a Struct_t when the m_a member is of a type StructType");
                    // A polymorphic entity may only take a dynamic type its
                    // declared type is an ancestor of; anything else could
                    // not be reached through the declared type at all.
                    require_with_loc_id(
                        dynamic_type_is_compatible(
                            x.m_args[i].m_sym_subclass, x.m_args[i].m_a),
                        "asr.verify.allocate.dynamic_type_extends_declared",
                        "Allocate names the dynamic type '" +
                        std::string(ASRUtils::symbol_name(
                            x.m_args[i].m_sym_subclass)) +
                        "', which does not extend the declared type",
                        x.m_args[i].m_a->base.loc);
                }
                // Check Allocating a string OR an array of string with deferred length
                // Not providing length in Allocate statement with non-deferredLength is permissible
                if(!x.m_source &&
                    ASRUtils::is_character(*ASRUtils::expr_type(x.m_args[i].m_a)) && 
                    ASRUtils::get_string_type(ASRUtils::expr_type(x.m_args[i].m_a))->m_len_kind == ASR::DeferredLength){
                    require(x.m_args[i].m_len_expr,
                        "Allocating a variable that's a string of deferred length requires providing a length to allocate with");
                }
            }

            if( x.m_source == nullptr ) {
                for( size_t i = 0; i < x.n_args; i++ ) {
                    if( ASRUtils::is_array(ASRUtils::expr_type(x.m_args[i].m_a)) &&
                            !is_rank_zero_selector(x.m_args[i].m_a) ) {
                        require(x.m_args[i].n_dims > 0,
                            "Allocate for arrays should have dimensions specified, "
                            "found only array variable with no dimensions");
                    }
                }
            }
        }

        BaseWalkVisitor<VerifyVisitor>::visit_Allocate(x);
    }

    void verify_sync_stat_list(const std::string &stmt_name, const Location &loc, ASR::expr_t *stat, ASR::expr_t *errmsg,
            const std::string &stat_name="m_stat", const std::string &errmsg_name="m_errmsg") {
        // stat/errmsg may reference an ExternalSymbol, which cannot be
        // dereferenced before externals are resolved (e.g. during modfile
        // deserialization), so only check their types when check_external is set.
        if (!check_external) return;
        if (stat) {
            ASR::ttype_t *stat_type = ASRUtils::expr_type(stat);
            require_with_loc(!ASRUtils::is_array(stat_type),
                stmt_name + "::" + stat_name + " must be a scalar", loc);
            require_with_loc(ASRUtils::is_integer(*stat_type),
                stmt_name + "::" + stat_name + " must be of integer type, found " +
                ASRUtils::type_to_str_fortran_expr(stat_type, stat), loc);
        }
        if (errmsg) {
            ASR::ttype_t *errmsg_type = ASRUtils::expr_type(errmsg);
            require_with_loc(!ASRUtils::is_array(errmsg_type),
                stmt_name + "::" + errmsg_name + " must be a scalar", loc);
            require_with_loc(ASRUtils::is_character(*errmsg_type),
                stmt_name + "::" + errmsg_name + " must be of string type, found " +
                ASRUtils::type_to_str_fortran_expr(errmsg_type, errmsg), loc);
        }
    }

    void visit_ExplicitDeallocate(const ExplicitDeallocate_t &x) {
        verify_association_deallocation(x);
        verify_sync_stat_list("ExplicitDeallocate", x.base.base.loc, x.m_stat, x.m_errmsg);
        BaseWalkVisitor<VerifyVisitor>::visit_ExplicitDeallocate(x);
    }

    void visit_SyncAll(const SyncAll_t &x) {
        verify_sync_stat_list("SyncAll", x.base.base.loc, x.m_stat, x.m_errmsg);
        BaseWalkVisitor<VerifyVisitor>::visit_SyncAll(x);
    }

    void visit_SyncImages(const SyncImages_t &x) {
        if (check_external && x.m_image_set) {
            ASR::ttype_t *image_set_type = ASRUtils::expr_type(x.m_image_set);
            require(!ASRUtils::is_array(image_set_type) || ASRUtils::extract_n_dims_from_ttype(image_set_type) == 1,
                "SyncImages::m_image_set must be a scalar");
            require(ASRUtils::is_integer(*image_set_type),
                "SyncImages::m_image_set must be of integer type");
        }
        verify_sync_stat_list("SyncImages", x.base.base.loc, x.m_stat, x.m_errmsg);
        BaseWalkVisitor<VerifyVisitor>::visit_SyncImages(x);
    }

    void visit_AtomicAdd(const AtomicAdd_t &x) {
        BaseWalkVisitor<VerifyVisitor>::visit_AtomicAdd(x);
        auto *type = ASRUtils::expr_type(x.m_target);
        auto *increment = ASRUtils::expr_type(x.m_increment);
        if (ASR::is_a<Var_t>(*x.m_target)) {
            auto *sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<Var_t>(x.m_target)->m_v);
            require(ASR::is_a<Variable_t>(*sym)
                && ASR::down_cast<Variable_t>(sym)->m_intent != ASR::intentType::In
                && ASR::down_cast<Variable_t>(sym)->m_storage != ASR::storage_typeType::Parameter,
                "AtomicAdd target must be writable");
        } else {
            require(ASR::is_a<StructInstanceMember_t>(*x.m_target),
                "AtomicAdd target must be a variable or a structure member");
        }
        require(ASR::is_a<Integer_t>(*type) || ASR::is_a<Real_t>(*type),
            "AtomicAdd target must be a scalar integer or real");
        int kind = ASRUtils::extract_kind_from_ttype_t(type);
        require(kind == 4 || kind == 8, "AtomicAdd target must have kind 4 or 8");
        require(type->type == increment->type &&
            ASRUtils::check_equal_type(type, increment, nullptr, nullptr),
            "AtomicAdd increment must match the target type");
    }

    void visit_SyncMemory(const SyncMemory_t &x) {
        verify_sync_stat_list("SyncMemory", x.base.base.loc, x.m_stat, x.m_errmsg);
        BaseWalkVisitor<VerifyVisitor>::visit_SyncMemory(x);
    }

    void visit_SyncTeam(const SyncTeam_t &x) {
        verify_sync_stat_list("SyncTeam", x.base.base.loc, x.m_stat, x.m_errmsg);
        BaseWalkVisitor<VerifyVisitor>::visit_SyncTeam(x);
    }

    void verify_event_notify_variable(const std::string &node, const Location &loc,
            ASR::expr_t *var, const std::string &field = "m_event_var",
            const std::string &type_name = "event_type") {
        // Like stat and errmsg, the variable may reference an ExternalSymbol
        // that is not resolved yet.
        if (!check_external) return;
        ASR::ttype_t *type = ASRUtils::expr_type(var);
        require_with_loc(!ASRUtils::is_array(type),
            node + "::" + field + " must be a scalar", loc);
        require_with_loc(ASR::is_a<ASR::StructType_t>(*type),
            node + "::" + field + " must be of a derived type", loc);
        require_with_loc(ASRUtils::is_iso_fortran_env_type_symbol(current_symtab,
                ASRUtils::get_struct_sym_from_struct_expr(var), type_name.c_str()),
            node + "::" + field + " must be of type " + type_name
                + " from iso_fortran_env", loc);
    }

    void visit_EventPost(const EventPost_t &x) {
        verify_event_notify_variable("EventPost", x.base.base.loc, x.m_event_var);
        verify_sync_stat_list("EventPost", x.base.base.loc, x.m_stat, x.m_errmsg);
        BaseWalkVisitor<VerifyVisitor>::visit_EventPost(x);
    }

    void visit_EventWait(const EventWait_t &x) {
        verify_event_notify_variable("EventWait", x.base.base.loc, x.m_event_var);
        require(!ASR::is_a<ASR::CoarrayRef_t>(*x.m_event_var),
            "EventWait::m_event_var must not be coindexed");
        if (x.m_until_count) {
            ASR::ttype_t *until_count_type = ASRUtils::expr_type(x.m_until_count);
            require(!ASRUtils::is_array(until_count_type),
                "EventWait::m_until_count must be a scalar");
            require(ASRUtils::is_integer(*until_count_type),
                "EventWait::m_until_count must be of integer type");
        }
        verify_sync_stat_list("EventWait", x.base.base.loc, x.m_stat, x.m_errmsg);
        BaseWalkVisitor<VerifyVisitor>::visit_EventWait(x);
    }

    void visit_NotifyWait(const NotifyWait_t &x) {
        verify_event_notify_variable("NotifyWait", x.base.base.loc, x.m_notify_var,
            "m_notify_var", "notify_type");
        require(!ASR::is_a<ASR::CoarrayRef_t>(*x.m_notify_var),
            "NotifyWait::m_notify_var must not be coindexed");
        if (x.m_until_count) {
            ASR::ttype_t *until_count_type = ASRUtils::expr_type(x.m_until_count);
            require(!ASRUtils::is_array(until_count_type),
                "NotifyWait::m_until_count must be a scalar");
            require(ASRUtils::is_integer(*until_count_type),
                "NotifyWait::m_until_count must be of integer type");
        }
        verify_sync_stat_list("NotifyWait", x.base.base.loc, x.m_stat, x.m_errmsg);
        BaseWalkVisitor<VerifyVisitor>::visit_NotifyWait(x);
    }

    void visit_ChangeTeam(const ChangeTeam_t &x) {
        verify_sync_stat_list("ChangeTeam", x.base.base.loc, x.m_stat, x.m_errmsg);
        verify_sync_stat_list("ChangeTeam", x.base.base.loc, x.m_end_stat, x.m_end_errmsg, "m_end_stat", "m_end_errmsg");
        if (x.n_coarray_associations > 0) {
            ASR::asr_t *owner = current_symtab->asr_owner;
            require(owner != nullptr && ASR::is_a<ASR::symbol_t>(*owner) &&
                    ASR::is_a<ASR::AssociateBlock_t>(*ASR::down_cast<ASR::symbol_t>(owner)),
                "ChangeTeam with coarray associations must be in an AssociateBlock");
        }
        for (size_t i = 0; i < x.n_coarray_associations; i++) {
            const ASR::coarray_association_t &assoc = x.m_coarray_associations[i];
            require(assoc.m_associate_name != nullptr &&
                    ASR::is_a<ASR::Var_t>(*assoc.m_associate_name),
                "ChangeTeam::m_coarray_associations[i].m_associate_name must be a Var");
            ASR::symbol_t *name_sym = ASR::down_cast<ASR::Var_t>(assoc.m_associate_name)->m_v;
            require(ASR::is_a<ASR::Variable_t>(*name_sym) &&
                    ASR::down_cast<ASR::Variable_t>(name_sym)->n_codims > 0 &&
                    ASRUtils::symbol_parent_symtab(name_sym) == current_symtab,
                "ChangeTeam::m_coarray_associations[i].m_associate_name must be a coarray "
                "declared in the AssociateBlock that encloses the ChangeTeam");
            require(assoc.m_selector != nullptr &&
                    ASR::is_a<ASR::Var_t>(*assoc.m_selector),
                "ChangeTeam::m_coarray_associations[i].m_selector must be a Var");
            ASR::symbol_t *selector_sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(assoc.m_selector)->m_v);
            require(ASR::is_a<ASR::Variable_t>(*selector_sym) &&
                    ASR::down_cast<ASR::Variable_t>(selector_sym)->n_codims > 0,
                "ChangeTeam::m_coarray_associations[i].m_selector must be a coarray");
        }
        BaseWalkVisitor<VerifyVisitor>::visit_ChangeTeam(x);
    }

    void visit_FormTeam(const FormTeam_t &x) {
        if (check_external) {
            ASR::ttype_t *team_number_type = ASRUtils::expr_type(x.m_team_number);
            require(!ASRUtils::is_array(team_number_type),
                "FormTeam::m_team_number must be a scalar");
            require(ASRUtils::is_integer(*team_number_type),
                "FormTeam::m_team_number must be of integer type");

            if (x.m_new_index) {
                ASR::ttype_t *new_index_type = ASRUtils::expr_type(x.m_new_index);
                require(!ASRUtils::is_array(new_index_type),
                    "FormTeam::m_new_index must be a scalar");
                require(ASRUtils::is_integer(*new_index_type),
                    "FormTeam::m_new_index must be of integer type");
            }
        }
        verify_sync_stat_list("FormTeam", x.base.base.loc, x.m_stat, x.m_errmsg);
        BaseWalkVisitor<VerifyVisitor>::visit_FormTeam(x);
    }

    // Every counted DO-loop head is normalized when it is created (see
    // ASRUtils::normalize_do_loop_head), so that passes and backends can
    // lower it without inventing variables, increments or casts.
    void verify_do_loop_head(const ASR::do_loop_head_t &head,
            const std::string &node, bool allow_do_forever) {
        if (!allow_do_forever) {
            require_with_loc(head.m_v != nullptr,
                node + "::m_head must have a DO variable", head.loc);
        }
        // The type check needs resolved ExternalSymbols
        if (!check_external) return;
        std::string reason;
        bool normalized = ASRUtils::is_normalized_do_loop_head(head, reason);
        require_with_loc(normalized,
            node + "::m_head is not normalized: " + reason, head.loc);
    }

    void visit_DoLoop(const DoLoop_t &x) {
        verify_do_loop_head(x.m_head, "DoLoop", true);
        BaseWalkVisitor<VerifyVisitor>::visit_DoLoop(x);
    }

    void visit_ForAllSingle(const ForAllSingle_t &x) {
        verify_do_loop_head(x.m_head, "ForAllSingle", false);
        BaseWalkVisitor<VerifyVisitor>::visit_ForAllSingle(x);
    }

    void visit_DoConcurrentLoop(const DoConcurrentLoop_t &x) {
        for ( size_t i = 0; i < x.n_head; i++ ) {
            verify_do_loop_head(x.m_head[i], "DoConcurrentLoop", false);
        }
        for ( size_t i = 0; i < x.n_local; i++ ) {
            require(ASR::is_a<ASR::Var_t>(*x.m_local[i]),
                "DoConcurrentLoop::m_local must be a Var");
        }
        for ( size_t i = 0; i < x.n_shared; i++ ) {
            require(ASR::is_a<ASR::Var_t>(*x.m_shared[i]),
                "DoConcurrentLoop::m_shared must be a Var");
        }
        BaseWalkVisitor<VerifyVisitor>::visit_DoConcurrentLoop(x);
    }

    void visit_OMPRegion(const OMPRegion_t &x) {
        for ( size_t i = 0; i < x.n_clauses; i++ ) {
            ASR::expr_t **vars = nullptr;
            size_t n_vars = 0;
            switch (x.m_clauses[i]->type) {
                case ASR::omp_clauseType::OMPPrivate: {
                    ASR::OMPPrivate_t *c = ASR::down_cast<ASR::OMPPrivate_t>(
                        x.m_clauses[i]);
                    vars = c->m_vars; n_vars = c->n_vars;
                    break;
                }
                case ASR::omp_clauseType::OMPShared: {
                    ASR::OMPShared_t *c = ASR::down_cast<ASR::OMPShared_t>(
                        x.m_clauses[i]);
                    vars = c->m_vars; n_vars = c->n_vars;
                    break;
                }
                case ASR::omp_clauseType::OMPFirstPrivate: {
                    ASR::OMPFirstPrivate_t *c =
                        ASR::down_cast<ASR::OMPFirstPrivate_t>(x.m_clauses[i]);
                    vars = c->m_vars; n_vars = c->n_vars;
                    break;
                }
                case ASR::omp_clauseType::OMPLastPrivate: {
                    ASR::OMPLastPrivate_t *c =
                        ASR::down_cast<ASR::OMPLastPrivate_t>(x.m_clauses[i]);
                    vars = c->m_vars; n_vars = c->n_vars;
                    break;
                }
                case ASR::omp_clauseType::OMPReduction: {
                    ASR::OMPReduction_t *c =
                        ASR::down_cast<ASR::OMPReduction_t>(x.m_clauses[i]);
                    vars = c->m_vars; n_vars = c->n_vars;
                    break;
                }
                case ASR::omp_clauseType::OMPIf: {
                    ASR::OMPIf_t *c =
                        ASR::down_cast<ASR::OMPIf_t>(x.m_clauses[i]);
                    require(c->m_condition != nullptr,
                        "the condition of an OMPIf clause must not be null");
                    if (check_external) {
                        ASR::ttype_t *t = ASRUtils::type_get_past_allocatable_pointer(
                            ASRUtils::expr_type(c->m_condition));
                        require(ASR::is_a<ASR::Logical_t>(*t)
                            && !ASRUtils::is_array(t),
                            "the condition of an OMPIf clause must be a "
                            "scalar logical");
                    }
                    break;
                }
                case ASR::omp_clauseType::OMPOverwrite: {
                    ASR::OMPOverwrite_t *c =
                        ASR::down_cast<ASR::OMPOverwrite_t>(x.m_clauses[i]);
                    require(x.m_region == ASR::omp_region_typeType::ParallelDo
                        && x.m_exec_target == ASR::exec_targetType::ExecDevice,
                        "OMPOverwrite may only be a clause of a parallel loop "
                        "assigned to the device");
                    ASR::expr_t *a = c->m_array;
                    while (ASR::is_a<ASR::StructInstanceMember_t>(*a)) {
                        a = ASR::down_cast<ASR::StructInstanceMember_t>(a)->m_v;
                    }
                    require(ASR::is_a<ASR::Var_t>(*a),
                        "the array of an OMPOverwrite clause must be an array "
                        "variable or a component of one");
                    if (check_external) {
                        require(ASRUtils::is_array(ASRUtils::expr_type(c->m_array)),
                            "the array of an OMPOverwrite clause must be an array "
                            "variable or a component of one");
                        ASR::ttype_t *t = ASRUtils::expr_type(c->m_condition);
                        require(ASR::is_a<ASR::Logical_t>(*t)
                            && !ASRUtils::is_array(t),
                            "the condition of an OMPOverwrite clause must be a "
                            "scalar logical");
                    }
                    break;
                }
                case ASR::omp_clauseType::OMPNumThreads: {
                    ASR::OMPNumThreads_t *c =
                        ASR::down_cast<ASR::OMPNumThreads_t>(x.m_clauses[i]);
                    require(c->m_num_threads != nullptr,
                        "OMPNumThreads::m_num_threads must not be null");
                    if (check_external) {
                        ASR::ttype_t *t = ASRUtils::type_get_past_allocatable_pointer(
                            ASRUtils::expr_type(c->m_num_threads));
                        require(ASR::is_a<ASR::Integer_t>(*t)
                            && !ASRUtils::is_array(t),
                            "OMPNumThreads::m_num_threads must be a scalar integer");
                    }
                    break;
                }
                case ASR::omp_clauseType::OMPSchedule: {
                    ASR::OMPSchedule_t *c =
                        ASR::down_cast<ASR::OMPSchedule_t>(x.m_clauses[i]);
                    if (c->m_chunk_size != nullptr && check_external) {
                        ASR::ttype_t *t = ASRUtils::type_get_past_allocatable_pointer(
                            ASRUtils::expr_type(c->m_chunk_size));
                        require(ASR::is_a<ASR::Integer_t>(*t)
                            && !ASRUtils::is_array(t),
                            "OMPSchedule::m_chunk_size must be a scalar integer");
                    }
                    break;
                }
                default: break;
            }
            for ( size_t j = 0; j < n_vars; j++ ) {
                require(ASR::is_a<ASR::Var_t>(*vars[j]),
                    "a variable named by an OMPRegion clause must be a Var");
            }
        }
        BaseWalkVisitor<VerifyVisitor>::visit_OMPRegion(x);
    }

};


} // namespace ASR

ASR::Function_t* declared_module_interface(SymbolTable *tu_scope,
        const char *parent_module, const std::string &name) {
    std::set<std::string> seen;
    while (parent_module != nullptr && tu_scope != nullptr) {
        std::string ancestor = parent_module;
        if (!seen.insert(ancestor).second) return nullptr;
        ASR::symbol_t *sym = tu_scope->resolve_symbol(ancestor);
        if (sym == nullptr || !ASR::is_a<ASR::Module_t>(*sym)) {
            return nullptr;
        }
        ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(sym);
        ASR::symbol_t *declared = m->m_symtab->get_symbol(name);
        if (declared != nullptr && ASR::is_a<ASR::Function_t>(*declared)) {
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(declared);
            if (ASRUtils::get_FunctionType(f)->m_deftype ==
                    ASR::deftypeType::Interface) {
                return f;
            }
        } else if (declared != nullptr &&
                ASR::is_a<ASR::GenericProcedure_t>(*declared)) {
            ASR::GenericProcedure_t *gp =
                ASR::down_cast<ASR::GenericProcedure_t>(declared);
            for (size_t i = 0; i < gp->n_procs; i++) {
                if (ASR::is_a<ASR::Function_t>(*gp->m_procs[i])) {
                    ASR::Function_t *f =
                        ASR::down_cast<ASR::Function_t>(gp->m_procs[i]);
                    if (f->m_symtab->parent == m->m_symtab &&
                            std::string(f->m_name) == name &&
                            ASRUtils::get_FunctionType(f)->m_deftype ==
                                ASR::deftypeType::Interface) {
                        return f;
                    }
                }
            }
        }
        parent_module = m->m_parent_module;
    }
    return nullptr;
}

bool asr_verify(const ASR::TranslationUnit_t &unit,
            const ASRVerifyOptions &options,
            diag::Diagnostics &diagnostics) {
    ASR::VerifyVisitor v(options.check_external, diagnostics);
    v.check_string_length_arguments = options.string_length_arguments;
    v.check_string_format_array_args = options.string_format_array_args;
    v.check_intrinsic_function = options.intrinsic_function;
    v.skip_bodies_defined_elsewhere = options.skip_bodies_defined_elsewhere;
    v.check_nested_vars = options.nested_vars;
    try {
        v.visit_TranslationUnit(unit);
    } catch (const ASRUtils::VerifyAbort &) {
        LCOMPILERS_ASSERT(diagnostics.has_error())
        return false;
    }
    if (options.require_main_program) {
        const ASR::Program_t *main_program = nullptr;
        for (const auto &item : unit.m_symtab->get_scope()) {
            if (!ASR::is_a<ASR::Program_t>(*item.second)) {
                continue;
            }
            if (main_program != nullptr) {
                diagnostics.message_label(
                    "standalone ASR must contain exactly one main program",
                    {item.second->base.loc}, "second main program",
                    diag::Level::Error, diag::Stage::ASRVerify,
                    "asr.verify.translation_unit.multiple_main_programs");
                return false;
            }
            main_program = ASR::down_cast<ASR::Program_t>(item.second);
        }
        if (main_program == nullptr) {
            diagnostics.message_label(
                "standalone ASR must contain exactly one main program",
                {unit.base.base.loc}, "main program is missing",
                diag::Level::Error, diag::Stage::ASRVerify,
                "asr.verify.translation_unit.main_program_missing");
            return false;
        }
    }
    return true;
}

bool asr_verify(const ASR::TranslationUnit_t &unit, bool check_external,
            diag::Diagnostics &diagnostics) {
    ASRVerifyOptions options;
    options.check_external = check_external;
    return asr_verify(unit, options, diagnostics);
}

} // namespace LCompilers
