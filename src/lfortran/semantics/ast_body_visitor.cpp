#include <string>
#include <cmath>
#include <cstring>
#include <set>
#include <unordered_set>

#include <lfortran/ast.h>
#include <lfortran/ast_kind.h>
#include <libasr/asr.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_goto_scopes.h>
#include <libasr/asr_verify.h>
#include <libasr/asr_side_effect.h>
#include <libasr/exception.h>
#include <lfortran/semantics/asr_implicit_cast_rules.h>
#include <lfortran/semantics/ast_common_visitor.h>
#include <lfortran/semantics/ast_to_asr.h>
#include <lfortran/semantics/ast_to_asr.h>
#include <lfortran/semantics/pure_checks.h>
#include <lfortran/parser/parser.h>
#include <lfortran/parser/parser_stype.h>
#include <libasr/string_utils.h>
#include <lfortran/utils.h>
#include <libasr/pass/instantiate_template.h>
#include <libasr/pass/pass_utils.h>

namespace LCompilers::LFortran {

class BodyVisitor : public CommonVisitor<BodyVisitor> {
private:

    // A normal RETURN leaves the alternate-return specifier at 0. The dummy
    // is intent(out), so the caller's slot is undefined until the procedure
    // writes it. Without this store, a caller that takes the normal return
    // reads an uninitialized value and can take an alternate branch.
    void zero_alternate_return(Vec<ASR::stmt_t*> &body, const Location &loc) {
        ASR::symbol_t *alt = current_scope->get_symbol("__lfortran_alt_ret");
        if (alt == nullptr) {
            return;
        }
        ASR::expr_t *var = ASRUtils::EXPR(ASR::make_Var_t(al, loc, alt));
        ASR::ttype_t *int_type = ASRUtils::expr_type(var);
        ASR::expr_t *zero = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
            al, loc, 0, int_type));
        ASR::stmt_t *assign = ASRUtils::STMT(ASR::make_Assignment_t(
            al, loc, var, zero, nullptr, false, false, false, false));
        Vec<ASR::stmt_t*> with_zero;
        with_zero.reserve(al, body.size() + 1);
        with_zero.push_back(al, assign);
        for (size_t i = 0; i < body.size(); i++) {
            with_zero.push_back(al, body[i]);
        }
        body.from_pointer_n_copy(al, with_zero.p, with_zero.n);
    }

    // The Fortran standard allows the stop code to be a default integer,
    // but the runtime ABI expects a 32-bit (kind=4) integer. When
    // -fdefault-integer-8 is active, integer literals become kind=8.
    // This helper inserts an explicit Cast to kind=4 when needed.
    ASR::expr_t* cast_stop_code_to_int32(ASR::expr_t* code,
                                         const Location& loc) {
        if (code && ASR::is_a<ASR::Integer_t>(
                *ASRUtils::expr_type(code))) {
            int kind = ASRUtils::extract_kind_from_ttype_t(
                ASRUtils::expr_type(code));
            if (kind != 4) {
                ASR::ttype_t* int32_type = ASRUtils::TYPE(
                    ASR::make_Integer_t(al, loc, 4));
                code = CastingUtil::perform_casting(
                    code, int32_type, al, loc);
            }
        }
        return code;
    }

    bool is_intrinsic_team(ASR::expr_t *team) {
        return is_intrinsic_iso_fortran_env_type(team, "team_type");
    }

    // Whether `e` is of the derived type `type_name` of iso_fortran_env
    bool is_intrinsic_iso_fortran_env_type(ASR::expr_t *e, const std::string &type_name) {
        ASR::ttype_t *e_type = ASRUtils::expr_type(e);
        if (!ASRUtils::is_struct(*e_type)) {
            return false;
        }

        ASR::symbol_t *type_sym = ASRUtils::get_struct_sym_from_struct_expr(e);
        if (type_sym) {
            type_sym = ASRUtils::symbol_get_past_external(type_sym);
        }
        if (type_sym && ASR::is_a<ASR::Struct_t>(*type_sym)) {
            ASR::Struct_t *struct_sym = ASR::down_cast<ASR::Struct_t>(type_sym);
            SymbolTable *parent_scope = struct_sym->m_symtab->parent;
            if (parent_scope && parent_scope->asr_owner) {
                ASR::asr_t *owner = parent_scope->asr_owner;
                if (ASR::is_a<ASR::symbol_t>(*owner) &&
                    ASR::is_a<ASR::Module_t>(*ASR::down_cast<ASR::symbol_t>(owner))) {
                    ASR::Module_t *mod = ASR::down_cast<ASR::Module_t>(ASR::down_cast<ASR::symbol_t>(owner));
                    return std::string(mod->m_name) == "lfortran_intrinsic_iso_fortran_env" &&
                           std::string(struct_sym->m_name) == type_name;
                }
            }
        }

        return false;
    }

    void check_intrinsic_team_value(ASR::expr_t *team, const Location &loc,
            const std::string &argument_name, const std::string &statement_name) {
        ASR::ttype_t *team_type = ASRUtils::expr_type(team);
        if (ASRUtils::is_array(team_type)) {
            diag.add(Diagnostic(
                "`" + argument_name + "` argument of `" + statement_name + "` must be scalar",
                Level::Error, Stage::Semantic,
                {Label("", {loc})}));
            throw SemanticAbort();
        }

        if (!is_intrinsic_team(team)) {
            diag.add(Diagnostic(
                "`" + argument_name + "` argument of `" + statement_name + "` must be of type `team_type` from `iso_fortran_env`, found " +
                ASRUtils::type_to_str_fortran_expr(team_type, team),
                Level::Error, Stage::Semantic,
                {Label("", {loc})}));
            throw SemanticAbort();
        }
    }

public:
    ASR::asr_t *asr;
    bool from_block;
    // The interface blocks of the specification part of the BLOCK construct
    // being visited
    std::unique_ptr<BlockInterfaceVisitor> block_interfaces;
    std::set<std::string> labels;
    // The branches that an assigned GO TO without a label list makes to
    // every label of the procedure; the ones a branch cannot reach from the
    // GO TO are dropped once the procedure is complete.
    std::set<const ASR::stmt_t*> assigned_goto_branches;
    size_t starting_n_body = 0;
    bool in_loop = false;
    // Temporarily binds names in `scope` to the given symbols, restoring the
    // previous bindings (if any) when the guard goes out of scope.
    struct ConstructNameBindings {
        SymbolTable *scope;
        std::vector<std::pair<std::string, ASR::symbol_t*>> saved;

        ConstructNameBindings(SymbolTable *scope_,
                const std::vector<std::pair<std::string, ASR::symbol_t*>> &bindings)
                : scope(scope_) {
            for (auto &binding : bindings) {
                saved.push_back({binding.first, scope->get_symbol(binding.first)});
                scope->add_or_overwrite_symbol(binding.first, binding.second);
            }
        }

        ~ConstructNameBindings() {
            for (size_t i = saved.size(); i-- > 0;) {
                if (saved[i].second) {
                    scope->overwrite_symbol(saved[i].first, saved[i].second);
                } else {
                    scope->erase_symbol(saved[i].first);
                }
            }
        }
    };

    // Source spelling of each compiler-generated DO CONCURRENT index
    // variable, so that diagnostics name the index-name the user wrote.
    std::map<ASR::symbol_t*, std::string> dc_index_source_names;
    std::vector<ASR::Variable_t*> dc_indices;

    void collect_dc_index_names(SymbolTable *scope, std::set<std::string> &names) {
        for (auto &item : scope->get_scope()) {
            names.insert(to_lower(item.first));
        }
        for (auto &item : scope->get_scope()) {
            SymbolTable *child = ASRUtils::symbol_symtab(item.second);
            if (child) {
                collect_dc_index_names(child, names);
            }
        }
    }

    void update_dc_index_dependencies(SymbolTable *scope,
            const std::set<std::string> &renamed_names) {
        PassUtils::UpdateDependenciesVisitor update(al);
        for (auto &item : scope->get_scope()) {
            if (ASR::is_a<ASR::Variable_t>(*item.second)) {
                auto *variable = ASR::down_cast<ASR::Variable_t>(item.second);
                for (size_t i = 0; i < variable->n_dependencies; i++) {
                    if (renamed_names.count(variable->m_dependencies[i])) {
                        update.visit_Variable(*variable);
                        break;
                    }
                }
            }
            SymbolTable *child = ASRUtils::symbol_symtab(item.second);
            if (child) {
                update_dc_index_dependencies(child, renamed_names);
            }
        }
    }

    void finalize_dc_index_names(SymbolTable *scope) {
        if (dc_indices.empty()) return;
        std::set<std::string> names;
        std::set<std::string> renamed_names;
        collect_dc_index_names(scope, names);
        // Implicit declarations and descendant BLOCK declarations are only
        // known after visiting all bodies. Avoid their names as well as the
        // host/use-associated names when choosing printable identifiers.
        // Creation order also keeps an index distinct from enclosing indices.
        for (auto *index : dc_indices) {
            ASR::symbol_t *sym = &index->base;
            const std::string &source_name = dc_index_source_names.at(sym);
            SymbolTable *parent = index->m_parent_symtab;
            std::string name;
            for (size_t counter = 0;; counter++) {
                std::string suffix = "__dc";
                if (counter > 0) suffix += std::to_string(counter);
                name = source_name.substr(0, 63 - suffix.size()) + suffix;
                if (names.find(name) == names.end() && !parent->resolve_symbol(name)) {
                    break;
                }
            }
            renamed_names.insert(index->m_name);
            parent->erase_symbol(index->m_name);
            index->m_name = s2c(al, name);
            parent->add_symbol(name, sym);
        }
        // Resolved expressions still point to the indices, but declaration
        // dependencies copied their old names. Refresh after every rename.
        update_dc_index_dependencies(scope, renamed_names);
    }

    // True when the innermost enclosing loop is a DO CONCURRENT construct
    bool in_do_concurrent = false;
    // The enclosing loops, innermost last: the construct name (empty when
    // the loop has none) and whether the loop is a DO CONCURRENT construct
    std::vector<std::pair<std::string, bool>> enclosing_loops;

    // Marks the body of a loop as being inside a loop and restores the
    // previous state when the loop visitor exits, including when it exits
    // through a SemanticAbort (e.g. with --continue-compilation).
    class LoopScope {
        bool &in_loop;
        bool &in_do_concurrent;
        std::vector<std::pair<std::string, bool>> &enclosing_loops;
        bool saved_in_loop;
        bool saved_in_do_concurrent;
    public:
        LoopScope(bool &in_loop_, bool &in_do_concurrent_,
                std::vector<std::pair<std::string, bool>> &enclosing_loops_,
                const char *name, bool is_do_concurrent)
                : in_loop(in_loop_), in_do_concurrent(in_do_concurrent_),
                  enclosing_loops(enclosing_loops_),
                  saved_in_loop(in_loop_), saved_in_do_concurrent(in_do_concurrent_) {
            in_loop = true;
            in_do_concurrent = is_do_concurrent;
            enclosing_loops.push_back({name ? to_lower(name) : std::string(),
                is_do_concurrent});
        }
        ~LoopScope() {
            in_loop = saved_in_loop;
            in_do_concurrent = saved_in_do_concurrent;
            enclosing_loops.pop_back();
        }
        LoopScope(const LoopScope &) = delete;
        LoopScope &operator=(const LoopScope &) = delete;
    };

    // Sets `in_executable_stmt` and restores its previous value on exit,
    // including through a SemanticAbort.
    class ExecutableStmtScope {
        bool &in_executable_stmt;
        bool saved;
    public:
        ExecutableStmtScope(bool &in_executable_stmt_, bool value)
                : in_executable_stmt(in_executable_stmt_),
                  saved(in_executable_stmt_) {
            in_executable_stmt = value;
        }
        ~ExecutableStmtScope() {
            in_executable_stmt = saved;
        }
        ExecutableStmtScope(const ExecutableStmtScope &) = delete;
        ExecutableStmtScope &operator=(const ExecutableStmtScope &) = delete;
    };
    int all_loops_blocks_nesting = 0;
    int pragma_nesting_level = 0;
    int pragma_nesting_level_2 = 0;
    bool openmp_collapse = false;
    int collapse_value=0;
    Vec<ASR::do_loop_head_t> do_loop_heads_for_collapse;
    Vec<ASR::stmt_t*> do_loop_bodies_for_collapse;
    AST::decl_stmt_t **starting_m_body = nullptr;
    std::vector<ASR::symbol_t*> do_loop_variables;
    std::map<ASR::asr_t*, std::pair<const AST::decl_stmt_t*,int64_t>> print_statements;
    // The defined output bindings and unit of a formatted WRITE whose FORMAT
    // statement is not known yet.
    std::map<ASR::asr_t*, std::pair<Vec<ASR::dtio_binding_t>, ASR::expr_t*>> format_label_dtio;
    std::vector<ASR::DoConcurrentLoop_t *> omp_constructs;
    std::vector<ASR::stmt_t*> omp_region_body={};
    // The regions of omp_region_body whose end directive was reached: they
    // are statements of the enclosing region now, not regions still open
    std::set<ASR::OMPRegion_t*> closed_omp_regions;
    enum class OMPDefaultKind {
        None,
        Private,
        FirstPrivate,
    };
    std::map<ASR::OMPRegion_t*, OMPDefaultKind> omp_region_defaults;
    // For each region still open, innermost last, the statement list
    // (`current_body`) in which its directive appeared.
    std::vector<Vec<ASR::stmt_t*>*> open_omp_region_bodies;
    bool in_current_omp_region() const {
        return !open_omp_region_bodies.empty() &&
            open_omp_region_bodies.back() == current_body;
    }
    bool is_first_section=false;
    int program_count = 0;

    BodyVisitor(Allocator &al, ASR::asr_t *unit, diag::Diagnostics &diagnostics,
        CompilerOptions &compiler_options,
        std::map<uint64_t, std::map<std::string, ASR::ttype_t*>> &implicit_mapping,
        std::map<uint64_t, std::vector<std::string>>& external_procedures_mapping,
        std::map<uint32_t, std::set<std::string>> &procedure_references,
        std::map<uint64_t, std::vector<std::string>>& explicit_intrinsic_procedures_mapping,
        std::map<uint32_t, std::map<std::string, std::pair<ASR::ttype_t*, ASR::symbol_t*>>> &instantiate_types,
        std::map<uint32_t, std::map<std::string, ASR::symbol_t*>> &instantiate_symbols,
        std::map<std::string, std::map<std::string, std::vector<AST::decl_stmt_t*>>> &entry_functions,
        std::map<std::string, std::vector<int>> &entry_function_arguments_mapping,
        std::map<uint32_t, std::vector<ASR::stmt_t*>> &data_structure,
        std::set<ASR::symbol_t*> &getter_functions,
        LCompilers::LocationManager &lm
    ) : CommonVisitor(
            al, nullptr, diagnostics, compiler_options, implicit_mapping,
            external_procedures_mapping, procedure_references,
            explicit_intrinsic_procedures_mapping, instantiate_types,
            instantiate_symbols, entry_functions, entry_function_arguments_mapping,
            data_structure, getter_functions, lm
        ), asr{unit}, from_block{false} {}

    void add_assignment_to_constant_variable_error(const Location& assignment_loc,
            const Location& constant_loc, const std::string& constant_label) {
        diag.add(diag::Diagnostic(
            "Cannot assign to a constant variable",
            diag::Level::Error, diag::Stage::Semantic, {
                diag::Label("assignment here", {assignment_loc}),
                diag::Label(constant_label, {constant_loc}, false),
            }));
        if (!compiler_options.continue_compilation) throw SemanticAbort();
    }

    // Returns whether it reported an error.
    bool check_assignment_to_constant_variable(ASR::symbol_t* sym,
            const Location& assignment_loc) {
        if (!sym) {
            return false;
        }
        ASR::symbol_t* base_sym = ASRUtils::symbol_get_past_external(sym);
        if (ASR::is_a<ASR::Variable_t>(*base_sym)) {
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(base_sym);
            if (v->m_storage == ASR::storage_typeType::Parameter) {
                add_assignment_to_constant_variable_error(assignment_loc,
                    v->base.base.loc, "declared as constant");
                return true;
            } else if (non_definable_associate_variables.find(sym) != non_definable_associate_variables.end()) {
                add_assignment_to_constant_variable_error(assignment_loc,
                    v->base.base.loc, "associated with constant selector");
                return true;
            }
        }
        return false;
    }

    // A named constant, or a subobject of one, is not a variable, so it
    // cannot be the data target of a pointer assignment (F2023 C1028).
    // Neither is an associate name of a constant selector (F2023 11.1.3.3).
    // Returns whether it reported an error.
    bool check_pointer_assignment_to_constant(ASR::expr_t* value) {
        if (designator_traverses_pointer(value, false)) {
            return false;
        }
        ASR::symbol_t* sym = extract_assignment_base_symbol(value);
        if (!sym) {
            return false;
        }
        ASR::symbol_t* base_sym = ASRUtils::symbol_get_past_external(sym);
        if (!ASR::is_a<ASR::Variable_t>(*base_sym)) {
            return false;
        }
        ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(base_sym);
        std::string message, constant_label;
        if (v->m_storage == ASR::storage_typeType::Parameter) {
            message = "is a named constant";
            constant_label = "declared as a named constant here";
        } else if (non_definable_associate_variables.count(sym) ||
                non_definable_associate_variables.count(base_sym)) {
            message = "is associated with a constant";
            constant_label = "associated with constant selector";
        } else {
            return false;
        }
        diag.add(diag::Diagnostic(
            "pointer assignment target `"
                + std::string(ASRUtils::symbol_name(sym)) + "` " + message
                + ", not a variable",
            diag::Level::Error, diag::Stage::Semantic, {
                diag::Label("a pointer assignment target must have the "
                    "target or pointer attribute", {value->base.loc}),
                diag::Label(constant_label, {v->base.base.loc}, false),
            }));
        if (!compiler_options.continue_compilation) throw SemanticAbort();
        return true;
    }

    // Checks that depend only on the target of an assignment, not its value.
    void check_assignment_target(ASR::expr_t* target,
            const Location& assignment_loc) {
        PureChecks::check_assignment_target(
            extract_assignment_base_symbol(target), current_scope,
            assignment_loc, diag, compiler_options);
        bool reported_const = check_assignment_to_constant_variable(
            extract_assignment_base_symbol(target), assignment_loc);
        if (!reported_const) {
            check_association_definable(target);
        }
        // A complex part (`z%re = y`) is assigned through its complex base.
        ASR::expr_t *lhs = target;
        if (ASR::is_a<ASR::Cast_t>(*lhs) && ASR::down_cast<ASR::Cast_t>(lhs)->m_kind
                == ASR::cast_kindType::ComplexToReal) {
            lhs = ASR::down_cast<ASR::Cast_t>(lhs)->m_arg;
        } else if (ASR::is_a<ASR::ComplexRe_t>(*lhs)) {
            lhs = ASR::down_cast<ASR::ComplexRe_t>(lhs)->m_arg;
        } else if (ASR::is_a<ASR::ComplexIm_t>(*lhs)) {
            lhs = ASR::down_cast<ASR::ComplexIm_t>(lhs)->m_arg;
        }
        bool is_valid_lhs = (
            lhs->type == ASR::exprType::Var ||
            lhs->type == ASR::exprType::ArrayItem ||
            lhs->type == ASR::exprType::ArraySection ||
            lhs->type == ASR::exprType::ArrayPhysicalCast ||
            lhs->type == ASR::exprType::StringSection ||
            lhs->type == ASR::exprType::StringItem ||
            lhs->type == ASR::exprType::StructInstanceMember ||
            lhs->type == ASR::exprType::UnionInstanceMember ||
            lhs->type == ASR::exprType::ComplexRe ||
            lhs->type == ASR::exprType::ComplexIm ||
            lhs->type == ASR::exprType::CoarrayRef
        );
        is_valid_lhs = is_valid_lhs || (lhs->type == ASR::exprType::Cast &&
            (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(ASRUtils::expr_type(lhs))) ||
             ASR::down_cast<ASR::Cast_t>(lhs)->m_kind == ASR::cast_kindType::ClassToIntrinsic));
        // Allow function calls on LHS if they return a POINTER
        if (!is_valid_lhs && lhs->type == ASR::exprType::FunctionCall) {
            ASR::ttype_t* lhs_type = ASRUtils::expr_type(lhs);
            if (ASRUtils::is_pointer(lhs_type)) {
                is_valid_lhs = true;
            }
        }
        if (!is_valid_lhs) {
            diag.add(Diagnostic(
                "The LHS of assignment can only be a variable or an array reference",
                Level::Error, Stage::Semantic, {
                    Label("",{assignment_loc})
                }));
            throw SemanticAbort();
        }
        if (!ASR::is_a<ASR::Var_t>(*target)) {
            return;
        }
        ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(target)->m_v;
        if (std::find(do_loop_variables.begin(), do_loop_variables.end(), sym)
                != do_loop_variables.end()) {
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
            std::string name = to_lower(std::string(v->m_name));
            auto source_name = dc_index_source_names.find(sym);
            if (source_name != dc_index_source_names.end()) {
                name = source_name->second;
            }
            diag.add(Diagnostic(
                "Assignment to loop variable `" + name + "` is not allowed",
                Level::Error, Stage::Semantic, {
                    Label("",{target->base.loc})
                }));
            throw SemanticAbort();
        }
        if (ASR::is_a<ASR::Variable_t>(*sym)) {
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
            // For a pointer dummy, INTENT(IN) restricts only its pointer
            // association, not its target (Fortran 2018 8.5.10).
            if (v->m_intent == ASR::intentType::In
                    && !ASRUtils::is_pointer(v->m_type)) {
                diag.add(Diagnostic(
                    "Cannot assign to an intent(in) variable `" + std::string(v->m_name) + "`",
                    Level::Error, Stage::Semantic, {
                        Label("",{target->base.loc})
                    }));
                throw SemanticAbort();
            }
        }
        if (ASR::is_a<ASR::Function_t>(*sym)
                && ASR::down_cast<ASR::Function_t>(sym)->m_return_var == nullptr) {
            diag.add(Diagnostic(
                "Assignment to subroutine is not allowed",
                Level::Error, Stage::Semantic, {
                    Label("",{target->base.loc})
                }));
            throw SemanticAbort();
        }
    }

    void mark_IO_side_effect() {
        current_function_deterministic = false;
        current_function_side_effect_free = false;
    }

    void visit_Declaration(const AST::Declaration_t& x) {
        if( from_block ) {
            visit_DeclarationUtil(x);
        }
    }

    void visit_Enum(const AST::Enum_t& x) {
        if( from_block ) {
            visit_EnumUtil(x);
        }
    }

    void visit_DerivedType(const AST::DerivedType_t& x) {
        if( !from_block ) {
            return;
        }
        // The bindings of a type-bound procedure part are only resolved by the
        // symbol table visitor, once the whole specification part of the
        // program unit has been visited.
        if( x.n_contains > 0 ) {
            diag.add(Diagnostic(
                "type-bound procedures of a derived type defined in a BLOCK "
                "construct are not supported yet",
                Level::Error, Stage::Semantic, {
                    Label("", {x.m_contains[0]->base.loc})
                }));
            throw SemanticAbort();
        }
        visit_DerivedTypeUtil(x);
    }

    void visit_Interface(const AST::Interface_t& x) {
        if( !from_block ) {
            return;
        }
        if( !block_interfaces ) {
            block_interfaces = std::make_unique<BlockInterfaceVisitor>(al,
                current_scope, diag, compiler_options, implicit_mapping,
                external_procedures_mapping, procedure_references,
                explicit_intrinsic_procedures_mapping, instantiate_types,
                instantiate_symbols, entry_functions,
                entry_function_arguments_mapping, data_structure, getter_functions, lm);
        }
        block_interfaces->visit_Interface(x);
    }

    void visit_Block(const AST::Block_t &x) {
        ImplicitNoneExternalScope implicit_none_external_scope(*this,
            x.m_items, x.n_items, true);
        // The specification part of the BLOCK is not executable; its
        // statements are, again, in transform_stmts.
        ExecutableStmtScope specification_part_scope(in_executable_stmt, false);
        all_loops_blocks_nesting++;
        from_block = true;
        // A BLOCK is the only construct through which the body visitor adds to
        // the `external_procedures` accumulator. Restore it when the block
        // ends, otherwise an `external` declared here stays visible to every
        // program unit processed afterwards.
        std::vector<std::string> saved_external_procedures = external_procedures;
        struct ExplicitIntrinsicScope {
            std::vector<std::string> &target;
            std::vector<std::string> saved;
            explicit ExplicitIntrinsicScope(std::vector<std::string> &procs)
                : target{procs}, saved{procs} {}
            ~ExplicitIntrinsicScope() { target = std::move(saved); }
            ExplicitIntrinsicScope(const ExplicitIntrinsicScope &) = delete;
            ExplicitIntrinsicScope &operator=(const ExplicitIntrinsicScope &) = delete;
        } explicit_intrinsic_scope(explicit_intrinsic_procedures);
        PendingAttributeScope pending_attribute_scope(*this, x.m_items, x.n_items);
        SymbolTable *parent_scope = current_scope;
        current_scope = al.make_new<SymbolTable>(parent_scope);
        ASR::asr_t* block;
        std::string name;
        if (x.m_stmt_name) {
            name = std::string(x.m_stmt_name);
            block = ASR::make_Block_t(al, x.base.base.loc,
                current_scope, x.m_stmt_name, nullptr, 0);
        } else {
            // TODO: Understand tests/block1.f90 to know if this is needed, otherwise
            // it might be possible to allow x.m_stmt_name to be nullptr
            name = parent_scope->get_unique_name("block");
            block = ASR::make_Block_t(al, x.base.base.loc,
                current_scope, s2c(al, name), nullptr, 0);
        }
        ASR::Block_t* block_t = ASR::down_cast<ASR::Block_t>(
            ASR::down_cast<ASR::symbol_t>(block));

        // A BLOCK construct cannot contain IMPLICIT statements (F2018 C1107);
        // it inherits the enclosing scoping unit's implicit typing rules.
        struct ImplicitDictionaryScope {
            std::map<std::string, ASR::ttype_t*> &target;
            std::map<std::string, ASR::ttype_t*> saved;
            explicit ImplicitDictionaryScope(
                    std::map<std::string, ASR::ttype_t*> &dict)
                : target{dict}, saved{dict} {}
            ~ImplicitDictionaryScope() { target = std::move(saved); }
            ImplicitDictionaryScope(const ImplicitDictionaryScope &) = delete;
            ImplicitDictionaryScope &operator=(const ImplicitDictionaryScope &) = delete;
        } implicit_dictionary_scope(implicit_dictionary);
        if (compiler_options.implicit_typing) {
            implicit_dictionary.clear();
            for (SymbolTable *s = parent_scope; s != nullptr; s = s->parent) {
                if (s->asr_owner == nullptr) continue;
                auto it = implicit_mapping.find(get_hash(s->asr_owner));
                if (it != implicit_mapping.end() && !it->second.empty()) {
                    implicit_dictionary = it->second;
                    break;
                }
            }
            if (!implicit_dictionary.empty()) {
                implicit_mapping[get_hash(block)] = implicit_dictionary;
            }
        }

        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Use)) continue;
            try {
                visit_decl_stmt(*x.m_items[i]);
            } catch (const SemanticAbort &a) {
                if (!compiler_options.continue_compilation) {
                    current_scope = parent_scope;
                    from_block = false;
                    external_procedures = saved_external_procedures;
                    all_loops_blocks_nesting--;
                    throw a;
                }
            }
        }
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            try {
                visit_decl_stmt(*x.m_items[i]);
            } catch (const SemanticAbort &a) {
                if (!compiler_options.continue_compilation) {
                    current_scope = parent_scope;
                    from_block = false;
                    external_procedures = saved_external_procedures;
                    all_loops_blocks_nesting--;
                    throw a;
                }
            }
        }
        report_saved_without_declaration();
        try {
            report_untyped_attribute_symbols();
        } catch (const SemanticAbort &a) {
            if (!compiler_options.continue_compilation) {
                current_scope = parent_scope;
                from_block = false;
                external_procedures = saved_external_procedures;
                all_loops_blocks_nesting--;
                throw a;
            }
        }
        if (block_interfaces) {
            std::unique_ptr<BlockInterfaceVisitor> interfaces
                = std::move(block_interfaces);
            try {
                interfaces->finalize(al, current_module_dependencies,
                    construct_variable_pointers);
            } catch (const SemanticAbort &a) {
                if (!compiler_options.continue_compilation) {
                    current_scope = parent_scope;
                    from_block = false;
                    external_procedures = saved_external_procedures;
                    all_loops_blocks_nesting--;
                    throw a;
                }
            }
        }
        try {
            validate_pending_contiguous();
        } catch (const SemanticAbort &a) {
            if (!compiler_options.continue_compilation) {
                current_scope = parent_scope;
                from_block = false;
                external_procedures = saved_external_procedures;
                all_loops_blocks_nesting--;
                throw a;
            }
        }

        // Resolve postponed type-bound procedure calls in dimension
        // specifications (e.g., dimension(self%obj%nelements())).
        // In the body visitor all symbols are already resolved, so
        // we can evaluate them now.
        for (auto &[expr_holder, symtable, funcCall, var_name, CheckFunc]
                : postponed_genericProcedure_calls_vec) {
            SymbolTable* current_scope_copy = current_scope;
            current_scope = symtable;
            this->visit_expr(*funcCall);
            *expr_holder = ASRUtils::EXPR(tmp); tmp = nullptr;
            if (CheckFunc) CheckFunc(*expr_holder);

            ASR::symbol_t* sym = current_scope->get_symbol(
                to_lower(std::string(var_name)));
            if (sym && ASR::is_a<ASR::Variable_t>(*sym)) {
                ASR::Variable_t* variable = ASR::down_cast<ASR::Variable_t>(sym);
                set_postponed_explicit_shape_physical_type(variable);
                SetChar var_dep;
                var_dep.reserve(al, 0);
                ASRUtils::collect_variable_dependencies(
                    al, var_dep, variable->m_type, nullptr, variable->m_value);
                variable->m_dependencies = var_dep.p;
                variable->n_dependencies = var_dep.n;
            }
            current_scope = current_scope_copy;
        }
        postponed_genericProcedure_calls_vec.clear();

        Vec<ASR::stmt_t*> body;
        body.reserve(al, x.n_items);
        // The getters of the interface bodies of the BLOCK read its variables
        // through pointers, which are associated with them on entry.
        for (auto &[pointer, variable] : construct_variable_pointers) {
            body.push_back(al, ASRUtils::STMT(ASR::make_Associate_t(al,
                variable->base.loc,
                ASRUtils::EXPR(ASR::make_Var_t(al, variable->base.loc, pointer)),
                ASRUtils::EXPR(ASR::make_Var_t(al, variable->base.loc, variable)), ASR::pointer_bounds_formType::NoPointerBounds)));
        }
        construct_variable_pointers.clear();
        transform_stmts(body, x.n_items, x.m_items);
        block_t->m_body = body.p;
        block_t->n_body = body.size();
        current_scope = parent_scope;
        current_scope->add_symbol(name, ASR::down_cast<ASR::symbol_t>(block));
        tmp = ASR::make_BlockCall_t(al, x.base.base.loc,  -1,
                                    ASR::down_cast<ASR::symbol_t>(block));
        from_block = false;
        external_procedures = saved_external_procedures;
        all_loops_blocks_nesting--;
    }

    // Transforms statements to a list of ASR statements
    // In addition, it also inserts the following nodes if needed:
    //   * ImplicitDeallocate
    //   * GoToTarget
    // The `body` Vec must already be reserved
    void transform_stmts(Vec<ASR::stmt_t*> &body, size_t n_body, AST::decl_stmt_t **m_body) {
        tmp = nullptr;
        CurrentBodyScope body_scope(*this, &body, current_scope);
        // The construct opened in this list whose end directive is optional
        // and that is still open
        ASR::OMPRegion_t *omp_region_without_end = nullptr;
        for (size_t i=0; i<n_body; i++) {
            // A program unit hands us its whole `items` list, the declarations
            // in it were already handled by the symbol table visitor
            if (!AST::is_executable_stmt(*m_body[i])) continue;
            bool is_omp_pragma = m_body[i]->type == AST::decl_stmtType::Pragma &&
                AST::down_cast<AST::Pragma_t>(m_body[i])->m_type == AST::OMPPragma;
            int open_omp_regions = pragma_nesting_level_2;
            size_t body_size_before = body.size();
            // If there is a label, create a GoToTarget node first
            int64_t label = stmt_label(m_body[i]);
            if (label != 0) {
                ASR::asr_t *l = ASR::make_GoToTarget_t(al, m_body[i]->base.loc, label,
                                    s2c(al, std::to_string(label)));
                body.push_back(al, ASR::down_cast<ASR::stmt_t>(l));
            }
            // Visit the statement
            LCOMPILERS_ASSERT(current_body != nullptr)
            try {
                // DATA initializes the objects it names, so they must exist
                ExecutableStmtScope executable_stmt_scope(in_executable_stmt,
                    m_body[i]->type != AST::decl_stmtType::DataStmt);
                this->visit_decl_stmt(*m_body[i]);
            } catch (const SemanticAbort &a) {
                if (!compiler_options.continue_compilation) {
                    throw a;
                } else {
                    tmp = nullptr;
                    tmp_vec.clear();
                }
            }
            if (in_current_omp_region() && !omp_region_body.empty() && !is_omp_pragma) {
                // Statements emitted directly into `current_body` while
                // visiting this statement (e.g., ALLOCATE with SOURCE=/MOLD=,
                // temporary setup statements, or GoToTarget labels) belong
                // inside the enclosing OpenMP region, not hoisted before it.
                // Loop-associated constructs (Do, ParallelDo, Simd, Distribute,
                // Taskloop) expect their associated DO loop to be m_body[0], so
                // keep any label or pre-loop setup before the loop construct.
                bool is_loop_construct = omp_region_without_end != nullptr &&
                    omp_region_without_end->m_region != ASR::omp_region_typeType::Atomic;
                if (!is_loop_construct && body.size() > body_size_before) {
                    for (size_t j = body_size_before; j < body.size(); j++) {
                        omp_region_body.push_back(body[j]);
                    }
                    body.n = body_size_before;
                }
                if (tmp && ASR::is_a<ASR::stmt_t>(*tmp)) {
                    ASR::stmt_t* tmp_stmt = ASRUtils::STMT(tmp);
                    omp_region_body.push_back(tmp_stmt);
                } else if (!tmp_vec.empty()) {
                    for (auto &x : tmp_vec) omp_region_body.push_back(ASRUtils::STMT(x));
                    tmp_vec.clear();
                }
            } else {
                if (tmp && ASR::is_a<ASR::stmt_t>(*tmp)) {
                    ASR::stmt_t* tmp_stmt = ASRUtils::STMT(tmp);
                    body.push_back(al, tmp_stmt);
                } else if (!tmp_vec.empty()) {
                    for (auto &x : tmp_vec) body.push_back(al, ASRUtils::STMT(x));
                    tmp_vec.clear();
                }
                tmp = nullptr;
            }
            // To avoid last statement to be entered twice once we exit this node
            tmp = nullptr;
            if (is_omp_pragma) {
                if (AST::down_cast<AST::Pragma_t>(m_body[i])->m_end) {
                    omp_region_without_end = nullptr;
                } else if (pragma_nesting_level_2 > open_omp_regions
                        && !omp_region_body.empty()
                        && ASR::is_a<ASR::OMPRegion_t>(*omp_region_body.back())) {
                    ASR::OMPRegion_t *region = ASR::down_cast<ASR::OMPRegion_t>(
                        omp_region_body.back());
                    if (omp_end_directive_is_optional(region->m_region)) {
                        omp_region_without_end = region;
                    }
                }
            } else if (omp_region_without_end != nullptr
                    && end_omp_region_without_end_directive(
                        omp_region_without_end, body, m_body, n_body, i)) {
                omp_region_without_end = nullptr;
            }
        }
    }

    // A call such as `f(3.0)` makes a scalar dummy `real :: f` a dummy
    // procedure only once that statement is visited. Record such dummies so
    // a generic call resolved earlier can match a procedure actual of the
    // same result type. A section (`f(1:2)`) is not a call. An interface
    // body is not scanned with its host. A name the body visitor binds in
    // an enclosing BLOCK, or as an associate name in the body of ASSOCIATE,
    // SELECT TYPE, or SELECT RANK, is a different entity, so it does not
    // mark the host dummy. A reference that still resolves to the host
    // dummy does, including a selector and a SELECT RANK `rank default`.
    struct ImplicitDummyProcedureFinder
            : public AST::BaseWalkVisitor<ImplicitDummyProcedureFinder> {
        std::set<std::string> &names;
        // The procedure scope, used to read public names of a blanket use.
        SymbolTable *scope;
        // Loads a module that the symbol-table pass has not seen yet.
        BodyVisitor *visitor;
        // Names bound by each enclosing nested scope, innermost last.
        std::vector<std::set<std::string>> block_locals;

        explicit ImplicitDummyProcedureFinder(std::set<std::string> &names,
                SymbolTable *scope, BodyVisitor *visitor)
            : names{names}, scope{scope}, visitor{visitor} {}

        static bool is_section(const AST::FuncCallOrArray_t &x) {
            for (size_t i = 0; i < x.n_args; i++) {
                if (x.m_args[i].m_start != nullptr || x.m_args[i].m_step != nullptr) {
                    return true;
                }
            }
            return false;
        }

        bool declared_in_block(const std::string &name) const {
            for (auto it = block_locals.rbegin(); it != block_locals.rend(); ++it) {
                if (it->find(name) != it->end()) {
                    return true;
                }
            }
            return false;
        }

        static void add_name(char *name, std::set<std::string> &locals) {
            if (name) {
                locals.insert(to_lower(name));
            }
        }

        static void add_declaration_names(const AST::Declaration_t &decl,
                std::set<std::string> &locals) {
            for (size_t j = 0; j < decl.n_syms; j++) {
                if (decl.m_syms[j].m_sym == AST::symbolType::Slash
                        || !decl.m_syms[j].m_name) {
                    continue;
                }
                add_name(decl.m_syms[j].m_name, locals);
            }
        }

        // Same names `import_all` brings in. Private specifics of a generic
        // stay hidden; enumerators are the module's external symbols.
        static bool blanket_use_imports(ASR::symbol_t *sym) {
            if (ASR::is_a<ASR::Function_t>(*sym)) {
                return ASR::down_cast<ASR::Function_t>(sym)->m_access
                    != ASR::accessType::Private;
            }
            if (ASR::is_a<ASR::GenericProcedure_t>(*sym)) {
                return ASR::down_cast<ASR::GenericProcedure_t>(sym)->m_access
                    != ASR::accessType::Private;
            }
            if (ASR::is_a<ASR::CustomOperator_t>(*sym)) {
                return ASR::down_cast<ASR::CustomOperator_t>(sym)->m_access
                    != ASR::accessType::Private;
            }
            if (ASR::is_a<ASR::Variable_t>(*sym)) {
                return ASR::down_cast<ASR::Variable_t>(sym)->m_access
                    == ASR::accessType::Public;
            }
            if (ASR::is_a<ASR::ExternalSymbol_t>(*sym)) {
                return ASR::down_cast<ASR::ExternalSymbol_t>(sym)->m_access
                    != ASR::accessType::Private;
            }
            if (ASR::is_a<ASR::Struct_t>(*sym)) {
                return ASR::down_cast<ASR::Struct_t>(sym)->m_access
                    != ASR::accessType::Private;
            }
            return ASR::is_a<ASR::Requirement_t>(*sym)
                || ASR::is_a<ASR::Template_t>(*sym)
                || ASR::is_a<ASR::Union_t>(*sym)
                || ASR::is_a<ASR::Namelist_t>(*sym);
        }

        void add_blanket_use_names(const AST::Use_t &x,
                std::set<std::string> &locals) {
            if (!x.m_module || !scope || !visitor) {
                return;
            }
            auto used = visitor->used_module(x);
            std::string msym = used.name;
            std::string written = to_lower(x.m_module);
            SymbolTable *tu = scope->get_tu_scope();
            ASR::symbol_t *sym = tu->get_symbol(msym);
            if (!sym) {
                if (used.intrinsic &&
                        !visitor->is_intrinsic_module(written)) {
                    return;
                }
                if (!used.intrinsic && visitor->is_intrinsic_module(written) &&
                        !ASRUtils::modfile_exists(
                            msym, visitor->compiler_options.po,
                            /*include_runtime_dir=*/false)) {
                    return;
                }
                // A use inside BLOCK is not loaded by the symbol-table pass.
                // An empty import would record the host dummy.
                std::set<std::string> loaded_submodules;
                sym = (ASR::symbol_t*)ASRUtils::load_module(visitor->al, tu,
                    msym, x.base.base.loc, used.intrinsic, loaded_submodules,
                    visitor->compiler_options.po, !visitor->diag.has_error(),
                    [&](const std::string &msg, const Location &err_loc) {
                        visitor->diag.add(diag::Diagnostic(
                            msg, diag::Level::Error, diag::Stage::Semantic, {
                                diag::Label("", {err_loc})}));
                        throw SemanticAbort();
                    }, visitor->lm, visitor->compiler_options.separate_compilation,
                    false);
            }
            if (!sym || !ASR::is_a<ASR::Module_t>(*sym)) {
                return;
            }
            ASR::Module_t *mod = ASR::down_cast<ASR::Module_t>(sym);
            if ((used.intrinsic && !mod->m_intrinsic) ||
                    (!used.intrinsic && visitor->is_intrinsic_module(written) &&
                     mod->m_intrinsic)) {
                return;
            }
            for (auto &item : mod->m_symtab->get_scope()) {
                if (blanket_use_imports(item.second)) {
                    locals.insert(to_lower(item.first));
                }
            }
        }

        void add_use_names(const AST::Use_t &x,
                std::set<std::string> &locals) {
            std::set<std::string> local_names;
            std::set<std::string> renamed_away;
            for (size_t i = 0; i < x.n_symbols; i++) {
                if (!AST::is_a<AST::UseSymbol_t>(*x.m_symbols[i])) {
                    continue;
                }
                const AST::UseSymbol_t &sym =
                    *AST::down_cast<AST::UseSymbol_t>(x.m_symbols[i]);
                std::string remote = sym.m_remote_sym
                    ? to_lower(sym.m_remote_sym) : "";
                std::string local = sym.m_local_rename
                    ? to_lower(sym.m_local_rename) : remote;
                if (!local.empty()) {
                    local_names.insert(local);
                }
                // `use m, a => b` does not leave `b` in scope.
                if (!x.m_only_present && sym.m_local_rename
                        && !remote.empty() && remote != local) {
                    renamed_away.insert(remote);
                }
            }
            std::set<std::string> imported = local_names;
            if (!x.m_only_present) {
                add_blanket_use_names(x, imported);
                for (const std::string &name : renamed_away) {
                    if (local_names.count(name) == 0) {
                        imported.erase(name);
                    }
                }
            }
            locals.insert(imported.begin(), imported.end());
        }

        static void add_program_unit_name(const AST::program_unit_t &unit,
                std::set<std::string> &locals) {
            char *name = nullptr;
            if (AST::is_a<AST::Function_t>(unit)) {
                name = AST::down_cast<AST::Function_t>(&unit)->m_name;
            } else if (AST::is_a<AST::Subroutine_t>(unit)) {
                name = AST::down_cast<AST::Subroutine_t>(&unit)->m_name;
            } else if (AST::is_a<AST::Procedure_t>(unit)) {
                name = AST::down_cast<AST::Procedure_t>(&unit)->m_name;
            }
            add_name(name, locals);
        }

        static void add_interface_names(const AST::Interface_t &iface,
                std::set<std::string> &locals) {
            if (iface.m_header && AST::is_a<AST::InterfaceHeaderName_t>(
                    *iface.m_header)) {
                add_name(AST::down_cast<AST::InterfaceHeaderName_t>(
                    iface.m_header)->m_name, locals);
            }
            for (size_t i = 0; i < iface.n_items; i++) {
                AST::interface_item_t *item = iface.m_items[i];
                if (AST::is_a<AST::InterfaceProc_t>(*item)) {
                    AST::program_unit_t *proc =
                        AST::down_cast<AST::InterfaceProc_t>(item)->m_proc;
                    if (proc) {
                        add_program_unit_name(*proc, locals);
                    }
                } else if (AST::is_a<AST::InterfaceModuleProcedure_t>(*item)) {
                    const AST::InterfaceModuleProcedure_t &proc =
                        *AST::down_cast<AST::InterfaceModuleProcedure_t>(item);
                    for (size_t j = 0; j < proc.n_names; j++) {
                        add_name(proc.m_names[j], locals);
                    }
                }
            }
        }

        void collect_block_locals(const AST::Block_t &x,
                std::set<std::string> &locals) {
            for (size_t i = 0; i < x.n_items; i++) {
                AST::decl_stmt_t *item = x.m_items[i];
                if (AST::is_a<AST::Declaration_t>(*item)) {
                    add_declaration_names(
                        *AST::down_cast<AST::Declaration_t>(item), locals);
                } else if (AST::is_a<AST::Use_t>(*item)) {
                    add_use_names(*AST::down_cast<AST::Use_t>(item), locals);
                } else if (AST::is_a<AST::Interface_t>(*item)) {
                    add_interface_names(
                        *AST::down_cast<AST::Interface_t>(item), locals);
                } else if (AST::is_a<AST::DerivedType_t>(*item)) {
                    add_name(AST::down_cast<AST::DerivedType_t>(item)->m_name,
                        locals);
                } else if (AST::is_a<AST::Enum_t>(*item)) {
                    const AST::Enum_t &en =
                        *AST::down_cast<AST::Enum_t>(item);
                    for (size_t j = 0; j < en.n_items; j++) {
                        if (AST::is_a<AST::Declaration_t>(*en.m_items[j])) {
                            add_declaration_names(
                                *AST::down_cast<AST::Declaration_t>(
                                    en.m_items[j]), locals);
                        }
                    }
                }
            }
        }

        void visit_stmts(AST::decl_stmt_t **body, size_t n_body) {
            for (size_t i = 0; i < n_body; i++) {
                visit_decl_stmt(*body[i]);
            }
        }

        void shadow_stmts(char *name, AST::decl_stmt_t **body, size_t n_body) {
            if (!name) {
                visit_stmts(body, n_body);
                return;
            }
            std::set<std::string> locals;
            add_name(name, locals);
            block_locals.push_back(std::move(locals));
            visit_stmts(body, n_body);
            block_locals.pop_back();
        }

        void visit_FuncCallOrArray(const AST::FuncCallOrArray_t &x) {
            if (x.n_member == 0 && !is_section(x)) {
                std::string name = to_lower(x.m_func);
                if (!declared_in_block(name)) {
                    names.insert(std::move(name));
                }
            }
            AST::BaseWalkVisitor<ImplicitDummyProcedureFinder>
                ::visit_FuncCallOrArray(x);
        }

        void visit_Block(const AST::Block_t &x) {
            std::set<std::string> locals;
            collect_block_locals(x, locals);
            block_locals.push_back(std::move(locals));
            AST::BaseWalkVisitor<ImplicitDummyProcedureFinder>::visit_Block(x);
            block_locals.pop_back();
        }

        // Selectors are resolved in the enclosing scope. Associate names
        // shadow only the construct body.
        void visit_AssociateBlock(const AST::AssociateBlock_t &x) {
            for (size_t i = 0; i < x.n_syms; i++) {
                AST::BaseWalkVisitor<ImplicitDummyProcedureFinder>::visit_var_sym(
                    x.m_syms[i]);
            }
            std::set<std::string> locals;
            for (size_t i = 0; i < x.n_syms; i++) {
                add_name(x.m_syms[i].m_name, locals);
            }
            block_locals.push_back(std::move(locals));
            visit_stmts(x.m_body, x.n_body);
            block_locals.pop_back();
        }

        void visit_SelectType(const AST::SelectType_t &x) {
            if (x.m_selector) {
                visit_expr(*x.m_selector);
            }
            if (!x.m_assoc_name) {
                // No new associate name. A scalar selector is still the
                // host symbol; an array selector is shadowed by the body
                // visitor, which needs the selector's type to know that.
                for (size_t i = 0; i < x.n_body; i++) {
                    visit_type_stmt(*x.m_body[i]);
                }
                return;
            }
            std::set<std::string> locals;
            add_name(x.m_assoc_name, locals);
            block_locals.push_back(std::move(locals));
            for (size_t i = 0; i < x.n_body; i++) {
                visit_type_stmt(*x.m_body[i]);
            }
            block_locals.pop_back();
        }

        void visit_SelectRank(const AST::SelectRank_t &x) {
            if (x.m_selector) {
                visit_expr(*x.m_selector);
            }
            for (size_t i = 0; i < x.n_body; i++) {
                AST::rank_stmt_t *stmt = x.m_body[i];
                if (AST::is_a<AST::RankExpr_t>(*stmt)) {
                    const AST::RankExpr_t &rank =
                        *AST::down_cast<AST::RankExpr_t>(stmt);
                    if (rank.m_value) {
                        visit_expr(*rank.m_value);
                    }
                    shadow_stmts(x.m_assoc_name, rank.m_body, rank.n_body);
                } else if (AST::is_a<AST::RankStar_t>(*stmt)) {
                    const AST::RankStar_t &rank =
                        *AST::down_cast<AST::RankStar_t>(stmt);
                    shadow_stmts(x.m_assoc_name, rank.m_body, rank.n_body);
                } else if (AST::is_a<AST::RankDefault_t>(*stmt)) {
                    const AST::RankDefault_t &rank =
                        *AST::down_cast<AST::RankDefault_t>(stmt);
                    visit_stmts(rank.m_body, rank.n_body);
                }
            }
        }

        void visit_Interface(const AST::Interface_t &/*x*/) {}
    };

    ASR::Function_t* implementation_function(SymbolTable* scope,
            const std::string &name) {
        ASR::symbol_t* sym = scope->get_symbol(name);
        if (sym && ASR::is_a<ASR::GenericProcedure_t>(
                *ASRUtils::symbol_get_past_external(sym))) {
            sym = scope->get_symbol(name + ASRUtils::genericprocedure_suffix);
        }
        if (!sym) {
            return nullptr;
        }
        sym = ASRUtils::symbol_get_past_external(sym);
        if (!ASR::is_a<ASR::Function_t>(*sym)) {
            return nullptr;
        }
        ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(sym);
        if (ASRUtils::get_FunctionType(fn)->m_deftype
                != ASR::deftypeType::Implementation) {
            return nullptr;
        }
        // ENTRY copies its dummies into a master function. The body visitor
        // types those copies when it builds the master.
        std::string fname = fn->m_name;
        const std::string master_suffix = "_main__lcompilers";
        if (entry_functions.find(fname) != entry_functions.end()
                || (fname.size() >= master_suffix.size()
                    && fname.compare(fname.size() - master_suffix.size(),
                        master_suffix.size(), master_suffix) == 0)) {
            return nullptr;
        }
        return fn;
    }

    void record_referenced_dummy_procedures(ASR::Function_t* fn,
            AST::decl_stmt_t** items, size_t n_items) {
        std::set<std::string> names;
        ImplicitDummyProcedureFinder finder(names, fn->m_symtab, this);
        for (size_t i = 0; i < n_items; i++) {
            finder.visit_decl_stmt(*items[i]);
        }
        if (names.empty()) {
            return;
        }
        for (size_t i = 0; i < fn->n_args; i++) {
            if (!fn->m_args[i] || !ASR::is_a<ASR::Var_t>(*fn->m_args[i])) {
                continue;
            }
            ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(fn->m_args[i])->m_v);
            if (!sym || !ASR::is_a<ASR::Variable_t>(*sym)
                    || ASRUtils::is_symbol_procedure_variable(sym)) {
                continue;
            }
            ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(sym);
            if (!ASRUtils::is_arg_dummy(v->m_intent)
                    || ASRUtils::is_array(v->m_type)
                    || names.count(to_lower(v->m_name)) == 0) {
                continue;
            }
            pending_implicit_dummy_procedures.insert(&v->base);
        }
    }

    void record_contained_procedures(SymbolTable* scope,
            AST::program_unit_t** contains, size_t n_contains) {
        for (size_t i = 0; i < n_contains; i++) {
            record_program_unit(scope, *contains[i]);
        }
    }

    void record_program_unit(SymbolTable* scope, const AST::program_unit_t &unit) {
        if (AST::is_a<AST::Subroutine_t>(unit)) {
            const AST::Subroutine_t &x = *AST::down_cast<AST::Subroutine_t>(&unit);
            ASR::Function_t* fn = implementation_function(scope, to_lower(x.m_name));
            if (!fn) {
                return;
            }
            record_referenced_dummy_procedures(fn, x.m_items, x.n_items);
            record_contained_procedures(fn->m_symtab, x.m_contains, x.n_contains);
        } else if (AST::is_a<AST::Function_t>(unit)) {
            const AST::Function_t &x = *AST::down_cast<AST::Function_t>(&unit);
            ASR::Function_t* fn = implementation_function(scope, to_lower(x.m_name));
            if (!fn) {
                return;
            }
            record_referenced_dummy_procedures(fn, x.m_items, x.n_items);
            record_contained_procedures(fn->m_symtab, x.m_contains, x.n_contains);
        } else if (AST::is_a<AST::Procedure_t>(unit)) {
            const AST::Procedure_t &x = *AST::down_cast<AST::Procedure_t>(&unit);
            ASR::Function_t* fn = implementation_function(scope, to_lower(x.m_name));
            if (!fn) {
                return;
            }
            record_referenced_dummy_procedures(fn, x.m_items, x.n_items);
            record_contained_procedures(fn->m_symtab, x.m_contains, x.n_contains);
        }
    }

    void record_mod(SymbolTable* scope, const AST::mod_t &mod) {
        SymbolTable* inner = nullptr;
        AST::program_unit_t** contains = nullptr;
        size_t n_contains = 0;
        if (AST::is_a<AST::Program_t>(mod)) {
            const AST::Program_t &x = *AST::down_cast<AST::Program_t>(&mod);
            ASR::symbol_t* sym = scope->get_symbol(to_lower(x.m_name));
            if (sym && ASR::is_a<ASR::Program_t>(*sym)) {
                inner = ASR::down_cast<ASR::Program_t>(sym)->m_symtab;
            }
            contains = x.m_contains;
            n_contains = x.n_contains;
        } else if (AST::is_a<AST::Module_t>(mod)) {
            const AST::Module_t &x = *AST::down_cast<AST::Module_t>(&mod);
            ASR::symbol_t* sym = scope->get_symbol(to_lower(x.m_name));
            if (sym && ASR::is_a<ASR::Module_t>(*sym)) {
                inner = ASR::down_cast<ASR::Module_t>(sym)->m_symtab;
            }
            contains = x.m_contains;
            n_contains = x.n_contains;
        } else if (AST::is_a<AST::Submodule_t>(mod)) {
            const AST::Submodule_t &x = *AST::down_cast<AST::Submodule_t>(&mod);
            ASR::symbol_t* sym = scope->get_symbol(
                to_lower(x.m_id) + "@" + to_lower(x.m_name));
            if (sym && ASR::is_a<ASR::Module_t>(*sym)) {
                inner = ASR::down_cast<ASR::Module_t>(sym)->m_symtab;
            }
            contains = x.m_contains;
            n_contains = x.n_contains;
        }
        if (inner) {
            record_contained_procedures(inner, contains, n_contains);
        }
    }

    void record_implicit_dummy_procedures(const AST::TranslationUnit_t &x) {
        if (!compiler_options.implicit_interface) {
            return;
        }
        ASR::TranslationUnit_t* unit = ASR::down_cast2<ASR::TranslationUnit_t>(asr);
        for (size_t i = 0; i < x.n_items; i++) {
            if (AST::is_a<AST::mod_t>(*x.m_items[i])) {
                record_mod(unit->m_symtab, *AST::down_cast<AST::mod_t>(x.m_items[i]));
            } else if (AST::is_a<AST::program_unit_t>(*x.m_items[i])) {
                record_program_unit(unit->m_symtab,
                    *AST::down_cast<AST::program_unit_t>(x.m_items[i]));
            }
        }
        if (!pending_implicit_dummy_procedures.empty()) {
            pending_implicit_dummy_procedure =
                [this](const ASR::Variable_t *v) {
                    return pending_implicit_dummy_procedures.find(
                            const_cast<ASR::symbol_t*>(&v->base))
                        != pending_implicit_dummy_procedures.end();
                };
        }
    }

    void visit_TranslationUnit(const AST::TranslationUnit_t &x) {
        program_count = 0;
        ASR::TranslationUnit_t *unit = ASR::down_cast2<ASR::TranslationUnit_t>(asr);
        current_scope = unit->m_symtab;
        record_implicit_dummy_procedures(x);
        Vec<ASR::asr_t*> items;
        items.reserve(al, x.n_items);
        for (size_t i=0; i<x.n_items; i++) {
            tmp = nullptr;
            if (x.m_items[i]->type == AST::astType::decl_stmt
                    && AST::is_a<AST::ImplicitNone_t>(
                        *AST::down_cast<AST::decl_stmt_t>(x.m_items[i]))) {
                continue;
            }
            if (compiler_options.interactive) {
                implicit_dictionary = implicit_mapping[get_hash(asr)];
                // A trailing END closes the cell unless it names a variable
                // declared here or in an earlier cell.
                if (i + 1 == x.n_items && AST::is_a<AST::expr_t>(*x.m_items[i])) {
                    auto *expr = AST::down_cast<AST::expr_t>(x.m_items[i]);
                    if (AST::is_a<AST::Name_t>(*expr)) {
                        auto *name = AST::down_cast<AST::Name_t>(expr);
                        if (name->n_member == 0 && is_program_end(name)
                                && !ASRUtils::get_variable_from_symbol(
                                    current_scope->resolve_symbol(to_lower(name->m_id)))) {
                            continue;
                        }
                    }
                }
            }
            // An interactive cell visits a statement with no procedure body.
            // Install one, as transform_stmts does, so a prologue (allocate
            // with source, mold, or a shared type parameter) is kept.
            AST::decl_stmt_t *stmt = nullptr;
            if (x.m_items[i]->type == AST::astType::decl_stmt) {
                AST::decl_stmt_t *decl = AST::down_cast<AST::decl_stmt_t>(x.m_items[i]);
                if (AST::is_executable_stmt(*decl)) {
                    stmt = decl;
                }
            }
            Vec<ASR::stmt_t*> body;
            bool failed = false;
            try {
                if (stmt) {
                    body.reserve(al, 4);
                    CurrentBodyScope body_scope(*this, &body, current_scope);
                    visit_ast(*x.m_items[i]);
                    // Same choice as transform_stmts: a statement in `tmp`
                    // wins over `tmp_vec`.
                    if (tmp && ASR::is_a<ASR::stmt_t>(*tmp)) {
                        body.push_back(al, ASRUtils::STMT(tmp));
                        tmp = nullptr;
                        tmp_vec.clear();
                    } else if (!tmp && !tmp_vec.empty()) {
                        for (auto &t: tmp_vec) {
                            body.push_back(al, ASRUtils::STMT(t));
                        }
                        tmp_vec.clear();
                    }
                } else {
                    visit_ast(*x.m_items[i]);
                }
            } catch (const SemanticAbort &a) {
                if (!compiler_options.continue_compilation) {
                    throw a;
                } else {
                    // A unit can be abandoned inside its own scope; restore the
                    // translation unit scope before checking following units.
                    current_scope = unit->m_symtab;
                    current_module = nullptr;
                    tmp = nullptr;
                    tmp_vec.clear();
                    failed = true;
                }
            }
            if (failed) {
                continue;
            }
            if (stmt) {
                for (size_t j = 0; j < body.size(); j++) {
                    items.push_back(al, &body.p[j]->base);
                }
            }
            if (tmp) {
                items.push_back(al, tmp);
            } else if (!tmp_vec.empty()) {
                for (auto &t: tmp_vec) {
                    items.push_back(al, t);
                }
                tmp_vec.clear();
            }
        }
        unit->m_items = items.p;
        unit->n_items = items.size();
        finalize_dc_index_names(unit->m_symtab);
        instantiate_pending_bodies();
    }

    template <typename T>
    void process_format_statement(ASR::asr_t *old_tmp, int64_t &label, Allocator &al, std::map<int64_t, std::string> &format_statements,
            ASR::dtio_binding_t* dtio_bindings, size_t n_dtio_bindings, ASR::expr_t* dtio_unit) {
        T *old_stmt = ASR::down_cast<T>(ASRUtils::STMT(old_tmp));  
        ASR::ttype_t *fmt_type = ASRUtils::TYPE(ASR::make_String_t(
            al, old_stmt->base.base.loc, 1,
            ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, old_stmt->base.base.loc, format_statements[label].size(),
                ASRUtils::TYPE(ASR::make_Integer_t(al, old_stmt->base.base.loc, 4)))),
                ASR::string_length_kindType::ExpressionLength,
            ASR::string_physical_typeType::DescriptorString));
        ASR::expr_t *fmt_constant = ASRUtils::EXPR(ASR::make_StringConstant_t(
            al, old_stmt->base.base.loc, s2c(al, format_statements[label]), fmt_type));
        ASR::ttype_t *type = ASRUtils::TYPE(ASR::make_Allocatable_t(al, old_stmt->base.base.loc,
                ASRUtils::TYPE(ASR::make_String_t(
                    al, old_stmt->base.base.loc, 1, nullptr,
                    ASR::string_length_kindType::DeferredLength,
                    ASR::string_physical_typeType::DescriptorString))));
        ASR::expr_t *string_format = ASRUtils::EXPR(ASRUtils::make_StringFormat_t_util(al, old_stmt->base.base.loc,
            fmt_constant, old_stmt->m_values, old_stmt->n_values, ASR::string_format_kindType::FormatFortran,
            dtio_bindings, n_dtio_bindings, dtio_unit, type, nullptr));
        Vec<ASR::expr_t *> print_args;
        print_args.reserve(al, 1);
        print_args.push_back(al, string_format);
        old_stmt->m_values = print_args.p;
        old_stmt->n_values = print_args.size();
    }

    void handle_format() {
        // The fallback READs of one statement share its entry, so the
        // statement is diagnosed once.
        std::set<const AST::decl_stmt_t*> diagnosed;
        for(auto it = print_statements.begin(); it != print_statements.end(); it++) {
            ASR::asr_t* old_tmp = it->first;
            const AST::decl_stmt_t* x = it->second.first;
            int64_t label = it->second.second;
            if (format_statements.find(label) == format_statements.end()) {
                if (!diagnosed.insert(x).second) continue;
                diag.semantic_error_label("The label " + std::to_string(label) + " does not point to any format statement",
                 {x->base.loc},"Invalid label in this statement");
            } else {
                // To Do :: after refactoring write, change process_format_statement() to tackle stringformat instead.
                if (AST::is_a<AST::Print_t>(*x)) {
                    ASR::Print_t* print_stmt = ASR::down_cast2<ASR::Print_t>(old_tmp);
                    if(ASR::is_a<ASR::StringFormat_t>(*print_stmt->m_text)){
                        ASR::StringFormat_t* string_fmt_arg = ASR::down_cast<ASR::StringFormat_t>(
                            print_stmt->m_text);
                        ASR::ttype_t *fmt_type = ASRUtils::TYPE(ASR::make_String_t(
                            al, print_stmt->base.base.loc, 1,
                            ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, print_stmt->base.base.loc, format_statements[label].size(),
                            ASRUtils::TYPE(ASR::make_Integer_t(al, print_stmt->base.base.loc, 4)))),
                            ASR::string_length_kindType::ExpressionLength,
                            ASR::string_physical_typeType::DescriptorString));
                        ASR::expr_t *fmt_constant = ASRUtils::EXPR(ASR::make_StringConstant_t(
                            al, print_stmt->base.base.loc, s2c(al, format_statements[label]), fmt_type));
                        string_fmt_arg->m_fmt = fmt_constant;
                    }
                } else if (AST::is_a<AST::Write_t>(*x)) {
                    ASR::dtio_binding_t* dtio_bindings = nullptr;
                    size_t n_dtio_bindings = 0;
                    ASR::expr_t* dtio_unit = nullptr;
                    auto dtio = format_label_dtio.find(old_tmp);
                    if (dtio != format_label_dtio.end()) {
                        dtio_bindings = dtio->second.first.p;
                        n_dtio_bindings = dtio->second.first.size();
                        dtio_unit = dtio->second.second;
                    }
                    process_format_statement<ASR::FileWrite_t>(old_tmp, label, al, format_statements,
                        dtio_bindings, n_dtio_bindings, dtio_unit);
                } else if (AST::is_a<AST::Read_t>(*x)) {
                    // For READ, set m_fmt to the resolved format string
                    // directly instead of wrapping values in StringFormat.
                    ASR::FileRead_t *read_stmt = ASR::down_cast2<ASR::FileRead_t>(old_tmp);
                    ASR::ttype_t *fmt_type = ASRUtils::TYPE(ASR::make_String_t(
                        al, read_stmt->base.base.loc, 1,
                        ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, read_stmt->base.base.loc,
                            format_statements[label].size(),
                            ASRUtils::TYPE(ASR::make_Integer_t(al, read_stmt->base.base.loc, 4)))),
                        ASR::string_length_kindType::ExpressionLength,
                        ASR::string_physical_typeType::DescriptorString));
                    read_stmt->m_fmt = ASRUtils::EXPR(ASR::make_StringConstant_t(
                        al, read_stmt->base.base.loc,
                        s2c(al, format_statements[label]), fmt_type));
                }
            }
        }
        format_statements.clear();
        print_statements.clear();
        format_label_dtio.clear();
    }

    // The call that assigns a new unit number to `unit` for the NEWUNIT=
    // specifier of OPEN: a call of the runtime's specific `newunit_int_<k>`
    // for the kind `k` of `unit`. NEWUNIT= is not a procedure reference, so
    // the procedure is taken from the runtime module, not looked up by name
    // in this scope, where a user `newunit` or `implicit none (external)`
    // would apply. It is imported under a name no user symbol can have.
    ASR::asr_t* make_newunit_call(ASR::expr_t* unit, const Location& loc) {
        SymbolTable *tu_symtab = ASRUtils::get_tu_symtab(current_scope);
        std::set<std::string> empty_set;
        ASR::Module_t *m = ASRUtils::load_module(al, tu_symtab,
            "lfortran_intrinsic_custom", loc, true, empty_set,
            compiler_options.po, !diag.has_error(),
            [&](const std::string &msg, const Location &loc) {
                diag.add(Diagnostic(msg, Level::Error, Stage::Semantic,
                    {Label("", {loc})}));
                throw SemanticAbort();
            }, lm, compiler_options.separate_compilation);
        int kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(unit));
        ASR::symbol_t *specific = m->m_symtab->get_symbol(
            "newunit_int_" + std::to_string(kind));
        LCOMPILERS_ASSERT(specific != nullptr);
        ASR::symbol_t *proc = import_generic_specific(specific, "newunit");
        Vec<ASR::call_arg_t> args;
        args.reserve(al, 1);
        ASR::call_arg_t arg;
        arg.loc = unit->base.loc;
        arg.m_value = unit;
        args.push_back(al, arg);
        return ASRUtils::make_SubroutineCall_t_util(al, loc, proc, nullptr,
            args.p, args.size(), nullptr, nullptr, false, current_scope,
            current_function_dependencies);
    }

    ASR::symbol_t* import_custom_dtio_procedure(const std::string &name,
            const Location& loc) {
        SymbolTable *tu_symtab = ASRUtils::get_tu_symtab(current_scope);
        std::set<std::string> empty_set;
        ASR::Module_t *m = ASRUtils::load_module(al, tu_symtab,
            "lfortran_intrinsic_custom", loc, true, empty_set,
            compiler_options.po, !diag.has_error(),
            [&](const std::string &msg, const Location &loc) {
                diag.add(Diagnostic(msg, Level::Error, Stage::Semantic,
                    {Label("", {loc})}));
                throw SemanticAbort();
            }, lm, compiler_options.separate_compilation);
        ASR::symbol_t *specific = m->m_symtab->get_symbol(name);
        LCOMPILERS_ASSERT(specific != nullptr);
        return import_generic_specific(specific, "dtio");
    }

    // The call of the runtime's procedure `name` that connects (to a copy
    // of the internal file `record`) or disconnects the unit `unit` through
    // which the child READ statements of a defined input procedure read from
    // an internal file. Like NEWUNIT=, the procedure is taken from the
    // runtime module under a name no user symbol can have.
    ASR::asr_t* make_dtio_internal_read_call(const std::string &name,
            ASR::expr_t* unit, ASR::expr_t* record, const Location& loc) {
        ASR::symbol_t *proc = import_custom_dtio_procedure(name, loc);
        Vec<ASR::call_arg_t> args;
        args.reserve(al, 2);
        ASR::call_arg_t arg;
        arg.loc = loc;
        arg.m_value = unit;
        args.push_back(al, arg);
        if (record != nullptr) {
            arg.m_value = record;
            args.push_back(al, arg);
        }
        return ASRUtils::make_SubroutineCall_t_util(al, loc, proc, nullptr,
            args.p, args.size(), nullptr, nullptr, false, current_scope,
            current_function_dependencies);
    }

    // Calls `dtio_list_directed_skip_blanks(unit, iostat, has_iostat)` from
    // `lfortran_intrinsic_custom` before a list-directed defined input
    // procedure so leading blanks and blank records are skipped (F2023 13.10.3.1).
    ASR::asr_t* make_dtio_list_directed_skip_blanks_call(ASR::expr_t* unit,
            ASR::expr_t* iostat, ASR::expr_t* has_iostat, const Location& loc) {
        ASR::symbol_t *proc = import_custom_dtio_procedure(
            "dtio_list_directed_skip_blanks", loc);
        Vec<ASR::call_arg_t> args;
        args.reserve(al, 3);
        ASR::call_arg_t arg;
        arg.loc = loc;
        arg.m_value = unit;
        args.push_back(al, arg);
        arg.m_value = iostat;
        args.push_back(al, arg);
        arg.m_value = has_iostat;
        args.push_back(al, arg);
        return ASRUtils::make_SubroutineCall_t_util(al, loc, proc, nullptr,
            args.p, args.size(), nullptr, nullptr, false, current_scope,
            current_function_dependencies);
    }

    ASR::asr_t* make_dtio_unformatted_read_begin_call(ASR::expr_t* unit,
            const Location& loc) {
        ASR::symbol_t *proc = import_custom_dtio_procedure(
            "dtio_unformatted_read_begin", loc);
        Vec<ASR::call_arg_t> args;
        args.reserve(al, 1);
        ASR::call_arg_t arg;
        arg.loc = loc;
        arg.m_value = unit;
        args.push_back(al, arg);
        return ASRUtils::make_SubroutineCall_t_util(al, loc, proc, nullptr,
            args.p, args.size(), nullptr, nullptr, false, current_scope,
            current_function_dependencies);
    }

    ASR::asr_t* make_dtio_unformatted_read_end_call(ASR::expr_t* unit,
            ASR::expr_t* iostat, ASR::expr_t* has_iostat, const Location& loc) {
        ASR::symbol_t *proc = import_custom_dtio_procedure(
            "dtio_unformatted_read_end", loc);
        Vec<ASR::call_arg_t> args;
        args.reserve(al, 3);
        ASR::call_arg_t arg;
        arg.loc = loc;
        arg.m_value = unit;
        args.push_back(al, arg);
        arg.m_value = iostat;
        args.push_back(al, arg);
        arg.m_value = has_iostat;
        args.push_back(al, arg);
        return ASRUtils::make_SubroutineCall_t_util(al, loc, proc, nullptr,
            args.p, args.size(), nullptr, nullptr, false, current_scope,
            current_function_dependencies);
    }

    ASR::asr_t* make_dtio_unformatted_write_begin_call(ASR::expr_t* unit,
            const Location& loc) {
        ASR::symbol_t *proc = import_custom_dtio_procedure(
            "dtio_unformatted_write_begin", loc);
        Vec<ASR::call_arg_t> args;
        args.reserve(al, 1);
        ASR::call_arg_t arg;
        arg.loc = loc;
        arg.m_value = unit;
        args.push_back(al, arg);
        return ASRUtils::make_SubroutineCall_t_util(al, loc, proc, nullptr,
            args.p, args.size(), nullptr, nullptr, false, current_scope,
            current_function_dependencies);
    }

    ASR::asr_t* make_dtio_unformatted_write_end_call(ASR::expr_t* unit,
            ASR::expr_t* iostat, const Location& loc) {
        ASR::symbol_t *proc = import_custom_dtio_procedure(
            "dtio_unformatted_write_end", loc);
        Vec<ASR::call_arg_t> args;
        args.reserve(al, 2);
        ASR::call_arg_t arg;
        arg.loc = loc;
        arg.m_value = unit;
        args.push_back(al, arg);
        arg.m_value = iostat;
        args.push_back(al, arg);
        return ASRUtils::make_SubroutineCall_t_util(al, loc, proc, nullptr,
            args.p, args.size(), nullptr, nullptr, false, current_scope,
            current_function_dependencies);
    }

    // Whether the format `fmt` is a single DT edit descriptor (F2023 R1307):
    // DT, an optional character literal constant and an optional v-list, in
    // parentheses. Sets the iotype argument of the defined input/output
    // procedure it calls, `DT` followed by the characters of the literal, and
    // the values of its v-list.
    static bool parse_dt_edit_descriptor(const std::string &fmt,
            std::string &iotype, std::vector<int64_t> &v_list) {
        // Blanks are not significant outside the character literal
        std::string f;
        for (char c : fmt) {
            if (c != ' ') f += c;
        }
        if (f.size() < 4 || f[0] != '(' || f.back() != ')' ||
                std::toupper(static_cast<unsigned char>(f[1])) != 'D' ||
                std::toupper(static_cast<unsigned char>(f[2])) != 'T') {
            return false;
        }
        size_t i = fmt.find_first_of("tT") + 1;
        auto skip_blanks = [&]() {
            while (i < fmt.size() && fmt[i] == ' ') i++;
        };
        skip_blanks();
        iotype = "DT";
        if (i < fmt.size() && (fmt[i] == '\'' || fmt[i] == '"')) {
            char quote = fmt[i++];
            while (true) {
                if (i >= fmt.size()) return false;
                if (fmt[i] == quote) {
                    if (i + 1 < fmt.size() && fmt[i + 1] == quote) {
                        iotype += quote;
                        i += 2;
                        continue;
                    }
                    i++;
                    break;
                }
                iotype += fmt[i++];
            }
            skip_blanks();
        }
        std::vector<int64_t> values;
        if (i < fmt.size() && fmt[i] == '(') {
            i++;
            while (true) {
                skip_blanks();
                bool negative = false;
                if (i < fmt.size() && (fmt[i] == '+' || fmt[i] == '-')) {
                    negative = fmt[i] == '-';
                    i++;
                    skip_blanks();
                }
                if (i >= fmt.size() ||
                        !std::isdigit(static_cast<unsigned char>(fmt[i]))) {
                    return false;
                }
                int64_t v = 0;
                while (i < fmt.size() &&
                        (std::isdigit(static_cast<unsigned char>(fmt[i])) || fmt[i] == ' ')) {
                    if (fmt[i] != ' ') {
                        v = v * 10 + (fmt[i] - '0');
                        if (v > INT32_MAX) return false;
                    }
                    i++;
                }
                values.push_back(negative ? -v : v);
                if (i < fmt.size() && fmt[i] == ',') {
                    i++;
                    continue;
                }
                if (i < fmt.size() && fmt[i] == ')') {
                    i++;
                    break;
                }
                return false;
            }
            skip_blanks();
        }
        // Only the closing parenthesis of the format is left
        if (i != fmt.find_last_not_of(' ') || fmt[i] != ')') {
            return false;
        }
        v_list = values;
        return true;
    }

    void visit_Open(const AST::Open_t& x) {
        mark_IO_side_effect();
        ASR::expr_t *a_newunit = nullptr, *a_filename = nullptr, *a_status = nullptr, *a_form = nullptr,
            *a_access = nullptr, *a_iostat = nullptr, *a_iomsg = nullptr, *a_action = nullptr, *a_delim = nullptr,
            *a_recl = nullptr, *a_position = nullptr, *a_blank = nullptr, *a_encoding = nullptr, *a_sign = nullptr,
            *a_decimal = nullptr, *a_round = nullptr, *a_pad = nullptr, *a_asynchronous = nullptr,
            *a_convert = nullptr;
        int64_t err_label = -1;
        if( x.n_args > 1 ) {
            diag.add(Diagnostic(
                "Number of arguments cannot be more than 1 in Open statement.",
                Level::Error, Stage::Semantic, {
                    Label("",{x.base.base.loc})
                }));
            throw SemanticAbort();
        }
        if( x.n_args == 1 ) {
            this->visit_expr(*x.m_args[0]);
            a_newunit = ASRUtils::EXPR(tmp);
        }
        for( std::uint32_t i = 0; i < x.n_kwargs; i++ ) {
            AST::keyword_t kwarg = x.m_kwargs[i];
            std::string m_arg_str(kwarg.m_arg);
            m_arg_str = to_lower(m_arg_str);
            if( m_arg_str == std::string("newunit") ||
                m_arg_str == std::string("unit") ) {
                if( a_newunit != nullptr ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `unit` found, `unit` has already been specified via argument or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_newunit = ASRUtils::EXPR(tmp);
                ASR::ttype_t* a_newunit_type = ASRUtils::expr_type(a_newunit);
                if( ( m_arg_str == std::string("newunit") &&
                     !ASRUtils::is_variable(a_newunit) ) ||
                    ( !ASR::is_a<ASR::Integer_t>(
                        *ASRUtils::type_get_past_allocatable_pointer(a_newunit_type))
                    ) ) {
                        diag.add(Diagnostic(
                            "`newunit`/`unit` must be a mutable variable of type, Integer or IntegerPointer",
                            Level::Error, Stage::Semantic, {
                                Label("",{x.base.base.loc})
                            }));
                        throw SemanticAbort();
                }

                if ( m_arg_str == std::string("newunit") ) {
                    check_association_definable(a_newunit);
                    tmp_vec.push_back(make_newunit_call(a_newunit, x.base.base.loc));
                }
            } else if( m_arg_str == std::string("file") ) {
                if( a_filename != nullptr ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `file` found, unit has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_filename = ASRUtils::EXPR(tmp);
                ASR::ttype_t* a_filename_type = ASRUtils::expr_type(a_filename);
                if (!ASRUtils::is_character(*a_filename_type)) {
                        diag.add(Diagnostic(
                            "`file` must be of type, String or StringPointer",
                            Level::Error, Stage::Semantic, {
                                Label("",{x.base.base.loc})
                            }));
                        throw SemanticAbort();
                }

                if (ASR::is_a<ASR::StringConstant_t>(*a_filename)) {
                    std::string str = std::string(ASR::down_cast<ASR::StringConstant_t>(a_filename)->m_s);
                    rtrim(str);
                    a_filename = ASRUtils::EXPR(ASR::make_StringConstant_t(
                                al, x.base.base.loc, s2c(al, str),
                                ASRUtils::TYPE(ASR::make_String_t(
                                    al, a_filename->base.loc, 1,
                                    ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, a_filename->base.loc, str.length(),
                                        ASRUtils::TYPE(ASR::make_Integer_t(al, a_filename->base.loc, 4)))),
                                    ASR::string_length_kindType::ExpressionLength,
                                    ASR::string_physical_typeType::DescriptorString))));
                }
            } else if( m_arg_str == std::string("status") ) {
                if( a_status != nullptr ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `status` found, unit has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_status = ASRUtils::EXPR(tmp);
                ASR::ttype_t* a_status_type = ASRUtils::expr_type(a_status);
                if (!ASRUtils::is_character(*a_status_type)) {
                        diag.add(Diagnostic(
                            "`status` must be of type, String or StringPointer",
                            Level::Error, Stage::Semantic, {
                                Label("",{x.base.base.loc})
                            }));
                        throw SemanticAbort();
                }
                if (ASR::is_a<ASR::StringConstant_t>(*a_status)) {
                    std::string str = std::string(ASR::down_cast<ASR::StringConstant_t>(a_status)->m_s);
                    rtrim(str);
                    a_status = ASRUtils::EXPR(ASR::make_StringConstant_t(
                                al, x.base.base.loc, s2c(al, str),
                                ASRUtils::TYPE(ASR::make_String_t(
                                    al, a_status->base.loc, 1,
                                    ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, a_status->base.loc, str.length(),
                                        ASRUtils::TYPE(ASR::make_Integer_t(al, a_status->base.loc, 4)))),
                                    ASR::string_length_kindType::ExpressionLength,
                                    ASR::string_physical_typeType::DescriptorString))));
                }
            } else if( m_arg_str == std::string("form") ) {
                if ( a_form != nullptr ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `form` found, unit has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();

                }
                this->visit_expr(*kwarg.m_value);
                a_form = ASRUtils::EXPR(tmp);
                ASR::ttype_t* a_form_type = ASRUtils::expr_type(a_form);
                if (!ASRUtils::is_character(*a_form_type)) {
                    diag.add(Diagnostic(
                        "`form` must be of type, String or StringPointer",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                if (ASR::is_a<ASR::StringConstant_t>(*a_form)) {
                    std::string str = std::string(ASR::down_cast<ASR::StringConstant_t>(a_form)->m_s);
                    rtrim(str);
                    a_form = ASRUtils::EXPR(ASR::make_StringConstant_t(
                                al, x.base.base.loc, s2c(al, str),
                                ASRUtils::TYPE(ASR::make_String_t(
                                    al, a_form->base.loc, 1,
                                    ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, a_form->base.loc, str.length(),
                                        ASRUtils::TYPE(ASR::make_Integer_t(al, a_form->base.loc, 4)))),
                                    ASR::string_length_kindType::ExpressionLength,
                                    ASR::string_physical_typeType::DescriptorString))));
                }
            } else if( m_arg_str == std::string("access") ) {  //TODO: Handle 'direct' as access argument
                if ( a_access != nullptr ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `access` found, unit has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();

                }
                this->visit_expr(*kwarg.m_value);
                a_access = ASRUtils::EXPR(tmp);
                ASR::ttype_t* a_access_type = ASRUtils::expr_type(a_access);
                if (!ASRUtils::is_character(*a_access_type)) {
                    diag.add(Diagnostic(
                        "`access` must be of type, String or StringPointer",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
            } else if( m_arg_str == std::string("iostat") ) {
                if ( a_iostat != nullptr ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `iostat` found, unit has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_iostat = ASRUtils::EXPR(tmp);
                check_association_definable(a_iostat);
                ASR::ttype_t* a_iostat_type = ASRUtils::expr_type(a_iostat);
                if (!ASRUtils::is_variable(a_iostat)) {
                    diag.add(Diagnostic(
                        "Non-variable expression for `iostat`",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                if (!ASRUtils::is_integer(*a_iostat_type)) {
                    diag.add(Diagnostic(
                        "`iostat` must be of type, integer or integer*",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
            } else if (m_arg_str == std::string("iomsg")) {
                if( a_iomsg != nullptr ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `iomsg` found, it has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_iomsg = ASRUtils::EXPR(tmp);
                check_association_definable(a_iomsg);
                ASR::ttype_t* a_iomsg_type = ASRUtils::expr_type(a_iomsg);
                if (!ASRUtils::is_variable(a_iomsg)) {
                    diag.add(Diagnostic(
                        "Non-variable expression for `iomsg`",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                if (!ASR::is_a<ASR::String_t>(*ASRUtils::type_get_past_allocatable_pointer(a_iomsg_type))) {
                    diag.add(Diagnostic(
                        "`iomsg` must be of type, String",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
            } else if (m_arg_str == std::string("action")) {
                if (a_action != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `action` found, it has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_action = ASRUtils::EXPR(tmp);
                ASR::ttype_t* a_action_type = ASRUtils::expr_type(a_action);
                if (!ASRUtils::is_character(*a_action_type)) {
                    diag.add(Diagnostic(
                        "`action` must be of type, String or StringPointer",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
            } else if (m_arg_str == std::string("delim")) {
                if (a_delim != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `delim` found, it has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_delim = ASRUtils::EXPR(tmp);
                ASR::ttype_t* a_delim_type = ASRUtils::expr_type(a_delim);
                if (!ASRUtils::is_character(*a_delim_type)) {
                    diag.add(Diagnostic(
                        "`delim` must be of type, String or StringPointer",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
            } else if (m_arg_str == std::string("position")) {
                if (a_position != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `position` found, it has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_position = ASRUtils::EXPR(tmp);
                ASR::ttype_t* a_position_type = ASRUtils::expr_type(a_position);
                if (!ASRUtils::is_character(*a_position_type)) {
                    diag.add(Diagnostic(
                        "`position` must be of type, String or StringPointer",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
            } else if (m_arg_str == std::string("recl")) {
                if (a_recl != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `recl` found, it has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_recl = ASRUtils::EXPR(tmp);
                ASR::ttype_t* a_recl_type = ASRUtils::expr_type(a_recl);
                if (!ASRUtils::is_integer(*a_recl_type)) {
                    diag.add(Diagnostic(
                        "`recl` must be of type, Integer",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
            } else if (m_arg_str == std::string("blank")) {
                if  (a_blank != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `blank` found, it has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_blank = ASRUtils::EXPR(tmp);
                ASR::ttype_t* a_blank_type = ASRUtils::expr_type(a_blank);
                if (!ASRUtils::is_character(*a_blank_type)) {
                    diag.add(Diagnostic(
                        "`blank` must be of type, String or StringPointer",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
            }
            else if (m_arg_str == std::string("encoding")) {
                if (a_encoding != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `encoding` found)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }

                this->visit_expr(*kwarg.m_value);
                a_encoding = ASRUtils::EXPR(tmp);

                ASR::ttype_t *a_encoding_type = ASRUtils::expr_type(a_encoding);
                if (!ASRUtils::is_character(*a_encoding_type)) {
                    diag.add(Diagnostic(
                        "`encoding` must be of type, String or StringPointer",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                if (ASR::is_a<ASR::StringConstant_t>(*a_encoding)) {
                    std::string str = std::string(ASR::down_cast<ASR::StringConstant_t>(a_encoding)->m_s);
                    rtrim(str);
                    a_encoding = ASRUtils::EXPR(
                        ASR::make_StringConstant_t(
                            al, x.base.base.loc, s2c(al, str),
                            ASRUtils::TYPE(
                                ASR::make_String_t(
                                    al, a_encoding->base.loc, 1,
                                    ASRUtils::EXPR(
                                        ASR::make_IntegerConstant_t(
                                            al, a_encoding->base.loc, str.length(),
                                            ASRUtils::TYPE(
                                                ASR::make_Integer_t(al, a_encoding->base.loc, 4)
                                            )
                                        )
                                    ),
                                    ASR::string_length_kindType::ExpressionLength,
                                    ASR::string_physical_typeType::DescriptorString
                                )
                            )
                        )
                    );
                }
            } else if (m_arg_str == std::string("sign")) {
                if (a_sign != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `sign` found)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }

                this->visit_expr(*kwarg.m_value);
                a_sign = ASRUtils::EXPR(tmp);

                ASR::ttype_t *a_sign_type = ASRUtils::expr_type(a_sign);
                if (!ASRUtils::is_character(*a_sign_type)) {
                    diag.add(Diagnostic(
                        "`sign` must be of type, String or StringPointer",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                if (ASR::is_a<ASR::StringConstant_t>(*a_sign)) {
                    std::string str = std::string(ASR::down_cast<ASR::StringConstant_t>(a_sign)->m_s);
                    rtrim(str);
                    a_sign = ASRUtils::EXPR(
                        ASR::make_StringConstant_t(
                            al, x.base.base.loc, s2c(al, str),
                            ASRUtils::TYPE(
                                ASR::make_String_t(
                                    al, a_sign->base.loc, 1,
                                    ASRUtils::EXPR(
                                        ASR::make_IntegerConstant_t(
                                            al, a_sign->base.loc, str.length(),
                                            ASRUtils::TYPE(
                                                ASR::make_Integer_t(al, a_sign->base.loc, 4)
                                            )
                                        )
                                    ),
                                    ASR::string_length_kindType::ExpressionLength,
                                    ASR::string_physical_typeType::DescriptorString
                                )
                            )
                        )
                    );
                }
            } else if (m_arg_str == std::string("err")) {
                if (err_label != -1) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `err` found, `err` has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                ASR::expr_t* label_expr = ASRUtils::expr_value(ASRUtils::EXPR(tmp));
                if (!ASR::is_a<ASR::IntegerConstant_t>(*label_expr)) {
                    Location diag_loc = kwarg.loc;
                    diag.add(Diagnostic(
                        "`err` must be a constant integer label",
                        Level::Error, Stage::Semantic, {Label("", {diag_loc})}));
                    throw SemanticAbort();
                }
                if (!ASRUtils::extract_int64_from_constant(label_expr, err_label)) {
                    Location diag_loc = kwarg.loc;
                    diag.add(Diagnostic(
                        "`err` must be a constant integer label",
                        Level::Error, Stage::Semantic, {Label("", {diag_loc})}));
                    throw SemanticAbort();
                }
                if (labels.find(std::to_string(err_label)) == labels.end()) {
                    Location diag_loc = kwarg.loc;
                    diag.add(Diagnostic(
                        "err= label " + std::to_string(err_label) + " is not defined",
                        Level::Error, Stage::Semantic, {Label("", {diag_loc})}));
                    throw SemanticAbort();
                }
            } else if (m_arg_str == std::string("decimal")) {
                if (a_decimal != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `decimal` found)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_decimal = ASRUtils::EXPR(tmp);
                ASR::ttype_t *a_decimal_type = ASRUtils::expr_type(a_decimal);
                if (!ASRUtils::is_character(*a_decimal_type)) {
                    diag.add(Diagnostic(
                        "`decimal` must be of type, String or StringPointer",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }

            } else if (m_arg_str == std::string("round")) {
                if (a_round != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `round` found)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_round = ASRUtils::EXPR(tmp);
                ASR::ttype_t *a_round_type = ASRUtils::expr_type(a_round);
                if (!ASRUtils::is_character(*a_round_type)) {
                    diag.add(Diagnostic(
                        "`round` must be of type, String or StringPointer",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }

            } else if (m_arg_str == std::string("pad")) {
                if (a_pad != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `pad` found)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_pad = ASRUtils::EXPR(tmp);
                ASR::ttype_t *a_pad_type = ASRUtils::expr_type(a_pad);
                if (!ASRUtils::is_character(*a_pad_type)) {
                    diag.add(Diagnostic(
                        "`pad` must be of type, String or StringPointer",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
            } else if (m_arg_str == std::string("asynchronous")) {
                if (a_asynchronous != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `asynchronous` found)""",
                        Level::Error, Stage::Semantic, {
                            Label("", {kwarg.m_value->base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_asynchronous = ASRUtils::EXPR(tmp);
                if (!ASRUtils::is_character(*ASRUtils::expr_type(a_asynchronous))) {
                    diag.add(Diagnostic(
                        "`asynchronous` must be of type String",
                        Level::Error, Stage::Semantic, {
                            Label("", {kwarg.m_value->base.loc})
                        }));
                    throw SemanticAbort();
                }
            } else if (m_arg_str == std::string("convert")) {
                // An extension (GFortran, Intel, NAG): the byte order of
                // unformatted data.
                if (a_convert != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `convert` found)""",
                        Level::Error, Stage::Semantic, {
                            Label("", {kwarg.m_value->base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_convert = ASRUtils::EXPR(tmp);
                if (!ASRUtils::is_character(*ASRUtils::expr_type(a_convert))) {
                    diag.add(Diagnostic(
                        "`convert` must be of type String",
                        Level::Error, Stage::Semantic, {
                            Label("", {kwarg.m_value->base.loc})
                        }));
                    throw SemanticAbort();
                }
                ASR::expr_t* convert_value = ASRUtils::expr_value(a_convert);
                if (convert_value && ASR::is_a<ASR::StringConstant_t>(*convert_value)) {
                    std::string convert = to_lower(
                        ASR::down_cast<ASR::StringConstant_t>(convert_value)->m_s);
                    rtrim(convert);
                    if (convert != "native" && convert != "swap" &&
                            convert != "big_endian" && convert != "little_endian") {
                        diag.add(Diagnostic(
                            "`convert` must be 'native', 'swap', 'big_endian' or 'little_endian'",
                            Level::Error, Stage::Semantic, {
                                Label("", {kwarg.m_value->base.loc})
                            }));
                        throw SemanticAbort();
                    }
                }
            }
            else {
                const std::unordered_set<std::string> unsupported_args {"fileopt"};
                if (unsupported_args.find(m_arg_str) == unsupported_args.end()) {
                    diag.add(diag::Diagnostic("Invalid argument `" + m_arg_str + "` supplied",
                        diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {x.base.base.loc})}));
                    throw SemanticAbort();
                } else {
                    diag.semantic_warning_label(
                        "Argument `" + m_arg_str + "` isn't supported yet",
                        {x.base.base.loc},
                        "ignored for now"
                    );
                }
            }
        }
        // ACCESS='APPEND' is a nonstandard extension: sequential access
        // positioned at the end of the file. A non-constant value is left
        // for the runtime, because it may be a standard access mode.
        if (a_access != nullptr) {
            ASR::expr_t *access_value = ASRUtils::expr_value(a_access);
            if (access_value != nullptr
                    && ASR::is_a<ASR::StringConstant_t>(*access_value)) {
                std::string acc = to_lower(ASR::down_cast<ASR::StringConstant_t>(
                    access_value)->m_s);
                rtrim(acc);
                if (acc == "append") {
                    if (a_position != nullptr) {
                        ASR::expr_t *position_value = ASRUtils::expr_value(a_position);
                        if (position_value != nullptr
                                && ASR::is_a<ASR::StringConstant_t>(*position_value)) {
                            std::string pos = ASR::down_cast<ASR::StringConstant_t>(
                                position_value)->m_s;
                            rtrim(pos);
                            if (to_lower(pos) != "append") {
                                diag.add(Diagnostic(
                                    "`access='append'` conflicts with position='" + pos + "'",
                                    Level::Error, Stage::Semantic, {
                                        Label("use position='append', or a standard access value",
                                            {a_position->base.loc})
                                    }));
                                throw SemanticAbort();
                            }
                        }
                    }
                    Location access_loc = a_access->base.loc;
                    diag.semantic_warning_label(
                        "`access='append'` is a non-standard extension",
                        {access_loc},
                        "use access='sequential', position='append'");
                    auto open_string = [&](const std::string &value) {
                        ASR::ttype_t *str_type = ASRUtils::TYPE(ASR::make_String_t(
                            al, access_loc, 1,
                            ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                                al, access_loc, (int64_t) value.size(),
                                ASRUtils::TYPE(ASR::make_Integer_t(al, access_loc, 4)))),
                            ASR::string_length_kindType::ExpressionLength,
                            ASR::string_physical_typeType::DescriptorString));
                        return ASRUtils::EXPR(ASR::make_StringConstant_t(
                            al, access_loc, s2c(al, value), str_type));
                    };
                    a_access = open_string("sequential");
                    if (a_position == nullptr) {
                        a_position = open_string("append");
                    }
                }
            }
        }
        if (a_recl != nullptr &&
            a_access != nullptr &&
            ASR::is_a<ASR::StringConstant_t>(*a_access)) {

            // RECL= is the record length for direct access, and the maximum
            // record length for sequential access.
            std::string acc =
                to_lower(ASR::down_cast<ASR::StringConstant_t>(a_access)->m_s);
            rtrim(acc);

            if (acc == "stream") {
                diag.add(Diagnostic(
                    "`recl` is not permitted with access='stream'",
                    Level::Error, Stage::Semantic,
                    { Label("", {x.base.base.loc}) }
                ));
                throw SemanticAbort();
            }
        }
        if( a_newunit == nullptr ) {
            diag.add(Diagnostic(
                "`newunit` or `unit` must be specified either in argument or keyword arguments.",
                Level::Error, Stage::Semantic, {
                    Label("",{x.base.base.loc})
                }));
            throw SemanticAbort();
        }
        // If no iostat variable and err label is present
        if (err_label != -1 && a_iostat == nullptr) {
            ASR::ttype_t* int_type = ASRUtils::TYPE(
                ASR::make_Integer_t(al, x.base.base.loc, 4));
            std::string iostat_name = current_scope->get_unique_name("__lfortran_iostat");
            ASR::symbol_t* iostat_sym = declare_implicit_variable2(
                x.base.base.loc, iostat_name, ASRUtils::intent_local, int_type);
            a_iostat = ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc, iostat_sym));
        }
        // FILE= is required for a constant STATUS of NEW or REPLACE. A
        // non-constant STATUS is not decided here; SCRATCH forbids FILE=.
        if (a_filename == nullptr && a_status != nullptr
                && ASR::is_a<ASR::StringConstant_t>(*a_status)) {
            std::string status = ASR::down_cast<ASR::StringConstant_t>(a_status)->m_s;
            std::string status_lower = to_lower(status);
            if (status_lower == "new" || status_lower == "replace") {
                diag.add(Diagnostic(
                    "open with status '" + status + "' requires a file specifier",
                    Level::Error, Stage::Semantic, {
                        Label("", {x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
        }
        ASR::expr_t *orig_iostat = prepare_i32_iostat_temp(x.base.base.loc, a_iostat);
        tmp = ASR::make_FileOpen_t(
            al, x.base.base.loc, x.m_label, a_newunit, a_filename, a_status, a_form, a_access, a_iostat, a_iomsg, a_action, a_delim, a_recl, a_position, a_blank, a_encoding, a_sign, a_decimal, a_round, a_pad, a_asynchronous, a_convert);
        tmp_vec.push_back(tmp);
        emit_i32_iostat_copyback(x.base.base.loc, orig_iostat, a_iostat, tmp_vec);
        if (err_label != -1) {
            emit_err_label_jump(err_label, orig_iostat ? orig_iostat : a_iostat, x.base.base.loc, tmp_vec);
        }
        tmp = nullptr;
    }

    ASR::expr_t* prepare_i32_iostat_temp(const Location &loc, ASR::expr_t *&iostat_arg) {
        if (!iostat_arg || !ASRUtils::is_integer(*ASRUtils::expr_type(iostat_arg)) ||
                ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(iostat_arg)) == 4) {
            return nullptr;
        }
        ASR::expr_t *orig_iostat = iostat_arg;
        ASR::ttype_t *int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
        ASRUtils::ASRBuilder b(al, loc);
        std::string temp_name = current_scope->get_unique_name("__lfortran_iostat");
        iostat_arg = b.Variable(current_scope, temp_name, int32_type, ASRUtils::intent_local);
        return orig_iostat;
    }

    void emit_i32_iostat_copyback(const Location &loc, ASR::expr_t *orig_iostat,
            ASR::expr_t *temp_iostat, std::vector<ASR::asr_t*> &stmts) {
        if (!orig_iostat) return;
        ASR::expr_t *value = temp_iostat;
        ImplicitCastRules::set_converted_value(al, loc, &value,
            ASRUtils::expr_type(value),
            ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(orig_iostat)), diag);
        stmts.push_back(ASRUtils::make_Assignment_t_util(
            al, loc, orig_iostat, value, nullptr, false, false));
    }

    void visit_Close(const AST::Close_t& x) {
        mark_IO_side_effect();
        ASR::expr_t *a_unit = nullptr, *a_iostat = nullptr, *a_iomsg = nullptr;
        ASR::expr_t *a_err = nullptr, *a_status = nullptr;
        if( x.n_args > 1 ) {
            diag.add(Diagnostic(
                "Number of arguments cannot be more than 1 in Close statement.",
                Level::Error, Stage::Semantic, {
                    Label("",{x.base.base.loc})
                }));
            throw SemanticAbort();
        }
        if( x.n_args == 1 ) {
            this->visit_expr(*x.m_args[0]);
            a_unit = ASRUtils::EXPR(tmp);
        }
        for( std::uint32_t i = 0; i < x.n_kwargs; i++ ) {
            AST::keyword_t kwarg = x.m_kwargs[i];
            std::string m_arg_str(kwarg.m_arg);
            m_arg_str = to_lower(m_arg_str);
            if( m_arg_str == std::string("unit") ) {
                if( a_unit != nullptr ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `unit` found, `unit` has already been specified via argument or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_unit = ASRUtils::EXPR(tmp);
                ASR::ttype_t* a_newunit_type = ASRUtils::expr_type(a_unit);
                if (!ASR::is_a<ASR::Integer_t>(*ASRUtils::type_get_past_allocatable_pointer(a_newunit_type))) {
                        diag.add(Diagnostic(
                            "`unit` must be of type, Integer or IntegerPointer",
                            Level::Error, Stage::Semantic, {
                                Label("",{x.base.base.loc})
                            }));
                        throw SemanticAbort();
                }
            } else if( m_arg_str == std::string("iostat") ) {
                if( a_iostat != nullptr ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `iostat` found, unit has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_iostat = ASRUtils::EXPR(tmp);
                check_association_definable(a_iostat);
                ASR::ttype_t* a_iostat_type = ASRUtils::expr_type(a_iostat);
                if( !ASRUtils::is_variable(a_iostat) ||
                    !ASR::is_a<ASR::Integer_t>(*ASRUtils::type_get_past_pointer(a_iostat_type)) ) {
                        diag.add(Diagnostic(
                            "`iostat` must be a variable of type, Integer or IntegerPointer",
                            Level::Error, Stage::Semantic, {
                                Label("",{x.base.base.loc})
                            }));
                        throw SemanticAbort();
                }
            } else if( m_arg_str == std::string("iomsg") ) {
                if( a_iomsg != nullptr ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `iomsg` found, unit has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_iomsg = ASRUtils::EXPR(tmp);
                check_association_definable(a_iomsg);
                ASR::ttype_t* a_iomsg_type = ASRUtils::expr_type(a_iomsg);
                if( !ASRUtils::is_variable(a_iomsg) ||
                    (!ASRUtils::is_character(*a_iomsg_type)) ) {
                        diag.add(Diagnostic(
                            "`iomsg` must be of type, String or StringPointer",
                            Level::Error, Stage::Semantic, {
                                Label("",{x.base.base.loc})
                            }));
                        throw SemanticAbort();
                    }
                if (ASRUtils::is_array(a_iomsg_type)) {
                    diag.add(Diagnostic(
                        "`iomsg` must be scalar",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
            } else if( m_arg_str == std::string("status") ) {
                if( a_status != nullptr ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `status` found, unit has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_status = ASRUtils::EXPR(tmp);
                ASR::ttype_t* a_status_type = ASRUtils::expr_type(a_status);
                if (!ASRUtils::is_character(*a_status_type)) {
                    diag.add(Diagnostic(
                        "`status` must be of type, String or StringPointer",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
            } else if( m_arg_str == std::string("err") ) {
                if( a_err != nullptr ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `err` found, `err` has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                if( kwarg.m_value->type != AST::exprType::Num ) {
                    diag.add(Diagnostic(
                        "`err` must be a literal integer",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_err = ASRUtils::EXPR(tmp);
            } else {
                diag.add(diag::Diagnostic("Invalid argument `" + m_arg_str + "` supplied",
                        diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {x.base.base.loc})}));
                throw SemanticAbort();
            }
        }
        if( a_unit == nullptr ) {
            diag.add(Diagnostic(
                "`newunit` or `unit` must be specified either in argument or keyword arguments.",
                Level::Error, Stage::Semantic, {
                    Label("",{x.base.base.loc})
                }));
            throw SemanticAbort();
        }
        ASR::expr_t *orig_iostat = prepare_i32_iostat_temp(x.base.base.loc, a_iostat);
        tmp = ASR::make_FileClose_t(al, x.base.base.loc, x.m_label, a_unit, a_iostat, a_iomsg, a_err, a_status);
        if (orig_iostat) {
            tmp_vec.push_back(tmp);
            emit_i32_iostat_copyback(x.base.base.loc, orig_iostat, a_iostat, tmp_vec);
            tmp = nullptr;
        }
    }

    void visit_Backspace(const AST::Backspace_t& x) {
        mark_IO_side_effect();
        ASR::expr_t *a_unit = nullptr, *a_iostat = nullptr;
        ASR::expr_t *a_iomsg = nullptr;
        ASR::expr_t *a_err = nullptr;
        if( x.n_args > 1 ) {
            diag.add(Diagnostic(
                "Number of arguments cannot be more than 1 in Backspace statement.",
                Level::Error, Stage::Semantic, {
                    Label("",{x.base.base.loc})
                }));
            throw SemanticAbort();
        }
        if( x.n_args == 1 ) {
            this->visit_expr(*x.m_args[0]);
            a_unit = ASRUtils::EXPR(tmp);
        }
        for( std::uint32_t i = 0; i < x.n_kwargs; i++ ) {
            AST::keyword_t kwarg = x.m_kwargs[i];
            std::string m_arg_str(kwarg.m_arg);
            m_arg_str = to_lower(m_arg_str);
            if( m_arg_str == std::string("unit") ) {
                if( a_unit != nullptr ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `unit` found, `unit` "
                        " has already been specified via argument or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_unit = ASRUtils::EXPR(tmp);
                ASR::ttype_t* a_newunit_type = ASRUtils::expr_type(a_unit);
                if (!ASR::is_a<ASR::Integer_t>(*ASRUtils::type_get_past_allocatable_pointer(a_newunit_type))) {
                        diag.add(Diagnostic(
                            "`unit` must be of type, Integer or IntegerPointer",
                            Level::Error, Stage::Semantic, {
                                Label("",{x.base.base.loc})
                            }));
                        throw SemanticAbort();
                }
            } else if( m_arg_str == std::string("iostat") ) {
                if( a_iostat != nullptr ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `iostat` found, unit has "
                        " already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_iostat = ASRUtils::EXPR(tmp);
                check_association_definable(a_iostat);
                ASR::ttype_t* a_iostat_type = ASRUtils::expr_type(a_iostat);
                if( !ASRUtils::is_variable(a_iostat) ||
                    (!ASR::is_a<ASR::Integer_t>(*ASRUtils::type_get_past_pointer(a_iostat_type))) ) {
                        diag.add(Diagnostic(
                            "`iostat` must be a variable of type, Integer "
                            " or IntegerPointer",
                            Level::Error, Stage::Semantic, {
                                Label("",{x.base.base.loc})
                            }));
                        throw SemanticAbort();
                }
            } else if ( m_arg_str == std::string("iomsg") ) {
                if (a_iomsg != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `iomsg` found, `iomsg` has already been specified.)""",
                        Level::Error, Stage::Semantic, {
                            Label("", {x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_iomsg = ASRUtils::EXPR(tmp);
                check_association_definable(a_iomsg);
                ASR::ttype_t *a_iomsg_type = ASRUtils::expr_type(a_iomsg);
                if (!ASRUtils::is_variable(a_iomsg) ||
                    !ASRUtils::is_character(*ASRUtils::type_get_past_pointer(a_iomsg_type))) {
                    diag.add(Diagnostic(
                        "`iomsg` must be a variable of type Character",
                        Level::Error, Stage::Semantic, {
                            Label("", {x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                if (ASRUtils::is_array(a_iomsg_type)) {
                    diag.add(Diagnostic(
                        "`iomsg` must be scalar",
                        Level::Error, Stage::Semantic, {
                            Label("", {x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
            } else if( m_arg_str == std::string("err") ) {
                if( a_err != nullptr ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `err` found, `err` has "
                        " already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                if( kwarg.m_value->type != AST::exprType::Num ) {
                    diag.add(Diagnostic(
                        "`err` must be a literal integer",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_err = ASRUtils::EXPR(tmp);
            } else {
                diag.add(diag::Diagnostic("Invalid argument `" + m_arg_str + "` supplied",
                        diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {x.base.base.loc})}));
                throw SemanticAbort();
            }
        }
        if( a_unit == nullptr ) {
            diag.add(Diagnostic(
                "`unit` must be specified either in argument or keyword arguments.",
                Level::Error, Stage::Semantic, {
                    Label("",{x.base.base.loc})
                }));
            throw SemanticAbort();
        }
        ASR::expr_t *orig_iostat = prepare_i32_iostat_temp(x.base.base.loc, a_iostat);
        tmp = ASR::make_FileBackspace_t(al, x.base.base.loc, x.m_label, a_unit, a_iostat, a_iomsg, a_err);
        if (orig_iostat) {
            tmp_vec.push_back(tmp);
            emit_i32_iostat_copyback(x.base.base.loc, orig_iostat, a_iostat, tmp_vec);
            tmp = nullptr;
        }
    }

    static void collect_implied_do_vars(ASR::expr_t* e, std::vector<ASR::symbol_t*>& vars) {
        if (!ASR::is_a<ASR::ImpliedDoLoop_t>(*e)) return;
        ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(e);
        vars.push_back(ASR::down_cast<ASR::Var_t>(idl->m_var)->m_v);
        for (size_t i = 0; i < idl->n_values; i++) {
            collect_implied_do_vars(idl->m_values[i], vars);
        }
    }

    // Rewrites the dimensions of an array section (`section_args != nullptr`)
    // or whole array (`section_args == nullptr`) in a READ implied-do list as
    // nested implied-do loops over its elements in column-major order. If
    // given, `item_part` selects the part of an element that is read. A stride
    // that is not a positive constant is accepted only with `any_stride`.
    ASR::expr_t* read_array_dims_as_implied_do_loop(const Location& loc,
            ASR::expr_t* arr, ASR::ttype_t* item_type,
            const ASR::array_index_t* section_args, size_t n_dims,
            bool any_stride = false,
            const std::function<ASR::expr_t*(ASR::expr_t*)> &item_part = nullptr) {
        ASRUtils::ASRBuilder b(al, loc);
        Vec<ASR::array_index_t> args;
        args.reserve(al, n_dims);
        // The variable, start, end and increment of the loop over each
        // dimension of the section or whole array, the first one innermost.
        std::vector<ASR::array_index_t> loops;
        std::vector<ASR::expr_t*> loop_vars;
        std::vector<int64_t> steps(n_dims, 1);
        if (section_args != nullptr) {
            for (size_t i = 0; i < n_dims; i++) {
                ASR::expr_t* step = section_args[i].m_step;
                if (step == nullptr) continue;
                if (!ASRUtils::extract_value(ASRUtils::expr_value(step), steps[i])) {
                    steps[i] = 0;
                }
                if (steps[i] <= 0 && !any_stride) {
                    return nullptr;
                }
            }
        }
        for (size_t i = 0; i < n_dims; i++) {
            ASR::array_index_t arg;
            arg.loc = loc;
            arg.m_left = nullptr;
            arg.m_right = nullptr;
            arg.m_step = nullptr;
            if (section_args != nullptr) {
                arg = section_args[i];
                if (arg.m_left == nullptr && arg.m_step == nullptr && arg.m_right != nullptr) {
                    args.push_back(al, arg);
                    continue;
                }
            }
            ASR::array_index_t loop;
            loop.loc = arg.loc;
            loop.m_left = arg.m_left ? arg.m_left : b.ArrayLBound(arr, i + 1);
            loop.m_right = arg.m_right ? arg.m_right : b.ArrayUBound(arr, i + 1);
            loop.m_step = steps[i] == 1 ? nullptr : arg.m_step;
            // A bound known at compile time, such as that of a fixed-size
            // array, is used as a constant, so that the loop has constant
            // bounds, as if it had been written with them.
            if (ASR::expr_t* left = ASRUtils::expr_value(loop.m_left)) {
                loop.m_left = left;
            }
            if (ASR::expr_t* right = ASRUtils::expr_value(loop.m_right)) {
                loop.m_right = right;
            }
            if (loop.m_step) {
                if (ASR::expr_t* step = ASRUtils::expr_value(loop.m_step)) {
                    loop.m_step = step;
                }
            }
            ASR::ttype_t* int_type = ASRUtils::type_get_past_allocatable_pointer(
                ASRUtils::expr_type(loop.m_left));
            int kind = ASRUtils::extract_kind_from_ttype_t(int_type);
            if (ASRUtils::extract_kind_from_ttype_t(
                    ASRUtils::expr_type(loop.m_right)) != kind) {
                loop.m_right = b.i2i_t(loop.m_right, int_type);
            }
            if (loop.m_step && ASRUtils::extract_kind_from_ttype_t(
                    ASRUtils::expr_type(loop.m_step)) != kind) {
                loop.m_step = b.i2i_t(loop.m_step, int_type);
            }
            ASR::symbol_t* var_sym = declare_implicit_variable2(loc,
                current_scope->get_unique_name("lfortran_read_section_index"),
                ASRUtils::intent_local, int_type);
            ASR::expr_t* var = ASRUtils::EXPR(ASR::make_Var_t(al, loc, var_sym));
            ASR::array_index_t index;
            index.loc = arg.loc;
            index.m_left = nullptr;
            index.m_right = var;
            index.m_step = nullptr;
            args.push_back(al, index);
            loops.push_back(loop);
            loop_vars.push_back(var);
        }
        ASR::expr_t* value = ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(al, loc,
            arr, args.p, args.size(), item_type,
            ASR::arraystorageType::ColMajor, nullptr,
            is_legacy_assumed_size_element(arr, args.p, args.size())));
        if (item_part) {
            value = item_part(value);
        }
        for (size_t i = 0; i < loops.size(); i++) {
            Vec<ASR::expr_t*> values;
            values.reserve(al, 1);
            values.push_back(al, value);
            ASR::ttype_t* type = ASRUtils::type_get_past_allocatable(
                ASRUtils::expr_type(value));
            value = ASRUtils::EXPR(ASR::make_ImpliedDoLoop_t(al, loc, values.p,
                values.size(), loop_vars[i], loops[i].m_left, loops[i].m_right,
                loops[i].m_step, type, nullptr));
        }
        return value;
    }

    // An array section in an implied-do loop of a READ input list, such as
    // c(:,i) in (ct(i), c(:,i), i=1,n), stands for its elements in array
    // element order. It is read as the implied-do loops over them,
    // (c(j,i), j=lbound(c,1),ubound(c,1)). A section with a vector
    // subscript, or a stride that is not a positive constant, is kept. So is
    // one that calls a procedure that is not pure: its designator is
    // evaluated once per iteration of the enclosing loop, but the loops
    // would evaluate it once per element.
    ASR::expr_t* read_section_as_implied_do_loop(ASR::ArraySection_t* section) {
        if (ASRUtils::is_array_indexed_with_array_indices(section)) {
            return nullptr;
        }
        CallFinder call_finder;
        call_finder.visit_expr(section->base);
        if (call_finder.found) {
            return nullptr;
        }
        return read_array_dims_as_implied_do_loop(section->base.base.loc,
            section->m_v, section->m_type, section->m_args, section->n_args);
    }

    // A whole array in an implied-do loop of a READ input list, such as
    // Jdummy in (Jdummy, i=1,n), stands for its elements in array element
    // order. Rewrite it as implied-do loops over its elements, just like
    // read_section_as_implied_do_loop does for an array section.
    ASR::expr_t* read_whole_array_as_implied_do_loop(ASR::expr_t* arr) {
        if (!ASR::is_a<ASR::Var_t>(*arr) &&
                !(ASR::is_a<ASR::StructInstanceMember_t>(*arr) &&
                  !ASRUtils::is_array(ASRUtils::expr_type(
                      ASR::down_cast<ASR::StructInstanceMember_t>(arr)->m_v)))) {
            return nullptr;
        }
        ASR::ttype_t* arr_type = ASRUtils::expr_type(arr);
        if (ASRUtils::is_assumed_rank_array(arr_type)) {
            return nullptr;
        }
        size_t n_dims = ASRUtils::extract_n_dims_from_ttype(arr_type);
        if (n_dims == 0) {
            return nullptr;
        }
        CallFinder call_finder;
        call_finder.visit_expr(*arr);
        if (call_finder.found) {
            return nullptr;
        }
        return read_array_dims_as_implied_do_loop(arr->base.loc, arr, arr_type,
            nullptr, n_dims);
    }

    ASR::ttype_t* compute_implied_do_type(ASR::expr_t** values, size_t n_values,
            const Location& loc) {
        ASR::ttype_t* type = nullptr;
        bool unique_type = true;
        Vec<ASR::ttype_t*> type_tuple;
        type_tuple.reserve(al, n_values);
        for (size_t i = 0; i < n_values; i++) {
            ASR::ttype_t* type_ = ASRUtils::type_get_past_allocatable(
                ASRUtils::expr_type(values[i]));
            if (type == nullptr) {
                type = type_;
            } else if (unique_type && !implied_do_value_types_equal(
                    type_, values[i], type, values[0])) {
                unique_type = false;
            }
            type_tuple.push_back(al, type_);
        }
        if (!unique_type) {
            type = ASRUtils::TYPE(ASR::make_Tuple_t(al, loc,
                type_tuple.p, type_tuple.size()));
        }
        return type;
    }

    // Rewrites the array sections and whole arrays in the implied-do loop
    // `idl` of a READ input list, and in the loops nested in it, as
    // implied-do loops over their elements.
    bool read_sections_as_implied_do_loops(ASR::ImpliedDoLoop_t* idl) {
        bool changed = false;
        for (size_t i = 0; i < idl->n_values; i++) {
            ASR::expr_t* value = idl->m_values[i];
            if (ASR::is_a<ASR::ImpliedDoLoop_t>(*value)) {
                if (read_sections_as_implied_do_loops(
                        ASR::down_cast<ASR::ImpliedDoLoop_t>(value))) {
                    changed = true;
                }
            } else if (ASR::is_a<ASR::ArraySection_t>(*value)) {
                ASR::expr_t* loop = read_section_as_implied_do_loop(
                    ASR::down_cast<ASR::ArraySection_t>(value));
                if (loop) {
                    idl->m_values[i] = loop;
                    changed = true;
                }
            } else if (ASRUtils::is_array(ASRUtils::expr_type(value))) {
                ASR::expr_t* loop = read_whole_array_as_implied_do_loop(value);
                if (loop) {
                    idl->m_values[i] = loop;
                    changed = true;
                }
            }
        }
        if (!changed) return false;
        // The type of the loop is that of its values, as for any other
        // implied-do loop.
        idl->m_type = compute_implied_do_type(idl->m_values, idl->n_values,
            idl->base.base.loc);
        return true;
    }

    // Replaces the subscripts, bounds and strides that locate the data
    // designator `e` and are not constant by new variables, and appends each
    // variable with the expression it stands for to `captured`.
    void capture_subscripts(ASR::expr_t* e,
            std::vector<std::pair<ASR::expr_t*, ASR::expr_t*>>& captured) {
        ASR::array_index_t* args = nullptr;
        size_t n_args = 0;
        if (ASR::is_a<ASR::ArraySection_t>(*e)) {
            ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(e);
            args = section->m_args;
            n_args = section->n_args;
            capture_subscripts(section->m_v, captured);
        } else if (ASR::is_a<ASR::ArrayItem_t>(*e)) {
            ASR::ArrayItem_t* item = ASR::down_cast<ASR::ArrayItem_t>(e);
            args = item->m_args;
            n_args = item->n_args;
            capture_subscripts(item->m_v, captured);
        } else if (ASR::is_a<ASR::StructInstanceMember_t>(*e)) {
            capture_subscripts(ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_v,
                captured);
        }
        auto capture = [&](ASR::expr_t*& index) {
            if (index == nullptr || ASRUtils::expr_value(index) != nullptr) return;
            const Location& loc = index->base.loc;
            ASRUtils::ASRBuilder b(al, loc);
            ASR::ttype_t* i8_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            ASR::expr_t* var = ASRUtils::EXPR(ASR::make_Var_t(al, loc,
                declare_implicit_variable2(loc,
                    current_scope->get_unique_name("lfortran_read_subscript"),
                    ASRUtils::intent_local, i8_type)));
            ASR::ttype_t* type = ASRUtils::type_get_past_allocatable_pointer(
                ASRUtils::expr_type(index));
            bool is_int8 = ASRUtils::extract_kind_from_ttype_t(type) == 8;
            captured.push_back({var, is_int8 ? index : b.i2i_t(index, i8_type)});
            index = is_int8 ? var : b.i2i_t(var, type);
        };
        for (size_t i = 0; i < n_args; i++) {
            capture(args[i].m_left);
            capture(args[i].m_right);
            capture(args[i].m_step);
        }
    }

    // The array section that the input item `item` reads, or whose real or
    // imaginary parts it reads, or nullptr.
    static ASR::ArraySection_t* section_of_input_item(ASR::expr_t* item) {
        if (ASR::is_a<ASR::ComplexRe_t>(*item)) {
            item = ASR::down_cast<ASR::ComplexRe_t>(item)->m_arg;
        } else if (ASR::is_a<ASR::ComplexIm_t>(*item)) {
            item = ASR::down_cast<ASR::ComplexIm_t>(item)->m_arg;
        }
        return ASR::is_a<ASR::ArraySection_t>(*item) ?
            ASR::down_cast<ASR::ArraySection_t>(item) : nullptr;
    }

    // Rewrites the input item `item`, which reads `section`, as implied-do
    // loops over its elements. Every subscript, bound and stride is evaluated
    // once, before the first element is read. The bounds of nested loops and
    // the subscripts in their body are evaluated repeatedly, so if they use
    // the elements that are read or call a procedure that is not pure, loops
    // that run once, around the others, hold their values.
    ASR::expr_t* read_section_in_order(ASR::expr_t* item, ASR::ArraySection_t* section) {
        const Location loc = item->base.loc;
        ASR::expr_t* designator = &section->base;
        CallFinder call_finder;
        call_finder.visit_expr(*designator);
        std::vector<std::pair<ASR::expr_t*, ASR::expr_t*>> captured;
        if (call_finder.found ||
                ASRUtils::input_items_may_locate(&designator, 1, &designator, 1)) {
            ASRUtils::ExprStmtDuplicator duplicator(al);
            section = ASR::down_cast<ASR::ArraySection_t>(
                duplicator.duplicate_expr(designator));
            capture_subscripts(&section->base, captured);
        }
        std::function<ASR::expr_t*(ASR::expr_t*)> part;
        if (ASR::is_a<ASR::ComplexRe_t>(*item) || ASR::is_a<ASR::ComplexIm_t>(*item)) {
            ASR::ttype_t* type = ASRUtils::extract_type(ASRUtils::expr_type(item));
            bool is_real_part = ASR::is_a<ASR::ComplexRe_t>(*item);
            part = [this, loc, type, is_real_part](ASR::expr_t* e) {
                return ASRUtils::EXPR(is_real_part ?
                    ASR::make_ComplexRe_t(al, loc, e, type, nullptr) :
                    ASR::make_ComplexIm_t(al, loc, e, type, nullptr));
            };
        }
        ASR::expr_t* loop = read_array_dims_as_implied_do_loop(section->base.base.loc,
            section->m_v, section->m_type, section->m_args, section->n_args,
            true, part);
        // The end and the increment are larger than any subscript, so the
        // loop runs once and evaluates the expression once.
        ASR::ttype_t* i8_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
        for (auto it = captured.rbegin(); it != captured.rend(); ++it) {
            Vec<ASR::expr_t*> values;
            values.reserve(al, 1);
            values.push_back(al, loop);
            loop = ASRUtils::EXPR(ASR::make_ImpliedDoLoop_t(al, loc, values.p,
                values.size(), it->first, it->second,
                ASRUtils::make_IntegerConstant_util(al, loc, int64_t(1) << 61, i8_type),
                ASRUtils::make_IntegerConstant_util(al, loc, int64_t(1) << 62, i8_type),
                ASRUtils::expr_type(loop), nullptr));
        }
        return loop;
    }

    // Whether an expression has an array or character operand, such as `l` in
    // `count(l < k)`, or a structure that is not a variable, such as `t(k)` in
    // `f(t(k))`. The compiler may evaluate such an expression, or a part of
    // it, before the statement.
    class EarlyOperandFinder : public ASR::BaseWalkVisitor<EarlyOperandFinder> {
    public:
        bool found = false;
        void visit_expr(const ASR::expr_t& x) {
            ASR::ttype_t* type = ASRUtils::expr_type(const_cast<ASR::expr_t*>(&x));
            found = found || ASRUtils::is_array(type) || ASRUtils::is_character(*type) ||
                ASR::is_a<ASR::StructConstructor_t>(x) ||
                (ASR::is_a<ASR::FunctionCall_t>(x) &&
                    ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(type)));
            if (!found) ASR::BaseWalkVisitor<EarlyOperandFinder>::visit_expr(x);
        }
    };

    // Appends the subscripts, substring bounds and loop bounds of the input
    // item `item` to `indices`, except those inside a nested loop's body.
    static void collect_input_item_indices(ASR::expr_t* item,
            std::vector<ASR::expr_t**>& indices) {
        auto add = [&](ASR::expr_t*& e) {
            if (e != nullptr) indices.push_back(&e);
        };
        auto add_args = [&](ASR::array_index_t* args, size_t n_args) {
            for (size_t i = 0; i < n_args; i++) {
                add(args[i].m_left);
                add(args[i].m_right);
                add(args[i].m_step);
            }
        };
        while (item != nullptr) {
            switch (item->type) {
                case ASR::exprType::ImpliedDoLoop: {
                    ASR::ImpliedDoLoop_t* e = ASR::down_cast<ASR::ImpliedDoLoop_t>(item);
                    add(e->m_start);
                    add(e->m_end);
                    add(e->m_increment);
                    return;
                }
                case ASR::exprType::ArrayItem: {
                    ASR::ArrayItem_t* e = ASR::down_cast<ASR::ArrayItem_t>(item);
                    add_args(e->m_args, e->n_args);
                    item = e->m_v;
                    break;
                }
                case ASR::exprType::ArraySection: {
                    ASR::ArraySection_t* e = ASR::down_cast<ASR::ArraySection_t>(item);
                    add_args(e->m_args, e->n_args);
                    item = e->m_v;
                    break;
                }
                case ASR::exprType::StringItem: {
                    ASR::StringItem_t* e = ASR::down_cast<ASR::StringItem_t>(item);
                    add(e->m_idx);
                    item = e->m_arg;
                    break;
                }
                case ASR::exprType::StringSection: {
                    ASR::StringSection_t* e = ASR::down_cast<ASR::StringSection_t>(item);
                    add(e->m_start);
                    add(e->m_end);
                    add(e->m_step);
                    item = e->m_arg;
                    break;
                }
                case ASR::exprType::StructInstanceMember: {
                    item = ASR::down_cast<ASR::StructInstanceMember_t>(item)->m_v;
                    break;
                }
                case ASR::exprType::ComplexRe: {
                    item = ASR::down_cast<ASR::ComplexRe_t>(item)->m_arg;
                    break;
                }
                case ASR::exprType::ComplexIm: {
                    item = ASR::down_cast<ASR::ComplexIm_t>(item)->m_arg;
                    break;
                }
                case ASR::exprType::ArrayPhysicalCast: {
                    item = ASR::down_cast<ASR::ArrayPhysicalCast_t>(item)->m_arg;
                    break;
                }
                default: return;
            }
        }
    }

    // The value that the variable of an implied-do loop of an input list has
    // after its loop, in terms of values before the statement, and the
    // variable that holds it, if one is needed.
    struct ValueAfterLoop {
        ASR::expr_t* value = nullptr;
        ASR::expr_t* var = nullptr;
    };

    // Whether a subscript or bound of the input item `item` has an operand
    // that EarlyOperandFinder finds.
    static bool has_index_evaluated_early(ASR::expr_t* item) {
        std::vector<ASR::expr_t**> indices;
        collect_input_item_indices(item, indices);
        for (ASR::expr_t** index : indices) {
            EarlyOperandFinder finder;
            finder.visit_expr(**index);
            if (finder.found) return true;
        }
        if (ASR::is_a<ASR::ImpliedDoLoop_t>(*item)) {
            ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(item);
            return std::any_of(idl->m_values, idl->m_values + idl->n_values,
                has_index_evaluated_early);
        }
        return false;
    }

    // Replaces the variables of earlier loops in `e` by their values after
    // the loops, except the variables in `hidden`.
    ASR::expr_t* with_values_after_loops(ASR::expr_t* e,
            std::map<ASR::symbol_t*, ValueAfterLoop>& after_loop,
            const std::vector<ASR::symbol_t*>& hidden) {
        for (auto& it : after_loop) {
            if (ASRUtils::expr_references_symbol(e, it.first) &&
                    std::find(hidden.begin(), hidden.end(), it.first) == hidden.end()) {
                e = ASRUtils::substitute_implied_do_loop_var(al, e, it.first,
                    value_after_loop(it.second));
            }
        }
        return e;
    }

    // Declares an integer variable for a value that is assigned before the
    // current statement. Each thread of an enclosing OpenMP region has its own.
    ASR::expr_t* declare_value_before_statement(const Location& loc,
            std::string name, ASR::ttype_t* type) {
        SymbolTable* scope = current_scope;
        // A clause of a region outside a block cannot name a variable in it.
        while (current_scope->asr_owner != nullptr &&
                ASR::is_a<ASR::symbol_t>(*current_scope->asr_owner) &&
                (ASR::is_a<ASR::Block_t>(*ASR::down_cast<ASR::symbol_t>(
                    current_scope->asr_owner)) ||
                ASR::is_a<ASR::AssociateBlock_t>(*ASR::down_cast<ASR::symbol_t>(
                    current_scope->asr_owner)))) {
            current_scope = current_scope->parent;
        }
        ASR::expr_t* var = ASRUtils::EXPR(ASR::make_Var_t(al, loc,
            declare_implicit_variable2(loc, current_scope->get_unique_name(name),
                ASRUtils::intent_local, type)));
        current_scope = scope;
        for (auto it = omp_region_body.rbegin(); it != omp_region_body.rend(); ++it) {
            if (!ASR::is_a<ASR::OMPRegion_t>(**it)) continue;
            ASR::OMPRegion_t* region = ASR::down_cast<ASR::OMPRegion_t>(*it);
            if (closed_omp_regions.count(region) || !creates_threads(region->m_region)) {
                continue;
            }
            Vec<ASR::expr_t*> vars;
            vars.reserve(al, 1);
            vars.push_back(al, var);
            Vec<ASR::omp_clause_t*> clauses;
            clauses.reserve(al, region->n_clauses + 1);
            for (size_t i = 0; i < region->n_clauses; i++) {
                clauses.push_back(al, region->m_clauses[i]);
            }
            clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
                ASR::make_OMPPrivate_t(al, loc, vars.p, vars.n)));
            region->m_clauses = clauses.p;
            region->n_clauses = clauses.n;
            break;
        }
        return var;
    }

    // Whether an OpenMP region runs its body in new threads or tasks. The
    // threads of the other regions are those of an enclosing one.
    static bool creates_threads(ASR::omp_region_typeType region) {
        switch (region) {
            case ASR::omp_region_typeType::Parallel:
            case ASR::omp_region_typeType::ParallelDo:
            case ASR::omp_region_typeType::ParallelSections:
            case ASR::omp_region_typeType::Task:
            case ASR::omp_region_typeType::Taskloop:
            case ASR::omp_region_typeType::Teams:
            case ASR::omp_region_typeType::TeamsDistribute:
            case ASR::omp_region_typeType::DistributeParallelDo:
                return true;
            default:
                return false;
        }
    }

    // The variable that holds `v.value`. It is assigned before the statement.
    ASR::expr_t* value_after_loop(ValueAfterLoop& v) {
        const Location& loc = v.value->base.loc;
        if (v.var == nullptr) {
            v.var = declare_value_before_statement(loc, "lfortran_read_after_loop",
                ASRUtils::type_get_past_allocatable_pointer(
                    ASRUtils::expr_type(v.value)));
            tmp_vec.push_back(ASR::make_Assignment_t(al, loc, v.var, v.value,
                nullptr, false, false, false, false));
        }
        return v.var;
    }

    void replace_loop_vars_evaluated_early(ASR::expr_t* item,
            std::map<ASR::symbol_t*, ValueAfterLoop>& after_loop,
            std::vector<ASR::symbol_t*> hidden = {}) {
        std::vector<ASR::expr_t**> indices;
        collect_input_item_indices(item, indices);
        for (ASR::expr_t** index : indices) {
            EarlyOperandFinder finder;
            finder.visit_expr(**index);
            if (finder.found) {
                *index = with_values_after_loops(*index, after_loop, hidden);
            }
        }
        if (ASR::is_a<ASR::ImpliedDoLoop_t>(*item)) {
            ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(item);
            hidden.push_back(ASR::down_cast<ASR::Var_t>(idl->m_var)->m_v);
            for (size_t i = 0; i < idl->n_values; i++) {
                replace_loop_vars_evaluated_early(idl->m_values[i], after_loop, hidden);
            }
        }
    }

    // Collects the variables and components that the input item `item` defines,
    // with those of its loops.
    static void collect_input_item_symbols(ASR::expr_t* item,
            std::vector<ASR::symbol_t*>& symbols) {
        if (ASR::is_a<ASR::ImpliedDoLoop_t>(*item)) {
            ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(item);
            symbols.push_back(ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(idl->m_var)->m_v));
            for (size_t i = 0; i < idl->n_values; i++) {
                collect_input_item_symbols(idl->m_values[i], symbols);
            }
            return;
        }
        if (ASR::is_a<ASR::ComplexRe_t>(*item)) {
            item = ASR::down_cast<ASR::ComplexRe_t>(item)->m_arg;
        } else if (ASR::is_a<ASR::ComplexIm_t>(*item)) {
            item = ASR::down_cast<ASR::ComplexIm_t>(item)->m_arg;
        }
        std::vector<ASR::expr_t*> indices;
        ASRUtils::decode_data_designator(item, symbols, indices);
    }

    // A subscript or bound with an operand that EarlyOperandFinder finds, such
    // as `count(l < k)`, may be evaluated before the statement, when the variable
    // `k` of an earlier implied-do loop still has its old value. Replaces such
    // a variable by the value it has after its loop, unless the bounds of that
    // loop use what the items before it define.
    void replace_loop_vars_evaluated_early(Vec<ASR::expr_t*>& values) {
        if (std::none_of(values.p, values.p + values.size(), has_index_evaluated_early)) {
            return;
        }
        std::map<ASR::symbol_t*, ValueAfterLoop> after_loop;
        std::set<ASR::symbol_t*> defined;
        for (size_t i = 0; i < values.size(); i++) {
            replace_loop_vars_evaluated_early(values.p[i], after_loop);
            ASR::symbol_t* var = nullptr;
            ASR::expr_t* value = nullptr;
            if (ASR::is_a<ASR::ImpliedDoLoop_t>(*values[i])) {
                ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(values[i]);
                var = ASR::down_cast<ASR::Var_t>(idl->m_var)->m_v;
                bool known = true;
                auto bound = [&](ASR::expr_t* e) {
                    e = with_values_after_loops(e, after_loop, {});
                    known = known &&
                        std::none_of(defined.begin(), defined.end(),
                            [&](ASR::symbol_t* v) {
                                return ASRUtils::expr_references_symbol(e, v);
                            });
                    return e;
                };
                ASR::expr_t* start = bound(idl->m_start);
                ASR::expr_t* end = bound(idl->m_end);
                ASR::expr_t* step = idl->m_increment ? bound(idl->m_increment) : nullptr;
                if (known) {
                    ASRUtils::ASRBuilder b(al, idl->base.base.loc);
                    ASRUtils::ExprStmtDuplicator dup(al);
                    ASR::ttype_t* type = ASRUtils::type_get_past_allocatable_pointer(
                        ASRUtils::expr_type(idl->m_var));
                    auto copy = [&](ASR::expr_t* e) {
                        return e ? dup.duplicate_expr(e) : b.i_t(1, type);
                    };
                    // start + max((end - start + step) / step, 0) * step
                    value = b.Add(copy(start), b.Mul(b.Max(b.Div(b.Add(
                        b.Sub(copy(end), copy(start)), copy(step)), copy(step)),
                        b.i_t(0, type)), copy(step)));
                }
            }
            std::vector<ASR::symbol_t*> symbols;
            collect_input_item_symbols(values[i], symbols);
            for (ASR::symbol_t* v : symbols) {
                defined.insert(v);
                for (auto it = after_loop.begin(); it != after_loop.end();) {
                    it = ASRUtils::symbol_get_past_external(it->first) == v ?
                        after_loop.erase(it) : std::next(it);
                }
            }
            if (value) {
                defined.erase(ASRUtils::symbol_get_past_external(var));
                after_loop[var].value = value;
            }
        }
    }

    // Rewrites an array section in the input list of a formatted READ as
    // implied-do loops over its elements if an item before it may define a
    // value that its bounds or subscripts use, as in `n, a(1:n)` or
    // `(b(i), i=1,n), a(1:i)`. The bounds of a loop are evaluated after the
    // items before it have been read, but the descriptor of a section is set up
    // before the statement. A section with a vector subscript is kept.
    // Returns the loops.
    std::set<ASR::expr_t*> read_located_sections_as_implied_do_loops(
            Vec<ASR::expr_t*>& values) {
        std::set<ASR::expr_t*> loops;
        std::vector<ASR::symbol_t*> loop_vars;
        for (size_t i = 1; i < values.size(); i++) {
            collect_implied_do_vars(values[i - 1], loop_vars);
            ASR::ArraySection_t* section = section_of_input_item(values[i]);
            if (section == nullptr ||
                    ASRUtils::is_array_indexed_with_array_indices(section) ||
                    ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(
                        ASRUtils::expr_type(values[i])))) {
                continue;
            }
            ASR::expr_t* designator = &section->base;
            bool uses_loop_var = std::any_of(loop_vars.begin(), loop_vars.end(),
                [&](ASR::symbol_t* v) {
                    return ASRUtils::expr_references_symbol(designator, v);
                });
            if (uses_loop_var ||
                    ASRUtils::input_items_may_locate(values.p, i, &designator, 1)) {
                values.p[i] = read_section_in_order(values[i], section);
                loops.insert(values[i]);
            }
        }
        return loops;
    }

    // Expands the implied-do loops of a READ input list. The backend does a
    // formatted READ as one data transfer that runs its loops. So such a READ
    // keeps its list unexpanded if the expansion keeps a nested loop or a
    // reference to a variable of an expanded loop, as in
    // `(a(i), i=1,2), b(i)`. The loops in `section_loops` stand for one array section
    // each and are not expanded, as they can have many elements.
    void expand_implied_do_loops_for_read(Vec<ASR::expr_t*>& values,
            std::vector<ASR::stmt_t*>& post_stmts, bool formatted,
            const std::set<ASR::expr_t*>& section_loops) {
        Vec<ASR::expr_t*> expanded;
        expanded.reserve(al, values.size());
        std::vector<ASR::stmt_t*> expanded_post_stmts;
        for (size_t i = 0; i < values.size(); i++) {
            if (ASR::is_a<ASR::ImpliedDoLoop_t>(*values[i]) &&
                    section_loops.find(values[i]) == section_loops.end()) {
                expand_implied_do_for_read(ASR::down_cast<ASR::ImpliedDoLoop_t>(values[i]),
                    expanded, expanded_post_stmts);
            } else {
                expanded.push_back(al, values[i]);
            }
        }
        if (formatted) {
            std::vector<ASR::symbol_t*> vars;
            for (size_t i = 0; i < values.size(); i++) {
                collect_implied_do_vars(values[i], vars);
            }
            bool keep = ASRUtils::has_nested_implied_do_loop(expanded.p, expanded.size());
            for (size_t i = 0; i < expanded.size(); i++) {
                ASR::symbol_t* own_var = ASR::is_a<ASR::ImpliedDoLoop_t>(*expanded[i]) ?
                    ASR::down_cast<ASR::Var_t>(ASR::down_cast<ASR::ImpliedDoLoop_t>(
                        expanded[i])->m_var)->m_v : nullptr;
                for (ASR::symbol_t* v : vars) {
                    keep = keep || (v != own_var &&
                        ASRUtils::expr_references_symbol(expanded[i], v));
                }
            }
            if (keep) return;
        }
        values = expanded;
        post_stmts.insert(post_stmts.end(), expanded_post_stmts.begin(),
            expanded_post_stmts.end());
    }

    // Expand ImpliedDoLoop for READ statements into individual elements or array section.
    // For constant bounds: (vals(i), i=1,3) -> vals(1), vals(2), vals(3)
    // For variable bounds: (vals(i), i=1,n) -> vals(1:n)
    void expand_implied_do_for_read(ASR::ImpliedDoLoop_t* idl, Vec<ASR::expr_t*>& out, std::vector<ASR::stmt_t*>& post_stmts) {
        int64_t start_val, end_val, inc_val = 1;
        bool constant_bounds = true;

        // Check if bounds are constant
        if (!ASRUtils::is_value_constant(idl->m_start) ||
            !ASRUtils::is_value_constant(idl->m_end)) {
            constant_bounds = false;
        } else if (!ASRUtils::extract_value(idl->m_start, start_val) ||
                   !ASRUtils::extract_value(idl->m_end, end_val)) {
            constant_bounds = false;
        }
        if (idl->m_increment) {
            if (!ASRUtils::is_value_constant(idl->m_increment) ||
                !ASRUtils::extract_value(idl->m_increment, inc_val)) {
                constant_bounds = false;
            }
        }

        ASR::symbol_t* loop_var = ASR::down_cast<ASR::Var_t>(idl->m_var)->m_v;
        if (constant_bounds) {
            // A nested loop that reuses the variable (not conforming) keeps
            // the loop unexpanded.
            std::vector<ASR::symbol_t*> nested_vars;
            for (size_t j = 0; j < idl->n_values; j++) {
                collect_implied_do_vars(idl->m_values[j], nested_vars);
            }
            if (std::find(nested_vars.begin(), nested_vars.end(), loop_var)
                    != nested_vars.end()) {
                constant_bounds = false;
            }
        }

        if (constant_bounds && inc_val != 0) {
            // Expand to individual elements, with the loop variable replaced
            // by its value everywhere in them, e.g. in `a(idx(i))`, and in
            // the bounds of a nested loop.
            int64_t idx = start_val;
            for (;
                 (inc_val > 0) ? (idx <= end_val) : (idx >= end_val);
                 idx += inc_val) {
                ASR::ttype_t* int_type = ASRUtils::expr_type(idl->m_var);
                ASR::expr_t* idx_const = ASRUtils::make_IntegerConstant_util(
                    al, idl->m_var->base.loc, idx, int_type);
                for (size_t j = 0; j < idl->n_values; j++) {
                    ASR::expr_t* value = idl->m_values[j];
                    if (ASRUtils::expr_references_symbol(value, loop_var)) {
                        value = ASRUtils::substitute_implied_do_loop_var(
                            al, value, loop_var, idx_const);
                    }
                    if (ASR::is_a<ASR::ImpliedDoLoop_t>(*value)) {
                        expand_implied_do_for_read(
                            ASR::down_cast<ASR::ImpliedDoLoop_t>(value), out, post_stmts);
                    } else {
                        out.push_back(al, value);
                    }
                }
            }
            ASR::ttype_t* int_type = ASRUtils::expr_type(idl->m_var);
            ASR::expr_t* final_idx_const = ASRUtils::make_IntegerConstant_util(
                al, idl->m_var->base.loc, idx, int_type);
            ASR::stmt_t* assign_stmt = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                al, idl->m_var->base.loc, idl->m_var, final_idx_const, nullptr, compiler_options.po.realloc_lhs_arrays, false));
            post_stmts.push_back(assign_stmt);
        } else {
            out.push_back(al, ASRUtils::EXPR((ASR::asr_t*)idl));
        }
    }

    // The values of IOSTAT_END and IOSTAT_EOR in ISO_FORTRAN_ENV, which the
    // runtime library stores in IOSTAT= for these conditions.
    static constexpr int64_t iostat_end_value = -1;
    static constexpr int64_t iostat_eor_value = -2;

    // Branches to the END=, ERR= and EOR= labels of a READ after it has
    // stored its status in a_iostat: EOR= is taken on an end-of-record
    // condition, END= only on an end-of-file condition and ERR= on an error.
    void emit_read_end_err_label_jumps(int64_t end_label, int64_t err_label,
            int64_t eor_label, ASR::expr_t* a_iostat, const Location& loc,
            std::vector<ASR::asr_t*>& tmp_vec) {
        ASR::ttype_t* iostat_type = ASRUtils::type_get_past_pointer(
            ASRUtils::expr_type(a_iostat));
        ASR::expr_t* zero = ASRUtils::make_IntegerConstant_util(
            al, loc, 0, iostat_type);
        ASR::ttype_t* cmp_type = ASRUtils::TYPE(ASR::make_Logical_t(
            al, loc, compiler_options.po.default_integer_kind));
        if (eor_label != -1) {
            ASR::expr_t* eor_value = ASRUtils::make_IntegerConstant_util(
                al, loc, iostat_eor_value, iostat_type);
            ASR::expr_t* eor_test = ASRUtils::EXPR(ASR::make_IntegerCompare_t(
                al, loc, a_iostat, ASR::cmpopType::Eq, eor_value, cmp_type, nullptr));
            Vec<ASR::stmt_t*> body; body.reserve(al, 1);
            body.push_back(al, ASRUtils::STMT(ASR::make_GoTo_t(
                al, loc, eor_label, s2c(al, std::to_string(eor_label)))));
            tmp_vec.push_back(ASR::make_If_t(al, loc, nullptr, eor_test,
                body.p, body.size(), nullptr, 0));
        }
        if (end_label != -1) {
            ASR::expr_t* end_value = ASRUtils::make_IntegerConstant_util(
                al, loc, iostat_end_value, iostat_type);
            ASR::expr_t* eof_test = ASRUtils::EXPR(ASR::make_IntegerCompare_t(
                al, loc, a_iostat, ASR::cmpopType::Eq, end_value, cmp_type, nullptr));
            Vec<ASR::stmt_t*> body; body.reserve(al, 1);
            body.push_back(al, ASRUtils::STMT(ASR::make_GoTo_t(
                al, loc, end_label, s2c(al, std::to_string(end_label)))));
            tmp_vec.push_back(ASR::make_If_t(al, loc, nullptr, eof_test,
                body.p, body.size(), nullptr, 0));
        }
        if (err_label != -1) {
            ASR::expr_t* err_test = ASRUtils::EXPR(ASR::make_IntegerCompare_t(
                al, loc, a_iostat, ASR::cmpopType::Gt, zero, cmp_type, nullptr));
            Vec<ASR::stmt_t*> body; body.reserve(al, 1);
            body.push_back(al, ASRUtils::STMT(ASR::make_GoTo_t(
                al, loc, err_label, s2c(al, std::to_string(err_label)))));
            tmp_vec.push_back(ASR::make_If_t(al, loc, nullptr, err_test,
                body.p, body.size(), nullptr, 0));
        }
    }

    // Appends the label branches that follow a READ with END=, ERR= or EOR=.
    // When the compiler inserted the IOSTAT= variable, an end-of-file or an
    // error condition without its label ends the program. At the end of the
    // file the READ runs again without IOSTAT=, so that the runtime library
    // does it. After an error the file is positioned after the bad record, and
    // another READ would take the next one.
    void emit_read_label_branches(ASR::asr_t* read_stmt, int64_t end_label,
            int64_t err_label, int64_t eor_label, ASR::expr_t* a_iostat,
            bool inserted_iostat, const Location& loc,
            std::vector<ASR::asr_t*>& tmp_vec) {
        emit_read_end_err_label_jumps(end_label, err_label, eor_label,
            a_iostat, loc, tmp_vec);
        if (!inserted_iostat) return;
        ASR::ttype_t* iostat_type = ASRUtils::type_get_past_pointer(
            ASRUtils::expr_type(a_iostat));
        ASR::expr_t* zero = ASRUtils::make_IntegerConstant_util(
            al, loc, 0, iostat_type);
        ASR::ttype_t* cmp_type = ASRUtils::TYPE(ASR::make_Logical_t(
            al, loc, compiler_options.po.default_integer_kind));
        // The fallback READ gets its own copy of the expressions:
        // an ASR expression node must belong to one statement only. A READ
        // whose FORMAT statement comes later gets its format resolved later.
        ASR::stmt_t* first_read = ASRUtils::STMT(read_stmt);
        auto fallback_read = [&]() {
            ASRUtils::ExprStmtDuplicator duplicator(al);
            ASR::FileRead_t* read = ASR::down_cast<ASR::FileRead_t>(
                duplicator.duplicate_stmt(first_read));
            read->m_iostat = nullptr;
            auto pending_format = print_statements.find(read_stmt);
            if (pending_format != print_statements.end()) {
                print_statements[&read->base.base] = pending_format->second;
            }
            return &read->base;
        };
        if (end_label == -1) {
            ASR::expr_t* eof_test = ASRUtils::EXPR(ASR::make_IntegerCompare_t(
                al, loc, a_iostat, ASR::cmpopType::Lt, zero, cmp_type, nullptr));
            Vec<ASR::stmt_t*> body; body.reserve(al, 1);
            body.push_back(al, fallback_read());
            tmp_vec.push_back(ASR::make_If_t(al, loc, nullptr, eof_test,
                body.p, body.size(), nullptr, 0));
        }
        if (err_label == -1) {
            ASR::expr_t* err_test = ASRUtils::EXPR(ASR::make_IntegerCompare_t(
                al, loc, a_iostat, ASR::cmpopType::Gt, zero, cmp_type, nullptr));
            Vec<ASR::stmt_t*> body; body.reserve(al, 1);
            const std::string message = "error in READ statement";
            ASR::ttype_t* message_type = ASRUtils::TYPE(ASR::make_String_t(al, loc, 1,
                ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc,
                    (int64_t) message.size(),
                    ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
                ASR::string_length_kindType::ExpressionLength,
                ASR::string_physical_typeType::DescriptorString));
            body.push_back(al, ASRUtils::STMT(ASR::make_ErrorStop_t(al, loc,
                ASRUtils::EXPR(ASR::make_StringConstant_t(al, loc,
                    s2c(al, message), message_type)))));
            tmp_vec.push_back(ASR::make_If_t(al, loc, nullptr, err_test,
                body.p, body.size(), nullptr, 0));
        }
    }

    // For OPEN and WRITE. The conditions with a negative status, end of file
    // and end of record, belong to input statements only: the runtime gives
    // one for a WRITE past the end of an internal file, which is an error.
    void emit_err_label_jump(int64_t err_label, ASR::expr_t* a_iostat,
            const Location& loc, std::vector<ASR::asr_t*>& tmp_vec) {
        if (err_label == -1) return;
        ASR::ttype_t* iostat_type = ASRUtils::type_get_past_pointer(
            ASRUtils::expr_type(a_iostat));
        ASR::expr_t* zero = ASRUtils::make_IntegerConstant_util(
            al, loc, 0, iostat_type);
        ASR::ttype_t* cmp_type = ASRUtils::TYPE(ASR::make_Logical_t(
            al, loc, compiler_options.po.default_integer_kind));
        ASR::expr_t* err_test = ASRUtils::EXPR(ASR::make_IntegerCompare_t(
            al, loc, a_iostat, ASR::cmpopType::NotEq, zero, cmp_type, nullptr));
        Vec<ASR::stmt_t*> body; body.reserve(al, 1);
        body.push_back(al, ASRUtils::STMT(ASR::make_GoTo_t(
            al, loc, err_label, s2c(al, std::to_string(err_label)))));
        tmp_vec.push_back(ASR::make_If_t(al, loc, nullptr, err_test,
            body.p, body.size(), nullptr, 0));
    }

    void collect_labels() {
        labels.clear();
        if (starting_m_body == nullptr) return;

        auto collect_labels_in_stmts = [&](AST::decl_stmt_t** body, size_t n_body,
                                           const auto& collect_labels_in_stmt_ref) -> void {
            if (!body) return;
            for (size_t i = 0; i < n_body; ++i) {
                collect_labels_in_stmt_ref(body[i], collect_labels_in_stmt_ref);
            }
        };

        auto collect_labels_in_stmt = [&](AST::decl_stmt_t* stmt,
                                     const auto& collect_labels_in_stmt_ref) -> void {
            if (!stmt) return;
            int64_t label = stmt_label(stmt);
            if (label != 0) {
                std::string label_name = std::to_string(label);
                if (!labels.insert(label_name).second) {
                    diag.add(Diagnostic(
                        "duplicate statement label " + label_name,
                        Level::Error, Stage::Semantic, {
                            Label("", {stmt->base.loc})
                        }));
                    if (!compiler_options.continue_compilation) {
                        throw SemanticAbort();
                    }
                }
            }

            switch (stmt->type) {
                case AST::decl_stmtType::If: {
                    AST::If_t* s = AST::down_cast<AST::If_t>(stmt);
                    collect_labels_in_stmts(s->m_body, s->n_body, collect_labels_in_stmt_ref);
                    collect_labels_in_stmts(s->m_orelse, s->n_orelse, collect_labels_in_stmt_ref);
                    break;
                }
                case AST::decl_stmtType::DoLoop: {
                    AST::DoLoop_t* s = AST::down_cast<AST::DoLoop_t>(stmt);
                    collect_labels_in_stmts(s->m_body, s->n_body, collect_labels_in_stmt_ref);
                    if (s->m_do_label != 0) {
                        labels.insert(std::to_string(s->m_do_label));
                    }
                    break;
                }
                case AST::decl_stmtType::InferDoLoop: {
                    auto* s = AST::down_cast<AST::InferDoLoop_t>(stmt);
                    collect_labels_in_stmts(s->m_body, s->n_body, collect_labels_in_stmt_ref);
                    if (s->m_do_label != 0) {
                        labels.insert(std::to_string(s->m_do_label));
                    }
                    break;
                }
                case AST::decl_stmtType::Where: {
                    AST::Where_t* s = AST::down_cast<AST::Where_t>(stmt);
                    collect_labels_in_stmts(s->m_body, s->n_body, collect_labels_in_stmt_ref);
                    collect_labels_in_stmts(s->m_orelse, s->n_orelse, collect_labels_in_stmt_ref);
                    break;
                }
                case AST::decl_stmtType::WhileLoop: {
                    AST::WhileLoop_t* s = AST::down_cast<AST::WhileLoop_t>(stmt);
                    collect_labels_in_stmts(s->m_body, s->n_body, collect_labels_in_stmt_ref);
                    break;
                }
                case AST::decl_stmtType::AssociateBlock: {
                    AST::AssociateBlock_t* s = AST::down_cast<AST::AssociateBlock_t>(stmt);
                    collect_labels_in_stmts(s->m_body, s->n_body, collect_labels_in_stmt_ref);
                    break;
                }
                case AST::decl_stmtType::Block: {
                    AST::Block_t* s = AST::down_cast<AST::Block_t>(stmt);
                    collect_labels_in_stmts(s->m_items, s->n_items, collect_labels_in_stmt_ref);
                    break;
                }
                case AST::decl_stmtType::ChangeTeam: {
                    AST::ChangeTeam_t* s = AST::down_cast<AST::ChangeTeam_t>(stmt);
                    collect_labels_in_stmts(s->m_body, s->n_body, collect_labels_in_stmt_ref);
                    break;
                }
                case AST::decl_stmtType::Select: {
                    AST::Select_t* s = AST::down_cast<AST::Select_t>(stmt);
                    for (size_t i = 0; i < s->n_body; ++i) {
                        AST::case_stmt_t* c = s->m_body[i];
                        if (!c) continue;
                        switch (c->type) {
                            case AST::case_stmtType::CaseStmt: {
                                AST::CaseStmt_t* cs = AST::down_cast<AST::CaseStmt_t>(c);
                                collect_labels_in_stmts(cs->m_body, cs->n_body, collect_labels_in_stmt_ref);
                                break;
                            }
                            case AST::case_stmtType::CaseStmt_Default: {
                                AST::CaseStmt_Default_t* cs = AST::down_cast<AST::CaseStmt_Default_t>(c);
                                collect_labels_in_stmts(cs->m_body, cs->n_body, collect_labels_in_stmt_ref);
                                break;
                            }
                            default:
                                break;
                        }
                    }
                    break;
                }
                default:
                    break;
            }
        };

        collect_labels_in_stmts(starting_m_body, starting_n_body, collect_labels_in_stmt);
    }

    // Returns true if parsing succeeded, false if should continue to next kwarg
    bool parse_read_label_kwarg(const char* kwarg_name, int64_t& label,
            AST::decl_stmtType _type, const AST::kw_argstar_t& kwarg,
            const Location& loc) {
        // END= and EOR= are only valid for READ; ERR= is valid for READ/WRITE
        bool read_only = (strcmp(kwarg_name, "end") == 0)
            || (strcmp(kwarg_name, "eor") == 0);
        bool valid_stmt = (_type == AST::decl_stmtType::Read) ||
                          (!read_only && _type == AST::decl_stmtType::Write);
        if (!valid_stmt) {
            Location diag_loc = kwarg.loc;
            if (diag_loc.first == 0 && diag_loc.last == 0) {
                diag_loc = loc;
            }
            diag.add(Diagnostic(
                std::string("`") + kwarg_name + "` is only supported for READ statements",
                Level::Error, Stage::Semantic, {Label("", {diag_loc})}));
            if (!compiler_options.continue_compilation) throw SemanticAbort();
            return false;
        }
        if (label != -1) {
            diag.add(Diagnostic(
                std::string("Duplicate value of `") + kwarg_name +
                    "` found, `" + kwarg_name + "` has already been specified via keyword arguments",
                Level::Error, Stage::Semantic, {Label("", {loc})}));
            if (!compiler_options.continue_compilation) throw SemanticAbort();
            return false;
        }
        this->visit_expr(*kwarg.m_value);
        if (tmp == nullptr) {
            if (!compiler_options.continue_compilation) throw SemanticAbort();
            return false;
        }
        ASR::expr_t* label_expr = ASRUtils::EXPR(tmp);
        if (!ASR::is_a<ASR::IntegerConstant_t>(*label_expr)) {
            Location diag_loc = kwarg.loc;
            if (diag_loc.first == 0 && diag_loc.last == 0) {
                diag_loc = kwarg.m_value->base.loc;
            }
            if (diag_loc.first == 0 && diag_loc.last == 0) {
                diag_loc = loc;
            }
            diag.add(Diagnostic(
                std::string("`") + kwarg_name + "` must be a literal integer label",
                Level::Error, Stage::Semantic, {Label("", {diag_loc})}));
            if (!compiler_options.continue_compilation) throw SemanticAbort();
            return false;
        }
        if (!ASRUtils::extract_int64_from_constant(label_expr, label)) {
            diag.add(Diagnostic(
                std::string("`") + kwarg_name + "` must be a literal integer label",
                Level::Error, Stage::Semantic, {Label("", {loc})}));
            if (!compiler_options.continue_compilation) throw SemanticAbort();
            return false;
        }
        if (labels.find(std::to_string(label)) == labels.end()) {
            Location diag_loc = kwarg.loc;
            if (diag_loc.first == 0 && diag_loc.last == 0) {
                diag_loc = kwarg.m_value->base.loc;
            }
            if (diag_loc.first == 0 && diag_loc.last == 0) {
                diag_loc = loc;
            }

            diag.add(Diagnostic(
                std::string(kwarg_name) + "= label " + std::to_string(label) + " is not defined",
                Level::Error, Stage::Semantic, {Label("", {diag_loc})}));
            if (!compiler_options.continue_compilation) throw SemanticAbort();
            return false;
        }
        return true;
    }

    // The derived type of the effective items of the output item `item` (the
    // item itself, or each element of an array item), or nullptr if they are
    // not of a derived type that can have a defined output procedure.
    ASR::ttype_t* dtio_effective_item_type(ASR::expr_t* item) {
        if (ASR::is_a<ASR::ImpliedDoLoop_t>(*item)) {
            return nullptr;
        }
        ASR::ttype_t* type = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(item)));
        if (!ASR::is_a<ASR::StructType_t>(*type) ||
                ASRUtils::is_unlimited_polymorphic_type(type) ||
                ASRUtils::get_struct_sym_from_struct_expr(item) == nullptr) {
            return nullptr;
        }
        return type;
    }

    // Whether the effective items of `item` are transferred by the defined
    // output procedure of one of `bindings`. An implied-do loop is, when every
    // derived-type item in it is.
    bool has_dtio_binding(ASR::expr_t* item, const Vec<ASR::dtio_binding_t> &bindings) {
        if (ASR::is_a<ASR::ImpliedDoLoop_t>(*item)) {
            ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(item);
            bool bound = false;
            for (size_t i = 0; i < idl->n_values; i++) {
                ASR::expr_t* value = idl->m_values[i];
                if (has_dtio_binding(value, bindings)) {
                    bound = true;
                } else if (ASR::is_a<ASR::ImpliedDoLoop_t>(*value) ||
                        ASR::is_a<ASR::StructType_t>(*ASRUtils::type_get_past_array(
                            ASRUtils::type_get_past_allocatable_pointer(
                                ASRUtils::expr_type(value))))) {
                    return false;
                }
            }
            return bound;
        }
        ASR::ttype_t* type = dtio_effective_item_type(item);
        if (type == nullptr) {
            return false;
        }
        ASR::symbol_t* struct_sym = ASRUtils::symbol_get_past_external(
            ASRUtils::get_struct_sym_from_struct_expr(item));
        bool polymorphic = ASRUtils::is_class_type(type);
        for (size_t i = 0; i < bindings.size(); i++) {
            if (ASRUtils::symbol_get_past_external(bindings[i].m_type_declaration) == struct_sym &&
                    bindings[i].m_polymorphic == polymorphic) {
                return true;
            }
        }
        return false;
    }

    // Resolves the defined output procedure (`write(formatted)`) of each
    // derived-type effective item of a formatted WRITE or PRINT, once per
    // pair of type and polymorphism. The effective items are the items, the
    // elements of array items and the items of implied-do loops. The runtime
    // formatter calls the procedure when such an item meets a DT edit
    // descriptor, or, for list-directed output, when it reaches the item.
    void build_dtio_write_bindings(const Vec<ASR::expr_t*> &items,
            Vec<ASR::dtio_binding_t> &bindings, const Location &loc) {
        for (size_t i = 0; i < items.size(); i++) {
            add_dtio_write_binding(items[i], false, bindings, loc);
        }
    }

    void add_dtio_write_binding(ASR::expr_t* item, bool in_implied_do,
            Vec<ASR::dtio_binding_t> &bindings, const Location &loc) {
        if (ASR::is_a<ASR::ImpliedDoLoop_t>(*item)) {
            ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(item);
            for (size_t i = 0; i < idl->n_values; i++) {
                add_dtio_write_binding(idl->m_values[i], true, bindings, loc);
            }
            return;
        }
        ASR::ttype_t* type = dtio_effective_item_type(item);
        if (type == nullptr || has_dtio_binding(item, bindings)) {
            return;
        }
        std::string read_write = "~write_formatted";
        ASR::symbol_t* a_original_name = nullptr;
        ASR::expr_t* expr_dt = nullptr;
        ASR::symbol_t* procedure = ASRUtils::resolve_defined_io_procedure(
            read_write, item, current_scope, al, item->base.loc,
            current_function_dependencies, current_module_dependencies,
            [&](const std::string &msg, const Location &loc) {
                diag.add(Diagnostic(msg, Level::Error, Stage::Semantic,
                    {Label("", {loc})}));
                throw SemanticAbort();
            }, a_original_name, expr_dt, true);
        if (procedure == nullptr) {
            return;
        }
        if (ASRUtils::is_class_type(type) &&
                (in_implied_do || ASRUtils::is_array(ASRUtils::expr_type(item)))) {
            diag.add(Diagnostic("defined output of the elements of a polymorphic "
                "array is not supported yet", Level::Error, Stage::Semantic,
                {Label("", {item->base.loc})}));
            throw SemanticAbort();
        }
        // The type, as a symbol of this scope, which a module file can
        // refer to.
        ASR::symbol_t* type_declaration = ASRUtils::get_struct_sym_from_struct_expr(item);
        if (!ASRUtils::is_visible_from(type_declaration, current_scope)) {
            type_declaration = ASRUtils::import_symbol(al, type_declaration,
                current_scope, ASR::accessType::Private, "1_");
        }
        ASR::dtio_binding_t binding;
        binding.loc = loc;
        binding.m_type_declaration = type_declaration;
        binding.m_polymorphic = ASRUtils::is_class_type(type);
        binding.m_procedure = procedure;
        binding.m_callback = nullptr;
        bindings.push_back(al, binding);
    }

    // Whether the loop `idl`, or a loop nested in it, has values of different
    // types (`has_tuple`) and whether one of its values is of derived type
    // (`has_struct`).
    void implied_do_value_kinds(ASR::ImpliedDoLoop_t* idl, bool &has_tuple,
            bool &has_struct) {
        if (ASR::is_a<ASR::Tuple_t>(*idl->m_type)) {
            has_tuple = true;
        }
        for (size_t i = 0; i < idl->n_values; i++) {
            ASR::expr_t* value = idl->m_values[i];
            if (ASR::is_a<ASR::ImpliedDoLoop_t>(*value)) {
                implied_do_value_kinds(ASR::down_cast<ASR::ImpliedDoLoop_t>(value),
                    has_tuple, has_struct);
            } else if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(
                    ASRUtils::expr_type(value)))) {
                has_struct = true;
            }
        }
    }

    // An output implied-do loop with values of different types is written in
    // one data transfer either by expanding it at compile time (see
    // `ASRUtils::expand_implied_do_loop`) or, for formatted output, by
    // wrapping each iteration's values in a temporary struct (see
    // `ASRUtils::can_wrap_tuple_io_items`), both used by the
    // `implied_do_loops` pass. Otherwise the values are written a record per
    // iteration, or through a temporary array that cannot hold values of
    // different derived types. An unformatted transfer cannot write derived
    // types from such a loop at all. Reject these unsupported forms for loops
    // with values of derived type.
    void check_mixed_derived_type_output_implied_do(ASR::expr_t* item,
            bool unformatted) {
        if (!ASR::is_a<ASR::ImpliedDoLoop_t>(*item)) {
            return;
        }
        ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(item);
        bool has_tuple = false, has_struct = false;
        implied_do_value_kinds(idl, has_tuple, has_struct);
        if (!has_tuple || !has_struct) {
            return;
        }
        const std::string values = "values of different types, including "
            "derived types,";
        std::string what;
        std::vector<Label> labels = {Label("", {item->base.loc})};
        if (unformatted) {
            what = "unformatted output of an implied-do loop with " + values;
        } else {
            Vec<ASR::expr_t*> expanded;
            expanded.reserve(al, 16);
            ASRUtils::ImpliedDoExpansion expansion =
                ASRUtils::expand_implied_do_loop(al, idl, expanded);
            if (expansion.blocker == ASRUtils::ImpliedDoExpansionBlocker::None ||
                    ASRUtils::can_wrap_tuple_io_items(al, idl)) {
                return;
            }
            switch (expansion.blocker) {
                case ASRUtils::ImpliedDoExpansionBlocker::None:
                    return;
                case ASRUtils::ImpliedDoExpansionBlocker::RunTimeBounds:
                    what = "output of an implied-do loop with run-time bounds "
                        "or step and " + values;
                    labels.push_back(Label("not a constant expression",
                        {expansion.culprit->base.loc}, false));
                    break;
                case ASRUtils::ImpliedDoExpansionBlocker::ReusedVariable:
                    what = "output of an implied-do loop with a nested loop "
                        "that reuses an enclosing loop variable and " + values;
                    labels.push_back(Label("reuses the variable of an enclosing loop",
                        {expansion.culprit->base.loc}, false));
                    break;
                case ASRUtils::ImpliedDoExpansionBlocker::TooManyIterations:
                    what = "output of an implied-do loop with more than " +
                        std::to_string(ASRUtils::implied_do_loop_folded_bounds_expansion_limit) +
                        " iterations, bounds that are not all literals and " + values;
                    break;
                case ASRUtils::ImpliedDoExpansionBlocker::TooManyValues:
                    what = "output of an implied-do loop with more than " +
                        std::to_string(ASRUtils::implied_do_loop_expansion_limit) +
                        " values of different derived types";
                    break;
            }
        }
        diag.add(Diagnostic(what + " is not supported yet",
            Level::Error, Stage::Semantic, labels));
        if (!compiler_options.continue_compilation) {
            throw SemanticAbort();
        }
    }

    void create_read_write_ASR_node(const AST::decl_stmt_t& read_write_stmt, AST::decl_stmtType _type) {
        int64_t m_label = -1;
        int64_t end_label = -1;
        int64_t err_label = -1;
        int64_t eor_label = -1;
        AST::argstar_t* m_args = nullptr; size_t n_args = 0;
        AST::kw_argstar_t* m_kwargs = nullptr; size_t n_kwargs = 0;
        AST::expr_t** m_values = nullptr; size_t n_values = 0;
        const Location& loc = read_write_stmt.base.loc;
        AST::Write_t* w = nullptr;
        AST::Read_t* r = nullptr;
        if( _type == AST::decl_stmtType::Write ) {
            w = (AST::Write_t*)(&read_write_stmt);
            m_label = w->m_label;
            m_args = w->m_args; n_args = w->n_args;
            m_kwargs = w->m_kwargs; n_kwargs = w->n_kwargs;
            m_values = w->m_values; n_values = w->n_values;
        } else if( _type == AST::decl_stmtType::Read ) {
            r = (AST::Read_t*)(&read_write_stmt);
            m_label = r->m_label;
            m_args = r->m_args; n_args = r->n_args;
            m_kwargs = r->m_kwargs; n_kwargs = r->n_kwargs;
            m_values = r->m_values; n_values = r->n_values;
        }

        ASR::expr_t *a_unit, *a_fmt, *a_iomsg, *a_iostat, *a_size, *a_id, *a_separator, *a_end, *a_fmt_constant, *a_advance, *a_pos, *a_rec, *a_pad, *a_asynchronous, *a_decimal, *a_delim;
        a_unit = a_fmt = a_iomsg = a_iostat = a_size = a_id = a_separator = a_end = a_fmt_constant = a_advance = a_pos = a_rec = a_pad = a_asynchronous = a_decimal = a_delim = nullptr;
        ASR::stmt_t *overloaded_stmt = nullptr;
        ASR::symbol_t *a_nml = nullptr;
        std::string read_write = "";
        bool needs_internal_iostat = false;
        bool formatted = (n_args == 2);
        Vec<ASR::expr_t*> a_values_vec;
        a_values_vec.reserve(al, n_values);

        // Handle the abbreviated READ fmt [, iolist] form where m_format holds
        // the format specifier string (e.g. read "(I2)", x ). This is distinct
        // from the parenthesized form and from args. We set a_fmt directly.
        if (_type == AST::decl_stmtType::Read && r != nullptr && r->m_format != nullptr) {
            this->visit_expr(*r->m_format);
            a_fmt = ASRUtils::EXPR(tmp);
            formatted = true;
        }

        // check if format as a keyword arg
        for (size_t i = 0; i < n_kwargs; i++) {
            std::string kwarg_name = to_lower(std::string(m_kwargs[i].m_arg));
            if (strcmp(kwarg_name.c_str(), "fmt") == 0) {
                formatted = true;
                break;
            }
        }

        if( n_args > 2 ) {
            diag.add(Diagnostic(
                "Number of arguments cannot be more than 2 in Read/Write statement.",
                Level::Error, Stage::Semantic, {
                    Label("",{loc})
                }));
            throw SemanticAbort();
        }
        bool nml_in_positional_args = false;
        if (n_args == 2 && m_args[1].m_value &&
                AST::is_a<AST::Name_t>(*m_args[1].m_value)) {
            AST::Name_t* name_expr = AST::down_cast<AST::Name_t>(m_args[1].m_value);
            std::string nml_name = to_lower(std::string(name_expr->m_id));
            ASR::symbol_t* nml_sym = current_scope->resolve_symbol(nml_name);
            if (nml_sym) {
                ASR::symbol_t* nml_sym_past = ASRUtils::symbol_get_past_external(nml_sym);
                if (ASR::is_a<ASR::Namelist_t>(*nml_sym_past)) {
                    if (n_values != 0) {
                        diag.add(Diagnostic(
                            "Namelist group cannot be combined with an I/O list",
                            Level::Error, Stage::Semantic, {
                                Label("", {m_args[1].m_value->base.loc})
                            }));
                        throw SemanticAbort();
                    }
                    a_nml = nml_sym;
                    formatted = false;
                    nml_in_positional_args = true;
                }
            }
        }
        std::vector<ASR::expr_t**> args = {&a_unit, &a_fmt};
        for( std::uint32_t i = 0; i < n_args; i++ ) {
            if (i == 1 && nml_in_positional_args) {
                continue;
            }
            if( m_args[i].m_value != nullptr ) {
                this->visit_expr(*m_args[i].m_value);
                *args[i] = ASRUtils::EXPR(tmp);
            }
        }
        // When a READ has a single positional arg that is a string constant,
        // it is the `READ fmt [, iolist]` form — the string is the format
        // specifier, not the unit. Move it to a_fmt and leave a_unit as
        // nullptr (the LLVM backend treats nullptr unit as stdin).
        if (_type == AST::decl_stmtType::Read
                && n_args == 1
                && a_unit != nullptr && a_fmt == nullptr
                && ASR::is_a<ASR::StringConstant_t>(*a_unit)) {
            a_fmt = a_unit;
            a_unit = nullptr;
            formatted = true;
        }
        bool unit_explicit = false;
        bool iostat_explicit = false;
        bool iomsg_explicit = false;
        if (_type == AST::decl_stmtType::Write && a_unit == nullptr) {
            ASR::ttype_t *int_type = ASRUtils::TYPE(
                ASR::make_Integer_t(al, loc, 4));
            a_unit = ASRUtils::EXPR(
                ASR::make_IntegerConstant_t(al, loc, 6, int_type)); //default output/input unit is 6
        }
        // Ensure iomsg is always present for WRITE
        if (_type == AST::decl_stmtType::Write && a_iomsg == nullptr) {
            // Create empty string iomsg
            ASR::ttype_t *str_type = ASRUtils::TYPE(
                ASR::make_String_t(
                    al, loc, 1,
                    ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                        al, loc, 0,
                        ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
                    ASR::string_length_kindType::ExpressionLength,
                    ASR::string_physical_typeType::DescriptorString));

            std::string iomsg_name =
                current_scope->get_unique_name("lfortran_iomsg");

            ASR::symbol_t *iomsg_sym = declare_implicit_variable2(
                loc, iomsg_name, ASRUtils::intent_local, str_type);

            a_iomsg = ASRUtils::EXPR(
                ASR::make_Var_t(al, loc, iomsg_sym));
        }

        //check positional fmt argument (second arg)
        if (a_fmt != nullptr) {
            ASR::ttype_t* fmt_type = ASRUtils::expr_type(a_fmt);
            bool is_array = ASRUtils::is_array(fmt_type);
            if (is_array && ASRUtils::is_character(*fmt_type)) {
                // Create temporary string variable to hold format string
                // by concatenating all elements of the array
                std::string fmt_string_name = current_scope->get_unique_name("_fmt_string");
                ASR::ttype_t* str_type = ASRUtils::TYPE(ASR::make_Allocatable_t(
                    al, a_fmt->base.loc,
                    ASRUtils::TYPE(ASR::make_String_t(
                    al, a_fmt->base.loc, 1, nullptr,
                    ASR::string_length_kindType::DeferredLength,
                    ASR::string_physical_typeType::DescriptorString))));
                ASR::symbol_t* fmt_string_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Variable_t(al, a_fmt->base.loc,
                    current_scope, s2c(al, fmt_string_name),
                nullptr, 0, ASR::intentType::Local, nullptr,
                nullptr, ASR::storage_typeType::Default, str_type,
                nullptr, ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false, 
                false, false, nullptr, false, false, false,
                ASR::pass_attrType::NotMethod, nullptr, nullptr, 0, nullptr, nullptr));
                current_scope->add_symbol(fmt_string_name, fmt_string_sym);
                ASR::expr_t* fmt_string_var = ASRUtils::EXPR(ASR::make_Var_t(
                    al, a_fmt->base.loc, fmt_string_sym));
                
                ASRUtils::ASRBuilder b(al, a_fmt->base.loc);

                ASR::ttype_t* empty_str_type = ASRUtils::TYPE(ASR::make_String_t(
                    al, a_fmt->base.loc, 1, b.i32(0),
                    ASR::string_length_kindType::ExpressionLength,
                    ASR::string_physical_typeType::DescriptorString));
                ASR::expr_t* empty_str = b.StringConstant("", empty_str_type);
                ASR::stmt_t* assign_stmt = ASRUtils::STMT(ASR::make_Assignment_t(
                    al, a_fmt->base.loc, fmt_string_var, empty_str, nullptr, true, false, false, false));
                tmp_vec.push_back((ASR::asr_t*)assign_stmt);

                std::string loop_var = current_scope->get_unique_name("i");
                ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, a_fmt->base.loc, 4));
                ASR::symbol_t* loop_var_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Variable_t(al, a_fmt->base.loc,
                    current_scope, s2c(al, loop_var), nullptr, 0, ASR::intentType::Local, nullptr, nullptr,
                    ASR::storage_typeType::Default, int_type, nullptr, ASR::abiType::Source,
                    ASR::accessType::Public, ASR::presenceType::Required, false, false, false, nullptr,
                    false, false, false, ASR::pass_attrType::NotMethod, nullptr, nullptr, 0, nullptr, nullptr));
                current_scope->add_symbol(loop_var, loop_var_sym);
                ASR::expr_t* loop_var_expr = ASRUtils::EXPR(ASR::make_Var_t(al, a_fmt->base.loc, loop_var_sym));

                ASR::expr_t* lb = b.ArrayLBound(a_fmt, 1);
                ASR::expr_t* ub = b.ArrayUBound(a_fmt, 1);

                ASR::do_loop_head_t head;
                head.m_v = loop_var_expr;
                head.m_start = lb;
                head.m_end = ub;
                head.m_increment = b.i32(1);
                head.loc = a_fmt->base.loc;

                Vec<ASR::array_index_t> args; args.reserve(al, 1);
                ASR::array_index_t idx; 
                idx.loc = a_fmt->base.loc;
                idx.m_left = nullptr; idx.m_right = loop_var_expr; idx.m_step = nullptr;
                args.push_back(al, idx);

                ASR::expr_t* array_elem = ASRUtils::EXPR(ASR::make_ArrayItem_t(
                    al, a_fmt->base.loc, a_fmt, args.p, args.n, 
                    ASRUtils::type_get_past_array(fmt_type),
                    ASR::arraystorageType::ColMajor, nullptr, false));

                ASR::expr_t* concat = b.StringConcat(fmt_string_var, array_elem, ASRUtils::type_get_past_allocatable(str_type));
                ASR::stmt_t* body_assign = ASRUtils::STMT(ASR::make_Assignment_t(
                    al, a_fmt->base.loc, fmt_string_var, concat, nullptr, true, false, false, false));
                
                Vec<ASR::stmt_t*> body; body.reserve(al, 1);
                body.push_back(al, body_assign);

                ASR::stmt_t* do_loop = ASRUtils::STMT(ASRUtils::make_DoLoop_t_util(
                    al, a_fmt->base.loc, nullptr, head, body.p, body.n, nullptr, 0));
                
                tmp_vec.push_back((ASR::asr_t*)do_loop);

                a_fmt = fmt_string_var;
            }
            if (ASR::is_a<ASR::Integer_t>(*ASRUtils::type_get_past_pointer(fmt_type)) && ASR::is_a<ASR::Var_t>(*a_fmt)) {
                diag.add(Diagnostic(
                    "Assigned format (using integer variable as format specifier) is not supported. "
                    "Use character variables instead.",
                    Level::Error, Stage::Semantic, {
                        Label("", {loc})
                    }));
                throw SemanticAbort();
            }
            if (ASR::is_a<ASR::StringConstant_t>(*a_fmt)) {
                ASR::StringConstant_t *fmt_const = ASR::down_cast<ASR::StringConstant_t>(a_fmt);
                std::string fmt_str = std::string(fmt_const->m_s);
                validate_format_string(fmt_str, a_fmt->base.loc, diag);
            }
            else if (ASR::is_a<ASR::Var_t>(*a_fmt)) {
                ASR::Var_t* var = ASR::down_cast<ASR::Var_t>(a_fmt);
                ASR::symbol_t* sym = var->m_v;
                if (ASR::is_a<ASR::Variable_t>(*sym)) {
                    ASR::Variable_t* var_sym = ASR::down_cast<ASR::Variable_t>(sym);
                    if (var_sym->m_storage == ASR::storage_typeType::Parameter) {
                        if (var_sym->m_value != nullptr &&
                            ASR::is_a<ASR::StringConstant_t>(*var_sym->m_value)) {
                            ASR::StringConstant_t *fmt_const = ASR::down_cast<ASR::StringConstant_t>(var_sym->m_value);
                            std::string fmt_str = std::string(fmt_const->m_s);
                            validate_format_string(fmt_str, a_fmt->base.loc, diag);
                        }
                        else if (var_sym->m_symbolic_value != nullptr &&
                                 ASR::is_a<ASR::StringConstant_t>(*var_sym->m_symbolic_value)) {
                            ASR::StringConstant_t *fmt_const = ASR::down_cast<ASR::StringConstant_t>(var_sym->m_symbolic_value);
                            std::string fmt_str = std::string(fmt_const->m_s);
                            validate_format_string(fmt_str, a_fmt->base.loc, diag);
                        }
                    }
                }
            }
        }
        std::vector<ASR::asr_t*> newline_for_advance;
        for( std::uint32_t i = 0; i < n_kwargs; i++ ) {
            AST::kw_argstar_t kwarg = m_kwargs[i];
            std::string m_arg_str(kwarg.m_arg);
            m_arg_str = to_lower(m_arg_str);
            if( m_arg_str == std::string("unit") ) {
                if( unit_explicit ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `unit` found, `unit` has already been specified via argument or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{loc})
                        }));
                    throw SemanticAbort();
                }
                unit_explicit = true;
                if (kwarg.m_value != nullptr) {
                    this->visit_expr(*kwarg.m_value);
                    a_unit = ASRUtils::EXPR(tmp);
                    ASR::ttype_t* a_unit_type = ASRUtils::expr_type(a_unit);
                    if  (!ASR::is_a<ASR::Integer_t>(*ASRUtils::type_get_past_allocatable_pointer(a_unit_type))
                         && !ASRUtils::is_character(*a_unit_type)) {
                            diag.add(Diagnostic(
                                "`unit` must be of type Integer or Character",
                                Level::Error, Stage::Semantic, {
                                    Label("",{loc})
                                }));
                            throw SemanticAbort();
                    }
                }
            } else if( m_arg_str == std::string("iostat") ) {
                if( iostat_explicit ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `iostat` found, unit has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{loc})
                        }));
                    throw SemanticAbort();
                }
                iostat_explicit = true;
                this->visit_expr(*kwarg.m_value);
                a_iostat = ASRUtils::EXPR(tmp);
                check_association_definable(a_iostat);
                ASR::ttype_t* a_iostat_type = ASRUtils::expr_type(a_iostat);
                if (!ASRUtils::is_variable(a_iostat)) {
                    diag.add(Diagnostic(
                        "Non-variable expression for `iostat`",
                        Level::Error, Stage::Semantic, {
                            Label("",{loc})
                        }));
                    throw SemanticAbort();
                }
                if (ASRUtils::is_array(a_iostat_type)) {
                    diag.add(Diagnostic(
                        "`iostat` must be scalar",
                        Level::Error, Stage::Semantic, {
                            Label("",{loc})
                        }));
                    throw SemanticAbort();
                }
                if (!ASR::is_a<ASR::Integer_t>(*ASRUtils::type_get_past_pointer(a_iostat_type))) {
                        diag.add(Diagnostic(
                            "`iostat` must be of type, Integer",
                            Level::Error, Stage::Semantic, {
                                Label("",{loc})
                            }));
                        throw SemanticAbort();
                }
            } else if( m_arg_str == std::string("iomsg") ) {
                if( iomsg_explicit ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `iomsg` found, it has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{loc})
                        }));
                    throw SemanticAbort();
                }
                iomsg_explicit = true;
                this->visit_expr(*kwarg.m_value);
                a_iomsg = ASRUtils::EXPR(tmp);
                check_association_definable(a_iomsg);
                ASR::ttype_t* a_iomsg_type = ASRUtils::expr_type(a_iomsg);
                if (!ASRUtils::is_variable(a_iomsg)) {
                    diag.add(Diagnostic(
                        "Non-variable expression for `iomsg`",
                        Level::Error, Stage::Semantic, {
                            Label("",{loc})
                        }));
                    throw SemanticAbort();
                }
                if (ASRUtils::is_array(a_iomsg_type)) {
                    diag.add(Diagnostic(
                        "`iomsg` must be scalar",
                        Level::Error, Stage::Semantic, {
                            Label("",{loc})
                        }));
                    throw SemanticAbort();
                }
                if (!ASR::is_a<ASR::String_t>(*ASRUtils::type_get_past_allocatable_pointer(a_iomsg_type))) {
                    diag.add(Diagnostic(
                        "`iomsg` must be of type, String",
                        Level::Error, Stage::Semantic, {
                            Label("",{loc})
                        }));
                    throw SemanticAbort();
                }
            } else if( m_arg_str == std::string("size") ) {
                if( a_size != nullptr ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `size` found, `size` has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_size = ASRUtils::EXPR(tmp);
                check_io_specifier_is_variable(a_size, "size");
                ASR::ttype_t* a_size_type = ASRUtils::expr_type(a_size);
                if( a_size->type != ASR::exprType::Var ||
                    (!ASR::is_a<ASR::Integer_t>(*ASRUtils::type_get_past_pointer(a_size_type))) ) {
                        diag.add(Diagnostic(
                            "`size` must be of type, Integer",
                            Level::Error, Stage::Semantic, {
                                Label("",{loc})
                            }));
                        throw SemanticAbort();
                }
            } else if( m_arg_str == std::string("id") ) {
                if( a_id != nullptr ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `id` found, it has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_id = ASRUtils::EXPR(tmp);
                check_association_definable(a_id);
                ASR::ttype_t* a_id_type = ASRUtils::expr_type(a_id);
                if (!ASR::is_a<ASR::Integer_t>(*ASRUtils::type_get_past_pointer(a_id_type))) {
                        diag.add(Diagnostic(
                            "`id` must be of type Integer",
                            Level::Error, Stage::Semantic, {
                                Label("",{loc})
                            }));
                        throw SemanticAbort();
                }
            } else if( m_arg_str == std::string("fmt")  ) {
                if( a_fmt != nullptr ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `fmt` found, it has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{loc})
                        }));
                    throw SemanticAbort();
                }
                if (kwarg.m_value != nullptr) {
                    tmp = nullptr;
                    this->visit_expr(*kwarg.m_value);
                    if (tmp == nullptr) {
                        diag.add(Diagnostic(
                            "?",
                            Level::Error, Stage::Semantic, {
                                Label("",{loc})
                            }));
                        throw SemanticAbort();
                    }
                    a_fmt = ASRUtils::EXPR(tmp); 
                    // check that fmt is not integer
                    ASR::ttype_t* fmt_type = ASRUtils::expr_type(a_fmt);
                    if (ASR::is_a<ASR::Integer_t>(*ASRUtils::type_get_past_pointer(fmt_type)) && ASR::is_a<ASR::Var_t>(*a_fmt)) {
                        diag.add(Diagnostic(
                            "Assigned format (using integer variable as format specifier) is not supported. "
                            "Use character variables instead.",
                            Level::Error, Stage::Semantic, {
                                Label("", {loc})
                            }));
                        throw SemanticAbort();
                    }
                    if (ASR::is_a<ASR::StringConstant_t>(*a_fmt)) {
                        ASR::StringConstant_t *fmt_const = ASR::down_cast<ASR::StringConstant_t>(a_fmt);
                        std::string fmt_str = std::string(fmt_const->m_s);
                        validate_format_string(fmt_str, a_fmt->base.loc, diag);
                    }
                    else if (ASR::is_a<ASR::Var_t>(*a_fmt)) {
                        ASR::Var_t* var = ASR::down_cast<ASR::Var_t>(a_fmt);
                        ASR::symbol_t* sym = var->m_v;
                        if (ASR::is_a<ASR::Variable_t>(*sym)) {
                            ASR::Variable_t* var_sym = ASR::down_cast<ASR::Variable_t>(sym);
                            if (var_sym->m_storage == ASR::storage_typeType::Parameter) {
                                if (var_sym->m_value != nullptr &&
                                    ASR::is_a<ASR::StringConstant_t>(*var_sym->m_value)) {
                                    ASR::StringConstant_t *fmt_const = ASR::down_cast<ASR::StringConstant_t>(var_sym->m_value);
                                    std::string fmt_str = std::string(fmt_const->m_s);
                                    validate_format_string(fmt_str, a_fmt->base.loc, diag);
                                }
                                else if (var_sym->m_symbolic_value != nullptr &&
                                         ASR::is_a<ASR::StringConstant_t>(*var_sym->m_symbolic_value)) {
                                    ASR::StringConstant_t *fmt_const = ASR::down_cast<ASR::StringConstant_t>(var_sym->m_symbolic_value);
                                    std::string fmt_str = std::string(fmt_const->m_s);
                                    validate_format_string(fmt_str, a_fmt->base.loc, diag);
                                }
                            }
                        }
                    }
                }
            } else if( m_arg_str == std::string("advance") ) {
                if( a_end != nullptr ) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `advance` found, it has already been specified via arguments or keyword arguments)""",
                    Level::Error, Stage::Semantic, {
                            Label("",{loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                ASR::expr_t* adv_val_expr = ASRUtils::EXPR(tmp);
                a_advance = adv_val_expr;
                ASR::ttype_t *str_type_len_0 = ASRUtils::TYPE(ASR::make_String_t(
                    al, loc, 1,
                    ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0,
                        ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
                    ASR::string_length_kindType::ExpressionLength,
                    ASR::string_physical_typeType::DescriptorString));
                ASR::expr_t *empty = ASRUtils::EXPR(ASR::make_StringConstant_t(
                    al, loc, s2c(al, ""), str_type_len_0));
                ASR::ttype_t *str_type_len_1 = ASRUtils::TYPE(ASR::make_String_t(
                    al, loc, 1,
                    ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 1,
                        ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
                    ASR::string_length_kindType::ExpressionLength, 
                    ASR::string_physical_typeType::DescriptorString));
                ASR::expr_t *newline = ASRUtils::EXPR(ASR::make_StringConstant_t(
                    al, loc, s2c(al, "\n"), str_type_len_1));
                if (ASR::is_a<ASR::StringConstant_t>(*adv_val_expr)) {
                    std::string adv_val = to_lower(ASR::down_cast<ASR::StringConstant_t>(adv_val_expr)->m_s);
                    if (adv_val == "yes") {
                        a_end = newline;
                    } else if (adv_val == "no") {
                        a_end = empty;
                    } else {
                        diag.add(Diagnostic(
                            "ADVANCE= specifier must have value = YES or NO",
                            Level::Error, Stage::Semantic, {
                                Label("",{adv_val_expr->base.loc})
                            }));
                        throw SemanticAbort();
                    }
                } else {
                    Vec<ASR::expr_t*> trim_arg; trim_arg.reserve(al, 1);
                    trim_arg.push_back(al, a_advance);
                    a_advance = ASRUtils::EXPR(ASR::make_IntrinsicElementalFunction_t(al, a_advance->base.loc,
                        static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::StringTrim),
                        trim_arg.p, trim_arg.n, 0, ASRUtils::expr_type(a_advance), nullptr));
                    if (_type == AST::decl_stmtType::Write) {
                        ASR::ttype_t *str_type_len_3 = ASRUtils::TYPE(ASR::make_String_t(
                            al, loc, 1,
                            ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 3,
                                ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
                            ASR::string_length_kindType::ExpressionLength,
                            ASR::string_physical_typeType::DescriptorString));
                        ASR::expr_t *yes_lower = ASRUtils::EXPR(ASR::make_StringConstant_t(
                            al, loc, s2c(al, "yes"), str_type_len_3));
                        ASR::expr_t *yes_upper = ASRUtils::EXPR(ASR::make_StringConstant_t(
                            al, loc, s2c(al, "YES"), str_type_len_3));
                        ASR::ttype_t *cmp_type = ASRUtils::TYPE(ASR::make_Logical_t(
                            al, loc, compiler_options.po.default_integer_kind));
                        ASR::expr_t *test_lower = ASRUtils::EXPR(ASR::make_StringCompare_t(al,
                            loc, a_advance, ASR::cmpopType::Eq, yes_lower, cmp_type, nullptr));
                        ASR::expr_t *test_upper = ASRUtils::EXPR(ASR::make_StringCompare_t(al,
                            loc, a_advance, ASR::cmpopType::Eq, yes_upper, cmp_type, nullptr));
                        ASR::expr_t *test = ASRUtils::EXPR(ASR::make_LogicalBinOp_t(al,
                            loc, test_lower, ASR::logicalbinopType::Or, test_upper, cmp_type, nullptr));
                        Vec<ASR::stmt_t*> body;
                        body.reserve(al, 1);
                        body.push_back(al, ASRUtils::STMT(
                            ASR::make_FileWrite_t(al, loc, 0, a_unit,
                            nullptr, nullptr, nullptr,
                            nullptr, 0, nullptr, newline, nullptr, formatted, a_nml, a_rec, nullptr, a_asynchronous, a_decimal, nullptr)));
                        newline_for_advance.push_back(ASR::make_If_t(al, loc, nullptr, test, body.p,
                                body.size(), nullptr, 0));
                    }
                    a_end = empty;
                }
            } else if (m_arg_str == "end") {
                if (!parse_read_label_kwarg("end", end_label, _type, kwarg, loc)) {
                    continue;
                }
            } else if (m_arg_str == "err") {
                if (!parse_read_label_kwarg("err", err_label, _type, kwarg, loc)) {
                    continue;
                }
            } else if (m_arg_str == "eor") {
                if (!parse_read_label_kwarg("eor", eor_label, _type, kwarg, loc)) {
                    continue;
                }
            } else if (m_arg_str == "nml") {
                if (a_nml != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `nml` found, it has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{loc})
                        }));
                    throw SemanticAbort();
                }
                if (kwarg.m_value == nullptr || kwarg.m_value->type != AST::exprType::Name) {
                    diag.add(Diagnostic(
                        "`nml` must be a namelist group name",
                        Level::Error, Stage::Semantic, {
                            Label("",{loc})
                        }));
                    throw SemanticAbort();
                }
                AST::Name_t* name_expr = AST::down_cast<AST::Name_t>(kwarg.m_value);
                std::string nml_name = to_lower(std::string(name_expr->m_id));
                a_nml = current_scope->resolve_symbol(nml_name);
                if (!a_nml) {
                    diag.add(Diagnostic(
                        "Namelist group '" + nml_name + "' not found",
                        Level::Error, Stage::Semantic, {
                            Label("",{loc})
                        }));
                    throw SemanticAbort();
                }
                // Unwrap external symbol to get the actual namelist
                ASR::symbol_t* nml_sym = ASRUtils::symbol_get_past_external(a_nml);
                if (!ASR::is_a<ASR::Namelist_t>(*nml_sym)) {
                    diag.add(Diagnostic(
                      "'" + nml_name + "' is not a namelist group",
                        Level::Error, Stage::Semantic, {
                            Label("",{loc})
                        }));
                    throw SemanticAbort();
                }
            } else if (m_arg_str == std::string("rec")) {
                if (a_rec != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `rec` found, it has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("",{loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_rec = ASRUtils::EXPR(tmp);
                ASR::ttype_t* a_rec_type = ASRUtils::expr_type(a_rec);
                if (!ASRUtils::is_integer(*a_rec_type)) {
                    diag.add(Diagnostic(
                        "`rec` must be of type, Integer",
                        Level::Error, Stage::Semantic, {
                            Label("",{loc})
                        }));
                    throw SemanticAbort();
                }
            } else if (m_arg_str == "pos") {
                if (a_pos != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `pos` found, it has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("", {loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_pos = ASRUtils::EXPR(tmp);
                ASR::ttype_t* a_pos_type = ASRUtils::expr_type(a_pos);
                if (!ASR::is_a<ASR::Integer_t>(*ASRUtils::type_get_past_allocatable_pointer(a_pos_type))) {
                    diag.add(Diagnostic(
                        "`pos` must be of type Integer",
                        Level::Error, Stage::Semantic, {
                            Label("", {loc})
                        }));
                    throw SemanticAbort();
                }
            } else if (m_arg_str == "pad") {
                // Pad specifier only allowed in Read statement, not write
                if (_type != AST::decl_stmtType::Read) {
                    diag.add(Diagnostic(
                        "`pad` specifier is only allowed in Read statements",
                        Level::Error, Stage::Semantic, {
                            Label("", {loc})
                        }));
                    throw SemanticAbort();
                }
                if (a_pad != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `pad` found, it has already been specified via arguments or keyword arguments)""",
                        Level::Error, Stage::Semantic, {
                            Label("", {loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_pad = ASRUtils::EXPR(tmp);
                ASR::ttype_t* a_pad_type = ASRUtils::expr_type(a_pad);
                // Pad specifier must be a character type variable
                if (!ASRUtils::is_character(*a_pad_type)) {
                    diag.add(Diagnostic(
                        "`pad` must be of type Character",
                        Level::Error, Stage::Semantic, {
                            Label("", {loc})
                        }));
                    throw SemanticAbort();
                }
            } else if (m_arg_str == std::string("decimal")) {
                if (a_decimal != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `decimal` found)""",
                        Level::Error, Stage::Semantic, {
                            Label("", {kwarg.m_value->base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_decimal = ASRUtils::EXPR(tmp);
                if (!ASRUtils::is_character(*ASRUtils::expr_type(a_decimal))) {
                    diag.add(Diagnostic(
                        "`decimal` must be of type character",
                        Level::Error, Stage::Semantic, {
                            Label("", {kwarg.m_value->base.loc})
                        }));
                    throw SemanticAbort();
                }
            } else if (m_arg_str == std::string("asynchronous")) {
                if (a_asynchronous != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `asynchronous` found)""",
                        Level::Error, Stage::Semantic, {
                            Label("", {kwarg.m_value->base.loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_asynchronous = ASRUtils::EXPR(tmp);
                if (!ASRUtils::is_character(*ASRUtils::expr_type(a_asynchronous))) {
                    diag.add(Diagnostic(
                        "`asynchronous` must be of type String",
                        Level::Error, Stage::Semantic, {
                            Label("", {kwarg.m_value->base.loc})
                        }));
                    throw SemanticAbort();
                }
            } else if (m_arg_str == std::string("delim")) {
                // delim= applies to output. A read that names it stays ignored.
                if (_type != AST::decl_stmtType::Write) {
                    continue;
                }
                if (a_delim != nullptr) {
                    diag.add(Diagnostic(
                        R"""(Duplicate value of `delim` found)""",
                        Level::Error, Stage::Semantic, {
                            Label("", {loc})
                        }));
                    throw SemanticAbort();
                }
                if (kwarg.m_value == nullptr) {
                    diag.add(Diagnostic(
                        "`delim` must be a scalar character",
                        Level::Error, Stage::Semantic, {
                            Label("", {loc})
                        }));
                    throw SemanticAbort();
                }
                this->visit_expr(*kwarg.m_value);
                a_delim = ASRUtils::EXPR(tmp);
                ASR::ttype_t *a_delim_type = ASRUtils::expr_type(a_delim);
                if (!ASRUtils::is_character(*a_delim_type)
                        || ASRUtils::is_array(a_delim_type)) {
                    diag.add(Diagnostic(
                        "`delim` must be a scalar character",
                        Level::Error, Stage::Semantic, {
                            Label("", {kwarg.m_value->base.loc})
                        }));
                    throw SemanticAbort();
                }
            }
        }
        if (a_unit && ASRUtils::is_character(*ASRUtils::expr_type(a_unit))) {
            check_io_variable_not_named_constant(a_unit,
                "internal file must be a variable, not a named constant");
        }
        if (a_rec && a_unit && ASRUtils::is_character(*ASRUtils::expr_type(a_unit))) {
            diag.add(Diagnostic(
                "`rec` specifier is not allowed for internal file I/O",
                Level::Error, Stage::Semantic, {
                    Label("", {loc})
                }));
            throw SemanticAbort();
        }
        if( a_fmt == nullptr && a_end != nullptr ) {
            diag.add(Diagnostic(
                R"""(List directed format(*) is not allowed with a ADVANCE= specifier)""",
                Level::Error, Stage::Semantic, {
                    Label("",{loc})
                }));
            throw SemanticAbort();
        }
        // List-directed output starts with a blank when at least one item is
        // written, which is only known at run time.
        bool list_directed_leading_blank = _type == AST::decl_stmtType::Write
            && a_fmt == nullptr && compiler_options.print_leading_space && formatted;
        if (_type == AST::decl_stmtType::Write) {
            a_fmt_constant = a_fmt;
        }
        std::vector<ASR::stmt_t*> post_stmts;
        for( std::uint32_t i = 0; i < n_values; i++ ) {
            if (AST::is_a<AST::Name_t>(*m_values[i])) {
                AST::Name_t* name_expr = AST::down_cast<AST::Name_t>(m_values[i]);
                std::string nml_name = to_lower(std::string(name_expr->m_id));
                ASR::symbol_t* nml_sym = current_scope->resolve_symbol(nml_name);
                if (nml_sym) {
                    ASR::symbol_t* nml_sym_past = ASRUtils::symbol_get_past_external(nml_sym);
                    if (ASR::is_a<ASR::Namelist_t>(*nml_sym_past)) {
                        if (a_nml != nullptr) {
                            diag.add(Diagnostic(
                                "Namelist group already specified",
                                Level::Error, Stage::Semantic, {
                                    Label("", {m_values[i]->base.loc})
                                }));
                            throw SemanticAbort();
                        }
                        if (n_values != 1) {
                            diag.add(Diagnostic(
                                "Namelist group must be the only item in the I/O list",
                                Level::Error, Stage::Semantic, {
                                    Label("", {m_values[i]->base.loc})
                                }));
                            throw SemanticAbort();
                        }
                        a_nml = nml_sym;
                        continue;
                    }
                }
            }
            if (_type == AST::decl_stmtType::Read
                    && AST::is_a<AST::Name_t>(*m_values[i])) {
                do_variable_assigned(AST::down_cast<AST::Name_t>(m_values[i])->m_id);
            }
            this->visit_expr(*m_values[i]);
            ASR::expr_t* expr = ASRUtils::EXPR(tmp);
            check_io_item_not_function(expr);
            check_io_item_not_named_constant(expr,
                _type == AST::decl_stmtType::Read);
            check_io_item_definable(expr, _type == AST::decl_stmtType::Read);
            if (_type == AST::decl_stmtType::Write) {
                expr = cast_assumed_rank_io_item(expr, loc, "write");
            } else if (_type == AST::decl_stmtType::Read) {
                check_read_item_not_vector_subscripted_complex_part(expr);
                std::vector<ASR::symbol_t*> loop_vars;
                check_read_item_not_implied_do_var(expr, loop_vars);
                expr = cast_assumed_rank_io_item(expr, loc, "read");
            }
            a_values_vec.push_back(al, expr);
        }
        if (_type == AST::decl_stmtType::Read) {
            for (size_t i = 0; i < a_values_vec.size(); i++) {
                if (ASR::is_a<ASR::ImpliedDoLoop_t>(*a_values_vec[i])) {
                    read_sections_as_implied_do_loops(
                        ASR::down_cast<ASR::ImpliedDoLoop_t>(a_values_vec[i]));
                }
            }
            std::set<ASR::expr_t*> section_loops;
            if (a_fmt) {
                replace_loop_vars_evaluated_early(a_values_vec);
                section_loops = read_located_sections_as_implied_do_loops(a_values_vec);
            }
            expand_implied_do_loops_for_read(a_values_vec, post_stmts,
                a_fmt != nullptr, section_loops);
            if (a_nml) {
                auto *group = ASR::down_cast<ASR::Namelist_t>(
                    ASRUtils::symbol_get_past_external(a_nml));
                for (size_t i = 0; i < group->n_var_list; i++) {
                    check_association_definable(ASRUtils::EXPR(ASR::make_Var_t(
                        al, loc, group->m_var_list[i])));
                }
            }
        } else if (a_unit && ASRUtils::is_character(*ASRUtils::expr_type(a_unit))) {
            check_association_definable(a_unit);
        }

        // A editing of integer items is a legacy Fortran 66 feature (deleted
        // in Fortran 77); supported, but warn when a constant format edits
        // every item with 'a' (only a/x/t descriptors, repeats, separators).
        if (_type == AST::decl_stmtType::Write && a_fmt != nullptr) {
            ASR::expr_t* fmt_value = ASRUtils::expr_value(a_fmt);
            if (fmt_value != nullptr && ASR::is_a<ASR::StringConstant_t>(*fmt_value)) {
                bool only_a = false;
                for (char ch : std::string(ASR::down_cast<ASR::StringConstant_t>(fmt_value)->m_s)) {
                    char c = std::toupper(ch);
                    if (c == 'A') { only_a = true; }
                    else if (std::isalpha(c) && c != 'X' && c != 'T') { only_a = false; break; }
                }
                for (size_t i = 0; only_a && i < a_values_vec.size(); i++) {
                    ASR::ttype_t* item_type = ASRUtils::extract_type(
                        ASRUtils::expr_type(a_values_vec[i]));
                    if (ASR::is_a<ASR::Integer_t>(*item_type)) {
                        diag.add(Diagnostic(
                            "'a' edit descriptor with an integer("
                            + std::to_string(ASRUtils::extract_kind_from_ttype_t(item_type))
                            + ") item is a legacy Fortran 66 feature (deleted in"
                            " Fortran 77); use a character item instead",
                            Level::Warning, Stage::Semantic, {
                                Label("", {a_values_vec[i]->base.loc})
                            }));
                        break;
                    }
                }
            }
        }
        read_write = (_type == AST::decl_stmtType::Write) ? "~write" : "~read";
        read_write += (formatted) ? "_formatted" : "_unformatted";
        // A formatted WRITE transfers each derived-type item that has a
        // defined output procedure through the runtime formatter, which calls
        // the procedure when the item meets a DT edit descriptor, or, for
        // list-directed output, when it reaches the item.
        bool dtio_through_formatter = _type == AST::decl_stmtType::Write
            && formatted && a_nml == nullptr;
        Vec<ASR::dtio_binding_t> dtio_bindings;
        dtio_bindings.reserve(al, 1);
        if (dtio_through_formatter && n_values > 0) {
            build_dtio_write_bindings(a_values_vec, dtio_bindings, loc);
        }
        // The status that decides the ERR= branch of a WRITE without IOSTAT= is
        // local to a BLOCK around the statement and the branch, also when the
        // containing region executes concurrently.
        bool has_write_err_label = _type == AST::decl_stmtType::Write
            && err_label != -1;
        bool has_write_status_block = has_write_err_label && !iostat_explicit;
        SymbolTable* status_scope = has_write_status_block
            ? al.make_new<SymbolTable>(current_scope) : current_scope;
        size_t write_status_begin = tmp_vec.size();
        auto declare_status_variable = [&](const std::string& name,
                ASR::ttype_t* type) -> ASR::symbol_t* {
            SymbolTable* scope = current_scope;
            current_scope = status_scope;
            ASR::symbol_t* status = declare_implicit_variable2(
                loc, name, ASRUtils::intent_local, type);
            current_scope = scope;
            return status;
        };
        // Emit the ERR= branch after the statements in `tmp_vec`.
        auto emit_write_err_branch = [&](ASR::expr_t* status) {
            emit_err_label_jump(err_label, status, loc, tmp_vec);
            if (!has_write_status_block) return;
            Vec<ASR::stmt_t*> body;
            body.reserve(al, tmp_vec.size() - write_status_begin);
            for (size_t i = write_status_begin; i < tmp_vec.size(); i++) {
                body.push_back(al, ASRUtils::STMT(tmp_vec[i]));
            }
            tmp_vec.resize(write_status_begin);
            std::string name = current_scope->get_unique_name("__lfortran_write");
            ASR::symbol_t* block = ASR::down_cast<ASR::symbol_t>(
                ASR::make_Block_t(al, loc, status_scope,
                    s2c(al, name), body.p, body.n));
            current_scope->add_symbol(name, block);
            tmp_vec.push_back(ASR::make_BlockCall_t(al, loc, -1, block));
        };
        std::string tmp_iostat_name;
        ASR::expr_t* dtio_tmp_iostat = nullptr;
        bool dtio_iostat_copyback = false;
        std::string tmp_iomsg_name;
        std::string dtio_internal_unit_name;
        ASR::expr_t* dtio_internal_unit = nullptr;
        std::string dtio_hoisted_unit_name;
        ASR::symbol_t* dtio_hoisted_unit_sym = nullptr;
        std::vector<ASR::stmt_t*> multi_unformatted_overloads;
        bool is_multi_unformatted_dtio = false;
        if (n_values > 0 && !dtio_through_formatter) {
            Vec<ASR::expr_t*> overload_args;
            overload_args.reserve(al, 2);
            overload_args.push_back(al, a_values_vec[0]);
            // The child READ statements of a defined input procedure read
            // from the record of an internal file through a unit that is
            // connected to it during the call (F2023 12.6.4.8.3).
            if (_type == AST::decl_stmtType::Read && formatted && a_nml == nullptr &&
                    a_unit != nullptr && !(a_fmt && ASR::is_a<ASR::IntegerConstant_t>(*a_fmt)) &&
                    ASRUtils::is_character(*ASRUtils::expr_type(a_unit)) &&
                    ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(a_unit)) <= 1) {
                dtio_internal_unit_name = current_scope->get_unique_name("__lfortran_dtio_unit");
                ASR::symbol_t* unit_sym = declare_implicit_variable2(loc,
                    dtio_internal_unit_name, ASRUtils::intent_local,
                    ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)));
                dtio_internal_unit = ASRUtils::EXPR(ASR::make_Var_t(al, loc, unit_sym));
                overload_args.push_back(al, dtio_internal_unit);
            } else if (((_type == AST::decl_stmtType::Read && formatted && a_fmt == nullptr) ||
                    !formatted) && a_nml == nullptr && a_unit != nullptr &&
                    ASRUtils::is_integer(*ASRUtils::type_get_past_allocatable_pointer(
                        ASRUtils::expr_type(a_unit))) &&
                    !ASR::is_a<ASR::Var_t>(*a_unit) &&
                    !ASR::is_a<ASR::IntegerConstant_t>(*a_unit)) {
                // Evaluate a non-trivial integer unit expression once so it is
                // shared by DTIO framing helpers and the defined I/O procedure.
                ASR::ttype_t* unit_type = ASRUtils::duplicate_type(al,
                    ASRUtils::type_get_past_allocatable_pointer(
                        ASRUtils::expr_type(a_unit)));
                dtio_hoisted_unit_name = current_scope->get_unique_name("__lfortran_dtio_unit");
                dtio_hoisted_unit_sym = declare_implicit_variable2(loc,
                    dtio_hoisted_unit_name, ASRUtils::intent_local, unit_type);
                overload_args.push_back(al,
                    ASRUtils::EXPR(ASR::make_Var_t(al, loc, dtio_hoisted_unit_sym)));
            } else {
                overload_args.push_back(al, a_unit);
            }
            std::vector<int64_t> dt_v_list;
            if (formatted) {
                if (a_fmt) {
                    // For user-defined derived-type I/O, the iotype argument
                    // should be "DT" (or "DT<suffix>"), not the full format
                    // string like "(dt)" or "(dt'suffix')", and the v-list
                    // of the edit descriptor is the `v_list` argument.
                    ASR::expr_t* iotype_arg = a_fmt;
                    std::string iotype_str;
                    if (ASR::is_a<ASR::StringConstant_t>(*a_fmt) &&
                            parse_dt_edit_descriptor(
                                ASR::down_cast<ASR::StringConstant_t>(a_fmt)->m_s,
                                iotype_str, dt_v_list)) {
                        ASR::ttype_t* char_type = ASRUtils::TYPE(
                            ASR::make_String_t(
                                al, loc, 1,
                                ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc,
                                    static_cast<int64_t>(iotype_str.size()),
                                    ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
                                ASR::string_length_kindType::ExpressionLength,
                                ASR::string_physical_typeType::DescriptorString));
                        iotype_arg = ASRUtils::EXPR(
                            ASR::make_StringConstant_t(al, loc, s2c(al, iotype_str), char_type));
                    }
                    overload_args.push_back(al, iotype_arg);
                } else {
                    ASR::ttype_t* char_type = ASRUtils::TYPE(
                        ASR::make_String_t(
                            al, loc, 1,
                            ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 12,
                                ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
                            ASR::string_length_kindType::ExpressionLength,
                            ASR::string_physical_typeType::DescriptorString));
                    ASR::expr_t* list_directed = ASRUtils::EXPR(
                        ASR::make_StringConstant_t(al, loc, s2c(al, "LISTDIRECTED"), char_type));
                    overload_args.push_back(al, list_directed);
                }
                const Location& loc = read_write_stmt.base.loc;
                ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
                Vec<ASR::dimension_t> dims;
                dims.reserve(al, 1);
                ASR::dimension_t dim;
                dim.loc = loc;
                dim.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 1, int_type));
                dim.m_length = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc,
                    static_cast<int64_t>(dt_v_list.size()), int_type));
                dims.push_back(al, dim);
                ASR::ttype_t* arr_type = ASRUtils::TYPE(ASR::make_Array_t(al, loc, int_type,
                    dims.p, dims.n, ASR::array_physical_typeType::FixedSizeArray, ASR::memory_spaceType::Global));
                Vec<ASR::expr_t*> arr_args;
                arr_args.reserve(al, dt_v_list.size());
                for (int64_t v : dt_v_list) {
                    arr_args.push_back(al, ASRUtils::EXPR(
                        ASR::make_IntegerConstant_t(al, loc, v, int_type)));
                }
                overload_args.push_back(al, ASRUtils::EXPR(ASRUtils::make_ArrayConstructor_t_util(
                    al, loc, arr_args.p, arr_args.n, arr_type, ASR::arraystorageType::ColMajor)));
            }
            int default_int_kind = compiler_options.po.default_integer_kind;
            ASR::expr_t *a_tmp_iostat = a_iostat;
            if (a_tmp_iostat == nullptr ||
                    !ASR::is_a<ASR::Var_t>(*a_tmp_iostat) ||
                    ASRUtils::extract_kind_from_ttype_t(
                        ASRUtils::type_get_past_pointer(
                            ASRUtils::expr_type(a_tmp_iostat))) != default_int_kind) {
                dtio_iostat_copyback = (a_iostat != nullptr);
                ASR::ttype_t* int_type =
                    ASRUtils::TYPE(ASR::make_Integer_t(al, loc, default_int_kind));

                tmp_iostat_name =
                    current_scope->get_unique_name("lfortran_tmp_iostat");

                ASR::symbol_t* iostat_sym =
                    declare_status_variable(tmp_iostat_name, int_type);

                a_tmp_iostat =
                    ASRUtils::EXPR(ASR::make_Var_t(al, loc, iostat_sym));
            }
            dtio_tmp_iostat = a_tmp_iostat;
            overload_args.push_back(al, a_tmp_iostat);
            ASR::expr_t *a_tmp_iomsg = a_iomsg;
            if (a_tmp_iomsg == nullptr) {
                ASR::ttype_t *str_type = ASRUtils::TYPE(
                    ASR::make_String_t(
                        al, loc, 1,
                        ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                            al, loc, 0,
                            ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
                        ASR::string_length_kindType::ExpressionLength,
                        ASR::string_physical_typeType::DescriptorString));
                tmp_iomsg_name =
                    current_scope->get_unique_name("lfortran_tmp_iomsg");
                ASR::symbol_t *iomsg_sym = declare_implicit_variable2(
                    loc, tmp_iomsg_name, ASRUtils::intent_local, str_type);
                a_tmp_iomsg =
                    ASRUtils::EXPR(ASR::make_Var_t(al, loc, iomsg_sym));
            }
            overload_args.push_back(al, a_tmp_iomsg);
            if (!formatted && a_values_vec.size() > 1) {
                multi_unformatted_overloads.assign(a_values_vec.size(), nullptr);
                ASRUtils::ExprStmtDuplicator dup(al);
                auto dup_or_null = [&](ASR::expr_t* e) -> ASR::expr_t* {
                    return e ? dup.duplicate_expr(e) : nullptr;
                };
                for (size_t vi = 0; vi < a_values_vec.size(); vi++) {
                    Vec<ASR::expr_t*> item_args;
                    item_args.reserve(al, overload_args.size());
                    item_args.push_back(al, a_values_vec[vi]);
                    for (size_t ai = 1; ai < overload_args.size(); ai++) {
                        item_args.push_back(al, dup_or_null(overload_args[ai]));
                    }
                    ASR::asr_t* item_asr = nullptr;
                    if (ASRUtils::use_overloaded_file_read_write(read_write, item_args,
                            current_scope, item_asr, al, read_write_stmt.base.loc,
                            current_function_dependencies, current_module_dependencies,
                            [&](const std::string &msg, const Location &loc) {
                                diag.add(Diagnostic(msg, Level::Error, Stage::Semantic,
                                    {Label("", {loc})}));
                                throw SemanticAbort();
                            })) {
                        multi_unformatted_overloads[vi] = ASRUtils::STMT(item_asr);
                        is_multi_unformatted_dtio = true;
                    }
                }
            } else if (ASRUtils::use_overloaded_file_read_write(read_write, overload_args,
                    current_scope, asr, al, read_write_stmt.base.loc,
                    current_function_dependencies, current_module_dependencies,
                    [&](const std::string &msg, const Location &loc) {
                        diag.add(Diagnostic(msg, Level::Error, Stage::Semantic,
                            {Label("", {loc})}));
                        throw SemanticAbort();
                    })) {
                overloaded_stmt = ASRUtils::STMT(asr);
            }
        }
        if (n_values > 0) {
            if (_type == AST::decl_stmtType::Write && overloaded_stmt == nullptr) {
                for (size_t i = 0; i < a_values_vec.size(); i++) {
                    if (is_multi_unformatted_dtio && multi_unformatted_overloads[i] != nullptr) {
                        continue;
                    }
                    check_mixed_derived_type_output_implied_do(a_values_vec[i],
                        !formatted);
                }
            }
            // If no overload found, expand any struct-typed values that are
            // not written by a defined output procedure into their member
            // components (recursively for nested structs). For READ and
            // unformatted WRITE, derived-type arrays and array sections are
            // expanded element-wise into implied-do loops in column-major
            // order so each element's components are transferred in component
            // order.
            if (overloaded_stmt == nullptr && a_values_vec.size() >= 1) {
                bool allow_struct_array_expansion =
                    (_type == AST::decl_stmtType::Read || !formatted);
                std::function<bool(ASR::expr_t*)> needs_struct_expansion;
                needs_struct_expansion = [&](ASR::expr_t* expr) -> bool {
                    if (has_dtio_binding(expr, dtio_bindings)) {
                        return false;
                    }
                    if (ASR::is_a<ASR::ImpliedDoLoop_t>(*expr)) {
                        ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(expr);
                        for (size_t iv = 0; iv < idl->n_values; iv++) {
                            if (needs_struct_expansion(idl->m_values[iv])) {
                                return true;
                            }
                        }
                        return false;
                    }
                    ASR::ttype_t* vtype = ASRUtils::type_get_past_allocatable_pointer(
                        ASRUtils::expr_type(expr));
                    if (ASR::is_a<ASR::StructType_t>(*vtype)) {
                        return true;
                    }
                    if (allow_struct_array_expansion && ASR::is_a<ASR::Array_t>(*vtype) &&
                            ASR::is_a<ASR::StructType_t>(*ASRUtils::type_get_past_array(vtype))) {
                        return true;
                    }
                    return false;
                };
                // Check if any value has struct type (or struct array type)
                bool has_struct = false;
                for (size_t vi = 0; vi < a_values_vec.size(); vi++) {
                    if (is_multi_unformatted_dtio && multi_unformatted_overloads[vi] != nullptr) {
                        continue;
                    }
                    if (needs_struct_expansion(a_values_vec[vi])) {
                        has_struct = true;
                        break;
                    }
                }
                if (has_struct) {
                    // Helper lambda: expand a struct expression into its member
                    // expressions, recursively handling nested structs.
                    // Appends the expanded (leaf) expressions to `expanded`.
                    std::function<void(ASR::expr_t*, Vec<ASR::expr_t*>&)> expand_struct_expr;
                    // Appends the components of `struct_def` held by
                    // `struct_expr`. The inherited components of an extended
                    // type come first in component order (F2023 7.5.7.2), so
                    // the parent is expanded before the type's own members.
                    std::function<void(ASR::expr_t*, ASR::Struct_t*, Vec<ASR::expr_t*>&)>
                        expand_struct_components;
                    expand_struct_components = [&](ASR::expr_t* struct_expr,
                                                   ASR::Struct_t* struct_def,
                                                   Vec<ASR::expr_t*>& expanded) {
                        if (struct_def->m_parent != nullptr) {
                            ASR::symbol_t *parent_sym = ASRUtils::symbol_get_past_external(
                                struct_def->m_parent);
                            expand_struct_components(struct_expr,
                                ASR::down_cast<ASR::Struct_t>(parent_sym), expanded);
                        }
                        for (size_t j = 0; j < struct_def->n_members; j++) {
                            char *member_name = struct_def->m_members[j];
                            ASR::symbol_t *member_sym =
                                struct_def->m_symtab->resolve_symbol(std::string(member_name));

                            ASR::Variable_t *member_var = ASR::down_cast<ASR::Variable_t>(member_sym);
                            ASR::symbol_t *member_ext = ASRUtils::import_struct_instance_member(
                                al, member_sym, current_scope);

                            ASR::expr_t *member_expr = ASRUtils::EXPR(
                                ASR::make_StructInstanceMember_t(
                                    al, struct_expr->base.loc, struct_expr,
                                    member_ext, member_var->m_type, nullptr));
                            // Recursively expand if the member is itself a struct
                            expand_struct_expr(member_expr, expanded);
                        }
                    };
                    expand_struct_expr = [&](ASR::expr_t* struct_expr,
                                             Vec<ASR::expr_t*>& expanded) {
                        if (has_dtio_binding(struct_expr, dtio_bindings)) {
                            expanded.push_back(al, struct_expr);
                            return;
                        }
                        if (ASR::is_a<ASR::ImpliedDoLoop_t>(*struct_expr)) {
                            // For ImpliedDoLoop (including nested ones) with struct values
                            // like read(*, *) (recs(i), i = 1, n) or read(*, *) (pts, i = 1, n),
                            // expand struct members inside the loop values.
                            ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(struct_expr);
                            Vec<ASR::expr_t*> idl_new_values;
                            idl_new_values.reserve(al, idl->n_values * 4);
                            for (size_t iv = 0; iv < idl->n_values; iv++) {
                                expand_struct_expr(idl->m_values[iv], idl_new_values);
                            }
                            ASR::ttype_t* new_type = idl->m_type;
                            if (idl_new_values.size() > 0) {
                                new_type = compute_implied_do_type(
                                    idl_new_values.p, idl_new_values.size(), idl->base.base.loc);
                            }
                            ASR::expr_t* new_idl = ASRUtils::EXPR(ASR::make_ImpliedDoLoop_t(
                                al, idl->base.base.loc, idl_new_values.p, idl_new_values.size(),
                                idl->m_var, idl->m_start, idl->m_end, idl->m_increment,
                                new_type, idl->m_value));
                            if (_type == AST::decl_stmtType::Read) {
                                read_sections_as_implied_do_loops(
                                    ASR::down_cast<ASR::ImpliedDoLoop_t>(new_idl));
                            }
                            expanded.push_back(al, new_idl);
                            return;
                        }
                        ASR::ttype_t* stype = ASRUtils::type_get_past_allocatable_pointer(
                            ASRUtils::expr_type(struct_expr));
                        if (allow_struct_array_expansion && ASR::is_a<ASR::Array_t>(*stype) &&
                                ASR::is_a<ASR::StructType_t>(*ASRUtils::type_get_past_array(stype))) {
                            ASR::expr_t* loop = nullptr;
                            if (ASR::is_a<ASR::ArraySection_t>(*struct_expr)) {
                                loop = read_section_as_implied_do_loop(
                                    ASR::down_cast<ASR::ArraySection_t>(struct_expr));
                            } else {
                                loop = read_whole_array_as_implied_do_loop(struct_expr);
                            }
                            if (loop != nullptr) {
                                expand_struct_expr(loop, expanded);
                                return;
                            }
                        }
                        if (!ASR::is_a<ASR::StructType_t>(*stype)) {
                            expanded.push_back(al, struct_expr);
                            return;
                        }
                        ASR::symbol_t *struct_sym = ASRUtils::symbol_get_past_external(
                            ASRUtils::get_struct_sym_from_struct_expr(struct_expr));
                        ASR::Struct_t *struct_def = ASR::down_cast<ASR::Struct_t>(struct_sym);

                        if (struct_def->n_members == 0 && struct_def->m_parent == nullptr) {
                            expanded.push_back(al, struct_expr);
                            return;
                        }
                        expand_struct_components(struct_expr, struct_def, expanded);
                    };

                    Vec<ASR::expr_t*> new_values_vec;
                    new_values_vec.reserve(al, a_values_vec.size() * 4);
                    std::vector<ASR::stmt_t*> new_multi_overloads;
                    if (is_multi_unformatted_dtio) {
                        new_multi_overloads.reserve(a_values_vec.size() * 4);
                    }
                    for (size_t vi = 0; vi < a_values_vec.size(); vi++) {
                        ASR::expr_t* expr = a_values_vec[vi];
                        if (is_multi_unformatted_dtio && multi_unformatted_overloads[vi] != nullptr) {
                            new_values_vec.push_back(al, expr);
                            new_multi_overloads.push_back(multi_unformatted_overloads[vi]);
                        } else if (!needs_struct_expansion(expr)) {
                            // Non-struct value, or one written by its defined
                            // output procedure: keep as-is
                            new_values_vec.push_back(al, expr);
                            if (is_multi_unformatted_dtio) {
                                new_multi_overloads.push_back(nullptr);
                            }
                        } else {
                            // Direct struct value, struct array/section, or
                            // ImpliedDoLoop (including nested) with struct
                            // values: expand into members.
                            size_t before = new_values_vec.size();
                            expand_struct_expr(expr, new_values_vec);
                            if (is_multi_unformatted_dtio) {
                                new_multi_overloads.insert(new_multi_overloads.end(),
                                    new_values_vec.size() - before, nullptr);
                            }
                        }
                    }
                    a_values_vec = new_values_vec;
                    if (is_multi_unformatted_dtio) {
                        multi_unformatted_overloads = std::move(new_multi_overloads);
                    }
                }
            }

            if (overloaded_stmt != nullptr || is_multi_unformatted_dtio) {
                needs_internal_iostat = true;
                if (dtio_hoisted_unit_sym != nullptr) {
                    tmp_vec.push_back(ASR::make_Assignment_t(al, loc,
                        ASRUtils::EXPR(ASR::make_Var_t(al, loc, dtio_hoisted_unit_sym)),
                        a_unit, nullptr, false, false, false, false));
                    a_unit = ASRUtils::EXPR(ASR::make_Var_t(al, loc, dtio_hoisted_unit_sym));
                }
            } else {
                // No DTIO overload found; remove temp variables from scope
                if (dtio_internal_unit != nullptr) {
                    current_scope->erase_symbol(dtio_internal_unit_name);
                    dtio_internal_unit = nullptr;
                }
                if (dtio_hoisted_unit_sym != nullptr) {
                    current_scope->erase_symbol(dtio_hoisted_unit_name);
                    dtio_hoisted_unit_sym = nullptr;
                }
                if (!tmp_iostat_name.empty()) {
                    status_scope->erase_symbol(tmp_iostat_name);
                }
                dtio_tmp_iostat = nullptr;
                dtio_iostat_copyback = false;
                if (!tmp_iomsg_name.empty()) {
                    current_scope->erase_symbol(tmp_iomsg_name);
                }
            }
        }
        if (needs_internal_iostat &&
            a_iostat == nullptr) {

            ASR::ttype_t* int_type =
                ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));

            std::string iostat_name =
                current_scope->get_unique_name("__lfortran_iostat");

            ASR::symbol_t* iostat_sym =
                declare_implicit_variable2(
                    loc, iostat_name,
                    ASRUtils::intent_local,
                    int_type);

            a_iostat = ASRUtils::EXPR(
                ASR::make_Var_t(al, loc, iostat_sym));
        }

        // The unit is passed to the defined output procedures. A unit given
        // by an expression is evaluated once, into a variable that is both
        // the unit of the statement and the one passed to them. An internal
        // file has no unit to pass.
        ASR::expr_t* dtio_unit = nullptr;
        if (dtio_bindings.size() > 0 && a_unit != nullptr &&
                ASRUtils::is_integer(*ASRUtils::type_get_past_allocatable_pointer(
                    ASRUtils::expr_type(a_unit)))) {
            if (!ASR::is_a<ASR::Var_t>(*a_unit) &&
                    !ASR::is_a<ASR::IntegerConstant_t>(*a_unit)) {
                ASR::ttype_t* unit_type = ASRUtils::duplicate_type(al,
                    ASRUtils::type_get_past_allocatable_pointer(
                        ASRUtils::expr_type(a_unit)));
                std::string unit_name = current_scope->get_unique_name("__lfortran_unit");
                ASR::symbol_t* unit_sym = declare_implicit_variable2(
                    loc, unit_name, ASRUtils::intent_local, unit_type);
                ASR::expr_t* unit_var = ASRUtils::EXPR(ASR::make_Var_t(al, loc, unit_sym));
                tmp_vec.push_back(ASR::make_Assignment_t(al, loc, unit_var, a_unit,
                    nullptr, false, false, false, false));
                a_unit = unit_var;
                for (ASR::asr_t* newline_if : newline_for_advance) {
                    ASR::If_t* if_stmt = ASR::down_cast2<ASR::If_t>(newline_if);
                    ASR::down_cast<ASR::FileWrite_t>(if_stmt->m_body[0])->m_unit = a_unit;
                }
            }
            dtio_unit = a_unit;
        }

        bool has_read_labels = _type == AST::decl_stmtType::Read
            && (end_label != -1 || err_label != -1 || eor_label != -1);
        bool inserted_iostat = false;
        if ((has_read_labels || has_write_err_label) && a_iostat == nullptr) {
            ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            std::string iostat_name = current_scope->get_unique_name("__lfortran_iostat");
            ASR::symbol_t* iostat_sym =
                declare_status_variable(iostat_name, int_type);
            a_iostat = ASRUtils::EXPR(ASR::make_Var_t(al, loc, iostat_sym));
            inserted_iostat = true;
        }

        // Runtime write functions take an int32 iostat pointer; convert any
        // non-int32 user iostat variable through a temporary.
        if (_type == AST::decl_stmtType::Write && overloaded_stmt == nullptr &&
                !is_multi_unformatted_dtio && a_iostat != nullptr) {
            ASR::ttype_t* orig_iostat_type = ASRUtils::type_get_past_pointer(
                ASRUtils::expr_type(a_iostat));
            if (ASRUtils::extract_kind_from_ttype_t(orig_iostat_type) != 4) {
                ASR::ttype_t* i32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
                std::string write_iostat_name =
                    current_scope->get_unique_name("__lfortran_write_iostat");
                ASR::symbol_t* write_iostat_sym = declare_implicit_variable2(
                    loc, write_iostat_name, ASRUtils::intent_local, i32_type);
                ASR::expr_t* orig_iostat = a_iostat;
                tmp_vec.push_back(ASR::make_Assignment_t(
                    al, loc,
                    ASRUtils::EXPR(ASR::make_Var_t(al, loc, write_iostat_sym)),
                    ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0, i32_type)),
                    nullptr, false, false, false, false));
                a_iostat = ASRUtils::EXPR(ASR::make_Var_t(al, loc, write_iostat_sym));
                ASR::expr_t* cast_rhs = ASRUtils::EXPR(ASR::make_Cast_t(
                    al, loc,
                    ASRUtils::EXPR(ASR::make_Var_t(al, loc, write_iostat_sym)),
                    ASR::cast_kindType::IntegerToInteger, orig_iostat_type,
                    nullptr, nullptr));
                post_stmts.push_back(ASRUtils::STMT(ASR::make_Assignment_t(
                    al, loc, orig_iostat, cast_rhs, nullptr, false, false, false, false)));
            }
        }

        if (a_fmt && ASR::is_a<ASR::IntegerConstant_t>(*a_fmt)) {
            int64_t label = 0;
            if (!ASRUtils::extract_int64_from_constant(a_fmt, label)) {
                diag.add(Diagnostic(
                    "format label out of range",
                    Level::Error, Stage::Semantic, {Label("", {a_fmt->base.loc})}));
                throw SemanticAbort();
            }
            if (format_statements.find(label) == format_statements.end()) {
                if (_type == AST::decl_stmtType::Write) {
                    tmp = ASR::make_FileWrite_t(al, loc, m_label, a_unit, a_iomsg, a_iostat,
                        a_id, a_values_vec.p, a_values_vec.size(), a_separator, a_end, nullptr, true, a_nml, a_rec, a_pos, a_asynchronous, a_decimal, a_delim);
                    print_statements[tmp] = std::make_pair(&w->base, label);
                    if (dtio_bindings.size() > 0) {
                        format_label_dtio[tmp] = std::make_pair(dtio_bindings, dtio_unit);
                    }
                    if (!tmp_vec.empty()) {
                        // The assignment of the unit comes first.
                        tmp_vec.push_back(tmp);
                        tmp = nullptr;
                    }
                } else if (_type == AST::decl_stmtType::Read) {
                    tmp = ASR::make_FileRead_t(al, loc, m_label, a_unit, a_fmt, a_iomsg,
                        a_iostat, a_advance, a_size, a_id, a_pos, a_values_vec.p, a_values_vec.size(),
                        nullptr, formatted, a_nml, a_rec, a_pad, a_decimal);
                    print_statements[tmp] = std::make_pair(&r->base, label);
                    if (!tmp_vec.empty() && !has_read_labels) {
                        // The assignments of values that it uses come first.
                        tmp_vec.push_back(tmp);
                        tmp = nullptr;
                    }
                }
                if (has_read_labels) {
                    tmp_vec.push_back(tmp);
                    emit_read_label_branches(tmp, end_label, err_label, eor_label,
                        a_iostat, inserted_iostat, loc, tmp_vec);
                    tmp = nullptr;
                }
                if (!post_stmts.empty()) {
                    if (tmp != nullptr) {
                        tmp_vec.push_back(tmp);
                        tmp = nullptr;
                    }
                    for (ASR::stmt_t* s : post_stmts) {
                        tmp_vec.push_back((ASR::asr_t*)s);
                    }
                }
                if (has_write_err_label) {
                    if (tmp != nullptr) {
                        tmp_vec.push_back(tmp);
                        tmp = nullptr;
                    }
                    emit_write_err_branch(a_iostat);
                }
                if (has_read_labels || has_write_err_label) {
                    tmp_vec.insert(tmp_vec.end(), newline_for_advance.begin(), newline_for_advance.end());
                }
                return;
            }
            ASR::ttype_t* a_fmt_type = ASRUtils::TYPE(ASR::make_String_t(
                al, a_fmt->base.loc, 1,
                ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                    al, a_fmt->base.loc, format_statements[label].size(),
                    ASRUtils::TYPE(ASR::make_Integer_t(al, a_fmt->base.loc, 4)))),
                ASR::string_length_kindType::ExpressionLength,
                ASR::string_physical_typeType::DescriptorString));
            a_fmt_constant = ASRUtils::EXPR(ASR::make_StringConstant_t(
                al, a_fmt->base.loc, s2c(al, format_statements[label]), a_fmt_type));
        }
        auto make_dtio_iostat_copyback = [&]() -> ASR::stmt_t* {
            ASRUtils::ExprStmtDuplicator dup(al);
            ASR::expr_t* lhs = dup.duplicate_expr(a_iostat);
            ASR::expr_t* rhs = ASRUtils::EXPR(ASR::make_Var_t(
                al, loc, ASR::down_cast<ASR::Var_t>(dtio_tmp_iostat)->m_v));
            ASR::ttype_t* iostat_type = ASRUtils::type_get_past_pointer(
                ASRUtils::expr_type(a_iostat));
            if (ASRUtils::extract_kind_from_ttype_t(iostat_type) !=
                    ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(rhs))) {
                rhs = ASRUtils::EXPR(ASR::make_Cast_t(
                    al, loc, rhs, ASR::cast_kindType::IntegerToInteger,
                    iostat_type, nullptr, nullptr));
            }
            return ASRUtils::STMT(ASR::make_Assignment_t(
                al, loc, lhs, rhs, nullptr, false, false, false, false));
        };
        auto make_dtio_i32_unit = [&]() -> ASR::expr_t* {
            ASR::ttype_t* i32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            ASR::expr_t* u = nullptr;
            if (dtio_hoisted_unit_sym != nullptr) {
                u = ASRUtils::EXPR(ASR::make_Var_t(al, loc, dtio_hoisted_unit_sym));
            } else if (ASR::is_a<ASR::Var_t>(*a_unit)) {
                u = ASRUtils::EXPR(ASR::make_Var_t(
                    al, loc, ASR::down_cast<ASR::Var_t>(a_unit)->m_v));
            } else if (ASR::is_a<ASR::IntegerConstant_t>(*a_unit)) {
                ASR::IntegerConstant_t* ic = ASR::down_cast<ASR::IntegerConstant_t>(a_unit);
                u = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                    al, loc, ic->m_n, ic->m_type));
            } else {
                ASRUtils::ExprStmtDuplicator dup(al);
                u = dup.duplicate_expr(a_unit);
            }
            if (ASRUtils::extract_kind_from_ttype_t(
                    ASRUtils::type_get_past_allocatable_pointer(
                        ASRUtils::expr_type(u))) != 4) {
                u = ASRUtils::EXPR(ASR::make_Cast_t(
                    al, loc, u, ASR::cast_kindType::IntegerToInteger,
                    i32_type, nullptr, nullptr));
            }
            return u;
        };
        auto emit_dtio_unformatted_read_end = [&](bool report_iostat) {
            ASR::ttype_t* i32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            ASR::expr_t* has_iostat_arg = ASRUtils::EXPR(
                ASR::make_IntegerConstant_t(al, loc, report_iostat ? 1 : 0, i32_type));
            ASR::symbol_t* dtio_iostat_sym =
                ASR::down_cast<ASR::Var_t>(dtio_tmp_iostat)->m_v;
            ASR::ttype_t* dtio_iostat_type = ASRUtils::type_get_past_pointer(
                ASRUtils::expr_type(dtio_tmp_iostat));
            if (ASRUtils::extract_kind_from_ttype_t(dtio_iostat_type) == 4) {
                ASR::expr_t* end_iostat = ASRUtils::EXPR(
                    ASR::make_Var_t(al, loc, dtio_iostat_sym));
                tmp_vec.push_back(make_dtio_unformatted_read_end_call(
                    make_dtio_i32_unit(), end_iostat, has_iostat_arg, loc));
            } else {
                std::string end_iostat_name =
                    current_scope->get_unique_name("__lfortran_dtio_end_iostat");
                ASR::symbol_t* end_iostat_sym = declare_implicit_variable2(
                    loc, end_iostat_name, ASRUtils::intent_local, i32_type);
                ASR::expr_t* cast_in = ASRUtils::EXPR(ASR::make_Cast_t(
                    al, loc,
                    ASRUtils::EXPR(ASR::make_Var_t(al, loc, dtio_iostat_sym)),
                    ASR::cast_kindType::IntegerToInteger, i32_type, nullptr, nullptr));
                tmp_vec.push_back(ASR::make_Assignment_t(
                    al, loc,
                    ASRUtils::EXPR(ASR::make_Var_t(al, loc, end_iostat_sym)),
                    cast_in, nullptr, false, false, false, false));
                tmp_vec.push_back(make_dtio_unformatted_read_end_call(
                    make_dtio_i32_unit(),
                    ASRUtils::EXPR(ASR::make_Var_t(al, loc, end_iostat_sym)),
                    has_iostat_arg, loc));
                ASR::expr_t* cast_out = ASRUtils::EXPR(ASR::make_Cast_t(
                    al, loc,
                    ASRUtils::EXPR(ASR::make_Var_t(al, loc, end_iostat_sym)),
                    ASR::cast_kindType::IntegerToInteger, dtio_iostat_type, nullptr, nullptr));
                tmp_vec.push_back(ASR::make_Assignment_t(
                    al, loc,
                    ASRUtils::EXPR(ASR::make_Var_t(al, loc, dtio_iostat_sym)),
                    cast_out, nullptr, false, false, false, false));
            }
        };
        if (is_multi_unformatted_dtio) {
            ASRUtils::ExprStmtDuplicator dup(al);
            auto dup_or_null = [&](ASR::expr_t* e) -> ASR::expr_t* {
                return e ? dup.duplicate_expr(e) : nullptr;
            };
            int default_int_kind = compiler_options.po.default_integer_kind;
            ASR::ttype_t* default_int_type = ASRUtils::TYPE(
                ASR::make_Integer_t(al, loc, default_int_kind));
            ASR::ttype_t* cmp_type = ASRUtils::TYPE(
                ASR::make_Logical_t(al, loc, default_int_kind));

            // Initialize the shared DTIO iostat variable to 0 so subsequent
            // items can short-circuit cleanly on any error or end-of-file.
            tmp_vec.push_back(ASR::make_Assignment_t(
                al, loc, dup.duplicate_expr(dtio_tmp_iostat),
                ASRUtils::make_IntegerConstant_util(al, loc, 0, default_int_type),
                nullptr, false, false, false, false));

            bool has_integer_unit = a_nml == nullptr && a_unit != nullptr
                && ASRUtils::is_integer(*ASRUtils::type_get_past_allocatable_pointer(
                    ASRUtils::expr_type(a_unit)));
            if (has_integer_unit) {
                if (_type == AST::decl_stmtType::Read) {
                    tmp_vec.push_back(make_dtio_unformatted_read_begin_call(
                        make_dtio_i32_unit(), loc));
                } else {
                    tmp_vec.push_back(make_dtio_unformatted_write_begin_call(
                        make_dtio_i32_unit(), loc));
                }
            }

            // Non-DTIO unformatted FileWrite/FileRead nodes require integer(4)
            // iostat. Only pass an iostat variable to non-DTIO transfers when
            // the user requested status handling (iostat=/end=/err=/eor=);
            // otherwise pass nullptr so runtime errors and EOF abort instead
            // of being silently swallowed. Reuse dtio_tmp_iostat when
            // default_integer_kind == 4; otherwise bridge through an integer(4)
            // temporary.
            bool capture_non_dtio_iostat = iostat_explicit || has_read_labels
                || has_write_err_label;
            ASR::symbol_t* non_dtio_i32_iostat_sym = nullptr;
            if (capture_non_dtio_iostat && default_int_kind != 4) {
                for (size_t vi = 0; vi < multi_unformatted_overloads.size(); vi++) {
                    if (multi_unformatted_overloads[vi] == nullptr) {
                        ASR::ttype_t* i32_type = ASRUtils::TYPE(
                            ASR::make_Integer_t(al, loc, 4));
                        std::string name = current_scope->get_unique_name(
                            "__lfortran_unfmt_iostat");
                        non_dtio_i32_iostat_sym =
                            declare_status_variable(name, i32_type);
                        break;
                    }
                }
            }

            size_t vi = 0;
            bool is_first_group = true;
            while (vi < a_values_vec.size()) {
                int64_t stmt_label = is_first_group ? m_label : 0;
                ASR::expr_t* item_pos = is_first_group ? a_pos : nullptr;
                ASR::expr_t* item_rec = is_first_group ? a_rec : nullptr;
                Vec<ASR::stmt_t*> group_stmts;
                group_stmts.reserve(al, 2);

                if (multi_unformatted_overloads[vi] != nullptr) {
                    ASR::stmt_t* item_stmt = nullptr;
                    if (_type == AST::decl_stmtType::Write) {
                        item_stmt = ASRUtils::STMT(ASR::make_FileWrite_t(
                            al, loc, stmt_label, dup_or_null(a_unit),
                            dup_or_null(a_iomsg), dup_or_null(a_iostat),
                            dup_or_null(a_id), nullptr, 0,
                            dup_or_null(a_separator), dup_or_null(a_end),
                            multi_unformatted_overloads[vi], false, nullptr,
                            item_rec, item_pos, dup_or_null(a_asynchronous),
                            dup_or_null(a_decimal), dup_or_null(a_delim)));
                    } else {
                        item_stmt = ASRUtils::STMT(ASR::make_FileRead_t(
                            al, loc, stmt_label, dup_or_null(a_unit),
                            nullptr, dup_or_null(a_iomsg), dup_or_null(a_iostat),
                            dup_or_null(a_advance), dup_or_null(a_size),
                            dup_or_null(a_id), item_pos, nullptr, 0,
                            multi_unformatted_overloads[vi],
                            false, nullptr, item_rec, dup_or_null(a_pad),
                            dup_or_null(a_decimal)));
                    }
                    group_stmts.push_back(al, item_stmt);
                    vi++;
                } else {
                    // Coalesce consecutive non-DTIO items into one unformatted
                    // transfer within the shared parent record frame.
                    Vec<ASR::expr_t*> non_dtio_vals;
                    non_dtio_vals.reserve(al, 1);
                    while (vi < a_values_vec.size() &&
                            multi_unformatted_overloads[vi] == nullptr) {
                        non_dtio_vals.push_back(al, a_values_vec[vi]);
                        vi++;
                    }
                    ASR::expr_t* non_dtio_iostat = nullptr;
                    if (capture_non_dtio_iostat) {
                        non_dtio_iostat = non_dtio_i32_iostat_sym != nullptr
                            ? ASRUtils::EXPR(ASR::make_Var_t(al, loc, non_dtio_i32_iostat_sym))
                            : dup.duplicate_expr(dtio_tmp_iostat);
                    }
                    ASR::stmt_t* item_stmt = nullptr;
                    if (_type == AST::decl_stmtType::Write) {
                        item_stmt = ASRUtils::STMT(ASR::make_FileWrite_t(
                            al, loc, stmt_label, dup_or_null(a_unit),
                            dup_or_null(a_iomsg), non_dtio_iostat,
                            dup_or_null(a_id), non_dtio_vals.p, non_dtio_vals.size(),
                            dup_or_null(a_separator), dup_or_null(a_end),
                            nullptr, false, nullptr,
                            item_rec, item_pos, dup_or_null(a_asynchronous),
                            dup_or_null(a_decimal), dup_or_null(a_delim)));
                    } else {
                        item_stmt = ASRUtils::STMT(ASR::make_FileRead_t(
                            al, loc, stmt_label, dup_or_null(a_unit),
                            nullptr, dup_or_null(a_iomsg), non_dtio_iostat,
                            dup_or_null(a_advance), dup_or_null(a_size),
                            dup_or_null(a_id), item_pos, non_dtio_vals.p,
                            non_dtio_vals.size(), nullptr,
                            false, nullptr, item_rec, dup_or_null(a_pad),
                            dup_or_null(a_decimal)));
                    }
                    group_stmts.push_back(al, item_stmt);
                    if (non_dtio_i32_iostat_sym != nullptr) {
                        ASR::expr_t* cast_rhs = ASRUtils::EXPR(ASR::make_Cast_t(
                            al, loc,
                            ASRUtils::EXPR(ASR::make_Var_t(al, loc, non_dtio_i32_iostat_sym)),
                            ASR::cast_kindType::IntegerToInteger,
                            default_int_type, nullptr, nullptr));
                        group_stmts.push_back(al, ASRUtils::STMT(ASR::make_Assignment_t(
                            al, loc, dup.duplicate_expr(dtio_tmp_iostat), cast_rhs,
                            nullptr, false, false, false, false)));
                    }
                }

                if (is_first_group) {
                    for (size_t gi = 0; gi < group_stmts.size(); gi++) {
                        tmp_vec.push_back((ASR::asr_t*)group_stmts[gi]);
                    }
                    is_first_group = false;
                } else {
                    ASR::expr_t* zero = ASRUtils::make_IntegerConstant_util(
                        al, loc, 0, default_int_type);
                    ASR::expr_t* ok_test = ASRUtils::EXPR(ASR::make_IntegerCompare_t(
                        al, loc, dup.duplicate_expr(dtio_tmp_iostat),
                        ASR::cmpopType::Eq, zero, cmp_type, nullptr));
                    tmp_vec.push_back(ASR::make_If_t(
                        al, loc, nullptr, ok_test,
                        group_stmts.p, group_stmts.size(), nullptr, 0));
                }
            }

            if (has_integer_unit) {
                if (_type == AST::decl_stmtType::Read) {
                    emit_dtio_unformatted_read_end(iostat_explicit || has_read_labels);
                } else {
                    ASR::expr_t* write_end_iostat = ASRUtils::EXPR(ASR::make_Var_t(
                        al, loc, ASR::down_cast<ASR::Var_t>(dtio_tmp_iostat)->m_v));
                    if (default_int_kind != 4) {
                        ASR::ttype_t* i32_type = ASRUtils::TYPE(
                            ASR::make_Integer_t(al, loc, 4));
                        write_end_iostat = ASRUtils::EXPR(ASR::make_Cast_t(
                            al, loc, write_end_iostat,
                            ASR::cast_kindType::IntegerToInteger,
                            i32_type, nullptr, nullptr));
                    }
                    tmp_vec.push_back(make_dtio_unformatted_write_end_call(
                        make_dtio_i32_unit(), write_end_iostat, loc));
                }
            }

            if (dtio_iostat_copyback) {
                tmp_vec.push_back((ASR::asr_t*)make_dtio_iostat_copyback());
            }
            if (has_read_labels) {
                emit_read_end_err_label_jumps(end_label, err_label, eor_label,
                    iostat_explicit ? a_iostat : dtio_tmp_iostat, loc, tmp_vec);
            }
            if (has_write_err_label) {
                emit_write_err_branch(iostat_explicit ? a_iostat : dtio_tmp_iostat);
            }
            for (ASR::stmt_t* s : post_stmts) {
                tmp_vec.push_back((ASR::asr_t*)s);
            }
            tmp_vec.insert(tmp_vec.end(), newline_for_advance.begin(), newline_for_advance.end());
            tmp = nullptr;
            return;
        }
        // A single character item written directly bypasses the
        // StringFormat, so the leading blank is then written by a statement
        // of its own.
        bool separate_leading_blank = false;
        // Don't use stringFormat with single character argument. An implied
        // do loop is a list of output items rather than a single character
        // value, even when all its items happen to be of character type, so
        // it is excluded here and wrapped in a StringFormat below.
        if (!a_fmt
            && _type == AST::decl_stmtType::Write
            && a_values_vec.size() == 1
            && !ASR::is_a<ASR::ImpliedDoLoop_t>(*a_values_vec[0])
            && ASR::is_a<ASR::String_t>(*ASRUtils::expr_type(a_values_vec[0]))){
            separate_leading_blank = list_directed_leading_blank;
            tmp = ASR::make_FileWrite_t(al, loc, m_label, a_unit,
            a_iomsg, a_iostat, a_id, a_values_vec.p,
            a_values_vec.size(), a_separator, a_end, overloaded_stmt, formatted, a_nml, a_rec, a_pos, a_asynchronous, a_decimal, a_delim);
        } else if ( _type == AST::decl_stmtType::Write ) { // If not the previous case, Wrap everything in stringFormat.
            if (formatted) {
                ASR::ttype_t *type = ASRUtils::TYPE(ASR::make_Allocatable_t(al, loc,
                    ASRUtils::TYPE(ASR::make_String_t(
                        al, loc, 1, nullptr,
                        ASR::string_length_kindType::DeferredLength,
                        ASR::string_physical_typeType::DescriptorString))));
                ASR::string_format_kindType kind = list_directed_leading_blank
                    ? ASR::string_format_kindType::FormatFortranLeadingBlank
                    : ASR::string_format_kindType::FormatFortran;
                ASR::expr_t* string_format = ASRUtils::EXPR(ASRUtils::make_StringFormat_t_util(al, a_fmt? a_fmt->base.loc : read_write_stmt.base.loc,
                    a_fmt_constant, a_values_vec.p, a_values_vec.size(), kind,
                    dtio_bindings.p, dtio_bindings.size(), dtio_unit, type, nullptr));
                a_values_vec.reserve(al, 1);
                a_values_vec.push_back(al, string_format);
            }
            tmp = ASR::make_FileWrite_t(al, loc, m_label, a_unit,
                a_iomsg, a_iostat, a_id,
                overloaded_stmt != nullptr ? nullptr : a_values_vec.p,
                overloaded_stmt != nullptr ? 0 : a_values_vec.size(),
                a_separator, a_end, overloaded_stmt, formatted, a_nml, a_rec, a_pos, a_asynchronous, a_decimal, a_delim);
        } else if( _type == AST::decl_stmtType::Read ) {
            if (formatted && a_fmt_constant) {
                // For READ, do not wrap values in StringFormat (which is for
                // output/WRITE). Instead, use the resolved format string as
                // m_fmt directly so that the read target variables are passed
                // as-is to the codegen, avoiding creation of temporaries.
                a_fmt = a_fmt_constant;
            }
            tmp = ASR::make_FileRead_t(al, loc, m_label, a_unit, a_fmt, a_iomsg,
               a_iostat, a_advance, a_size, a_id, a_pos,
               overloaded_stmt != nullptr ? nullptr : a_values_vec.p,
               overloaded_stmt != nullptr ? 0 : a_values_vec.size(),
               overloaded_stmt, formatted, a_nml, a_rec, a_pad, a_decimal);
        }

        if (separate_leading_blank) {
            ASR::asr_t* file_write_asr_t = construct_leading_space(loc);
            ASR::FileWrite_t* file_write = ASR::down_cast<ASR::FileWrite_t>(ASRUtils::STMT(file_write_asr_t));
            file_write->m_id = a_id;
            file_write->m_iomsg = a_iomsg;
            file_write->m_iostat = a_iostat;
            file_write->m_unit = a_unit;
            file_write->m_label = m_label;
            tmp_vec.push_back(file_write_asr_t);
        }
        if (dtio_internal_unit != nullptr) {
            tmp_vec.push_back(make_dtio_internal_read_call(
                ASRUtils::is_array(ASRUtils::expr_type(a_unit))
                    ? "dtio_internal_read_begin_array"
                    : "dtio_internal_read_begin_scalar",
                dtio_internal_unit, a_unit, loc));
        }
        bool is_unformatted_dtio_read = _type == AST::decl_stmtType::Read
            && overloaded_stmt != nullptr && !formatted
            && a_nml == nullptr && a_unit != nullptr
            && ASRUtils::is_integer(*ASRUtils::type_get_past_allocatable_pointer(
                ASRUtils::expr_type(a_unit)));
        bool is_list_directed_dtio_read = _type == AST::decl_stmtType::Read
            && overloaded_stmt != nullptr && formatted
            && a_fmt == nullptr && a_nml == nullptr;
        if (is_list_directed_dtio_read) {
            ASR::ttype_t* i32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
            ASR::expr_t* skip_unit = nullptr;
            if (dtio_internal_unit != nullptr) {
                skip_unit = ASRUtils::EXPR(ASR::make_Var_t(
                    al, loc, ASR::down_cast<ASR::Var_t>(dtio_internal_unit)->m_v));
            } else if (dtio_hoisted_unit_sym != nullptr) {
                skip_unit = ASRUtils::EXPR(ASR::make_Var_t(al, loc, dtio_hoisted_unit_sym));
            } else if (a_unit != nullptr) {
                if (ASR::is_a<ASR::Var_t>(*a_unit)) {
                    skip_unit = ASRUtils::EXPR(ASR::make_Var_t(
                        al, loc, ASR::down_cast<ASR::Var_t>(a_unit)->m_v));
                } else if (ASR::is_a<ASR::IntegerConstant_t>(*a_unit)) {
                    ASR::IntegerConstant_t* ic = ASR::down_cast<ASR::IntegerConstant_t>(a_unit);
                    skip_unit = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                        al, loc, ic->m_n, ic->m_type));
                } else {
                    skip_unit = a_unit;
                }
            } else {
                skip_unit = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 5, i32_type));
            }
            if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(skip_unit)) != 4) {
                skip_unit = ASRUtils::EXPR(ASR::make_Cast_t(
                    al, loc, skip_unit, ASR::cast_kindType::IntegerToInteger, i32_type, nullptr, nullptr));
            }
            std::string skip_iostat_name =
                current_scope->get_unique_name("__lfortran_dtio_skip_iostat");
            ASR::symbol_t* skip_iostat_sym = declare_implicit_variable2(
                loc, skip_iostat_name, ASRUtils::intent_local, i32_type);
            ASR::expr_t* skip_iostat = ASRUtils::EXPR(
                ASR::make_Var_t(al, loc, skip_iostat_sym));
            int64_t report_flags = ((iostat_explicit || end_label != -1) ? 1 : 0)
                | ((iostat_explicit || err_label != -1) ? 2 : 0);
            ASR::expr_t* report_flags_arg = ASRUtils::EXPR(
                ASR::make_IntegerConstant_t(al, loc, report_flags, i32_type));
            tmp_vec.push_back(make_dtio_list_directed_skip_blanks_call(
                skip_unit, skip_iostat, report_flags_arg, loc));
            ASR::expr_t* zero = ASRUtils::EXPR(
                ASR::make_IntegerConstant_t(al, loc, 0, i32_type));
            ASR::ttype_t* cmp_type = ASRUtils::TYPE(ASR::make_Logical_t(
                al, loc, compiler_options.po.default_integer_kind));
            ASR::expr_t* ok_test = ASRUtils::EXPR(ASR::make_IntegerCompare_t(
                al, loc, skip_iostat, ASR::cmpopType::Eq, zero, cmp_type, nullptr));
            Vec<ASR::stmt_t*> then_body;
            then_body.reserve(al, dtio_iostat_copyback ? 2 : 1);
            then_body.push_back(al, ASRUtils::STMT(tmp));
            if (dtio_iostat_copyback) {
                then_body.push_back(al, make_dtio_iostat_copyback());
            }
            Vec<ASR::stmt_t*> else_body;
            else_body.reserve(al, 1);
            if (report_flags != 0 && a_iostat != nullptr) {
                ASRUtils::ExprStmtDuplicator dup(al);
                ASR::expr_t* lhs = dup.duplicate_expr(a_iostat);
                ASR::expr_t* rhs = ASRUtils::EXPR(ASR::make_Var_t(al, loc, skip_iostat_sym));
                ASR::ttype_t* iostat_type = ASRUtils::type_get_past_pointer(
                    ASRUtils::expr_type(a_iostat));
                if (ASRUtils::extract_kind_from_ttype_t(iostat_type) != 4) {
                    rhs = ASRUtils::EXPR(ASR::make_Cast_t(
                        al, loc, rhs, ASR::cast_kindType::IntegerToInteger, iostat_type, nullptr, nullptr));
                }
                else_body.push_back(al, ASRUtils::STMT(ASR::make_Assignment_t(
                    al, loc, lhs, rhs, nullptr, false, false, false, false)));
            }
            tmp_vec.push_back(ASR::make_If_t(al, loc, nullptr, ok_test,
                then_body.p, then_body.size(),
                else_body.size() > 0 ? else_body.p : nullptr, else_body.size()));
        } else if (is_unformatted_dtio_read) {
            tmp_vec.push_back(make_dtio_unformatted_read_begin_call(
                make_dtio_i32_unit(), loc));
            tmp_vec.push_back(tmp);
            emit_dtio_unformatted_read_end(iostat_explicit || has_read_labels);
            if (dtio_iostat_copyback) {
                tmp_vec.push_back((ASR::asr_t*)make_dtio_iostat_copyback());
            }
        } else {
            tmp_vec.push_back(tmp);
            if (dtio_iostat_copyback) {
                tmp_vec.push_back((ASR::asr_t*)make_dtio_iostat_copyback());
            }
        }
        if (dtio_internal_unit != nullptr) {
            tmp_vec.push_back(make_dtio_internal_read_call("dtio_internal_read_end",
                dtio_internal_unit, nullptr, loc));
        }
        if (has_read_labels) {
            emit_read_label_branches(tmp, end_label, err_label, eor_label,
                a_iostat, inserted_iostat, loc, tmp_vec);
        }
        for (ASR::stmt_t* s : post_stmts) {
            tmp_vec.push_back((ASR::asr_t*)s);
        }
        if (has_write_err_label) {
            // The jump comes after the statement that copies the status to
            // IOSTAT=. A defined output procedure returns its status in its
            // own variable when the WRITE has no IOSTAT=.
            emit_write_err_branch(
                overloaded_stmt != nullptr && !iostat_explicit
                    ? dtio_tmp_iostat : a_iostat);
        }
        tmp_vec.insert(tmp_vec.end(), newline_for_advance.begin(), newline_for_advance.end());
        tmp = nullptr;
    }

    void visit_Write(const AST::Write_t& x) {
        create_read_write_ASR_node(x.base, x.class_type);
    }

    void visit_Read(const AST::Read_t& x) {
        create_read_write_ASR_node(x.base, x.class_type);
    }

    template <typename T>
    void fill_args_for_rewind_inquire_flush(const T& x, const size_t max_args,
        std::vector<ASR::expr_t*>& args, const size_t args_size,
        std::map<std::string, size_t>& argname2idx, std::string& stmt_name) {
        if( x.n_args + x.n_kwargs > max_args ) {
            diag.add(Diagnostic(
                "Incorrect number of arguments passed to " + stmt_name + "."
                " It accepts a total of 3 arguments namely unit, iostat and err.",
                Level::Error, Stage::Semantic, {
                    Label("",{x.base.base.loc})
                }));
            throw SemanticAbort();
        }

        for( size_t i = 0; i < args_size; i++ ) {
            args.push_back(nullptr);
        }
        for( size_t i = 0; i < x.n_args; i++ ) {
            visit_expr(*x.m_args[i]);
            args[i] = ASRUtils::EXPR(tmp);
        }

        for( size_t i = 0; i < x.n_kwargs; i++ ) {
            if( x.m_kwargs[i].m_value ) {
                std::string m_arg_str = to_lower(std::string(x.m_kwargs[i].m_arg));
                if (argname2idx.find(m_arg_str) == argname2idx.end()) {
                    diag.add(diag::Diagnostic("Invalid argument `" + m_arg_str + "` supplied",
                        diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {x.base.base.loc})}));
                    throw SemanticAbort();
                } else if (args[argname2idx[m_arg_str]]) {
                    diag.add(Diagnostic(
                        m_arg_str + " has already been specified.",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                visit_expr(*x.m_kwargs[i].m_value);
                args[argname2idx[m_arg_str]] = ASRUtils::EXPR(tmp);
            }
        }
    }

    void visit_Rewind(const AST::Rewind_t& x) {
        mark_IO_side_effect();
        std::map<std::string, size_t> argname2idx = {{"unit", 0}, {"iostat", 1}, {"err", 2 }, {"iomsg", 3}};
        std::vector<ASR::expr_t*> args;
        std::string node_name = "Rewind";
        fill_args_for_rewind_inquire_flush(x, 4, args, 4, argname2idx, node_name);
        ASR::expr_t *unit = args[0], *iostat = args[1], *err = args[2], *iomsg = args[3];
        check_io_specifier_is_variable(iostat, "iostat");
        check_io_specifier_is_variable(iomsg, "iomsg");
        ASR::expr_t *orig_iostat = prepare_i32_iostat_temp(x.base.base.loc, iostat);
        tmp = ASR::make_FileRewind_t(al, x.base.base.loc, x.m_label, unit, iostat, err, iomsg);
        if (orig_iostat) {
            tmp_vec.push_back(tmp);
            emit_i32_iostat_copyback(x.base.base.loc, orig_iostat, iostat, tmp_vec);
            tmp = nullptr;
        }
    }

    void visit_Endfile(const AST::Endfile_t& x) {
        mark_IO_side_effect();
        std::map<std::string, size_t> argname2idx = {{"unit", 0}, {"iostat", 1}, {"iomsg", 2}, {"err", 3}};
        std::vector<ASR::expr_t*> args;
        std::string node_name = "Endfile";
        fill_args_for_rewind_inquire_flush(x, 4, args, 4, argname2idx, node_name);
        ASR::expr_t *unit = args[0], *iostat = args[1], *iomsg  = args[2], *err = args[3];
        check_io_specifier_is_variable(iostat, "iostat");
        check_io_specifier_is_variable(iomsg, "iomsg");
        ASR::expr_t *orig_iostat = prepare_i32_iostat_temp(x.base.base.loc, iostat);
        tmp = ASR::make_FileEndfile_t(al, x.base.base.loc, x.m_label, unit, iostat, iomsg, err);
        if (orig_iostat) {
            tmp_vec.push_back(tmp);
            emit_i32_iostat_copyback(x.base.base.loc, orig_iostat, iostat, tmp_vec);
            tmp = nullptr;
        }
    }

    void visit_Instantiate(const AST::Instantiate_t &x) {
        // Substitutions are recorded only after the whole instantiation succeeds.
        // With --continue-compilation, a failed declaration can leave some symbols
        // behind, but its bodies must not be built with missing substitutions.
        auto type_subs_it = instantiate_types.find(x.base.base.loc.first);
        auto symbol_subs_it = instantiate_symbols.find(x.base.base.loc.first);
        if (type_subs_it == instantiate_types.end()
                || symbol_subs_it == instantiate_symbols.end()) {
            return;
        }

        ASR::symbol_t *sym = current_scope->resolve_symbol(to_lower(x.m_name));
        if (sym == nullptr) {
            return;
        }
        ASR::symbol_t *template_sym = ASRUtils::symbol_get_past_external(sym);
        if (!ASR::is_a<ASR::Template_t>(*template_sym)) {
            return;
        }
        ASR::Template_t* temp = ASR::down_cast<ASR::Template_t>(template_sym);

        std::map<std::string, std::pair<ASR::ttype_t*, ASR::symbol_t*>> type_subs = type_subs_it->second;
        std::map<std::string, ASR::symbol_t*> symbol_subs = symbol_subs_it->second;
        std::vector<std::pair<ASR::symbol_t*, ASR::symbol_t*>> symbols;

        if (x.n_symbols == 0) {
            for (auto const &sym_pair: temp->m_symtab->get_scope()) {
                ASR::symbol_t *s = sym_pair.second;
                std::string s_name = ASRUtils::symbol_name(s);
                // A derived type is instantiated under its own name too, and
                // the bodies of its type-bound procedures are instantiated
                // with it, as are the procedures that the declaration of a
                // named constant calls.
                if (((ASR::is_a<ASR::Function_t>(*s) || ASR::is_a<ASR::Struct_t>(*s))
                            && !ASRUtils::is_template_arg(sym, s_name))
                        || is_template_named_constant(s, template_sym)) {
                    ASR::symbol_t *new_s = current_scope->resolve_symbol(s_name);
                    if (new_s == nullptr) {
                        continue;
                    }
                    symbols.push_back({new_s, s});
                }
            }
        } else {
            for (size_t i = 0; i < x.n_symbols; i++){
                std::string remote_sym, local_sym, spec;
                if (instantiation_generic_spec(x.m_symbols[i], remote_sym,
                        local_sym, spec)) {
                    // The specific procedures of a generic spec are recorded
                    // in the substitutions by their names in the template.
                    // A deferred procedure is replaced by its actual argument,
                    // which has no body to instantiate.
                    ASR::CustomOperator_t *op = ASR::down_cast<ASR::CustomOperator_t>(
                        temp->m_symtab->get_symbol(remote_sym));
                    for (size_t j = 0; j < op->n_procs; j++) {
                        ASR::symbol_t *s = op->m_procs[j];
                        std::string s_name = ASRUtils::symbol_name(s);
                        if (ASRUtils::is_template_arg(template_sym, s_name)) {
                            continue;
                        }
                        symbols.push_back({symbol_subs[s_name], s});
                    }
                    continue;
                }
                AST::UseSymbol_t* use_symbol = AST::down_cast<AST::UseSymbol_t>(x.m_symbols[i]);
                ASR::symbol_t *s = temp->m_symtab->get_symbol(to_lower(use_symbol->m_remote_sym));
                std::string new_s_name = to_lower(use_symbol->m_remote_sym);
                if (use_symbol->m_local_rename) {
                    new_s_name = to_lower(use_symbol->m_local_rename);
                }
                ASR::symbol_t *new_s = current_scope->resolve_symbol(new_s_name);
                if (s == nullptr || new_s == nullptr) {
                    continue;
                }
                symbols.push_back({new_s, s});
            }
        }
        queue_body_instantiation(type_subs, symbol_subs, symbols);
    }

    void visit_Inquire(const AST::Inquire_t& x) {
        mark_IO_side_effect();
        for (size_t i = 0; i < x.n_kwargs; i++) {
            const auto &kw = x.m_kwargs[i];
            // Parentheses turn a variable into an expression, but ASR drops them.
            if (to_lower(kw.m_arg) == "delim" && kw.m_value
                    && AST::is_a<AST::Parenthesis_t>(*kw.m_value)) {
                diag.add(Diagnostic("delim in inquire must be a definable variable",
                    Level::Error, Stage::Semantic, {
                        Label("", {kw.m_value->base.loc})
                    }));
                throw SemanticAbort();
            }
        }
        std::map<std::string, size_t> argname2idx = {
            {"unit", 0}, {"file", 1}, {"iostat", 2}, {"err", 3},
            {"exist", 4}, {"opened", 5}, {"number", 6}, {"named", 7},
            {"name", 8}, {"access", 9}, {"sequential", 10}, {"direct", 11},
            {"form", 12}, {"formatted", 13}, {"unformatted", 14}, {"recl", 15},
            {"nextrec", 16}, {"blank", 17}, {"position", 18}, {"action", 19},
            {"read", 20}, {"write", 21}, {"readwrite", 22}, {"delim", 23},
            {"pad", 24}, {"flen", 25}, {"blocksize", 26}, {"convert", 27},
            {"carriagecontrol", 28}, {"size", 29}, {"pos", 30}, {"decimal", 31},
            {"iolength", 32}, {"sign", 33}, {"encoding", 34},
            {"stream", 35}, {"iomsg", 36}, {"round", 37}, {"pending", 38}, {"asynchronous", 39}};
        std::vector<ASR::expr_t*> args;
        Vec<ASR::expr_t*> iolength_args; iolength_args.reserve(al, 0);
        std::string node_name = "Inquire";
        fill_args_for_rewind_inquire_flush(x, 39, args, 40, argname2idx, node_name);
        ASR::expr_t *unit = args[0], *file = args[1], *iostat = args[2], *err = args[3];
        ASR::expr_t *exist = args[4], *opened = args[5], *number = args[6], *named = args[7];
        ASR::expr_t *name = args[8], *access = args[9], *sequential = args[10], *direct = args[11];
        ASR::expr_t *form = args[12], *formatted = args[13], *unformatted = args[14], *recl = args[15];
        ASR::expr_t *nextrec = args[16], *blank = args[17], *position = args[18], *action = args[19];
        ASR::expr_t *read = args[20], *write = args[21], *readwrite = args[22], *delim = args[23];
        ASR::expr_t *pad = args[24], *flen = args[25], *blocksize = args[26], *convert = args[27];
        ASR::expr_t *carriagecontrol = args[28], *size = args[29], *pos = args[30], *decimal = args[31];
        ASR::expr_t *iolength = args[32], *sign=args[33], *encoding=args[34];
        ASR::expr_t *stream = args[35], *iomsg = args[36], *round = args[37];
        ASR::expr_t *pending = args[38], *asynchronous = args[39];
        if (delim) {
            ASR::ttype_t *type = ASRUtils::expr_type(delim);
            if (!ASRUtils::is_character(*type) || ASRUtils::is_array(type)
                    || ASRUtils::extract_kind_from_ttype_t(type) != 1) {
                diag.add(Diagnostic(
                    "delim in inquire must be a scalar character(kind=1) variable",
                    Level::Error, Stage::Semantic, {
                        Label("", {delim->base.loc})
                    }));
                throw SemanticAbort();
            }
            if (!is_expr_definable(delim)) {
                diag.add(Diagnostic("delim in inquire must be a definable variable",
                    Level::Error, Stage::Semantic, {
                        Label("", {delim->base.loc})
                    }));
                throw SemanticAbort();
            }
        }
        // Every specifier but UNIT=, FILE= and ERR= is a variable that the
        // statement defines (F2018 12.10.2); DELIM=, SIZE= and POS= are
        // checked separately.
        for (size_t i = 0; i < x.n_kwargs; i++) {
            std::string spec = to_lower(x.m_kwargs[i].m_arg);
            if (spec == "unit" || spec == "file" || spec == "err"
                    || spec == "delim" || spec == "size" || spec == "pos") {
                continue;
            }
            ASR::expr_t *arg = args[argname2idx[spec]];
            if (arg && !is_expr_definable(arg)) {
                diag.add(Diagnostic(spec + " in inquire must be a definable variable",
                    Level::Error, Stage::Semantic, {
                        Label("", {arg->base.loc})
                    }));
                throw SemanticAbort();
            }
        }
        bool is_iolength_present = iolength != nullptr;
        for( size_t i = 0; i < args.size() - 1; i++ ) {
            if( is_iolength_present && i!=32 && args[i] ) {
                diag.add(Diagnostic(
                    "No argument should be specified when iolength is already present.",
                    Level::Error, Stage::Semantic, {
                        Label("",{x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
        }

        if (x.n_values > 0) {
            if (!is_iolength_present) {
                diag.add(Diagnostic(
                    "iolength must be present when positional arguments are used.",
                    Level::Error, Stage::Semantic, {
                        Label("",{x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
            iolength_args.reserve(al, x.n_values);
            for (size_t i = 0; i < x.n_values; i++) {
                this->visit_expr(*x.m_values[i]);
                ASR::expr_t* expr = ASRUtils::EXPR(tmp);
                check_io_item_definable(expr, false);
                iolength_args.push_back(al, expr);
            }
        }

        // F2018 9.6.4.6: SIZE= and POS= are scalar integer variables.
        const auto check_inquire_integer_variable = [&](ASR::expr_t* arg, const char* name) {
            if (arg == nullptr) {
                return;
            }
            ASR::ttype_t *type = ASRUtils::expr_type(arg);
            if (!ASRUtils::is_integer(*type) || ASRUtils::is_array(type)
                    || !is_expr_definable(arg)) {
                diag.add(Diagnostic(
                    std::string(name) + " in inquire must be a scalar integer variable",
                    Level::Error, Stage::Semantic, {
                        Label("", {arg->base.loc})
                    }));
                throw SemanticAbort();
            }
        };
        check_inquire_integer_variable(size, "size");
        check_inquire_integer_variable(pos, "pos");

        // UNIT= is passed to the runtime as integer(4).
        if (unit && ASRUtils::is_integer(*ASRUtils::expr_type(unit)) &&
                ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(unit)) != 4) {
            ASR::ttype_t *int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc, 4));
            ImplicitCastRules::set_converted_value(al, x.base.base.loc, &unit,
                ASRUtils::expr_type(unit), int32_type, diag);
        }

        // SIZE= and POS= are queried as integer(8), while RECL=, NUMBER=,
        // IOSTAT=, and NEXTREC= are queried as integer(4); a variable of
        // another kind is assigned from a statement-local temporary.
        SymbolTable *int64_scope = nullptr;
        std::vector<std::pair<ASR::expr_t*, ASR::expr_t*>> int64_targets;
        auto query_as_int_kind = [&](ASR::expr_t *&arg, const char *temp_name, int target_kind) {
            if (!arg || !ASRUtils::is_integer(*ASRUtils::expr_type(arg)) ||
                    ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(arg)) == target_kind) {
                return;
            }
            if (!int64_scope) {
                int64_scope = al.make_new<SymbolTable>(current_scope);
            }
            ASR::ttype_t *target_type = ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc, target_kind));
            ASRUtils::ASRBuilder b(al, x.base.base.loc);
            ASR::expr_t *temp = b.Variable(int64_scope, temp_name,
                target_type, ASRUtils::intent_local);
            int64_targets.push_back({arg, temp});
            arg = temp;
        };
        query_as_int_kind(size, "__lfortran_inquire_size", 8);
        query_as_int_kind(pos, "__lfortran_inquire_pos", 8);
        query_as_int_kind(recl, "__lfortran_inquire_recl", 4);
        query_as_int_kind(number, "__lfortran_inquire_number", 4);
        query_as_int_kind(iostat, "__lfortran_inquire_iostat", 4);
        query_as_int_kind(nextrec, "__lfortran_inquire_nextrec", 4);

        tmp = ASR::make_FileInquire_t(al, x.base.base.loc, x.m_label,
                                  unit, file, iostat, err,
                                  exist, opened, number, named,
                                  name, access, sequential, direct,
                                  form, formatted, unformatted, recl,
                                  nextrec, blank, position, action,
                                  read, write, readwrite, delim,
                                  pad, flen, blocksize, convert,
                                  carriagecontrol, size, pos, iolength,
                                  iolength_args.p, iolength_args.n, decimal,
                                  sign, encoding, stream, iomsg, round,
                                  pending, asynchronous);
        if (int64_scope) {
            // The query and conversions share statement-local storage, including
            // when the containing region executes concurrently.
            Vec<ASR::stmt_t*> body;
            body.reserve(al, 1 + int64_targets.size());
            body.push_back(al, ASRUtils::STMT(tmp));
            for (auto &[target, temp] : int64_targets) {
                ASR::expr_t *value = temp;
                ImplicitCastRules::set_converted_value(al, x.base.base.loc, &value,
                    ASRUtils::expr_type(value),
                    ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(target)), diag);
                body.push_back(al, ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                    al, x.base.base.loc, target, value, nullptr, false, false)));
            }
            std::string name = current_scope->get_unique_name("__lfortran_inquire");
            ASR::symbol_t *block = ASR::down_cast<ASR::symbol_t>(
                ASR::make_Block_t(al, x.base.base.loc, int64_scope,
                    s2c(al, name), body.p, body.n));
            current_scope->add_symbol(name, block);
            tmp = ASR::make_BlockCall_t(al, x.base.base.loc, -1, block);
        }
    }

    void visit_Flush(const AST::Flush_t& x) {
        mark_IO_side_effect();
        std::map<std::string, size_t> argname2idx = {{"unit", 0}, {"err", 1}, {"iomsg", 2}, {"iostat", 3}};
        std::vector<ASR::expr_t*> args;
        std::string node_name = "Flush";
        fill_args_for_rewind_inquire_flush(x, 4, args, 4, argname2idx, node_name);
        if( !args[0] ) {
            diag.add(Diagnostic(
                "unit must be present in flush statement arguments",
                Level::Error, Stage::Semantic, {
                    Label("",{x.base.base.loc})
                }));
            throw SemanticAbort();
        }
        ASR::expr_t *unit = args[0], *err = args[1], *iomsg = args[2], *iostat = args[3];
        check_io_specifier_is_variable(iostat, "iostat");
        check_io_specifier_is_variable(iomsg, "iomsg");
        ASR::expr_t *orig_iostat = prepare_i32_iostat_temp(x.base.base.loc, iostat);
        tmp = ASR::make_Flush_t(al, x.base.base.loc, x.m_label, unit, err, iomsg, iostat, false);
        if (orig_iostat) {
            tmp_vec.push_back(tmp);
            emit_i32_iostat_copyback(x.base.base.loc, orig_iostat, iostat, tmp_vec);
            tmp = nullptr;
        }
    }

    // F2018 R1035 and R1036: a bound of a pointer bounds-spec or
    // bounds-remapping-list is a scalar integer expression.
    void check_pointer_bound(ASR::expr_t* bound) {
        ASR::ttype_t* bound_type = ASRUtils::expr_type(bound);
        if (ASRUtils::is_array(bound_type)) {
            diag.add(Diagnostic(
                "a bound in a pointer bounds specification or remapping list "
                "must be scalar",
                Level::Error, Stage::Semantic, {
                    Label("", {bound->base.loc})}));
            throw SemanticAbort();
        }
        if (!ASRUtils::is_integer(*bound_type)) {
            diag.add(Diagnostic(
                "a bound in a pointer bounds specification or remapping list "
                "must be of type integer, found " +
                ASRUtils::type_to_str_with_kind(bound_type, bound),
                Level::Error, Stage::Semantic, {
                    Label("", {bound->base.loc})}));
            throw SemanticAbort();
        }
        // F2018 C7109: a BOZ literal constant is typeless and can appear
        // only in a DATA statement or as an intrinsic argument.
        if (is_boz_constant(bound)) {
            diag.add(Diagnostic(
                "a bound in a pointer bounds specification or remapping list "
                "must be of type integer, found a BOZ literal constant",
                Level::Error, Stage::Semantic, {
                    Label("", {bound->base.loc})}));
            throw SemanticAbort();
        }
    }

    /*
        A pointer assignment `p(lb:) => a` (bounds-spec) or `p(lb:ub) => a`
        (bounds-remapping-list) gives the pointer the bounds in `target`.
        Every lower bound is required, and either all or none of the upper
        bounds; no stride is allowed, and none is recorded. With a
        bounds-spec, the upper bounds are left absent: the extents of the
        pointer are those of the data target, so they follow from it, and
        the backend evaluates the data target and each lower bound once.
        The data target of a bounds-remapping-list is not `null()` and has
        rank one or is simply contiguous. A bounds-spec with the data target
        `null()` disassociates the pointer, so `target` is replaced by the
        pointer itself. Returns the form of the bounds.
    */
    ASR::pointer_bounds_formType set_pointer_assignment_bounds(
            const AST::Associate_t& x, ASR::expr_t*& target_expr,
            ASR::expr_t* value) {
        ASR::ArraySection_t* target = ASR::down_cast<ASR::ArraySection_t>(target_expr);
        LCOMPILERS_ASSERT(AST::is_a<AST::FuncCallOrArray_t>(*x.m_target));
        AST::FuncCallOrArray_t* ast_target =
            AST::down_cast<AST::FuncCallOrArray_t>(x.m_target);
        LCOMPILERS_ASSERT(ast_target->n_args == target->n_args);
        size_t n_upper_bounds = 0;
        for (size_t i = 0; i < ast_target->n_args; i++) {
            if (ast_target->m_args[i].m_start == nullptr) {
                diag.add(Diagnostic(
                    "every lower bound must be present in a pointer bounds "
                    "specification or remapping list",
                    Level::Error, Stage::Semantic, {
                        Label("", {x.m_target->base.loc})}));
                throw SemanticAbort();
            }
            // F2018 R1035 and R1036. The parser gives a triplet without a
            // stride the stride 1, located at the whole triplet.
            AST::expr_t* step = ast_target->m_args[i].m_step;
            if (step != nullptr && (step->base.loc.first != ast_target->m_args[i].loc.first ||
                    step->base.loc.last != ast_target->m_args[i].loc.last)) {
                diag.add(Diagnostic(
                    "a stride cannot appear in a pointer bounds specification "
                    "or remapping list",
                    Level::Error, Stage::Semantic, {
                        Label("", {x.m_target->base.loc})}));
                throw SemanticAbort();
            }
            check_pointer_bound(target->m_args[i].m_left);
            if (ast_target->m_args[i].m_end != nullptr) {
                check_pointer_bound(target->m_args[i].m_right);
                n_upper_bounds++;
            }
            target->m_args[i].m_step = nullptr;
        }
        if (ASR::is_a<ASR::PointerNullConstant_t>(*value)) {
            // F2018 10.2.2.3, paragraphs 2 and 9
            if (n_upper_bounds == target->n_args) {
                diag.add(Diagnostic(
                    "the data target of a pointer bounds remapping list "
                    "cannot be null()",
                    Level::Error, Stage::Semantic, {
                        Label("", {value->base.loc})}));
                throw SemanticAbort();
            }
            if (n_upper_bounds == 0) {
                target_expr = target->m_v;
                return ASR::pointer_bounds_formType::NoPointerBounds;
            }
        }
        if (n_upper_bounds == target->n_args) {
            // F2018 10.2.2.3, paragraph 9
            if (ASRUtils::extract_n_dims_from_ttype(ASRUtils::expr_type(value)) != 1 &&
                    !ASRUtils::is_simply_contiguous(value)) {
                diag.add(Diagnostic(
                    "the data target of a pointer bounds remapping list must "
                    "have rank one or be simply contiguous",
                    Level::Error, Stage::Semantic, {
                        Label("", {value->base.loc})}));
                throw SemanticAbort();
            }
            return ASR::pointer_bounds_formType::PointerBoundsRemapping;
        }
        if (n_upper_bounds != 0) {
            diag.add(Diagnostic(
                "either all or none of the upper bounds must be present in a "
                "pointer bounds remapping list",
                Level::Error, Stage::Semantic, {
                    Label("", {x.m_target->base.loc})}));
            throw SemanticAbort();
        }
        if (static_cast<size_t>(ASRUtils::extract_n_dims_from_ttype(
                ASRUtils::expr_type(value))) != target->n_args) {
            diag.add(Diagnostic(
                "the rank of the pointer and of the data target must agree "
                "in a pointer bounds specification",
                Level::Error, Stage::Semantic, {
                    Label("", {x.base.base.loc})}));
            throw SemanticAbort();
        }
        for (size_t i = 0; i < target->n_args; i++) {
            target->m_args[i].m_right = nullptr;
        }
        return ASR::pointer_bounds_formType::PointerBoundsSpec;
    }

    void visit_Associate(const AST::Associate_t& x) {
        if (AST::is_a<AST::FuncCallOrArray_t>(*x.m_target)) {
            pointer_bounds_args =
                AST::down_cast<AST::FuncCallOrArray_t>(x.m_target)->m_args;
        }
        this->visit_expr(*(x.m_target));
        pointer_bounds_args = nullptr;
        ASR::expr_t* target = ASRUtils::EXPR(tmp);
        bool is_invalid = check_assignment_to_constant_variable(
            extract_assignment_base_symbol(target), x.base.base.loc);
        if (!is_invalid) {
            check_association_definable(target, /*pointer_association=*/true);
            check_intent_in_pointer_or_alloc_target(target, "pointer-assign to");
            if (is_associate_name_var(target)) {
                diag.add(Diagnostic(
                    "an associate name does not have the pointer attribute",
                    Level::Error, Stage::Semantic, {
                        Label("", {target->base.loc})
                    }));
                throw SemanticAbort();
            }
        }
        ASR::ttype_t* target_type = ASRUtils::expr_type(target);
        {
            NullContextScope null_ctx(*this, target_type, target);
            tmp = nullptr;
            // The name of a specific intrinsic function as the target of
            // a procedure pointer needs no INTRINSIC attribute
            if (ASR::is_a<ASR::FunctionType_t>(
                        *ASRUtils::type_get_past_pointer(target_type))
                    && AST::is_a<AST::Name_t>(*x.m_value)
                    && AST::down_cast<AST::Name_t>(x.m_value)->n_member == 0) {
                std::string name = to_lower(
                    AST::down_cast<AST::Name_t>(x.m_value)->m_id);
                if (!current_scope->resolve_symbol(name)) {
                    ASR::symbol_t* wrapper = specific_intrinsic_wrapper(
                        x.m_value->base.loc, name);
                    if (wrapper) {
                        tmp = ASR::make_Var_t(al, x.m_value->base.loc, wrapper);
                    }
                }
            }
            if (!tmp) {
                this->visit_expr(*(x.m_value));
            }
        }
        ASR::expr_t* value = ASRUtils::EXPR(tmp);
        // Inside a `select rank (arr)` block the selector keeps its assumed-rank
        // type, but the rank is fixed by the enclosing `rank (N)` case. Cast it
        // to a rank N descriptor, otherwise the pointer would be associated with
        // an assumed-rank array of unknown rank and the bounds would be lost.
        if (ASR::is_a<ASR::Var_t>(*value) &&
                ASRUtils::is_assumed_rank_array(ASRUtils::expr_type(value))) {
            std::string value_name = ASRUtils::symbol_name(
                ASR::down_cast<ASR::Var_t>(value)->m_v);
            auto it = assumed_rank_arrays.find(value_name);
            if (it != assumed_rank_arrays.end() && it->second > 0) {
                ASR::ttype_t* elem_type = ASRUtils::extract_type(
                    ASRUtils::expr_type(value));
                ASR::ttype_t* desc_type = ASRUtils::create_array_type_with_empty_dims(
                    al, it->second, elem_type);
                value = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(al,
                    value->base.loc, value,
                    ASR::array_physical_typeType::AssumedRankArray,
                    ASR::array_physical_typeType::DescriptorArray, desc_type, nullptr));
            }
        }
        // A conditional expression produces a value, not an object, so it is
        // neither a target nor a pointer and cannot be associated with one.
        if (ASR::is_a<ASR::IfExp_t>(*value)) {
            diag.add(Diagnostic(
                "a conditional expression cannot be a pointer assignment "
                "target",
                Level::Error, Stage::Semantic, {
                    Label("this is a value, not a target or a pointer",
                        {value->base.loc})}));
            throw SemanticAbort();
        }
        bool is_invalid_value = check_procedure_component_of_constant(value,
            "a pointer assignment target");
        if (!is_invalid_value) {
            is_invalid_value = check_pointer_assignment_to_constant(value);
        }
        is_invalid = is_invalid_value || is_invalid;
        // With --continue-compilation, drop the reported statement.
        if (is_invalid) {
            throw SemanticAbort();
        }
        ASR::pointer_bounds_formType bounds_form =
            ASR::pointer_bounds_formType::NoPointerBounds;
        if (ASR::is_a<ASR::ArraySection_t>(*target) && ASRUtils::is_pointer(
                ASRUtils::expr_type(ASR::down_cast<ASR::ArraySection_t>(target)->m_v))) {
            bounds_form = set_pointer_assignment_bounds(x, target, value);
            target_type = ASRUtils::expr_type(target);
        }
        tmp = nullptr;
        ASR::ttype_t* value_type = ASRUtils::expr_type(value);
        // An elemental intrinsic is a value. Pointer assignment needs a
        // pointer or a target, so this must not associate.
        if (ASR::is_a<ASR::IntrinsicElementalFunction_t>(*value) &&
                !ASRUtils::is_pointer(value_type)) {
            diag.semantic_error_label(
                "target expression in pointer assignment must deliver a pointer result",
                {value->base.loc},
                "the intrinsic result is a value, not a pointer");
            throw SemanticAbort();
        }
        bool is_target_pointer = ASRUtils::is_pointer(target_type);
        if (ASR::is_a<ASR::ArraySection_t>(*target)) {
            ASR::ArraySection_t* array_section = ASR::down_cast<ASR::ArraySection_t>(target);
            ASR::ttype_t* var_type = ASRUtils::expr_type(array_section->m_v);
            if (ASRUtils::is_pointer(var_type)) {
                is_target_pointer = true;
            }
        }
        if ( !is_target_pointer && !ASR::is_a<ASR::FunctionType_t>(*target_type) ) {
            diag.add(Diagnostic(
                "Only a pointer variable can be associated with another variable.",
                Level::Error, Stage::Semantic, {
                    Label("",{x.base.base.loc})
                }));
            throw SemanticAbort();
        }

        ASR::ttype_t* target_type_underlying = ASRUtils::type_get_past_pointer(target_type);
        ASR::ttype_t* value_type_underlying = ASRUtils::type_get_past_pointer(value_type);
        if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(target_type))
            && ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(value_type))) {
            ASR::Struct_t* target_struct = ASR::down_cast<ASR::Struct_t>(
                ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(target)));
            // Set value of `value_struct` to `target_struct` to
            // handle the case of a pointer null constant assignment.
            ASR::Struct_t* value_struct = target_struct;

            if (!ASR::is_a<ASR::PointerNullConstant_t>(*value)) {
                value_struct = ASR::down_cast<ASR::Struct_t>(ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(value)));
            }

            // A `class(*)` pointer can be associated with a target of any type.
            // A non-polymorphic pointer of a SEQUENCE or BIND(C) type can be
            // associated with a `class(*)` target.
            bool seq_or_bindc_from_upoly =
                ASRUtils::is_unlimited_polymorphic_type(value_struct) &&
                !ASRUtils::is_class_type(ASRUtils::extract_type(target_type)) &&
                (target_struct->m_is_sequence ||
                    target_struct->m_abi == ASR::abiType::BindC);
            if (ASRUtils::is_derived_type_similar(target_struct, value_struct) ||
                    ASRUtils::is_unlimited_polymorphic_type(target_struct) ||
                    seq_or_bindc_from_upoly) {
                tmp = ASRUtils::make_Associate_t_util(al, x.base.base.loc, target, value,
                    bounds_form);
            }
        } else if (ASR::is_a<ASR::FunctionType_t>(*target_type_underlying) && ASR::is_a<ASR::FunctionType_t>(*value_type_underlying)) {
            ASR::FunctionType_t* target_func_type = ASR::down_cast<ASR::FunctionType_t>(target_type_underlying);
            ASR::FunctionType_t* value_func_type = ASR::down_cast<ASR::FunctionType_t>(value_type_underlying);
            
            // A pointer with an implicit interface (`procedure()`,
            // `procedure(real)`, an external pointer) keeps it: it can be
            // associated with procedures of different interfaces, each cast
            // to the pointer's type, and every reference through it is made
            // through an interface built from its actuals.
            // `real, external, pointer :: f` is still a function returning a
            // pointer (#14357), not a procedure pointer.
            bool implicit_iface = ASR::is_a<ASR::Pointer_t>(*target_type) &&
                ASRUtils::is_opaque_procedure_type(target_type);

            bool target_is_sub = (target_func_type->m_return_var_type == nullptr);
            bool value_is_sub = (value_func_type->m_return_var_type == nullptr);
            // A procedure with an implicit interface (an `external` or dummy
            // procedure, or a procedure pointer with an implicit interface)
            // is accepted as the target of a subroutine pointer even when it
            // has a type, implicit or declared, and is cast to the pointer's
            // interface below. The association counts as a subroutine
            // reference, so a procedure also referenced as a function is
            // rejected.
            bool value_may_be_sub = target_is_sub &&
                ASRUtils::is_opaque_procedure_type(value_type);
            if (value_may_be_sub && !value_is_sub && !implicit_iface &&
                    ASR::is_a<ASR::Var_t>(*value)) {
                ASR::symbol_t* value_sym = ASR::down_cast<ASR::Var_t>(value)->m_v;
                check_implicit_procedure_kind(value->base.loc,
                    ASRUtils::symbol_name(value_sym), value_sym, false);
            }

            if (target_is_sub != value_is_sub && !implicit_iface &&
                    !value_may_be_sub) {
                std::string value_name = "";
                if (ASR::is_a<ASR::IntrinsicElementalFunction_t>(*value) || 
                    ASR::is_a<ASR::IntrinsicImpureFunction_t>(*value)) {
                    value_name = "intrinsic function";
                } else if (ASR::is_a<ASR::Var_t>(*value)) {
                    ASR::symbol_t* value_sym = ASR::down_cast<ASR::Var_t>(value)->m_v;
                    value_name = ASRUtils::symbol_name(value_sym);
                } else if (ASR::is_a<ASR::FunctionCall_t>(*value)) {
                    ASR::FunctionCall_t* fc = ASR::down_cast<ASR::FunctionCall_t>(value);
                    if (fc->m_name) {
                        value_name = ASRUtils::symbol_name(fc->m_name);
                    }
                }
                if (value_name.empty()) {
                    value_name = "unknown";
                }
                std::string expected_type = target_is_sub ? "a subroutine" : "a function";
                diag.add(Diagnostic(
                    "Interface mismatch in procedure pointer assignment at (1): '" + value_name + "' is not " + expected_type,
                    Level::Error, Stage::Semantic, {
                        Label("(1)",{x.base.base.loc})
                    }));
                throw SemanticAbort();
            }            
            if (implicit_iface) {
                // Every reference through a pointer with an implicit
                // interface has an implicit interface, so it cannot be
                // associated with a procedure that requires an explicit
                // interface (F2018 15.4.2.2).
                ASR::Function_t* value_proc = designated_explicit_procedure(value);
                std::string reason = value_proc != nullptr
                    ? explicit_interface_reason(value_proc) : "";
                if (!reason.empty()) {
                    diag.semantic_error_label(
                        "interface mismatch in procedure pointer assignment",
                        {target->base.loc, value->base.loc}, "the pointer has an "
                        "implicit interface, but " + reason + ", which requires "
                        "an explicit interface");
                    throw SemanticAbort();
                }
                // A pointer with an implicit interface that is a function
                // can only be associated with a function of the same type
                // (F2018 10.2.2.4 p6). The pointer is untyped when it was
                // not declared with a type.
                ASR::ttype_t* target_result = target_func_type->m_return_var_type;
                ASR::ttype_t* value_result = value_func_type->m_return_var_type;
                bool value_is_known_subroutine = value_result == nullptr &&
                    !ASRUtils::is_opaque_procedure_type(value_type);
                if (target_result != nullptr && (value_is_known_subroutine ||
                        (value_result != nullptr &&
                            !same_function_result_type(target_result, value_result)))) {
                    std::string target_result_str = function_result_type_str(
                        target_result);
                    std::string label = value_is_known_subroutine
                        ? "the target is a subroutine, but the pointer is a "
                            "function of type " + target_result_str
                        : "the result of the target is "
                            + function_result_type_str(value_result)
                            + ", but the pointer is a function of type "
                            + target_result_str;
                    diag.semantic_error_label(
                        "interface mismatch in procedure pointer assignment",
                        {target->base.loc, value->base.loc}, label);
                    throw SemanticAbort();
                }
                tmp = ASRUtils::make_Associate_t_util(al, x.base.base.loc, target,
                    cast_procedure(value, target_func_type, nullptr));
            } else if (ASRUtils::is_opaque_procedure_type(value_type)) {
                // A procedure with an implicit interface associated with a
                // pointer of an explicit interface is cast to that interface.
                ASR::symbol_t* target_sym = nullptr;
                if (ASR::is_a<ASR::Var_t>(*target)) {
                    target_sym = ASR::down_cast<ASR::Var_t>(target)->m_v;
                } else if (ASR::is_a<ASR::StructInstanceMember_t>(*target)) {
                    target_sym = ASR::down_cast<ASR::StructInstanceMember_t>(target)->m_m;
                }
                ASR::symbol_t* target_decl = nullptr;
                if (target_sym && ASR::is_a<ASR::Variable_t>(
                        *ASRUtils::symbol_get_past_external(target_sym))) {
                    target_decl = ASR::down_cast<ASR::Variable_t>(
                        ASRUtils::symbol_get_past_external(target_sym))->m_type_declaration;
                }
                tmp = ASRUtils::make_Associate_t_util(al, x.base.base.loc, target,
                    cast_procedure(value, target_func_type, target_decl));
            } else if (ASRUtils::types_equal(target_type, value_type, target, value)) {
                auto* expected = const_cast<ASR::Function_t*>(
                    ASRUtils::get_function_from_expr(target));
                auto* actual = const_cast<ASR::Function_t*>(
                    ASRUtils::get_function_from_expr(value));
                if (actual && expected) {
                    auto mismatch = ASRUtils::interface_mismatch(
                        "procedure pointer target", actual, expected,
                        actual->n_args, true);
                    if (mismatch.mismatch) {
                        diag.semantic_error_label(
                            "interface mismatch in procedure pointer assignment",
                            {target->base.loc, value->base.loc},
                            mismatch.message);
                        throw SemanticAbort();
                    }
                }
                if (target_func_type->m_pure && !value_func_type->m_pure &&
                        !ASR::is_a<ASR::PointerNullConstant_t>(*value)) {
                    diag.semantic_error_label(
                        "interface mismatch in procedure pointer assignment",
                        {target->base.loc, value->base.loc},
                        "a pure procedure pointer requires a pure target");
                    throw SemanticAbort();
                }
                tmp = ASRUtils::make_Associate_t_util(al, x.base.base.loc, target, value);
            }
        } else if (ASRUtils::types_equal(target_type, value_type, target, value)) {
            tmp = ASRUtils::make_Associate_t_util(al, x.base.base.loc, target, value,
                bounds_form);
        }
        // Procedure characteristics only have to agree when the pointer has
        // an explicit interface (F2018 10.2.2.4), so a procedure pointer
        // assignment involving an implicit interface is not a mismatch.
        bool implicit_procedure_assignment =
            ASR::is_a<ASR::FunctionType_t>(*target_type_underlying) &&
            ASR::is_a<ASR::FunctionType_t>(*value_type_underlying) &&
            (ASRUtils::is_opaque_procedure_type(target_type) ||
                ASRUtils::is_opaque_procedure_type(value_type));
        if (tmp == nullptr && !implicit_procedure_assignment) {
            auto pointer_type_to_str = [&](ASR::ttype_t* t, ASR::expr_t* e) {
                t = ASRUtils::type_get_past_allocatable_pointer(t);
                ASR::ttype_t* elem = ASRUtils::type_get_past_array(t);
                std::string res;
                if (ASR::is_a<ASR::StructType_t>(*elem)) {
                    if (ASRUtils::is_unlimited_polymorphic_type(elem)) {
                        res = "class(*)";
                    } else {
                        // `null(mold)` does not record the derived type of its mold.
                        ASR::symbol_t* struct_sym =
                            ASR::is_a<ASR::PointerNullConstant_t>(*e) ? nullptr
                                : ASRUtils::get_struct_sym_from_struct_expr(e);
                        if (struct_sym) {
                            res = (ASRUtils::is_class_type(elem) ? "class(" : "type(")
                                + std::string(ASRUtils::symbol_name(
                                    ASRUtils::symbol_get_past_external(struct_sym)))
                                + ")";
                        } else {
                            res = "derived type";
                        }
                    }
                    if (ASRUtils::is_array(t)) {
                        ASRUtils::encode_dimensions(ASRUtils::extract_n_dims_from_ttype(t),
                            res, false);
                    }
                    return res;
                }
                if (ASR::is_a<ASR::FunctionType_t>(*elem)) {
                    return procedure_interface_to_str(procedure_interface(e));
                }
                if (ASR::is_a<ASR::String_t>(*elem)) {
                    return ASRUtils::type_to_str_fortran_symbol(t, nullptr, true);
                }
                return ASRUtils::type_to_str_with_kind(t, e);
            };
            std::string ltype = pointer_type_to_str(target_type, target);
            std::string rtype = pointer_type_to_str(value_type, value);
            if (ASR::is_a<ASR::FunctionType_t>(*target_type_underlying) &&
                    ASR::is_a<ASR::FunctionType_t>(*value_type_underlying)) {
                diag.semantic_error_label(
                    "interface mismatch in procedure pointer assignment",
                    {target->base.loc, value->base.loc},
                    "incompatible interfaces (" + ltype + " and " + rtype + ")"
                );
            } else {
                diag.semantic_error_label(
                    "type mismatch in pointer assignment, the types must be compatible",
                    {target->base.loc, value->base.loc},
                    "type mismatch (" + ltype + " and " + rtype + ")"
                );
            }
            throw SemanticAbort();
        }
    }

    void visit_AssociateBlock(const AST::AssociateBlock_t& x) {
        SymbolTable* new_scope = al.make_new<SymbolTable>(current_scope);
        std::string name = current_scope->get_unique_name("associate_block");
        ASR::asr_t* associate_block = ASR::make_AssociateBlock_t(al, x.base.base.loc,
                                        new_scope, s2c(al, name), nullptr, 0);
        Vec<ASR::stmt_t*> body;
        body.reserve(al, x.n_body);
        // Copies the values of associate names back to their selectors
        Vec<ASR::stmt_t*> copy_back_stmts;
        copy_back_stmts.reserve(al, 0);
        for( size_t i = 0; i < x.n_syms; i++ ) {
            if (AST::is_a<AST::BOZ_t>(*x.m_syms[i].m_initializer)) {
                diag.add(Diagnostic(
                    "Association target cannot be a BOZ literal constant",
                    Level::Error, Stage::Semantic, {
                        Label("", {x.m_syms[i].m_initializer->base.loc})
                    }));
                throw SemanticAbort();
            }
            this->visit_expr(*x.m_syms[i].m_initializer);
            ASR::expr_t* tmp_expr = ASRUtils::EXPR(tmp);
            ASR::ttype_t* tmp_type = ASRUtils::expr_type(tmp_expr);
            // A function reference whose result is not a data pointer is an
            // expression, even when the associate name below is associated
            // with the result itself rather than with a copy of it.
            bool selector_is_function_result = ASR::is_a<ASR::FunctionCall_t>(*tmp_expr) &&
                !ASRUtils::is_pointer(tmp_type);
            bool create_associate_stmt = false;
            bool copy_back = false;
            bool selector_is_constant = ASRUtils::is_value_constant(tmp_expr) ||
                selector_has_constant_or_non_definable_base(tmp_expr);

            // A parenthesized selector `(x)` is a primary (R1001), not a
            // designator, so per F2018 11.1.3.3 the selector is an expression.
            // It is evaluated when the ASSOCIATE statement executes and the
            // associate name holds a copy of its value, so a later redefinition
            // of `x` is not visible through the associate name. None of the
            // designator cases below, which alias the associate name to the
            // selector's storage, may therefore apply. The parentheses are
            // dropped by visit_Parenthesis, so this is decided on the AST.
            bool selector_is_parenthesized =
                AST::is_a<AST::Parenthesis_t>(*x.m_syms[i].m_initializer);
            if( !selector_is_parenthesized ) {
                if( ASR::is_a<ASR::Var_t>(*tmp_expr) ) {
                    ASR::Variable_t* variable = ASRUtils::EXPR2VAR(tmp_expr);
                    if (variable->m_storage != ASR::storage_typeType::Parameter) {
                        create_associate_stmt = true;
                        tmp_type = variable->m_type;
                    }
                } else if (ASR::is_a<ASR::StructInstanceMember_t>(*tmp_expr)) {
                    ASR::StructInstanceMember_t* sim = ASR::down_cast<ASR::StructInstanceMember_t>(tmp_expr);
                    if (!selector_is_constant && !ASRUtils::is_value_constant(sim->m_value)) {
                        create_associate_stmt = true;
                        tmp_type = sim->m_type;
                    }
                } else if (ASR::is_a<ASR::StringSection_t>(*tmp_expr)) {
                    if (ASRUtils::is_array(tmp_type)) {
                        // The substrings of an array of strings, such as of
                        // a component of an array of derived-type objects,
                        // are not an array that a descriptor can describe.
                        // The associate name holds a copy of them, which is
                        // copied back at the end of the construct (but not
                        // when a branch leaves the construct early).
                        copy_back = !selector_is_constant;
                    } else {
                        create_associate_stmt = !selector_is_constant;
                    }
                } else if (ASR::is_a<ASR::ComplexRe_t>(*tmp_expr) ||
                           ASR::is_a<ASR::ComplexIm_t>(*tmp_expr)) {
                    // Complex parts are designators. Associate them with the
                    // original storage instead of copying their current value.
                    create_associate_stmt = !selector_is_constant;
                } else if( ASR::is_a<ASR::ArraySection_t>(*tmp_expr) ) {
                    create_associate_stmt = !selector_is_constant;
                    ASR::ArraySection_t* tmp_array_section = ASR::down_cast<ASR::ArraySection_t>(tmp_expr);
                    ASR::ttype_t* base_type = nullptr;
                    if (ASR::is_a<ASR::Var_t>(*tmp_array_section->m_v)) {
                        ASR::Variable_t* variable = ASRUtils::EXPR2VAR(tmp_array_section->m_v);
                        base_type = variable->m_type;
                    } else {
                        base_type = ASRUtils::expr_type(tmp_array_section->m_v);
                    }
                    ASR::dimension_t *var_dims;
                    ASRUtils::extract_dimensions_from_ttype(base_type, var_dims);
                    Vec<ASR::dimension_t> tmp_dims; tmp_dims.reserve(al, 1);
                    bool has_vector_subscript = false;
                    for ( size_t i = 0; i < tmp_array_section->n_args; i++ ) {
                        // A triplet has its lower bound filled in. A vector
                        // subscript has no bounds and an array index, and it
                        // contributes one dimension of the section (F2018
                        // 9.5.3.1), the same way a triplet does.
                        ASR::expr_t* subscript = tmp_array_section->m_args[i].m_right;
                        bool vector_subscript = tmp_array_section->m_args[i].m_left == nullptr
                            && tmp_array_section->m_args[i].m_step == nullptr
                            && subscript != nullptr
                            && ASRUtils::is_array(ASRUtils::expr_type(subscript));
                        if (tmp_array_section->m_args[i].m_left || vector_subscript) {
                            tmp_dims.push_back(al, var_dims[i]);
                        }
                        has_vector_subscript = has_vector_subscript || vector_subscript;
                    }
                    tmp_type = ASRUtils::duplicate_type(al, base_type, &tmp_dims);
                    if (has_vector_subscript) {
                        // A vector subscript is not a regular strided section,
                        // so the associate name cannot share the base
                        // descriptor. Copy the selected elements into an
                        // allocatable of the section's rank. Its shape is
                        // fixed when the selector is evaluated.
                        create_associate_stmt = false;
                        tmp_type = ASRUtils::duplicate_type_with_empty_dims(al, tmp_type);
                    }
                } else if (ASR::is_a<ASR::ArrayItem_t>(*tmp_expr)) {
                    if (ASRUtils::is_array(tmp_type) && ASR::is_a<ASR::StructInstanceMember_t>(
                            *ASR::down_cast<ASR::ArrayItem_t>(tmp_expr)->m_v)) {
                        // An element of an array component of each element of
                        // an array of derived-type objects, such as
                        // `x(:)%a(3)`, is not an array that a descriptor can
                        // describe: the associate name holds a copy, copied
                        // back at the end of the construct, as above.
                        copy_back = !selector_is_constant;
                    } else {
                        create_associate_stmt = !selector_is_constant;
                    }
                } else if (ASR::is_a<ASR::ArrayReshape_t>(*tmp_expr)) {
                    create_associate_stmt = !selector_is_constant;
                } else if (ASR::is_a<ASR::FunctionCall_t>(*tmp_expr) &&
                           ASRUtils::is_pointer(tmp_type)) {
                    // A reference to a function with a data pointer result is a
                    // variable, so the associate name must be associated with the
                    // target the pointer refers to instead of being assigned a
                    // copy of its value.
                    create_associate_stmt = !selector_is_constant;
                } else if (ASRUtils::is_finalizable_function_reference(tmp_expr)) {
                    // The associate name is associated with the function
                    // result itself, which is finalized after the ASSOCIATE
                    // construct (F2018 7.5.6.3 p5), and only then. A copy
                    // would be a second entity to finalize.
                    create_associate_stmt = true;
                }
            }

            if ( !create_associate_stmt && ASR::is_a<ASR::Pointer_t>(*tmp_type) ) {
                // The value of a pointer expression is copied into the
                // associate name, which is an ordinary variable holding that
                // copy and is not itself a pointer.
                tmp_type = ASRUtils::type_get_past_pointer(tmp_type);
            }

            // A whole array is a variable or a named constant, or a component
            // of a scalar, that is not parenthesized.
            bool selector_is_whole_array =
                !selector_is_parenthesized &&
                (ASR::is_a<ASR::Var_t>(*tmp_expr) ||
                 (ASR::is_a<ASR::StructInstanceMember_t>(*tmp_expr) &&
                  !ASRUtils::is_array(ASRUtils::expr_type(
                    ASR::down_cast<ASR::StructInstanceMember_t>(tmp_expr)->m_v))));
            bool allocate_with_selector_shape = false;
            if ( !create_associate_stmt && !selector_is_whole_array &&
                    ASRUtils::is_array(tmp_type) ) {
                // The lower bound of each dimension of the associate name is
                // LBOUND of the selector (F2018 11.1.3.3), which is 1 unless
                // the selector is a whole array (F2018 16.9.109). The type of
                // an expression can carry the bounds of an operand instead,
                // and that of a parenthesized variable always does.
                ASR::dimension_t* selector_dims = nullptr;
                size_t n_dims = ASRUtils::extract_dimensions_from_ttype(tmp_type, selector_dims);
                if ( !ASRUtils::is_dimension_empty(selector_dims, n_dims) ) {
                    Vec<ASR::dimension_t> dims = ASRUtils::make_dimensions_with_lower_bounds_one(
                        al, tmp_expr->base.loc, selector_dims, n_dims);
                    tmp_type = ASRUtils::duplicate_type(al,
                        ASRUtils::type_get_past_allocatable_pointer(tmp_type), &dims);
                } else {
                    // A variable without a declared shape is copied into an
                    // allocatable, which would take the bounds of the
                    // variable when the assignment allocates it. It is
                    // allocated with the shape of the variable first. A
                    // polymorphic array and a string whose length is not an
                    // expression are left to the assignment. The copy of the
                    // substrings of an array of strings is allocated with
                    // their shape as well.
                    ASR::ttype_t* element_type = ASRUtils::extract_type(tmp_type);
                    allocate_with_selector_shape = (ASR::is_a<ASR::Var_t>(*tmp_expr) || copy_back) &&
                        !ASRUtils::is_class_type(element_type) &&
                        !(ASR::is_a<ASR::String_t>(*element_type) &&
                          ASR::down_cast<ASR::String_t>(element_type)->m_len_kind !=
                            ASR::string_length_kindType::ExpressionLength);
                }
            }

            if ( create_associate_stmt && !ASR::is_a<ASR::Pointer_t>(*tmp_type) ) {
                tmp_type = ASRUtils::duplicate_type_with_empty_dims(al, tmp_type);
                tmp_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, tmp_type->base.loc,
                    ASRUtils::type_get_past_allocatable(tmp_type)));
            } else if ( !create_associate_stmt && !ASR::is_a<ASR::Allocatable_t>(*tmp_type) &&
                        ((ASRUtils::is_array(tmp_type) && ASRUtils::is_dimension_empty(tmp_type)) ||
                         ASRUtils::is_deferredLength_string(tmp_type)) ) {
                // For non-lvalue expressions that need runtime-determined
                // storage (e.g., array constructors with runtime-determined
                // sizes, or deferred-length string expressions like
                // concatenation), wrap in Allocatable so that the subsequent
                // assignment can allocate memory for the target.
                tmp_type = ASRUtils::TYPE(ASR::make_Allocatable_t(al,
                    tmp_type->base.loc, tmp_type));
            }

            std::string name = to_lower(x.m_syms[i].m_name);
            char *name_c = s2c(al, name);
            SetChar variable_dependencies_vec;
            variable_dependencies_vec.reserve(al, 1);
            ASRUtils::collect_variable_dependencies(al, variable_dependencies_vec, tmp_type, nullptr, nullptr, name);
            ASR::symbol_t* struct_sym = ASRUtils::import_struct_sym_as_external(al, tmp_expr, current_scope);
            // An associate name for a simply contiguous array is a pointer
            // that is associated with all of it, so it is contiguous too
            // (F2018 9.5.4).
            bool selector_is_definable = !selector_is_parenthesized &&
                (create_associate_stmt || copy_back) &&
                !selector_is_function_result &&
                is_expr_definable(tmp_expr);
            bool selector_has_target = !selector_is_parenthesized &&
                (create_associate_stmt || copy_back) &&
                !selector_is_function_result &&
                is_valid_pointer_target(tmp_expr);
            bool contiguous = create_associate_stmt && ASRUtils::is_array(tmp_type) &&
                ASRUtils::is_simply_contiguous(tmp_expr);
            // The associate name is a local entity of the construct also if its
            // selector is saved: each execution of the construct has its own.
            ASR::asr_t *v = ASRUtils::make_Variable_t_util(al, x.base.base.loc, new_scope,
                                                 name_c, variable_dependencies_vec.p, variable_dependencies_vec.size(),
                                                 ASR::intentType::Local, nullptr, nullptr, ASR::storage_typeType::Default, tmp_type, struct_sym,
                                                 ASR::abiType::Source, ASR::accessType::Private, ASR::presenceType::Required,
                                                 false, selector_has_target, contiguous);
            new_scope->add_symbol(name, ASR::down_cast<ASR::symbol_t>(v));
            ASR::symbol_t* associate_sym = ASR::down_cast<ASR::symbol_t>(v);
            associate_variables.insert(associate_sym);
            if (selector_is_constant) {
                non_definable_associate_variables.insert(associate_sym);
            }
            // The selector is a value rather than a variable: copied into the
            // associate name (not for copy-back of a variable), a function
            // result, or a non-pointer part of the associate name of such a
            // selector in turn.
            ASR::symbol_t *selector_base = extract_assignment_base_symbol(tmp_expr);
            bool base_is_expr_associate = selector_base &&
                !designator_traverses_pointer(tmp_expr, false) &&
                expression_associate_variables.count(selector_base);
            if (!selector_is_constant &&
                    ((!create_associate_stmt && !copy_back) ||
                     selector_is_function_result ||
                     base_is_expr_associate)) {
                expression_associate_variables.insert(associate_sym);
            } else if (!selector_is_constant && !selector_is_definable) {
                readonly_associate_variables.insert(associate_sym);
            }
            ASR::expr_t* target_var = ASRUtils::EXPR(ASR::make_Var_t(al, v->loc, ASR::down_cast<ASR::symbol_t>(v)));
            if( create_associate_stmt ) {
                ASR::stmt_t* associate_stmt = ASRUtils::STMT(ASRUtils::make_Associate_t_util(al, tmp_expr->base.loc, target_var, tmp_expr));
                body.push_back(al, associate_stmt);
            } else {
                if ( allocate_with_selector_shape ) {
                    size_t n_dims = ASRUtils::extract_n_dims_from_ttype(tmp_type);
                    Vec<ASR::dimension_t> dims; dims.reserve(al, n_dims);
                    ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(
                        al, tmp_expr->base.loc, 4));
                    // Substrings have the shape of their strings
                    ASR::expr_t* shaped = ASR::is_a<ASR::StringSection_t>(*tmp_expr)
                        ? ASR::down_cast<ASR::StringSection_t>(tmp_expr)->m_arg : tmp_expr;
                    for ( size_t d = 0; d < n_dims; d++ ) {
                        ASR::dimension_t dim;
                        dim.loc = tmp_expr->base.loc;
                        dim.m_start = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                            al, tmp_expr->base.loc, 1, int_type));
                        dim.m_length = ASRUtils::get_size(shaped, d + 1, al);
                        dims.push_back(al, dim);
                    }
                    ASR::alloc_arg_t alloc_arg;
                    alloc_arg.loc = tmp_expr->base.loc;
                    alloc_arg.m_a = target_var;
                    alloc_arg.m_dims = dims.p;
                    alloc_arg.n_dims = dims.size();
                    alloc_arg.m_len_expr = nullptr;
                    alloc_arg.m_sym_subclass = nullptr;
                    alloc_arg.m_type = nullptr;
                    alloc_arg.m_codims = nullptr;
                    alloc_arg.n_codims = 0;
                    Vec<ASR::alloc_arg_t> alloc_args; alloc_args.reserve(al, 1);
                    alloc_args.push_back(al, alloc_arg);
                    body.push_back(al, ASRUtils::STMT(ASR::make_Allocate_t(al,
                        tmp_expr->base.loc, alloc_args.p, alloc_args.n,
                        nullptr, nullptr, nullptr)));
                }
                ASRUtils::make_ArrayBroadcast_t_util(al, tmp_expr->base.loc, target_var, tmp_expr);
                // For non-lvalue associate expressions (e.g., array constructors),
                // always use realloc_lhs to ensure memory is allocated for
                // the target variable whose dimensions may be runtime-determined.
                ASR::stmt_t* assign_stmt = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(al, tmp_expr->base.loc, target_var, tmp_expr, nullptr, true, false));
                body.push_back(al, assign_stmt);
                // An associate name of a nondefinable selector, such as one
                // with a vector subscript, cannot be changed. Its copy would
                // overwrite what the construct assigned to the selector.
                if (copy_back && selector_is_definable) {
                    ASRUtils::ExprStmtDuplicator duplicator(al);
                    copy_back_stmts.push_back(al, ASRUtils::STMT(
                        ASRUtils::make_Assignment_t_util(al, tmp_expr->base.loc,
                            duplicator.duplicate_expr(tmp_expr),
                            ASRUtils::EXPR(ASR::make_Var_t(al, v->loc,
                                ASR::down_cast<ASR::symbol_t>(v))),
                            nullptr, false, false)));
                }
            }
        }
        SymbolTable* current_scope_copy = current_scope;
        current_scope = new_scope;
        transform_stmts(body, x.n_body, x.m_body);
        current_scope = current_scope_copy;
        for (size_t i = 0; i < copy_back_stmts.size(); i++) {
            body.push_back(al, copy_back_stmts[i]);
        }
        for( auto &item: new_scope->get_scope() ) {
            associate_variables.erase(item.second);
            non_definable_associate_variables.erase(item.second);
            expression_associate_variables.erase(item.second);
            readonly_associate_variables.erase(item.second);
        }
        ASR::AssociateBlock_t* associate_block_t = ASR::down_cast<ASR::AssociateBlock_t>(
            ASR::down_cast<ASR::symbol_t>(associate_block));
        associate_block_t->m_body = body.p;
        associate_block_t->n_body = body.size();
        current_scope->add_symbol(name, ASR::down_cast<ASR::symbol_t>(associate_block));
        tmp = ASR::make_AssociateBlockCall_t(al, x.base.base.loc, ASR::down_cast<ASR::symbol_t>(associate_block));
    }

    void set_string_len_if_needed(const AST::Allocate_t& x, Vec<ASR::alloc_arg_t> &alloc_args_vec, bool cond, ASR::expr_t* expr) {
            if (cond && ASRUtils::is_character(*ASRUtils::expr_type(expr))) {
                ASR::expr_t* string_len = ASRUtils::EXPR(
                    ASR::make_StringLen_t(al, x.base.base.loc, expr,
                        ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc,
                            compiler_options.po.default_integer_kind)),
                        nullptr
                    )
                );
                for (size_t i = 0; i < alloc_args_vec.size(); i++) {
                    LCOMPILERS_ASSERT(
                        ASRUtils::is_character(*ASRUtils::expr_type(alloc_args_vec[i].m_a)) ||
                        ASRUtils::is_class_type(ASRUtils::extract_type(ASRUtils::expr_type(alloc_args_vec[i].m_a)))
                    );
                    alloc_args_vec.p[i].m_len_expr = string_len;
                }
            }
        }

    // Evaluates the kind of an intrinsic type-spec. It is any constant
    // expression: a literal, a named constant or a constant intrinsic call
    // such as kind(1.d0).
    int64_t evaluate_type_spec_kind(AST::expr_t* kind_expr) {
        visit_expr(*kind_expr);
        return ASRUtils::extract_kind<SemanticAbort>(
            ASRUtils::EXPR(tmp), kind_expr->base.loc, diag);
    }

    // The derived-type-spec `t(4, k=8)` of a typed allocation, which the
    // parser reads as the function reference or array element `t(4, k=8)`,
    // as the AttrType that the declaration `type(t(4, k=8))` has.
    AST::AttrType_t* func_call_to_derived_type_spec(const AST::FuncCallOrArray_t& x) {
        if (x.n_member > 0 || x.n_subargs > 0 || x.n_temp_args > 0) {
            diag.add(Diagnostic(
                "invalid derived type type-spec in ALLOCATE statement",
                Level::Error, Stage::Semantic, {Label("", {x.base.base.loc})}));
            throw SemanticAbort();
        }
        Vec<AST::kind_item_t> kinds;
        kinds.reserve(al, x.n_args + x.n_keywords);
        for (size_t i = 0; i < x.n_args; i++) {
            const AST::fnarg_t& arg = x.m_args[i];
            AST::kind_item_t item;
            item.loc = arg.loc;
            item.m_id = nullptr;
            item.m_value = nullptr;
            if (!arg.m_start && arg.m_end && !arg.m_step) {
                item.m_value = arg.m_end;
                item.m_type = AST::kind_item_typeType::Value;
            } else if (!arg.m_start && !arg.m_end && arg.m_step) {
                // `t(:)`
                item.m_type = AST::kind_item_typeType::Colon;
            } else {
                diag.add(Diagnostic(
                    "invalid type parameter value in a type-spec",
                    Level::Error, Stage::Semantic, {Label("", {arg.loc})}));
                throw SemanticAbort();
            }
            kinds.push_back(al, item);
        }
        for (size_t i = 0; i < x.n_keywords; i++) {
            AST::kind_item_t item;
            item.loc = x.m_keywords[i].loc;
            item.m_id = x.m_keywords[i].m_arg;
            item.m_value = x.m_keywords[i].m_value;
            item.m_type = AST::kind_item_typeType::Value;
            kinds.push_back(al, item);
        }
        return AST::down_cast2<AST::AttrType_t>(AST::make_AttrType_t(al,
            x.base.base.loc, AST::decl_typeType::TypeType, kinds.p,
            kinds.size(), nullptr, x.m_func, AST::symbolType::None));
    }

    // Lowers the derived-type-spec `spec` of a typed allocation into the
    // type fields of `alloc_arg`. Returns the symbol that the type name
    // resolves to, the template of a parameterized derived type.
    ASR::symbol_t* lower_allocate_derived_type_spec(AST::AttrType_t* spec,
            ASR::alloc_arg_t& alloc_arg, const Location& loc) {
        ASR::symbol_t* sym = resolve_derived_type_spec(spec);
        alloc_arg.m_type = ASRUtils::make_StructType_t_util(al, loc, sym, true);
        alloc_arg.m_sym_subclass = sym;
        return current_scope->resolve_symbol(to_lower(spec->m_name));
    }

    // C938 and C940: a derived-type-spec in an ALLOCATE statement specifies
    // the declared type of a nonpolymorphic allocate-object, or an extension
    // of the declared type of a polymorphic one, with the same kind type
    // parameter values.
    void check_allocate_derived_type_spec(ASR::expr_t* object,
            ASR::symbol_t* spec_sym, ASR::symbol_t* spec_template,
            const Location& spec_loc) {
        bool polymorphic = ASRUtils::is_class_type(
            ASRUtils::extract_type(ASRUtils::expr_type(object)));
        switch (derived_type_spec_mismatch(spec_sym, spec_template, object,
                polymorphic)) {
            case TypeSpecMismatch::None: {
                return;
            }
            case TypeSpecMismatch::KindParameters: {
                diag.add(Diagnostic(
                    "the kind type parameter values of the type-spec must be "
                    "the same as those of the allocate-object",
                    Level::Error, Stage::Semantic, {
                        Label("type-spec", {spec_loc}),
                        Label("allocate-object", {object->base.loc}, false)}));
                throw SemanticAbort();
            }
            case TypeSpecMismatch::Type: {
                diag.add(Diagnostic(polymorphic
                    ? "the type-spec must specify an extension of the "
                      "declared type of the polymorphic allocate-object"
                    : "the type-spec must specify the declared type of the "
                      "nonpolymorphic allocate-object",
                    Level::Error, Stage::Semantic, {
                        Label("type-spec", {spec_loc}),
                        Label("allocate-object", {object->base.loc}, false)}));
                throw SemanticAbort();
            }
        }
    }

    // Fortran 2018 7.4.4.2 & 9.7.1.2: a negative character length parameter
    // evaluates to zero.
    ASR::expr_t* clamp_character_length_non_negative(ASR::expr_t* len_expr,
            const Location& loc) {
        if (!len_expr) return nullptr;
        ASR::ttype_t* raw_type = ASRUtils::expr_type(len_expr);
        ASR::ttype_t* len_type = ASRUtils::type_get_past_allocatable_pointer(raw_type);
        if (!ASR::is_a<ASR::Integer_t>(*len_type)) {
            return len_expr;
        }
        ASR::expr_t* val = ASRUtils::expr_value(len_expr);
        if (val && ASR::is_a<ASR::IntegerConstant_t>(*val)) {
            int64_t len_val = ASR::down_cast<ASR::IntegerConstant_t>(val)->m_n;
            if (len_val < 0) {
                return ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                    al, loc, 0, len_type));
            }
            return len_expr;
        }
        // Evaluate non-constant expressions once into a temporary, then clamp
        // negative values to 0. Avoid IfExp here so the Fortran backend emits
        // standard Fortran instead of an F2023 conditional expression.
        ASR::ttype_t* logical_type = ASRUtils::TYPE(ASR::make_Logical_t(
            al, loc, 4));
        std::string tmp_name = current_scope->get_unique_name(
            "lfortran_tmp_alloc_len");
        ASR::asr_t* tmp_sym = ASRUtils::make_Variable_t_util(
            al, loc, current_scope, s2c(al, tmp_name),
            nullptr, 0, ASR::intentType::Local, nullptr, nullptr,
            ASR::storage_typeType::Default, len_type, nullptr,
            current_procedure_abi_type, ASR::Public,
            ASR::presenceType::Required, false);
        current_scope->add_symbol(tmp_name,
            ASR::down_cast<ASR::symbol_t>(tmp_sym));
        ASR::symbol_t* sym = ASR::down_cast<ASR::symbol_t>(tmp_sym);
        ASR::expr_t* tmp_var = ASRUtils::EXPR(ASR::make_Var_t(
            al, loc, sym));
        current_body->push_back(al, ASRUtils::STMT(
            ASRUtils::make_Assignment_t_util(al, loc,
                tmp_var, len_expr, nullptr, false, false)));
        ASR::expr_t* is_neg = ASRUtils::EXPR(ASR::make_IntegerCompare_t(
            al, loc, ASRUtils::EXPR(ASR::make_Var_t(al, loc, sym)),
            ASR::cmpopType::Lt,
            ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0, len_type)),
            logical_type, nullptr));
        Vec<ASR::stmt_t*> if_body;
        if_body.reserve(al, 1);
        if_body.push_back(al, ASRUtils::STMT(
            ASRUtils::make_Assignment_t_util(al, loc,
                ASRUtils::EXPR(ASR::make_Var_t(al, loc, sym)),
                ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0, len_type)),
                nullptr, false, false)));
        current_body->push_back(al, ASRUtils::STMT(ASR::make_If_t(
            al, loc, nullptr, is_neg, if_body.p, if_body.size(),
            nullptr, 0)));
        return ASRUtils::EXPR(ASR::make_Var_t(al, loc, sym));
    }

    // Lowers the type-spec of a typed allocation into the type fields of
    // `alloc_arg`. Returns the symbol that the type name of a derived-type-spec
    // resolves to, and nullptr for an intrinsic type-spec.
    ASR::symbol_t* lower_allocate_type_spec(AST::expr_t* type_spec, ASR::alloc_arg_t& alloc_arg,
            const Location& loc) {
        if( AST::is_a<AST::TypeSpec_t>(*type_spec) ) {
            AST::AttrType_t* spec = AST::down_cast<AST::AttrType_t>(
                AST::down_cast<AST::TypeSpec_t>(type_spec)->m_vartype);
            std::string type_name = to_lower(spec->m_name);
            if( type_name == "character" || type_name == "integer"
                    || type_name == "real" || type_name == "complex"
                    || type_name == "logical" ) {
                diag.add(Diagnostic(
                    "The type-spec: `" + std::string(spec->m_name)
                    + "` with a type parameter value `*` or `:` is not supported yet",
                    Level::Error, Stage::Semantic, {
                        Label("",{type_spec->base.loc})
                    }));
                throw SemanticAbort();
            }
            return lower_allocate_derived_type_spec(spec, alloc_arg, loc);
        }
        if( AST::is_a<AST::FuncCallOrArray_t>(*type_spec) ) {
            AST::FuncCallOrArray_t* func_call_t =
                AST::down_cast<AST::FuncCallOrArray_t>(type_spec);
            std::string type_name = to_lower(std::string(func_call_t->m_func));
            if( type_name == "character" ) {
                int64_t kind = 1;
                bool has_len = false;
                bool has_kind = false;
                if (func_call_t->n_member > 0 || func_call_t->n_subargs > 0
                        || func_call_t->n_temp_args > 0) {
                    diag.add(Diagnostic(
                        "invalid character type-spec in ALLOCATE statement",
                        Level::Error, Stage::Semantic, {
                            Label("", {type_spec->base.loc})
                        }));
                    throw SemanticAbort();
                }
                if (func_call_t->n_args == 0 && func_call_t->n_keywords == 0) {
                    diag.add(Diagnostic(
                        "character type-spec requires at least one type parameter (`len` or `kind`)",
                        Level::Error, Stage::Semantic, {
                            Label("", {type_spec->base.loc})
                        }));
                    throw SemanticAbort();
                }
                if (func_call_t->n_args + func_call_t->n_keywords > 2) {
                    diag.add(Diagnostic(
                        "character type-spec accepts at most two type parameters (`len` and `kind`)",
                        Level::Error, Stage::Semantic, {
                            Label("", {type_spec->base.loc})
                        }));
                    throw SemanticAbort();
                }
                if (func_call_t->n_args > 0 && func_call_t->n_keywords > 0) {
                    for (size_t i = 0; i < func_call_t->n_args; i++) {
                        if (func_call_t->m_args[i].loc.first > func_call_t->m_keywords[0].loc.first) {
                            diag.add(Diagnostic(
                                "positional type parameter cannot follow a keyword type parameter in character type-spec",
                                Level::Error, Stage::Semantic, {
                                    Label("", {func_call_t->m_args[i].loc})
                                }));
                            throw SemanticAbort();
                        }
                    }
                }
                for (size_t i = 0; i < func_call_t->n_args; i++) {
                    const AST::fnarg_t& arg = func_call_t->m_args[i];
                    if (arg.m_start || !arg.m_end || arg.m_step) {
                        diag.add(Diagnostic(
                            "invalid type parameter value in character type-spec",
                            Level::Error, Stage::Semantic, {
                                Label("", {arg.loc})
                            }));
                        throw SemanticAbort();
                    }
                }
                if (func_call_t->n_args >= 1) {
                    visit_expr(*func_call_t->m_args[0].m_end);
                    alloc_arg.m_len_expr = ASRUtils::EXPR(tmp);
                    has_len = true;
                }
                if (func_call_t->n_args == 2) {
                    kind = evaluate_type_spec_kind(func_call_t->m_args[1].m_end);
                    has_kind = true;
                }
                for( size_t i = 0; i < func_call_t->n_keywords; i++ ) {
                    std::string kw = to_lower(std::string(func_call_t->m_keywords[i].m_arg));
                    if( kw == "len" ) {
                        if (has_len) {
                            diag.add(Diagnostic(
                                "duplicate `len` type parameter in character type-spec",
                                Level::Error, Stage::Semantic, {
                                    Label("", {func_call_t->m_keywords[i].loc})
                                }));
                            throw SemanticAbort();
                        }
                        visit_expr(*func_call_t->m_keywords[i].m_value);
                        alloc_arg.m_len_expr = ASRUtils::EXPR(tmp);
                        has_len = true;
                    } else if( kw == "kind" ) {
                        if (has_kind) {
                            diag.add(Diagnostic(
                                "duplicate `kind` type parameter in character type-spec",
                                Level::Error, Stage::Semantic, {
                                    Label("", {func_call_t->m_keywords[i].loc})
                                }));
                            throw SemanticAbort();
                        }
                        kind = evaluate_type_spec_kind(func_call_t->m_keywords[i].m_value);
                        has_kind = true;
                    } else {
                        diag.add(Diagnostic(
                            "only `len` and `kind` are allowed as type parameters in character type-spec",
                            Level::Error, Stage::Semantic, {
                                Label("", {func_call_t->m_keywords[i].loc})
                            }));
                        throw SemanticAbort();
                    }
                }
                if (!ASRUtils::is_supported_character_kind(kind)) {
                    diag.add(Diagnostic(
                        "kind " + std::to_string(kind) +
                        " is not supported for character, only 1 and 4 are",
                        Level::Error, Stage::Semantic, {
                            Label("", {type_spec->base.loc})
                        }));
                    throw SemanticAbort();
                }
                if (!alloc_arg.m_len_expr) {
                    // Per Fortran 2023 7.4.4.2 p4, an omitted character length defaults to 1.
                    alloc_arg.m_len_expr = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                        al, loc, 1, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4))));
                }
                alloc_arg.m_len_expr = clamp_character_length_non_negative(
                    alloc_arg.m_len_expr, loc);
                ASR::expr_t* type_len_expr = alloc_arg.m_len_expr;
                if (type_len_expr) {
                    ASRUtils::ExprStmtDuplicator duplicator(al);
                    type_len_expr = duplicator.duplicate_expr(type_len_expr);
                }
                alloc_arg.m_type = ASRUtils::TYPE(ASR::make_String_t(al,
                    loc, kind, type_len_expr,
                    ASR::string_length_kindType::ExpressionLength,
                    ASR::string_physical_typeType::DescriptorString));
            } else if( type_name == "integer" || type_name == "real"
                    || type_name == "complex" || type_name == "logical" ) {
                int64_t kind = 4;
                if( type_name == "integer" ) {
                    kind = compiler_options.po.default_integer_kind;
                } else if( type_name == "real" || type_name == "complex" ) {
                    kind = compiler_options.po.default_real_kind;
                }
                if (func_call_t->n_args == 1 && func_call_t->m_args[0].m_end) {
                    kind = evaluate_type_spec_kind(func_call_t->m_args[0].m_end);
                } else {
                    for( size_t j = 0; j < func_call_t->n_keywords; j++ ) {
                        if( to_lower(std::string(func_call_t->m_keywords[j].m_arg)) == "kind" ) {
                            kind = evaluate_type_spec_kind(func_call_t->m_keywords[j].m_value);
                        }
                    }
                }
                if( type_name == "integer" ) {
                    alloc_arg.m_type = ASRUtils::TYPE(ASR::make_Integer_t(al,
                        loc, kind));
                } else if( type_name == "real" ) {
                    alloc_arg.m_type = ASRUtils::TYPE(ASR::make_Real_t(al,
                        loc, kind));
                } else if( type_name == "complex" ) {
                    alloc_arg.m_type = ASRUtils::TYPE(ASR::make_Complex_t(al,
                        loc, kind));
                } else if( type_name == "logical" ) {
                    alloc_arg.m_type = ASRUtils::TYPE(ASR::make_Logical_t(al,
                        loc, kind));
                }
            } else {
                return lower_allocate_derived_type_spec(
                    func_call_to_derived_type_spec(*func_call_t), alloc_arg, loc);
            }
        } else if( AST::is_a<AST::Name_t>(*type_spec) ) {
            AST::Name_t* name_t = AST::down_cast<AST::Name_t>(type_spec);
            std::string name_lower = to_lower(name_t->m_id);
            if( name_lower == "integer" ) {
                alloc_arg.m_type = ASRUtils::TYPE(ASR::make_Integer_t(al,
                    loc, compiler_options.po.default_integer_kind));
            } else if( name_lower == "real" ) {
                alloc_arg.m_type = ASRUtils::TYPE(ASR::make_Real_t(al,
                    loc, compiler_options.po.default_real_kind));
            } else if( name_lower == "complex" ) {
                alloc_arg.m_type = ASRUtils::TYPE(ASR::make_Complex_t(al,
                    loc, compiler_options.po.default_real_kind));
            } else if( name_lower == "logical" ) {
                alloc_arg.m_type = ASRUtils::TYPE(ASR::make_Logical_t(al,
                    loc, 4));
            } else {
                ASR::symbol_t *v = current_scope->resolve_symbol(name_lower);
                if (v && ASRUtils::symbol_get_past_external(v)
                        && ASR::is_a<ASR::Struct_t>(*ASRUtils::symbol_get_past_external(v))) {
                    // `t` is `t()`, with the default kind type parameter
                    // values of a parameterized derived type
                    AST::AttrType_t* spec = AST::down_cast2<AST::AttrType_t>(
                        AST::make_AttrType_t(al, type_spec->base.loc,
                            AST::decl_typeType::TypeType, nullptr, 0, nullptr,
                            name_t->m_id, AST::symbolType::None));
                    return lower_allocate_derived_type_spec(spec, alloc_arg, loc);
                } else if (v) {
                    ASR::ttype_t* struct_t = ASRUtils::make_StructType_t_util(al, loc, v, true);
                    alloc_arg.m_type = struct_t;
                    alloc_arg.m_sym_subclass = v;
                } else {
                    diag.add(Diagnostic(
                        "The type-spec: `" + std::string(name_t->m_id)
                        + "` is not supported yet",
                        Level::Error, Stage::Semantic, {
                            Label("",{type_spec->base.loc})
                        }));
                    throw SemanticAbort();
                }
            }
        } else {
            LCOMPILERS_ASSERT_MSG(false, std::to_string(type_spec->type));
        }
        return nullptr;
    }

    // The dynamic type that MOLD= gives a polymorphic `target`, when the
    // mold is of a derived type known at compile time, as a type-spec does.
    // The dynamic type of a polymorphic mold is known only at run time.
    ASR::symbol_t* get_mold_subclass(ASR::expr_t* target, ASR::expr_t* mold) {
        ASR::ttype_t* mold_elem_type = ASRUtils::extract_type(ASRUtils::expr_type(mold));
        if (!ASRUtils::is_class_type(ASRUtils::extract_type(ASRUtils::expr_type(target)))
                || !ASR::is_a<ASR::StructType_t>(*mold_elem_type)
                || ASRUtils::is_class_type(mold_elem_type)) {
            return nullptr;
        }
        return ASRUtils::import_struct_sym_as_external(al, mold,
            current_scope);
    }

    // Lower the codimensions `[...]` written after the name of an allocate
    // object, or of the associate name of a coarray association.
    void lower_coarray_codims(const AST::CoarrayRef_t &coarray_ast,
            Vec<ASR::codimension_t> &codims_vec) {
        ASR::ttype_t *int_type = ASRUtils::TYPE(ASR::make_Integer_t(al,
            coarray_ast.base.base.loc, compiler_options.po.default_integer_kind));
        ASR::expr_t *const_1 = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al,
            coarray_ast.base.base.loc, 1, int_type));
        codims_vec.reserve(al, coarray_ast.n_coargs);
        for (size_t j = 0; j < coarray_ast.n_coargs; j++) {
            ASR::codimension_t new_codim;
            new_codim.loc = coarray_ast.m_coargs[j].loc;
            new_codim.m_start = nullptr;
            new_codim.m_end = nullptr;
            if (coarray_ast.m_coargs[j].m_star == AST::codimension_typeType::CodimensionStar) {
                if (j != coarray_ast.n_coargs - 1) {
                    diag.add(Diagnostic(
                        "The upper cobound `*` must appear "
                        "only in the last codimension",
                        Level::Error, Stage::Semantic, {
                            Label("", {coarray_ast.m_coargs[j].loc})
                        }));
                    throw SemanticAbort();
                }
                if (coarray_ast.m_coargs[j].m_start) {
                    this->visit_expr(*(coarray_ast.m_coargs[j].m_start));
                    new_codim.m_start = ASRUtils::EXPR(tmp);
                } else {
                    new_codim.m_start = const_1;
                }
                new_codim.m_end = nullptr;
                new_codim.m_end_star = ASR::codimension_typeType::CodimensionStar;
            } else {
                if (j == coarray_ast.n_coargs - 1) {
                    diag.add(Diagnostic(
                        "The last upper cobound of a coarray must be `*`",
                        Level::Error, Stage::Semantic, {
                            Label("", {coarray_ast.m_coargs[j].loc})
                        }));
                    throw SemanticAbort();
                }
                if (coarray_ast.m_coargs[j].m_start) {
                    this->visit_expr(*(coarray_ast.m_coargs[j].m_start));
                    new_codim.m_start = ASRUtils::EXPR(tmp);
                } else {
                    // If only a scalar cobound is provided (e.g. 2), it represents the upper bound.
                    // The lower bound implicitly defaults to 1.
                    new_codim.m_start = const_1;
                }
                LCOMPILERS_ASSERT_MSG(coarray_ast.m_coargs[j].m_end, "missing ucobound")
                this->visit_expr(*(coarray_ast.m_coargs[j].m_end));
                new_codim.m_end = ASRUtils::EXPR(tmp);
                new_codim.m_end_star = ASR::codimension_typeType::CodimensionExpr;
            }
            codims_vec.push_back(al, new_codim);
        }
    }

    void visit_Allocate(const AST::Allocate_t& x) {
        Vec<ASR::alloc_arg_t> alloc_args_vec;
        alloc_args_vec.reserve(al, x.n_args);
        ASR::ttype_t *int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc, compiler_options.po.default_integer_kind));
        ASR::expr_t* const_1 = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, x.base.base.loc, 1, int_type));
        // The type-spec of a typed allocation, `allocate(type-spec :: a, b)`,
        // applies to every allocation object, but the parser attaches it to
        // the first one only. Lower it once for the whole statement.
        bool has_type_spec = x.n_args > 0 && x.m_args[0].m_start &&
            !x.m_args[0].m_end && x.m_args[0].m_step;
        for( size_t i = 0; i < x.n_args; i++ ) {
            if( x.m_args[i].m_start && !x.m_args[i].m_end && !x.m_args[i].m_step ) {
                // `allocate(t(*) :: )`
                diag.add(Diagnostic(
                    "an allocate-object must follow the type-spec",
                    Level::Error, Stage::Semantic, {
                        Label("", {x.m_args[i].m_start->base.loc})
                    }));
                throw SemanticAbort();
            }
        }
        ASR::alloc_arg_t type_spec_arg;
        type_spec_arg.m_len_expr = nullptr;
        type_spec_arg.m_type = nullptr;
        type_spec_arg.m_sym_subclass = nullptr;
        ASR::symbol_t* type_spec_template = nullptr;
        if( has_type_spec ) {
            type_spec_template = lower_allocate_type_spec(x.m_args[0].m_start,
                type_spec_arg, x.base.base.loc);
            ASR::expr_t* len_expr = type_spec_arg.m_len_expr;
            if( x.n_args > 1 && len_expr && !ASRUtils::expr_value(len_expr) &&
                    !ASR::is_a<ASR::Var_t>(*len_expr) ) {
                // The type parameter is evaluated once for the statement,
                // so store it in a temporary shared by all the objects.
                ASR::ttype_t* len_type = ASRUtils::expr_type(len_expr);
                std::string tmp_name = current_scope->get_unique_name(
                    "lfortran_tmp_alloc_len");
                ASR::asr_t* tmp_sym = ASRUtils::make_Variable_t_util(
                    al, x.base.base.loc, current_scope, s2c(al, tmp_name),
                    nullptr, 0, ASR::intentType::Local, nullptr, nullptr,
                    ASR::storage_typeType::Default, len_type, nullptr,
                    current_procedure_abi_type, ASR::Public,
                    ASR::presenceType::Required, false);
                current_scope->add_symbol(tmp_name,
                    ASR::down_cast<ASR::symbol_t>(tmp_sym));
                ASR::expr_t* tmp_var = ASRUtils::EXPR(ASR::make_Var_t(
                    al, x.base.base.loc, ASR::down_cast<ASR::symbol_t>(tmp_sym)));
                current_body->push_back(al, ASRUtils::STMT(
                    ASRUtils::make_Assignment_t_util(al, x.base.base.loc,
                        tmp_var, len_expr, nullptr, false, false)));
                ASR::String_t* str_type = ASR::down_cast<ASR::String_t>(type_spec_arg.m_type);
                type_spec_arg.m_len_expr = tmp_var;
                type_spec_arg.m_type = ASRUtils::TYPE(ASR::make_String_t(al,
                    x.base.base.loc, str_type->m_kind, tmp_var,
                    str_type->m_len_kind, str_type->m_physical_type));
            }
        }
        for( size_t i = 0; i < x.n_args; i++ ) {
            ASR::alloc_arg_t new_arg;
            new_arg.m_a = nullptr;
            new_arg.m_dims = nullptr;
            new_arg.n_dims = 0;
            new_arg.m_len_expr = nullptr;
            new_arg.m_type = nullptr;
            new_arg.m_sym_subclass = nullptr;
            new_arg.m_codims = nullptr;
            new_arg.n_codims = 0;
            ASR::expr_t* tmp_stmt = nullptr;
            new_arg.loc = x.base.base.loc;
            // The derived-type-spec of this allocation and its type name's symbol
            AST::expr_t* arg_type_spec = nullptr;
            ASR::symbol_t* arg_type_spec_template = nullptr;
            auto visit_ast_alloc_expr = [&](AST::expr_t* ast_target) -> ASR::expr_t* {
                if (AST::is_a<AST::CoarrayRef_t>(*ast_target)) {
                    const AST::CoarrayRef_t &coarray_ast = *AST::down_cast<AST::CoarrayRef_t>(ast_target);
                    Vec<ASR::codimension_t> codims_vec;
                    lower_coarray_codims(coarray_ast, codims_vec);
                    new_arg.m_codims = codims_vec.p;
                    new_arg.n_codims = codims_vec.size();

                    if (coarray_ast.n_args > 0) {
                        AST::expr_t* base_ast = AST::down_cast<AST::expr_t>(
                            AST::make_FuncCallOrArray_t(al, coarray_ast.base.base.loc,
                                coarray_ast.m_name, coarray_ast.m_member,
                                coarray_ast.n_member, coarray_ast.m_args,
                                coarray_ast.n_args, coarray_ast.m_fnkw,
                                coarray_ast.n_fnkw, nullptr, 0, nullptr, 0));
                        this->visit_expr(*base_ast);
                    } else {
                        AST::expr_t* base_ast = AST::down_cast<AST::expr_t>(
                            AST::make_Name_t(al, coarray_ast.base.base.loc,
                                coarray_ast.m_name, coarray_ast.m_member,
                                coarray_ast.n_member));
                        this->visit_expr(*base_ast);
                    }
                    return ASRUtils::EXPR(tmp);
                } else {
                    this->visit_expr(*ast_target);
                    return ASRUtils::EXPR(tmp);
                }
            };
            bool plain_object = x.m_args[i].m_end && !x.m_args[i].m_start && !x.m_args[i].m_step;
            if( has_type_spec && (i == 0 || plain_object) ) {
                tmp_stmt = visit_ast_alloc_expr(i == 0 ? x.m_args[0].m_step : x.m_args[i].m_end);
                if( i == 0 ) {
                    new_arg.m_type = type_spec_arg.m_type;
                    new_arg.m_len_expr = type_spec_arg.m_len_expr;
                } else {
                    // Each object gets its own copy of the type-spec
                    if( type_spec_arg.m_type ) {
                        new_arg.m_type = ASRUtils::duplicate_type(al, type_spec_arg.m_type);
                    }
                    if( type_spec_arg.m_len_expr ) {
                        ASRUtils::ExprStmtDuplicator duplicator(al);
                        duplicator.allow_procedure_calls = true;
                        new_arg.m_len_expr = duplicator.duplicate_expr(type_spec_arg.m_len_expr);
                    }
                }
                new_arg.m_sym_subclass = type_spec_arg.m_sym_subclass;
                arg_type_spec = x.m_args[0].m_start;
                arg_type_spec_template = type_spec_template;
            } else if( plain_object ) {
                tmp_stmt = visit_ast_alloc_expr(x.m_args[i].m_end);

                if (ASR::is_a<ASR::StringItem_t>(*tmp_stmt)) {
                    diag.add(Diagnostic(
                        "Deferred-length CHARACTER variable must be allocated with a character length `character(..)`",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.m_args[i].m_end->base.loc})
                        }));
                    throw SemanticAbort();
                }
            } else if( x.m_args[i].m_start && !x.m_args[i].m_end && x.m_args[i].m_step ) {
                tmp_stmt = visit_ast_alloc_expr(x.m_args[i].m_step);
                arg_type_spec = x.m_args[i].m_start;
                arg_type_spec_template = lower_allocate_type_spec(
                    x.m_args[i].m_start, new_arg, x.base.base.loc);
            }
            ASR::expr_t *array_stmt = tmp_stmt;
            // Assume that tmp is an `ArraySection` or `ArrayItem`
            if( ASR::is_a<ASR::ArraySection_t>(*array_stmt) ) {
                ASR::ArraySection_t* array_ref = ASR::down_cast<ASR::ArraySection_t>(array_stmt);
                new_arg.m_a = array_ref->m_v;
                if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*new_arg.m_a)) {
                    new_arg.m_a = ASR::down_cast<ASR::ArrayPhysicalCast_t>(new_arg.m_a)->m_arg;
                }
                Vec<ASR::dimension_t> dims_vec;
                dims_vec.reserve(al, array_ref->n_args);
                for( size_t j = 0; j < array_ref->n_args; j++ ) {
                    ASR::dimension_t new_dim; new_dim.m_length = nullptr;
                    new_dim.m_start = nullptr;
                    new_dim.loc = array_ref->m_args[j].loc;
                    ASR::expr_t* m_left = array_ref->m_args[j].m_left;
                    if( m_left != nullptr ) {
                        new_dim.m_start = m_left;
                    } else {
                        new_dim.m_start = const_1;
                    }
                    ASR::expr_t* m_right = array_ref->m_args[j].m_right;
                    new_dim.m_length = ASRUtils::compute_length_from_start_end(al, new_dim.m_start, m_right);
                    dims_vec.push_back(al, new_dim);
                }
                new_arg.m_dims = dims_vec.p;
                new_arg.n_dims = dims_vec.size();
            } else if( ASR::is_a<ASR::ArrayItem_t>(*array_stmt) ) {
                ASR::ArrayItem_t* array_ref = ASR::down_cast<ASR::ArrayItem_t>(array_stmt);
                new_arg.m_a = array_ref->m_v;
                if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*new_arg.m_a)) {
                    new_arg.m_a = ASR::down_cast<ASR::ArrayPhysicalCast_t>(new_arg.m_a)->m_arg;
                }
                Vec<ASR::dimension_t> dims_vec;
                dims_vec.reserve(al, array_ref->n_args);
                for( size_t j = 0; j < array_ref->n_args; j++ ) {
                    ASR::dimension_t new_dim; new_dim.m_length = nullptr;
                    new_dim.m_start = nullptr;
                    new_dim.loc = array_ref->m_args[j].loc;
                    new_dim.m_start = const_1;
                    new_dim.m_length = ASRUtils::compute_length_from_start_end(al, new_dim.m_start,
                                            array_ref->m_args[j].m_right);
                    dims_vec.push_back(al, new_dim);
                }
                new_arg.m_dims = dims_vec.p;
                new_arg.n_dims = dims_vec.size();
            } else if( ASR::is_a<ASR::Var_t>(*array_stmt) ||
                       ASR::is_a<ASR::StructInstanceMember_t>(*array_stmt) ) {
                new_arg.m_a = array_stmt;
                new_arg.m_dims = nullptr;
                new_arg.n_dims = 0;
            }
            if( new_arg.m_a ) {
                check_not_associate_name(new_arg.m_a, "allocated");
                check_association_definable(new_arg.m_a, /*pointer_association=*/true);
                check_intent_in_pointer_or_alloc_target(new_arg.m_a, "allocate");
            }
            if( arg_type_spec_template && new_arg.m_a ) {
                check_allocate_derived_type_spec(new_arg.m_a,
                    new_arg.m_sym_subclass, arg_type_spec_template,
                    arg_type_spec->base.loc);
            }
            alloc_args_vec.push_back(al, new_arg);
        }

        bool cond = x.n_keywords == 0;
        // `source_cond` and `mold_cond` record whether the keyword appears
        // anywhere in the statement, in any order among the other alloc-opts.
        bool source_cond = false, mold_cond = false;
        ASR::expr_t *stat = nullptr, *errmsg = nullptr, *source = nullptr, *mold = nullptr;
        for ( size_t i=0; i<x.n_keywords; i++ ) {
            std::string keyword = to_lower(x.m_keywords[i].m_arg);
            bool is_stat = keyword == "stat";
            bool is_errmsg = keyword == "errmsg";
            bool is_source = keyword == "source";
            bool is_mold = keyword == "mold";
            cond = cond || (is_stat || is_errmsg || is_source || is_mold);
            if( is_stat ) {
                this->visit_expr(*(x.m_keywords[i].m_value));
                stat = ASRUtils::EXPR(tmp);
                check_association_definable(stat);
            } else if( is_errmsg ) {
                this->visit_expr(*(x.m_keywords[i].m_value));
                errmsg = ASRUtils::EXPR(tmp);
                check_association_definable(errmsg);
            } else if( is_source ) {
                source_cond = true;
                this->visit_expr(*(x.m_keywords[i].m_value));
                source = ASRUtils::EXPR(tmp);
                if (ASRUtils::is_assumed_rank_array(ASRUtils::expr_type(source)) &&
                        ASR::is_a<ASR::Var_t>(*source)) {
                    std::string var_name = ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(source)->m_v);
                    if (assumed_rank_arrays.find(var_name) != assumed_rank_arrays.end()) {
                        size_t rank = assumed_rank_arrays[var_name];
                        ASR::ttype_t* elem_type = ASRUtils::extract_type(ASRUtils::expr_type(source));
                        ASR::ttype_t* new_type = ASRUtils::create_array_type_with_empty_dims(al, rank, elem_type);
                        source = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(al, source->base.loc,
                            source, ASR::array_physical_typeType::AssumedRankArray,
                            ASR::array_physical_typeType::DescriptorArray, new_type, nullptr));
                    }
                }
                set_string_len_if_needed(x, alloc_args_vec, source_cond, source);
            } else if ( is_mold ) {
                mold_cond = true;
                this->visit_expr(*(x.m_keywords[i].m_value));
                mold = ASRUtils::EXPR(tmp);
                set_string_len_if_needed(x, alloc_args_vec, mold_cond, mold);
            }
        }

        // When source is a FunctionCall, materialize it into a temporary
        // variable so the function is called only once. Without this, the
        // source expression is duplicated into ArrayBound, ArraySize,
        // Allocate, and Assignment nodes, causing multiple evaluations.
        // A scalar whose result is finalized after the statement (F2018
        // 7.5.6.3 p5) is left in place when every object is a scalar, since
        // it is then not duplicated: assigning it to a temporary would
        // finalize the undefined temporary, and the result and the temporary
        // would both be finalized. The array_op pass copies the source into
        // an array object separately, so the temporary is kept for it.
        bool source_used_once = source_cond && source != nullptr &&
            ASRUtils::is_finalizable_function_reference(source);
        for (size_t i = 0; source_used_once && i < alloc_args_vec.size(); i++) {
            if (alloc_args_vec[i].n_dims > 0 ||
                    ASRUtils::is_array(ASRUtils::expr_type(alloc_args_vec[i].m_a))) {
                source_used_once = false;
            }
        }
        if (source_cond && source != nullptr &&
                ASR::is_a<ASR::FunctionCall_t>(*source) && !source_used_once) {
            ASR::ttype_t* source_type = ASRUtils::expr_type(source);
            std::string tmp_name = current_scope->get_unique_name(
                "__lfortran_allocate_source_tmp");
            SetChar variable_dependencies_vec;
            variable_dependencies_vec.reserve(al, 1);
            ASRUtils::collect_variable_dependencies(
                al, variable_dependencies_vec, source_type);
            ASR::symbol_t* type_decl = ASRUtils::get_struct_sym_from_struct_expr(source);
            if (type_decl != nullptr) {
                type_decl = ASRUtils::import_struct_type(al, type_decl, current_scope);
            }
            ASR::asr_t* tmp_sym = ASRUtils::make_Variable_t_util(
                al, x.base.base.loc, current_scope, s2c(al, tmp_name),
                variable_dependencies_vec.p, variable_dependencies_vec.size(),
                ASR::intentType::Local, nullptr, nullptr,
                ASR::storage_typeType::Default, source_type, type_decl,
                current_procedure_abi_type, ASR::Public,
                ASR::presenceType::Required, false);
            current_scope->add_symbol(tmp_name,
                ASR::down_cast<ASR::symbol_t>(tmp_sym));
            ASR::expr_t* tmp_var = ASRUtils::EXPR(ASR::make_Var_t(
                al, x.base.base.loc, ASR::down_cast<ASR::symbol_t>(tmp_sym)));
            // A pointer result is associated with the temporary, which then
            // refers to the target like the function reference itself.
            ASR::stmt_t* assign_source = ASRUtils::is_pointer(source_type)
                ? ASRUtils::STMT(ASRUtils::make_Associate_t_util(
                    al, x.base.base.loc, tmp_var, source))
                : ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                    al, x.base.base.loc, tmp_var, source, nullptr,
                    compiler_options.po.realloc_lhs_arrays, false));
            current_body->push_back(al, assign_source);
            source = tmp_var;
        }

        if ( mold_cond || source_cond ) {
            Vec<ASR::alloc_arg_t> new_alloc_args_vec;
            new_alloc_args_vec.reserve(al, alloc_args_vec.size());
            for (size_t i = 0; i < alloc_args_vec.size(); i++) {
                if ( alloc_args_vec[i].n_dims == 0 ) {
                    if (mold_cond ) {
                        ASR::ttype_t* mold_type = ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(mold));
                        ASR::ttype_t* a_type = ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(alloc_args_vec[i].m_a));
                        if ( ASRUtils::check_equal_type(mold_type, a_type, mold, alloc_args_vec[i].m_a) ) {
                            if (ASRUtils::is_array(mold_type)) {
                                // Compute m_len_expr for character arrays
                                ASR::expr_t* len_expr = alloc_args_vec[i].m_len_expr;
                                if (len_expr == nullptr && ASRUtils::is_character(*ASRUtils::type_get_past_array(mold_type))) {
                                    len_expr = ASRUtils::EXPR(
                                        ASR::make_StringLen_t(al, x.base.base.loc, mold,
                                            ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc,
                                                compiler_options.po.default_integer_kind)),
                                            nullptr
                                        )
                                    );
                                }
                                // Record the mold's element type: it marks the
                                // allocation as MOLD=, so the mold's values are not
                                // copied, and gives a class(*) target its dynamic type.
                                ASR::ttype_t* mold_elem_type = ASRUtils::extract_type(mold_type);
                                if (ASR::is_a<ASR::Array_t>(*mold_type) && ASR::down_cast<ASR::Array_t>(mold_type)->n_dims > 0 && ASR::down_cast<ASR::Array_t>(mold_type)->m_dims[0].m_length != nullptr) {
                                    ASR::Array_t* mold_array_type = ASR::down_cast<ASR::Array_t>(mold_type);
                                    ASR::alloc_arg_t new_arg;
                                    new_arg.loc = alloc_args_vec[i].loc;
                                    new_arg.m_a = alloc_args_vec[i].m_a;
                                    new_arg.m_len_expr = len_expr;
                                    new_arg.m_type = mold_elem_type;
                                    new_arg.m_sym_subclass = get_mold_subclass(alloc_args_vec[i].m_a, mold);
                                    new_arg.m_dims = ASRUtils::dimensions_copy(al, mold_array_type->m_dims, mold_array_type->n_dims);
                                    new_arg.n_dims = mold_array_type->n_dims;
                                    new_arg.m_codims = nullptr;
                                    new_arg.n_codims = 0;
                                    new_alloc_args_vec.push_back(al, new_arg);
                                } else {
                                    int n_dims = ASRUtils::extract_n_dims_from_ttype(mold_type);
                                    ASR::expr_t* mold_for_bounds = mold;
                                    if (n_dims == 0 && ASRUtils::is_assumed_rank_array(mold_type) &&
                                            ASR::is_a<ASR::Var_t>(*mold)) {
                                        std::string var_name = ASRUtils::symbol_name(
                                            ASR::down_cast<ASR::Var_t>(mold)->m_v);
                                        auto it = assumed_rank_arrays.find(var_name);
                                        if (it != assumed_rank_arrays.end()) {
                                            n_dims = it->second;
                                            ASR::ttype_t* elem_type = ASRUtils::extract_type(mold_type);
                                            ASR::ttype_t* new_type = ASRUtils::create_array_type_with_empty_dims(
                                                al, n_dims, elem_type);
                                            mold_for_bounds = ASRUtils::EXPR(
                                                ASRUtils::make_ArrayPhysicalCast_t_util(al, mold->base.loc,
                                                    mold, ASR::array_physical_typeType::AssumedRankArray,
                                                    ASR::array_physical_typeType::DescriptorArray, new_type, nullptr));
                                        }
                                    }
                                    Vec<ASR::dimension_t> mold_dims_vec; mold_dims_vec.reserve(al, n_dims);
                                    ASR::ttype_t* integer_type = ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc, 4));
                                    for(int i=0; i<n_dims; i++) {
                                        ASR::dimension_t dim;
                                        dim.loc = x.base.base.loc;
                                        dim.m_start = ASRUtils::EXPR(ASR::make_ArrayBound_t(
                                            al, x.base.base.loc, mold_for_bounds,
                                            ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                                                al, x.base.base.loc, i+1, integer_type)),
                                            integer_type, ASR::arrayboundType::LBound, nullptr));
                                        dim.m_length = ASRUtils::EXPR(ASR::make_ArraySize_t(
                                al, x.base.base.loc, mold_for_bounds, ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, x.base.base.loc, i+1, integer_type)), integer_type, nullptr));
                                        mold_dims_vec.push_back(al, dim);
                                    }
                                    ASR::alloc_arg_t new_arg;
                                    new_arg.loc = alloc_args_vec[i].loc;
                                    new_arg.m_a = alloc_args_vec[i].m_a;
                                    new_arg.m_len_expr = len_expr;
                                    new_arg.m_type = mold_elem_type;
                                    new_arg.m_sym_subclass = get_mold_subclass(alloc_args_vec[i].m_a, mold);
                                    new_arg.m_dims = mold_dims_vec.p;
                                    new_arg.n_dims = mold_dims_vec.size();
                                    new_arg.m_codims = nullptr;
                                    new_arg.n_codims = 0;
                                    new_alloc_args_vec.push_back(al, new_arg);
                                }
                            } else if ( ASR::is_a<ASR::StructType_t>(*mold_type) ||
                                        ASRUtils::is_unlimited_polymorphic_type(a_type) ) {
                                // For StructType mold or when allocatee is
                                // unlimited polymorphic (class(*)), record the
                                // mold type so the runtime allocates the
                                // correct concrete type.
                                ASR::alloc_arg_t new_arg;
                                new_arg.loc = alloc_args_vec[i].loc;
                                new_arg.m_a = alloc_args_vec[i].m_a;
                                new_arg.m_len_expr = nullptr;
                                new_arg.m_type = mold_type;
                                new_arg.m_sym_subclass = nullptr;
                                new_arg.m_dims = nullptr;
                                new_arg.n_dims = 0;
                                new_arg.m_codims = nullptr;
                                new_arg.n_codims = 0;
                                new_alloc_args_vec.push_back(al, new_arg);
                            } else if ( ASRUtils::is_character(*mold_type) && ASRUtils::is_character(*a_type)) {
                                ASR::alloc_arg_t new_arg;
                                new_arg.loc = alloc_args_vec[i].loc;
                                new_arg.m_a = alloc_args_vec[i].m_a;
                                new_arg.m_len_expr = ASRUtils::EXPR(
                                    ASR::make_StringLen_t(al, x.base.base.loc, mold,
                                        ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc,
                                            compiler_options.po.default_integer_kind)),
                                        nullptr
                                    )
                                );
                                new_arg.m_type = nullptr;
                                new_arg.m_sym_subclass = nullptr;
                                new_arg.m_dims = nullptr;
                                new_arg.n_dims = 0;
                                new_arg.m_codims = nullptr;
                                new_arg.n_codims = 0;
                                new_alloc_args_vec.push_back(al, new_arg);
                            } else if ( ASRUtils::is_integer(*mold_type) ||
                                        ASRUtils::is_real(*mold_type) ||
                                        ASRUtils::is_complex(*mold_type) ||
                                        ASRUtils::is_logical(*mold_type) ||
                                        ASR::is_a<ASR::CPtr_t>(*mold_type) ) {
                                // A scalar mold of a numeric, logical or
                                // C pointer type has no shape, length or
                                // dynamic type to give. Record its type: it
                                // marks the allocation as MOLD=, so the
                                // mold's value is not copied.
                                ASR::alloc_arg_t new_arg = alloc_args_vec[i];
                                new_arg.m_type = mold_type;
                                new_alloc_args_vec.push_back(al, new_arg);
                            } else {
                                diag.add(Diagnostic("The type of the argument is not supported yet for mold.",
                                    Level::Error, Stage::Semantic, {
                                        Label("",{mold->base.loc})
                                    }));
                                throw SemanticAbort();
                            }
                        } else {
                            diag.add(Diagnostic(
                                "The type of the variable to be allocated does not match the type of the mold.",
                                Level::Error, Stage::Semantic, {
                                    Label("",{x.base.base.loc})
                                }));
                            throw SemanticAbort();
                        }
                    } else if ( source_cond && ASRUtils::is_array(ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(source))) ) {
                        ASR::ttype_t* source_type = ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(source));
                        ASR::alloc_arg_t new_arg;
                        // Compute m_len_expr for character arrays
                        ASR::expr_t* len_expr = alloc_args_vec[i].m_len_expr;
                        if (len_expr == nullptr && ASRUtils::is_character(*ASRUtils::type_get_past_array(source_type))) {
                            len_expr = ASRUtils::EXPR(
                                ASR::make_StringLen_t(al, x.base.base.loc, source,
                                    ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc,
                                        compiler_options.po.default_integer_kind)),
                                    nullptr
                                )
                            );
                        }
                        if (ASR::down_cast<ASR::Array_t>(source_type)->n_dims > 0 && ASR::down_cast<ASR::Array_t>(source_type)->m_dims[0].m_length != nullptr) {
                            ASR::Array_t* source_array_type = ASR::down_cast<ASR::Array_t>(source_type);
                            new_arg.loc = alloc_args_vec[i].loc;
                            new_arg.m_a = alloc_args_vec[i].m_a;
                            new_arg.m_len_expr = len_expr;
                            new_arg.m_type = nullptr;
                            new_arg.m_sym_subclass = nullptr;
                            new_arg.m_dims = ASRUtils::dimensions_copy(al, source_array_type->m_dims, source_array_type->n_dims);
                            new_arg.n_dims = source_array_type->n_dims;
                            new_arg.m_codims = nullptr;
                            new_arg.n_codims = 0;
                        } else {
                            int n_dims = ASRUtils::extract_n_dims_from_ttype(source_type);
                            Vec<ASR::dimension_t> source_dims_vec; source_dims_vec.reserve(al, n_dims);
                            ASR::ttype_t* integer_type = ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc, 4));
                            for(int i=0; i<n_dims; i++) {
                                ASR::dimension_t dim;
                                dim.loc = x.base.base.loc;
                                dim.m_start = ASRUtils::EXPR(ASR::make_ArrayBound_t(
                                    al, x.base.base.loc, source,
                                    ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                                        al, x.base.base.loc, i+1, integer_type)),
                                    integer_type, ASR::arrayboundType::LBound, nullptr));
                                dim.m_length = ASRUtils::EXPR(ASR::make_ArraySize_t(
                                    al, x.base.base.loc, source, ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                                        al, x.base.base.loc, i+1, integer_type)), integer_type, nullptr));
                                source_dims_vec.push_back(al, dim);
                            }
                            new_arg.loc = alloc_args_vec[i].loc;
                            new_arg.m_a = alloc_args_vec[i].m_a;
                            new_arg.m_len_expr = len_expr;
                            new_arg.m_type = nullptr;
                            new_arg.m_sym_subclass = nullptr;
                            new_arg.m_dims = source_dims_vec.p;
                            new_arg.n_dims = source_dims_vec.size();
                            new_arg.m_codims = nullptr;
                            new_arg.n_codims = 0;
                        }
                        new_alloc_args_vec.push_back(al, new_arg);
                    } else {
                        new_alloc_args_vec.push_back(al, alloc_args_vec[i]);
                    }
                } else {
                    // n_dims > 0: explicit bounds provided in the allocate statement.
                    // Record the mold's element type: it marks the allocation as
                    // MOLD=, so the mold's values are not copied, and gives a
                    // class(*) target its dynamic type.
                    if (mold_cond) {
                        ASR::alloc_arg_t new_arg = alloc_args_vec[i];
                        new_arg.m_type = ASRUtils::extract_type(
                            ASRUtils::expr_type(mold));
                        new_arg.m_sym_subclass = get_mold_subclass(alloc_args_vec[i].m_a, mold);
                        new_alloc_args_vec.push_back(al, new_arg);
                    } else {
                        new_alloc_args_vec.push_back(al, alloc_args_vec[i]);
                    }
                }
            }
            alloc_args_vec = new_alloc_args_vec;
            if (!source_cond && mold_cond) {
                // mold= only specifies shape/type, no data copy needed.
                // For assumed-rank mold, avoid setting source since the
                // array_op pass cannot handle assumed-rank expressions.
                ASR::ttype_t* mold_type_ = ASRUtils::type_get_past_allocatable_pointer(
                    ASRUtils::expr_type(mold));
                if (!ASRUtils::is_assumed_rank_array(mold_type_)) {
                    source = mold;
                }
            } else if (!source_cond) {
                source = mold;
            }
        }

        if( !cond ) {
            diag.add(Diagnostic(
                "`allocate` statement only "
                "accepts four keyword arguments: "
                "`stat`, `errmsg`, `source` and `mold`",
                Level::Error, Stage::Semantic, {
                    Label("",{x.base.base.loc})
                }));
            throw SemanticAbort();
        }

        // Perform all validation checks BEFORE creating any ASR nodes
        // to avoid creating malformed ASR when continuing compilation after errors
        for (size_t i = 0; i < alloc_args_vec.n; i++) {
            ASR::expr_t* alloc_expr = alloc_args_vec.p[i].m_a;
            ASR::ttype_t* alloc_type = ASRUtils::expr_type(alloc_expr);
            
            if (!ASRUtils::is_allocatable(alloc_type) && !ASRUtils::is_pointer(alloc_type)) {
                ASR::symbol_t* sym = get_allocate_expr_sym(alloc_expr);
                ASR::symbol_t* sym_past_external = sym ? ASRUtils::symbol_get_past_external(sym) : nullptr;
                bool sym_is_variable = sym_past_external && ASR::is_a<ASR::Variable_t>(*sym_past_external);
                ASR::ttype_t* sym_type = sym_is_variable ? ASRUtils::symbol_type(sym) : nullptr;
                if (!sym_is_variable || !sym_type || (!ASRUtils::is_allocatable(sym_type) && !ASRUtils::is_pointer(sym_type))) {
                    std::string var_name = sym ? ASRUtils::symbol_name(sym) : "variable";
                    std::string type_str = sym_is_variable ?
                        ASRUtils::type_to_str_fortran_expr(alloc_type, alloc_expr) :
                        std::string("`") + var_name + "`";
                    diag.add(Diagnostic(
                        "Allocate should only be called with Allocatable or Pointer type inputs, found " + type_str,
                        Level::Error, Stage::Semantic, {
                            Label("'" + var_name + "' is not allocatable or pointer", {alloc_expr->base.loc})
                        }));
                    throw SemanticAbort();
                }
            }
        }
        
        if (source) {
            for (size_t i = 0; i < alloc_args_vec.n ; i++) {
                ASR::ttype_t* source_type = ASRUtils::expr_type(source);
                ASR::ttype_t* var_type = ASRUtils::expr_type(alloc_args_vec.p[i].m_a);

                ASR::dimension_t* source_m_dims = nullptr;
                ASR::dimension_t* var_m_dims = alloc_args_vec.p[i].m_dims;
                ASR::dimension_t* var_m_dims_decl = nullptr;
                size_t source_n_dims = ASRUtils::extract_dimensions_from_ttype(source_type, source_m_dims);
                size_t var_n_dims = alloc_args_vec.p[i].n_dims;
                size_t var_n_dims_decl = ASRUtils::extract_dimensions_from_ttype(var_type, var_m_dims_decl);

                // Compare base element types (stripping Array/Allocatable/Pointer)
                // because a scalar source is valid for array allocation per
                // Fortran standard (F2018 9.7.1.2). Rank is checked separately below.
                ASR::ttype_t* source_base_type = ASRUtils::extract_type(source_type);
                ASR::ttype_t* var_base_type = ASRUtils::extract_type(var_type);
                if (!ASRUtils::is_unlimited_polymorphic_type(var_base_type) &&
                    !ASRUtils::check_equal_type(source_base_type, var_base_type, source, alloc_args_vec.p[i].m_a)) {
                    std::string source_type_str = ASRUtils::type_to_str_fortran_expr(source_type, source);
                    std::string var_type_str = ASRUtils::type_to_str_fortran_expr(var_type, alloc_args_vec.p[i].m_a);
                    diag.add(Diagnostic(
                        "Type mismatch: The `source` argument in `allocate` must have the same type as the allocated variable.\n"
                        "Expected type: " + var_type_str + ", but got: " + source_type_str + ".",
                        Level::Error, Stage::Semantic, {
                            Label("incompatible types in `allocate` statement", {alloc_args_vec.p[i].m_a->base.loc, source->base.loc})
                        }));
                    throw SemanticAbort();
                }

                if (source_n_dims != 0 && ((var_n_dims != 0 && var_n_dims != source_n_dims) || (var_n_dims == 0 && source_n_dims != var_n_dims_decl))) {
                    diag.add(Diagnostic(
                        "Dimension mismatch in `allocate` statement.",
                        Level::Error, Stage::Semantic, {
                            Label("mismatch in dimensions between allocated variable and `source`", {alloc_args_vec.p[i].m_a->base.loc, source->base.loc})
                        }));
                    throw SemanticAbort();
                } else if (source_n_dims == 0 && (var_n_dims == 0 && var_n_dims_decl != 0)) {
                    diag.add(Diagnostic(
                        "Cannot allocate an array from a scalar source.",
                        Level::Error, Stage::Semantic, {
                            Label("allocated variable is an array, but `source` is a scalar",
                                {alloc_args_vec.p[i].m_a->base.loc})
                        }));
                    throw SemanticAbort();
                }

                // Check individual dimension shapes
                if (source_m_dims && var_m_dims) {
                    for (size_t j = 0; j < var_n_dims; j++) {
                        int64_t source_dim_shape = ASRUtils::extract_dim_value_int(source_m_dims[j].m_length);
                        int64_t var_dim_shape = ASRUtils::extract_dim_value_int(var_m_dims[j].m_length);

                        if (source_dim_shape != -1 && var_dim_shape != -1 && source_dim_shape != var_dim_shape) {
                            diag.add(Diagnostic(
                                        "Shape mismatch in `allocate` statement.",
                                        Level::Error, Stage::Semantic, {
                                            Label("shape mismatch in dimension " + std::to_string(j+1),
                                                {alloc_args_vec.p[i].m_a->base.loc, source->base.loc})
                                        }));
                                    throw SemanticAbort();
                        }
                    }
                }
            }
        }

        for (size_t ai = 0; ai < alloc_args_vec.size(); ai++) {
            ASR::expr_t *obj = alloc_args_vec.p[ai].m_a;
            if (obj && ASR::is_a<ASR::Var_t>(*obj)) {
                check_module_coarray_alloc(ASR::down_cast<ASR::Var_t>(obj)->m_v,
                    obj->base.loc, "Allocating");
            }
        }

        tmp = ASR::make_Allocate_t(al, x.base.base.loc,
                                    alloc_args_vec.p, alloc_args_vec.size(),
                                    stat, errmsg, source);

        if (source) {
            current_body->push_back(al, ASRUtils::STMT(ASR::make_Allocate_t(al, x.base.base.loc,
                                        alloc_args_vec.p, alloc_args_vec.size(),
                                        stat, errmsg, source)));
            // Pushing assignment statements to source
            if (source_cond) {
                for (size_t i = 0; i < alloc_args_vec.n ; i++) {
                    // Create assignment statement only for scalars that are
                    // not of derived type. The backend copies the source into
                    // a scalar of derived type, and the array_op pass into
                    // the elements of an array.
                    // All validation was already done above before creating the Allocate ASR node
                    ASR::ttype_t* tgt_t = ASRUtils::type_get_past_allocatable_pointer(
                        ASRUtils::expr_type(alloc_args_vec[i].m_a));
                    if (!ASR::is_a<ASR::StructType_t>(*tgt_t) &&
                            !ASRUtils::is_array(tgt_t)) {
                        ASRUtils::ExprStmtDuplicator expr_duplicator(al);
                        ASR::expr_t* source_copy = expr_duplicator.duplicate_expr(source);
                        ASR::stmt_t* assign_stmt = ASRUtils::STMT(
                            ASRUtils::make_Assignment_t_util(
                                al, x.base.base.loc, alloc_args_vec[i].m_a, source_copy, nullptr, compiler_options.po.realloc_lhs_arrays, false
                            )
                        );
                        current_body->push_back(al, assign_stmt);
                    }
                }
            }
            tmp = nullptr;
        } else {
            for( size_t i = 0; i < x.n_args; i++ ) {
                if(alloc_args_vec.p[i].m_a && ASRUtils::is_array(ASRUtils::expr_type(alloc_args_vec.p[i].m_a)) &&
                    alloc_args_vec.p[i].n_dims == 0 &&
                    !is_rank_zero_selector(alloc_args_vec.p[i].m_a)) {
                    diag.add(Diagnostic(
                        "Allocate for arrays should have dimensions specified, "
                        "found only array variable with no dimensions",
                        Level::Error, Stage::Semantic, {
                            Label("Array specification required in allocate statement", {alloc_args_vec.p[i].m_a->base.loc})
                        }));
                    throw SemanticAbort();
                }
            }
        }
    }

    // True for the selector inside its `rank (0)` block, where it is a scalar.
    bool is_rank_zero_selector(ASR::expr_t* expr) {
        if (!ASR::is_a<ASR::Var_t>(*expr) ||
                !ASRUtils::is_assumed_rank_array(ASRUtils::expr_type(expr))) {
            return false;
        }
        auto it = assumed_rank_arrays.find(ASRUtils::symbol_name(
            ASR::down_cast<ASR::Var_t>(expr)->m_v));
        return it != assumed_rank_arrays.end() && it->second == 0;
    }

    ASR::symbol_t* get_allocate_expr_sym(ASR::expr_t* v) {
        if (ASR::is_a<ASR::Var_t>(*v)) {
            ASR::Var_t *var = ASR::down_cast<ASR::Var_t>(v);
            return var->m_v;
        }
        if (ASR::is_a<ASR::StructInstanceMember_t>(*v)) {
            ASR::StructInstanceMember_t *sim = ASR::down_cast<ASR::StructInstanceMember_t>(v);
            return get_allocate_expr_sym(sim->m_v);
        }
        if (ASR::is_a<ASR::ArrayItem_t>(*v)) {
            ASR::ArrayItem_t *arri = ASR::down_cast<ASR::ArrayItem_t>(v);
            return get_allocate_expr_sym(arri->m_v);
        }
        if (ASR::is_a<ASR::ArraySection_t>(*v)) {
            ASR::ArraySection_t *arrs = ASR::down_cast<ASR::ArraySection_t>(v);
            return get_allocate_expr_sym(arrs->m_v);
        }
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*v)) {
            ASR::ArrayPhysicalCast_t *apc = ASR::down_cast<ASR::ArrayPhysicalCast_t>(v);
            return get_allocate_expr_sym(apc->m_arg);
        }
        throw LCompilersException("get_allocate_expr_sym: unhandled expression type " +
            std::to_string(v->type));
        return nullptr;
    }

    // With --coarray=true, an allocatable coarray that is declared in a module
    // and used from another program unit is not lowered to PRIF yet (#20711).
    // Reject it, instead of silently generating wrong code.
    void check_module_coarray_alloc(ASR::symbol_t *sym, const Location &loc,
            const std::string &what) {
        if (!compiler_options.po.coarray || !sym ||
                !ASR::is_a<ASR::ExternalSymbol_t>(*sym)) {
            return;
        }
        ASR::symbol_t *past = ASRUtils::symbol_get_past_external(sym);
        if (!past || !ASR::is_a<ASR::Variable_t>(*past)) {
            return;
        }
        ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(past);
        if (v->n_codims == 0 || !ASR::is_a<ASR::Allocatable_t>(*v->m_type)) {
            return;
        }
        diag.add(Diagnostic(
            what + " an allocatable coarray declared in a module from "
            "a different program unit is not supported yet",
            Level::Error, Stage::Semantic, {
                Label("", {loc})
            }));
        throw SemanticAbort();
    }

    // Report `expr` if it is the associate name of an enclosing ASSOCIATE
    // or CHANGE TEAM construct. An associating entity has neither the
    // ALLOCATABLE nor the POINTER attribute (F2023 11.1.3.3), though in ASR
    // it may be a pointer to the selector's storage, so it is not an
    // allocate or a deallocate object.
    void check_not_associate_name(ASR::expr_t *expr,
            const std::string &verb) {
        if (!ASR::is_a<ASR::Var_t>(*expr) || !is_associate_name_var(expr)) {
            return;
        }
        ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(
            ASR::down_cast<ASR::Var_t>(expr)->m_v);
        diag.add(Diagnostic(
            "the associate name `" + std::string(ASRUtils::symbol_name(sym)) + "` is neither "
            "allocatable nor a pointer, so it cannot be " + verb,
            Level::Error, Stage::Semantic, {
                Label("", {expr->base.loc})
            }));
        throw SemanticAbort();
    }

    inline void check_for_deallocation(ASR::symbol_t* tmp_sym, const Location& loc) {
        tmp_sym = ASRUtils::symbol_get_past_external(tmp_sym);
        if( !ASR::is_a<ASR::Variable_t>(*tmp_sym) ) {
            diag.add(Diagnostic(
                "Only an allocatable variable symbol "
                "can be deallocated.",
                Level::Error, Stage::Semantic, {
                    Label("",{loc})
                }));
            throw SemanticAbort();
        }

        ASR::Variable_t* tmp_v = ASR::down_cast<ASR::Variable_t>(tmp_sym);
        if( ASR::is_a<ASR::Allocatable_t>(*tmp_v->m_type) &&
            tmp_v->m_storage != ASR::storage_typeType::Save ) {
            // If it is not allocatable, it can also be a pointer
            if (ASR::is_a<ASR::Pointer_t>(*tmp_v->m_type) ||
                ASR::is_a<ASR::Allocatable_t>(*tmp_v->m_type)) {
                // OK
            } else {
                diag.add(Diagnostic(
                    "Only an allocatable or a pointer variable "
                                    "can be deallocated.",
                    Level::Error, Stage::Semantic, {
                        Label("",{loc})
                    }));
                throw SemanticAbort();
            }
        }
    }

    void visit_Deallocate(const AST::Deallocate_t& x) {
        Vec<ASR::expr_t*> arg_vec;
        arg_vec.reserve(al, x.n_args);
        for( size_t i = 0; i < x.n_args; i++ ) {
            this->visit_expr(*(x.m_args[i].m_end));
            ASR::expr_t* tmp_expr = ASRUtils::EXPR(tmp);
            if( ASR::is_a<ASR::Var_t>(*tmp_expr) ) {
                check_not_associate_name(tmp_expr, "deallocated");
                check_intent_in_pointer_or_alloc_target(tmp_expr, "deallocate");
                const ASR::Var_t* tmp_var = ASR::down_cast<ASR::Var_t>(tmp_expr);
                ASR::symbol_t* tmp_sym = tmp_var->m_v;
                check_for_deallocation(tmp_sym, tmp_expr->base.loc);
                check_module_coarray_alloc(tmp_sym, tmp_expr->base.loc, "Deallocating");
            } else if( ASR::is_a<ASR::StructInstanceMember_t>(*tmp_expr) ) {
                check_association_definable(tmp_expr, /*pointer_association=*/true);
                check_intent_in_pointer_or_alloc_target(tmp_expr, "deallocate");
                const ASR::StructInstanceMember_t* tmp_struct_ref = ASR::down_cast<ASR::StructInstanceMember_t>(tmp_expr);
                ASR::symbol_t* tmp_member = tmp_struct_ref->m_m;
                check_for_deallocation(tmp_member, tmp_expr->base.loc);
            } else {
                diag.add(Diagnostic(
                    "Cannot deallocate variables in expression " +
                    ASRUtils::type_to_str_fortran_expr(ASRUtils::expr_type((tmp_expr)), tmp_expr),
                    Level::Error, Stage::Semantic, {
                        Label("",{tmp_expr->base.loc})
                    }));
                throw SemanticAbort();
            }
            arg_vec.push_back(al, tmp_expr);
        }
        ASR::expr_t *stat = nullptr, *errmsg = nullptr;
        for (size_t i = 0; i < x.n_keywords; i++) {
            std::string name = to_lower(x.m_keywords[i].m_arg);
            if (name != "stat" && name != "errmsg") {
                continue;
            }
            this->visit_expr(*(x.m_keywords[i].m_value));
            ASR::expr_t* value = ASRUtils::EXPR(tmp);
            check_association_definable(value);
            ASR::ttype_t* value_type = ASRUtils::expr_type(value);
            bool is_stat = name == "stat";
            if (ASRUtils::is_array(value_type) || (is_stat ?
                    !ASRUtils::is_integer(*value_type) :
                    !ASRUtils::is_character(*value_type))) {
                diag.add(Diagnostic(
                    "`" + name + "` argument of `deallocate` must be a scalar of type " +
                    (is_stat ? "integer" : "character") + ", found " +
                    ASRUtils::type_to_str_with_kind(value_type, value),
                    Level::Error, Stage::Semantic, {
                        Label("", {value->base.loc})
                    }));
                throw SemanticAbort();
            }
            (is_stat ? stat : errmsg) = value;
        }
        tmp = ASR::make_ExplicitDeallocate_t(al, x.base.base.loc,
                                            arg_vec.p, arg_vec.size(), stat, errmsg);
    }

    void visit_Return(const AST::Return_t& x) {
        if (std::any_of(enclosing_loops.begin(), enclosing_loops.end(),
                [](const std::pair<std::string, bool> &loop) {
                    return loop.second; })) {
            // C1140 (F2023): no RETURN within a DO CONCURRENT construct
            diag.add(Diagnostic("`return` statement is not allowed in a `do concurrent` loop",
                                Level::Error,
                                Stage::Semantic,
                                { Label("", { x.base.base.loc }) }));
            throw SemanticAbort();
        }
        if (x.m_value) {
            // RETURN n — alternate return: assign n to __lfortran_alt_ret, then return
            ASR::symbol_t *alt_ret_sym = current_scope->resolve_symbol("__lfortran_alt_ret");
            if (alt_ret_sym) {
                this->visit_expr(*x.m_value);
                ASR::expr_t *ret_val = ASRUtils::EXPR(tmp);
                ASR::expr_t *alt_ret_var = ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc, alt_ret_sym));
                ASR::ttype_t *int_type = ASRUtils::expr_type(alt_ret_var);
                ret_val = CastingUtil::perform_casting(ret_val, int_type, al, x.base.base.loc);
                ASR::stmt_t *assign = ASRUtils::STMT(ASR::make_Assignment_t(al, x.base.base.loc,
                    alt_ret_var, ret_val, nullptr, false, false, false, false));
                tmp_vec.push_back(reinterpret_cast<ASR::asr_t*>(assign));
                tmp_vec.push_back(ASR::make_Return_t(al, x.base.base.loc));
                tmp = nullptr;
                return;
            }
        }
        tmp = ASR::make_Return_t(al, x.base.base.loc);
    }

    void visit_case_stmt(const AST::case_stmt_t& x) {
        Vec<ASR::case_stmt_t*> case_stmts;
        case_stmts.reserve(al, 1);
        visit_case_stmt(x, case_stmts);
        tmp = nullptr;
        tmp_vec.clear();
        for (size_t i = 0; i < case_stmts.size(); i++) {
            tmp_vec.push_back(reinterpret_cast<ASR::asr_t*>(case_stmts[i]));
        }
    }

    void visit_case_stmt(const AST::case_stmt_t& x, Vec<ASR::case_stmt_t*>& case_stmts) {
        AST::CaseStmt_t* Case_Stmt = (AST::CaseStmt_t*)(&(x.base));
        std::vector<ASR::expr_t*> expr_accum;
        auto emit_expr_group = [&](const Location &loc) {
            if (expr_accum.empty()) return;
            Vec<ASR::expr_t*> expr_vec;
            expr_vec.reserve(al, expr_accum.size());
            for (ASR::expr_t* item: expr_accum) {
                expr_vec.push_back(al, item);
            }
            Vec<ASR::stmt_t*> case_body_vec;
            case_body_vec.reserve(al, Case_Stmt->n_body);
            transform_stmts(case_body_vec, Case_Stmt->n_body, Case_Stmt->m_body);
            ASR::case_stmt_t *new_case = ASR::down_cast<ASR::case_stmt_t>(
                ASR::make_CaseStmt_t(al, loc, expr_vec.p, expr_vec.size(),
                                        case_body_vec.p, case_body_vec.size(), false));
            case_stmts.push_back(al, new_case);
            expr_accum.clear();
        };

        for( std::uint32_t i = 0; i < Case_Stmt->n_test; i++ ) {
            if (AST::is_a<AST::CaseCondExpr_t>(*(Case_Stmt->m_test[i]))) {
                AST::CaseCondExpr_t *condexpr
                    = AST::down_cast<AST::CaseCondExpr_t>(Case_Stmt->m_test[i]);
                {
                    // A case value is a constant expression
                    ExecutableStmtScope case_value_scope(in_executable_stmt, false);
                    this->visit_expr(*condexpr->m_cond);
                }
                ASR::expr_t* case_expr = ASRUtils::EXPR(tmp);
                if (ASRUtils::is_array(ASRUtils::expr_type(case_expr))) {
                    diag.add(Diagnostic(
                        "case value must be scalar",
                        Level::Error, Stage::Semantic, {
                            Label("", {case_expr->base.loc})
                        }));
                    throw SemanticAbort();
                }
                expr_accum.push_back(case_expr);
                continue;
            } else if (AST::is_a<AST::CaseCondRange_t>(*(Case_Stmt->m_test[i]))) {
                emit_expr_group(x.base.loc);
                AST::CaseCondRange_t *condrange
                    = AST::down_cast<AST::CaseCondRange_t>(Case_Stmt->m_test[i]);
                ASR::expr_t *m_start = nullptr, *m_end = nullptr;
                // The bounds are constant expressions; transform_stmts marks
                // the statements of the case as executable again.
                ExecutableStmtScope case_value_scope(in_executable_stmt, false);
                if( condrange->m_start != nullptr ) {
                    this->visit_expr(*(condrange->m_start));
                    m_start = ASRUtils::EXPR(tmp);
                    if (ASRUtils::is_array(ASRUtils::expr_type(m_start))) {
                        diag.add(Diagnostic(
                            "case value must be scalar",
                            Level::Error, Stage::Semantic, {
                                Label("", {m_start->base.loc})
                            }));
                        throw SemanticAbort();
                    }
                }
                if( condrange->m_end != nullptr ) {
                    this->visit_expr(*(condrange->m_end));
                    m_end = ASRUtils::EXPR(tmp);
                    if (ASRUtils::is_array(ASRUtils::expr_type(m_end))) {
                        diag.add(Diagnostic(
                            "case value must be scalar",
                            Level::Error, Stage::Semantic, {
                                Label("", {m_end->base.loc})
                            }));
                        throw SemanticAbort();
                    }
                }
                Vec<ASR::stmt_t*> case_body_vec;
                case_body_vec.reserve(al, Case_Stmt->n_body);
                transform_stmts(case_body_vec, Case_Stmt->n_body, Case_Stmt->m_body);
                ASR::case_stmt_t *new_case = ASR::down_cast<ASR::case_stmt_t>(
                    ASR::make_CaseStmt_Range_t(al, x.base.loc, m_start, m_end,
                                                case_body_vec.p, case_body_vec.size()));
                case_stmts.push_back(al, new_case);
                continue;
            } else {
                LCOMPILERS_ASSERT(false);
            }
        }
        emit_expr_group(x.base.loc);
    }

    void visit_Select(const AST::Select_t& x) {
        this->visit_expr(*(x.m_test));
        ASR::expr_t* a_test = ASRUtils::EXPR(tmp);
        if (ASRUtils::is_array(ASRUtils::expr_type(a_test))) {
            diag.add(Diagnostic(
                "select case expression must be scalar",
                Level::Error, Stage::Semantic, {
                    Label("", {a_test->base.loc})
                }));
            throw SemanticAbort();
        }
        ASR::ttype_t *a_test_type = ASRUtils::expr_type(a_test);
        if (!ASRUtils::is_integer(*a_test_type) &&
                !ASRUtils::is_character(*a_test_type) &&
                !ASRUtils::is_logical(*a_test_type)) {
            diag.add(Diagnostic(
                "select case expression must be of type integer, character, or logical",
                Level::Error, Stage::Semantic, {
                    Label("", {a_test->base.loc})
                }));
            throw SemanticAbort();
        }
        Vec<ASR::case_stmt_t*> a_body_vec;
        a_body_vec.reserve(al, x.n_body);
        Vec<ASR::stmt_t*> def_body;
        def_body.reserve(al, 1);
        for( std::uint32_t i = 0; i < x.n_body; i++ ) {
            AST::case_stmt_t *body = x.m_body[i];
            if (AST::is_a<AST::CaseStmt_Default_t>(*body)) {
                if (def_body.size() != 0) {
                    diag.add(Diagnostic(
                        "Default case present more than once",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                AST::CaseStmt_Default_t *d =
                        AST::down_cast<AST::CaseStmt_Default_t>(body);
                transform_stmts(def_body, d->n_body, d->m_body);
            } else {
                visit_case_stmt(*body, a_body_vec);
            }
        }

        tmp = ASR::make_Select_t(al, x.base.base.loc, x.m_stmt_name, a_test, a_body_vec.p,
                           a_body_vec.size(), def_body.p, def_body.size(), false);
    }

    void visit_SelectRank(const AST::SelectRank_t& x) {
        all_loops_blocks_nesting++;
        if ( !x.m_selector ) {
            diag.add(Diagnostic(
                "Selector expression is missing in select rank statement.",
                Level::Error, Stage::Semantic, {
                    Label("",{x.base.base.loc})
                }));
            throw SemanticAbort();
        }
        visit_expr(*x.m_selector);
        ASR::expr_t* m_selector = ASRUtils::EXPR(tmp);
        std::string array_var_name = "";
        if (ASR::is_a<ASR::Var_t>(*m_selector)) {
            ASR::Var_t* selector_var = ASR::down_cast<ASR::Var_t>(m_selector);
            if (ASR::is_a<ASR::Variable_t>(*selector_var->m_v)) {
                ASR::Variable_t* selector_variable = ASR::down_cast<ASR::Variable_t>(selector_var->m_v);
                array_var_name = selector_variable->m_name;
            }
        }
        // The rank of the selector is only known inside the construct, so its
        // `assumed_rank_arrays` and `assumed_size_selectors` entries are
        // restored to the enclosing ones at `end select`, also when the
        // construct is abandoned by an error. So are those of the associate
        // name, which is assumed-rank in a `rank (*)` block.
        struct AssumedRankEntryRestorer {
            std::map<std::string, int> &ranks;
            std::set<std::string> &assumed_size;
            std::string name;
            bool had_entry;
            int rank;
            bool was_assumed_size;
            AssumedRankEntryRestorer(std::map<std::string, int> &ranks,
                    std::set<std::string> &assumed_size, const std::string &name)
                : ranks(ranks), assumed_size(assumed_size), name(name),
                  had_entry(ranks.find(name) != ranks.end()),
                  rank(had_entry ? ranks[name] : 0),
                  was_assumed_size(assumed_size.find(name) != assumed_size.end()) {}
            ~AssumedRankEntryRestorer() {
                if (had_entry) {
                    ranks[name] = rank;
                } else {
                    ranks.erase(name);
                }
                if (was_assumed_size) {
                    assumed_size.insert(name);
                } else {
                    assumed_size.erase(name);
                }
            }
        };
        AssumedRankEntryRestorer restore_rank_entry(assumed_rank_arrays,
            assumed_size_selectors, array_var_name);
        std::string assoc_var_name = x.m_assoc_name ? to_lower(x.m_assoc_name) : "";
        AssumedRankEntryRestorer restore_assoc_rank_entry(assumed_rank_arrays,
            assumed_size_selectors, assoc_var_name);
        ASR::ttype_t* selector_type = ASRUtils::expr_type(m_selector);
        if( !ASR::is_a<ASR::Array_t>(*selector_type)) {
            // Throw error if selector is not an array
        }
        Vec<ASR::rank_stmt_t*> select_rank_body;
        Vec<ASR::stmt_t*> select_rank_default;
        select_rank_body.reserve(al, x.n_body);
        select_rank_default.reserve(al, 1);
        for(size_t i=0; i<x.n_body; i++) {
            SymbolTable* parent_scope = current_scope;
            current_scope = al.make_new<SymbolTable>(parent_scope);
            if (x.m_assoc_name) {
                assumed_rank_arrays.erase(assoc_var_name);
                assumed_size_selectors.erase(assoc_var_name);
            }
            // Adds the associate name to the block scope as an assumed-rank
            // entity that aliases the selector (F2023 11.1.10.3).
            auto add_assumed_rank_assoc = [&](Vec<ASR::stmt_t*>& body) {
                ASR::ttype_t* target_type = ASRUtils::type_get_past_allocatable(selector_type);
                if (!ASR::is_a<ASR::Pointer_t>(*target_type)) {
                    target_type = ASRUtils::make_Pointer_t_util(al, m_selector->base.loc, target_type);
                }
                ASR::symbol_t* type_decl = nullptr;
                if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(selector_type))) {
                    type_decl = ASRUtils::get_struct_sym_from_struct_expr(m_selector);
                }
                char* assoc_name = s2c(al, assoc_var_name);
                ASR::symbol_t* assoc_sym = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(al, x.base.base.loc,
                    current_scope, assoc_name, nullptr, 0, ASR::intentType::Local,
                    nullptr, nullptr, ASR::storage_typeType::Default, target_type, type_decl,
                    ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false));
                current_scope->add_symbol(assoc_name, assoc_sym);
                body.push_back(al, ASRUtils::STMT(ASRUtils::make_Associate_t_util(al, x.base.base.loc,
                    ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc, assoc_sym)), m_selector)));
            };
            // The block of `rank (n)` or `rank (*)`, in which the selector
            // is an array of rank `rank`, as a call of a new Block. In a
            // `rank (*)` block it is assumed-size (`is_assumed_size`), and
            // its associate name aliases it.
            auto make_rank_block = [&](int rank, bool is_assumed_size,
                    const Location& loc, AST::decl_stmt_t** body, size_t n_body) {
                assumed_rank_arrays[array_var_name] = rank;
                if (is_assumed_size) {
                    assumed_size_selectors.insert(array_var_name);
                } else {
                    assumed_size_selectors.erase(array_var_name);
                }
                Vec<ASR::stmt_t*> rank_body; rank_body.reserve(al, n_body + 1);
                if (x.m_assoc_name && is_assumed_size) {
                    assumed_rank_arrays[assoc_var_name] = rank;
                    assumed_size_selectors.insert(assoc_var_name);
                    add_assumed_rank_assoc(rank_body);
                } else if (x.m_assoc_name) {
                    char* assoc_name = s2c(al, to_lower(x.m_assoc_name));
                    ASR::ttype_t* variable_type = ASRUtils::extract_type(selector_type);
                    ASR::ttype_t* desc_type = ASRUtils::create_array_type_with_empty_dims(al, rank, variable_type);
                    ASR::ttype_t* target_type = ASRUtils::make_Pointer_t_util(al, m_selector->base.loc, desc_type);
                    ASR::symbol_t* type_decl = nullptr;
                    if (ASR::is_a<ASR::StructType_t>(*variable_type)) {
                        type_decl = ASRUtils::get_struct_sym_from_struct_expr(m_selector);
                    }
                    ASR::symbol_t* assoc_sym = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(al, x.base.base.loc,
                        current_scope, assoc_name, nullptr, 0, ASR::intentType::Local,
                        nullptr, nullptr, ASR::storage_typeType::Default, target_type, type_decl,
                        ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false));
                    current_scope->add_symbol(assoc_name, assoc_sym);
                    ASR::expr_t* assoc_var = ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc, assoc_sym));
                    ASR::expr_t* cast_expr = nullptr;
                    if (ASRUtils::is_class_type(variable_type) && rank == 0) {
                        cast_expr = m_selector;
                    } else {
                        cast_expr = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(al, m_selector->base.loc, m_selector,
                            ASR::array_physical_typeType::AssumedRankArray, ASR::array_physical_typeType::DescriptorArray, desc_type, nullptr));
                    }
                    ASR::stmt_t* assoc_stmt = ASRUtils::STMT(ASRUtils::make_Associate_t_util(al, x.base.base.loc, assoc_var, cast_expr));
                    rank_body.push_back(al, assoc_stmt);
                }
                // Create the Block before transform_stmts so that
                // current_scope->asr_owner is set. This ensures
                // ADD_ASR_DEPENDENCIES correctly walks up the scope chain
                // and records dependencies for calls inside select rank.
                std::string block_name = parent_scope->get_unique_name("~select_rank_block_");
                ASR::symbol_t* block_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Block_t(al,
                    loc, current_scope, s2c(al, block_name),
                    nullptr, 0));
                ASR::Block_t* block_t = ASR::down_cast<ASR::Block_t>(block_sym);
                parent_scope->add_symbol(block_name, block_sym);
                transform_stmts(rank_body, n_body, body);
                block_t->m_body = rank_body.p;
                block_t->n_body = rank_body.size();
                Vec<ASR::stmt_t*> block_call_stmt; block_call_stmt.reserve(al, 1);
                block_call_stmt.push_back(al, ASRUtils::STMT(ASR::make_BlockCall_t(al, loc, -1, block_sym)));
                return block_call_stmt;
            };
            switch (x.m_body[i]->type) {
                case AST::rank_stmtType::RankExpr: {
                    // rank(1), rank(2), rank(3) etc. : Need to be an IntegerConstant
                    AST::RankExpr_t* rank_expr = AST::down_cast<AST::RankExpr_t>(x.m_body[i]);
                    visit_expr(*rank_expr->m_value);
                    ASR::expr_t* rank_expr_value = ASRUtils::EXPR(tmp);
                    if( !ASR::is_a<ASR::IntegerConstant_t>(*rank_expr_value) ) {
                        diag.add(Diagnostic(
                            "Rank expression must be an integer constant.",
                            Level::Error, Stage::Semantic, {
                                Label("",{rank_expr->m_value->base.loc})
                            }));
                        throw SemanticAbort();
                    }
                    int64_t rank_val = 0;
                    if (!ASRUtils::extract_int64_from_constant(rank_expr_value, rank_val) ||
                        rank_val < std::numeric_limits<int>::min() ||
                        rank_val > std::numeric_limits<int>::max()) {
                        diag.add(Diagnostic(
                            "Rank expression is out of range.",
                            Level::Error, Stage::Semantic, {
                                Label("",{rank_expr->m_value->base.loc})
                            }));
                        throw SemanticAbort();
                    }
                    int rank = static_cast<int>(rank_val);
                    Vec<ASR::stmt_t*> block_call_stmt = make_rank_block(rank, false,
                        rank_expr->base.base.loc, rank_expr->m_body, rank_expr->n_body);
                    select_rank_body.push_back(al, ASR::down_cast<ASR::rank_stmt_t>(ASR::make_RankExpr_t(al, rank_expr->base.base.loc,
                        rank_expr_value, block_call_stmt.p, block_call_stmt.size())));
                    break;
                }

                case AST::rank_stmtType::RankStar: {
                    // rank (*): the selector is assumed-size, and in the
                    // block it is a rank-one array (F2023 11.1.10.3).
                    AST::RankStar_t* rank_star = AST::down_cast<AST::RankStar_t>(x.m_body[i]);
                    Vec<ASR::stmt_t*> block_call_stmt = make_rank_block(1, true,
                        rank_star->base.base.loc, rank_star->m_body, rank_star->n_body);
                    select_rank_body.push_back(al, ASR::down_cast<ASR::rank_stmt_t>(ASR::make_RankStar_t(al, rank_star->base.base.loc,
                        block_call_stmt.p, block_call_stmt.size())));
                    break;
                }

                case AST::rank_stmtType::RankDefault: {
                    // rank default
                    // TODO: throw error if more than one default case statement is present
                    AST::RankDefault_t* rank_default = AST::down_cast<AST::RankDefault_t>(x.m_body[i]);
                    if (!array_var_name.empty()) {
                        assumed_rank_arrays.erase(array_var_name);
                        assumed_size_selectors.erase(array_var_name);
                    }
                    if (!x.m_assoc_name) {
                        current_scope = parent_scope;
                        transform_stmts(select_rank_default, rank_default->n_body, rank_default->m_body);
                        break;
                    }
                    Vec<ASR::stmt_t*> default_body; default_body.reserve(al, rank_default->n_body + 1);
                    add_assumed_rank_assoc(default_body);
                    std::string block_name = parent_scope->get_unique_name("~select_rank_block_");
                    ASR::symbol_t* block_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Block_t(al,
                        rank_default->base.base.loc, current_scope, s2c(al, block_name),
                        nullptr, 0));
                    ASR::Block_t* block_t = ASR::down_cast<ASR::Block_t>(block_sym);
                    parent_scope->add_symbol(block_name, block_sym);
                    transform_stmts(default_body, rank_default->n_body, rank_default->m_body);
                    block_t->m_body = default_body.p;
                    block_t->n_body = default_body.size();
                    select_rank_default.push_back(al, ASRUtils::STMT(ASR::make_BlockCall_t(al,
                        rank_default->base.base.loc, -1, block_sym)));
                    break;
                }
            }
            current_scope = parent_scope;
        }

        all_loops_blocks_nesting--;
        tmp = ASR::make_SelectRank_t(al, x.base.base.loc, x.m_stmt_name,
                    m_selector, select_rank_body.p, 
                    select_rank_body.size(), select_rank_default.p, select_rank_default.size());
    }

    void visit_SelectType(const AST::SelectType_t& x) {
        struct SelectDepth {
            int &depth;
            explicit SelectDepth(int &d) : depth(d) { depth++; }
            ~SelectDepth() { depth--; }
            SelectDepth(const SelectDepth &) = delete;
            SelectDepth &operator=(const SelectDepth &) = delete;
        } nesting{all_loops_blocks_nesting};
        if( !x.m_selector ) {
            diag.add(Diagnostic(
                "Selector expression is missing in select type statement.",
                Level::Error, Stage::Semantic, {
                    Label("",{x.base.base.loc})
                }));
            throw SemanticAbort();
        }
        visit_expr(*x.m_selector);
        ASR::expr_t* m_selector = ASRUtils::EXPR(tmp);
        // F2018 11.1.11.2 / 11.1.3.3: the associating entity has the TARGET
        // attribute if and only if the selector is a variable (including a
        // data-pointer function reference, R902) with the TARGET or POINTER
        // attribute. A parenthesized selector is an expression, not a variable.
        bool selector_is_parenthesized =
            AST::is_a<AST::Parenthesis_t>(*x.m_selector);
        bool selector_has_target = !selector_is_parenthesized &&
            is_valid_pointer_target(m_selector);
        // The selector of `select type` must be polymorphic (i.e. of type
        // `class(derived)` or `class(*)`). A non-polymorphic selector (e.g. a
        // plain integer) used to segfault later when matching a `type is`
        // branch; reject it up front, matching gfortran's "Selector shall be
        // polymorphic in SELECT TYPE statement".
        {
            ASR::ttype_t* selector_type = ASRUtils::extract_type(
                ASRUtils::expr_type(m_selector));
            if (!ASRUtils::is_class_type(selector_type)
                    && !ASRUtils::is_unlimited_polymorphic_type(selector_type)) {
                diag.add(Diagnostic(
                    "Selector shall be polymorphic in SELECT TYPE statement",
                    Level::Error, Stage::Semantic, {
                        Label("",{x.m_selector->base.loc})
                    }));
                throw SemanticAbort();
            }
        }
        // When the selector is a function call, create a temporary variable
        // to hold the result. The codegen expects Var or StructInstanceMember
        // as the selector, not a FunctionCall.
        if( ASR::is_a<ASR::FunctionCall_t>(*m_selector) ) {
            ASR::ttype_t* selector_type = ASRUtils::expr_type(m_selector);
            std::string tmp_name = current_scope->get_unique_name("~select_type_selector_tmp_");
            ASR::symbol_t* type_decl = ASRUtils::get_struct_sym_from_struct_expr(m_selector);
            // The type_declaration obtained above may reference a symbol
            // in a sibling scope (e.g. the called function's scope). We must
            // resolve it to a symbol accessible from current_scope so that
            // serialization (modfile) does not produce cross-scope references.
            if (type_decl != nullptr) {
                std::string decl_name = ASRUtils::symbol_name(type_decl);
                ASR::symbol_t* local_decl = current_scope->get_symbol(decl_name);
                if (local_decl != nullptr) {
                    type_decl = local_decl;
                } else {
                    // Symbol not found in current scope; add an ExternalSymbol
                    // referencing the original struct from its owner scope.
                    // Find the containing Module and build scope_names so that
                    // deserialization can resolve this via find_scoped_symbol.
                    ASR::Module_t* mod = ASRUtils::get_sym_module(type_decl);
                    char* ext_module_name;
                    char** scope_names_p = nullptr;
                    size_t scope_names_n = 0;
                    if (mod != nullptr) {
                        ext_module_name = mod->m_name;
                        // Build scope_names: path from module to type_decl's
                        // parent scope (collected bottom-up, then reversed).
                        Vec<char*> scope_names_vec;
                        scope_names_vec.reserve(al, 4);
                        const SymbolTable *s = ASRUtils::symbol_parent_symtab(type_decl);
                        while (s != mod->m_symtab) {
                            scope_names_vec.push_back(al,
                                ASRUtils::symbol_name(
                                    ASR::down_cast<ASR::symbol_t>(s->asr_owner)));
                            s = s->parent;
                        }
                        // Reverse to get outermost-first order
                        for (size_t i = 0; i < scope_names_vec.size() / 2; i++) {
                            std::swap(scope_names_vec.p[i],
                                scope_names_vec.p[scope_names_vec.size() - 1 - i]);
                        }
                        scope_names_p = scope_names_vec.p;
                        scope_names_n = scope_names_vec.size();
                    } else {
                        ext_module_name = ASRUtils::symbol_name(
                            ASRUtils::get_asr_owner(type_decl));
                    }
                    type_decl = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(
                        al, x.base.base.loc, current_scope,
                        s2c(al, decl_name), type_decl,
                        ext_module_name,
                        scope_names_p, scope_names_n, s2c(al, decl_name),
                        ASR::accessType::Public));
                    current_scope->add_symbol(decl_name, type_decl);
                }
            }
            ASR::symbol_t* tmp_sym = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
                al, x.base.base.loc, current_scope, s2c(al, tmp_name),
                nullptr, 0, ASR::intentType::Local, nullptr, nullptr,
                ASR::storage_typeType::Default, selector_type, type_decl,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::presenceType::Required, false));
            current_scope->add_symbol(tmp_name, tmp_sym);
            ASR::expr_t* tmp_var = ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc, tmp_sym));
            // The name of a pointer result is associated with what it points
            // to; the value of any other result is copied.
            current_body->push_back(al, ASRUtils::STMT(
                ASRUtils::is_pointer(selector_type)
                    ? ASRUtils::make_Associate_t_util(
                        al, x.base.base.loc, tmp_var, m_selector)
                    : ASRUtils::make_Assignment_t_util(
                        al, x.base.base.loc, tmp_var, m_selector, nullptr,
                        compiler_options.po.realloc_lhs_arrays, false)));
            m_selector = tmp_var;
        }
        Vec<ASR::stmt_t*> select_type_default;
        select_type_default.reserve(al, 1);
        Vec<ASR::type_stmt_t*> select_type_body;
        select_type_body.reserve(al, x.n_body);
        char* select_assoc_name = x.m_assoc_name ?
            s2c(al, to_lower(x.m_assoc_name)) : nullptr;
        if( !select_assoc_name && ASR::is_a<ASR::Cast_t>(*m_selector) &&
                AST::is_a<AST::Name_t>(*x.m_selector) ) {
            // The selector is the associate name of an enclosing SELECT TYPE,
            // which is lowered to a cast of the selector of that construct.
            // The type guards of this construct declare the name again.
            select_assoc_name = s2c(al, to_lower(
                AST::down_cast<AST::Name_t>(x.m_selector)->m_id));
        }
        ASR::Variable_t* selector_variable = nullptr;
        ASR::ttype_t* selector_variable_type = nullptr;
        ASR::symbol_t* select_variable_m_type_declaration = nullptr;
        char** selector_variable_dependencies = nullptr;
        size_t selector_variable_n_dependencies = 0;
        if( ASR::is_a<ASR::Var_t>(*m_selector) ) {
            ASR::symbol_t* selector_sym = ASR::down_cast<ASR::Var_t>(m_selector)->m_v;
            selector_sym = ASRUtils::symbol_get_past_external(selector_sym);
            LCOMPILERS_ASSERT(ASR::is_a<ASR::Variable_t>(*selector_sym));
            selector_variable = ASR::down_cast<ASR::Variable_t>(selector_sym);
            selector_variable_type = selector_variable->m_type;
            select_variable_m_type_declaration = selector_variable->m_type_declaration;
            selector_variable_dependencies = selector_variable->m_dependencies;
            selector_variable_n_dependencies = selector_variable->n_dependencies;
        } else if( ASR::is_a<ASR::StructInstanceMember_t>(*m_selector) ) {
            ASR::symbol_t* selector_sym = ASR::down_cast<ASR::StructInstanceMember_t>(m_selector)->m_m;
            LCOMPILERS_ASSERT(ASR::is_a<ASR::ExternalSymbol_t>(*selector_sym));
            ASR::symbol_t* selector_ext = ASR::down_cast<ASR::ExternalSymbol_t>(selector_sym)->m_external;
            LCOMPILERS_ASSERT(ASR::is_a<ASR::Variable_t>(*selector_ext));
            selector_variable = ASR::down_cast<ASR::Variable_t>(selector_ext);
            selector_variable_type = selector_variable->m_type;
            select_variable_m_type_declaration = ASRUtils::get_struct_sym_from_struct_expr(m_selector);
            selector_variable_dependencies = selector_variable->m_dependencies;
            selector_variable_n_dependencies = selector_variable->n_dependencies;
        } else {
            // A selector that is not a variable (e.g. an array element
            // `a(1)`) has no selector variable; take the type declaration
            // from the expression.
            select_variable_m_type_declaration = ASRUtils::get_struct_sym_from_struct_expr(m_selector);
        }

        auto make_typed_selector_view_type = [&](const Location& loc,
                ASR::ttype_t* selector_type, ASR::ttype_t* guard_type) -> ASR::ttype_t* {
            bool is_ptr = ASR::is_a<ASR::Pointer_t>(*selector_type);
            ASR::ttype_t* base_type = ASRUtils::type_get_past_allocatable(
                ASRUtils::type_get_past_pointer(selector_type));

            ASR::ttype_t* result = guard_type;
            if (ASR::is_a<ASR::Array_t>(*base_type)) {
                is_ptr = true; // TODO :: All selector view variables should be pointers.

                ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(base_type);
                bool is_assumed_rank = arr->m_physical_type == ASR::array_physical_typeType::AssumedRankArray;

                if (is_assumed_rank) {
                    int known_rank = -1;
                    if (selector_variable) {
                        auto it = assumed_rank_arrays.find(selector_variable->m_name);
                        if (it != assumed_rank_arrays.end()) {
                            known_rank = it->second;
                        }
                    }
                    if (known_rank > 0) {
                        result = ASRUtils::create_array_type_with_empty_dims(al, known_rank, guard_type);
                    } else if (known_rank == 0) {
                        result = guard_type;
                    } else {
                        result = ASRUtils::TYPE(ASR::make_Array_t(
                            al, loc, guard_type, arr->m_dims, arr->n_dims,
                            ASR::array_physical_typeType::AssumedRankArray, ASR::memory_spaceType::Global));
                    }
                } else if (arr->m_physical_type == ASR::array_physical_typeType::UnboundedPointerArray) {
                    // Assumed-size arrays have no upper bound to store in a
                    // descriptor; keep UnboundedPointerArray without wrapping
                    // in Pointer_t (which would force DescriptorArray).
                    is_ptr = false;
                    result = ASRUtils::make_Array_t_util(
                        al, loc, guard_type, arr->m_dims, arr->n_dims,
                        ASR::abiType::Source, false, arr->m_physical_type, true);
                } else {
                    result = ASRUtils::make_Array_t_util(
                        al, loc, guard_type, arr->m_dims, arr->n_dims,
                        ASR::abiType::Source, false, arr->m_physical_type, true);
                }
            }
            if (is_ptr) result = ASRUtils::make_Pointer_t_util(al, loc, result);
            return result;
        };

        for( size_t i = 0; i < x.n_body; i++ ) {
            SymbolTable* parent_scope = current_scope;
            current_scope = al.make_new<SymbolTable>(parent_scope);
            ASR::Variable_t* assoc_variable = nullptr;
            ASR::symbol_t* assoc_sym = nullptr;
            bool need_shadow_assoc = (select_assoc_name != nullptr);
            if (!need_shadow_assoc && selector_variable) {
                ASR::ttype_t* sel_base = ASRUtils::type_get_past_allocatable(
                    ASRUtils::type_get_past_pointer(selector_variable->m_type));
                need_shadow_assoc = ASR::is_a<ASR::Array_t>(*sel_base);
            }
            char* assoc_name = nullptr;
            if (need_shadow_assoc) {
                assoc_name = select_assoc_name ? select_assoc_name :
                    (selector_variable ? selector_variable->m_name : nullptr);
            }
            if (assoc_name) {
                assoc_sym = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(
                    al, x.base.base.loc, current_scope, assoc_name,
                    nullptr, 0, ASR::intentType::Local, nullptr, nullptr,
                    ASR::storage_typeType::Default, nullptr, nullptr, ASR::abiType::Source,
                    ASR::accessType::Public, ASR::presenceType::Required, false,
                    selector_has_target));
                current_scope->add_symbol(std::string(assoc_name), assoc_sym);
                assoc_variable = ASR::down_cast<ASR::Variable_t>(assoc_sym);
            } else if (selector_variable) {
                assoc_variable = selector_variable;
            }
            struct AssocVarGuard {
                std::set<ASR::symbol_t*> &vars;
                ASR::symbol_t *sym;
                AssocVarGuard(std::set<ASR::symbol_t*> &v, ASR::symbol_t *s)
                    : vars(v), sym(s) {
                    if (sym) vars.insert(sym);
                }
                ~AssocVarGuard() {
                    if (sym) vars.erase(sym);
                }
                AssocVarGuard(const AssocVarGuard &) = delete;
                AssocVarGuard &operator=(const AssocVarGuard &) = delete;
            } assoc_var_guard{associate_variables, assoc_sym};
            // `class is (t(4))` is a TypeStmtType with a CLASS derived-type-spec
            AST::AttrType_t* class_guard_spec = nullptr;
            if( AST::is_a<AST::TypeStmtType_t>(*x.m_body[i]) ) {
                AST::decl_attribute_t* vartype =
                    AST::down_cast<AST::TypeStmtType_t>(x.m_body[i])->m_vartype;
                if( vartype && AST::is_a<AST::AttrType_t>(*vartype) &&
                        AST::down_cast<AST::AttrType_t>(vartype)->m_type
                            == AST::decl_typeType::TypeClass ) {
                    class_guard_spec = AST::down_cast<AST::AttrType_t>(vartype);
                }
            }
            switch( class_guard_spec ? AST::type_stmtType::ClassStmt : x.m_body[i]->type ) {
                case AST::type_stmtType::ClassStmt: {
                    ASR::symbol_t* sym = nullptr;
                    const Location& guard_loc = x.m_body[i]->base.loc;
                    AST::decl_stmt_t** guard_body = nullptr;
                    size_t guard_n_body = 0;
                    if( class_guard_spec ) {
                        AST::TypeStmtType_t* type_stmt =
                            AST::down_cast<AST::TypeStmtType_t>(x.m_body[i]);
                        guard_body = type_stmt->m_body;
                        guard_n_body = type_stmt->n_body;
                        sym = resolve_derived_type_spec(class_guard_spec);
                    } else {
                        AST::ClassStmt_t* class_stmt = AST::down_cast<AST::ClassStmt_t>(x.m_body[i]);
                        guard_body = class_stmt->m_body;
                        guard_n_body = class_stmt->n_body;
                        sym = current_scope->resolve_symbol(to_lower(std::string(class_stmt->m_id)));
                    }
                    if( assoc_variable ) {
                        ASR::ttype_t* selector_type = nullptr;
                        ASR::symbol_t* selector_m_type_declaration = nullptr;
                        ASR::symbol_t* sym_underlying = ASRUtils::symbol_get_past_external(sym);
                        if( ASR::is_a<ASR::Struct_t>(*sym_underlying) ) {
                            selector_type = ASRUtils::make_StructType_t_util(al, sym->base.loc, sym, false);
                            // Apply array wrapper if selector is an array
                            if (selector_variable_type && ASRUtils::is_array(selector_variable_type)) {
                                // Use the guard type (selector_type) as element type, preserving array structure from selector
                                selector_type = make_typed_selector_view_type(
                                    guard_loc, ASRUtils::type_get_past_allocatable(selector_variable_type), selector_type);
                            } else if (!selector_variable_type || ASRUtils::is_pointer(selector_variable_type) || assoc_sym) {
                                selector_type = ASRUtils::make_Pointer_t_util(al, sym->base.loc, ASRUtils::extract_type(selector_type));
                            }
                            selector_m_type_declaration = sym;
                        } else {
                            diag.add(Diagnostic(
                                "Only class and derived type in select type test expressions.",
                                Level::Error, Stage::Semantic, {
                                    Label("",{guard_loc})
                                }));
                            throw SemanticAbort();
                        }
                        SetChar assoc_deps;
                        assoc_deps.reserve(al, 1);
                        ASRUtils::collect_variable_dependencies(al, assoc_deps, selector_type, nullptr, nullptr, ASRUtils::symbol_name(sym_underlying));
                        assoc_variable->m_dependencies = assoc_deps.p;
                        assoc_variable->n_dependencies = assoc_deps.size();
                        assoc_variable->m_type = selector_type;
                        // The associate name lives in the type guard's own
                        // block, which the selector's type need not enclose.
                        assoc_variable->m_type_declaration =
                            ASRUtils::import_type_declaration(al,
                                selector_m_type_declaration,
                                assoc_variable->m_parent_symtab);
                    }
                    Vec<ASR::stmt_t*> class_stmt_body;
                    class_stmt_body.reserve(al, guard_n_body);
                    ASR::expr_t* dest_expr = assoc_sym ?
                        ASRUtils::EXPR(ASR::make_Var_t(al, guard_loc, assoc_sym)) :
                        m_selector;
                    ASR::expr_t* casted_selector = m_selector;
                    if (!ASRUtils::is_unlimited_polymorphic_type(m_selector)) {
                        casted_selector = ASRUtils::EXPR(ASR::make_Cast_t(al,
                            guard_loc, m_selector, ASR::cast_kindType::ClassToClass,
                            assoc_variable->m_type, nullptr, dest_expr));
                    }
                    if( assoc_sym ) {
                        class_stmt_body.push_back(al, ASRUtils::STMT(ASRUtils::make_Associate_t_util(al,
                            guard_loc, dest_expr, casted_selector)) );
                    }
                    std::string block_name = parent_scope->get_unique_name("~select_type_block_");
                    ASR::symbol_t* block_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Block_t(
                                                    al, guard_loc,
                                                    current_scope, s2c(al, block_name),
                                                    nullptr, 0));
                    // Set up select_type_casts_map for direct selector variable access without assoc_name
                    ASR::symbol_t* selector_sym_for_map = nullptr;
                    if (!assoc_sym && ASR::is_a<ASR::Var_t>(*m_selector) &&
                            !ASRUtils::is_unlimited_polymorphic_type(m_selector)) {
                        selector_sym_for_map = ASR::down_cast<ASR::Var_t>(m_selector)->m_v;
                        ASR::ttype_t* cast_type = assoc_variable->m_type;
                        select_type_casts_map[selector_sym_for_map] = {ASR::cast_kindType::ClassToClass, cast_type, sym};
                    }
                    transform_stmts(class_stmt_body, guard_n_body, guard_body);
                    // Clear the map entry
                    if (selector_sym_for_map) {
                        select_type_casts_map.erase(selector_sym_for_map);
                    }
                    ASR::Block_t* block_t_ = ASR::down_cast<ASR::Block_t>(block_sym);
                    block_t_->m_body = class_stmt_body.p;
                    block_t_->n_body = class_stmt_body.size();
                    parent_scope->add_symbol(block_name, block_sym);
                    Vec<ASR::stmt_t*> block_call_stmt;
                    block_call_stmt.reserve(al, 1);
                    block_call_stmt.push_back(al, ASRUtils::STMT(ASR::make_BlockCall_t(al, guard_loc, -1, block_sym)));
                    select_type_body.push_back(al, ASR::down_cast<ASR::type_stmt_t>(ASR::make_ClassStmt_t(al,
                        guard_loc, sym, block_call_stmt.p, block_call_stmt.size())));
                    break;
                }
                case AST::type_stmtType::TypeStmtName: {
                    AST::TypeStmtName_t* type_stmt_name = AST::down_cast<AST::TypeStmtName_t>(x.m_body[i]);
                    ASR::symbol_t* sym = current_scope->resolve_symbol(to_lower(std::string(type_stmt_name->m_name)));
                    if( assoc_variable ) {
                        ASR::ttype_t* selector_type = nullptr;
                        ASR::symbol_t* selector_m_type_declaration = nullptr;
                        ASR::symbol_t* sym_underlying = ASRUtils::symbol_get_past_external(sym);
                        if( ASR::is_a<ASR::Struct_t>(*sym_underlying) ) {
                            selector_type = ASRUtils::make_StructType_t_util(al, sym->base.loc, sym, true);
                            // Apply array wrapper if selector is an array
                            if (selector_variable_type && ASRUtils::is_array(selector_variable_type)) {
                                // Use the guard type (selector_type) as element type, preserving array structure from selector
                                selector_type = make_typed_selector_view_type(
                                    type_stmt_name->base.base.loc, ASRUtils::type_get_past_allocatable(selector_variable_type), selector_type);
                            } else if (!selector_variable_type || ASRUtils::is_pointer(selector_variable_type) || assoc_sym) {
                                selector_type = ASRUtils::make_Pointer_t_util(al, sym->base.loc, ASRUtils::extract_type(selector_type));
                            }
                            selector_m_type_declaration = sym;
                        } else {
                            diag.add(Diagnostic(
                                "Only class and derived type in select type test expressions.",
                                Level::Error, Stage::Semantic, {
                                    Label("",{type_stmt_name->base.base.loc})
                                }));
                            throw SemanticAbort();
                        }
                        SetChar assoc_deps;
                        assoc_deps.reserve(al, 1);
                        ASRUtils::collect_variable_dependencies(al, assoc_deps, selector_type, nullptr, nullptr, ASRUtils::symbol_name(sym_underlying));
                        assoc_variable->m_dependencies = assoc_deps.p;
                        assoc_variable->n_dependencies = assoc_deps.size();
                        assoc_variable->m_type = selector_type;
                        assoc_variable->m_type_declaration = selector_m_type_declaration;
                    }
                    Vec<ASR::stmt_t*> type_stmt_name_body;
                    type_stmt_name_body.reserve(al, type_stmt_name->n_body);
                    ASR::expr_t* dest_expr_tsn = assoc_sym ?
                        ASRUtils::EXPR(ASR::make_Var_t(al, type_stmt_name->base.base.loc, assoc_sym)) :
                        m_selector;
                    ASR::expr_t* casted_selector_tsn = m_selector;
                    if (!ASRUtils::is_unlimited_polymorphic_type(m_selector)) {
                        casted_selector_tsn = ASRUtils::EXPR(ASR::make_Cast_t(al,
                            type_stmt_name->base.base.loc, m_selector, ASR::cast_kindType::ClassToStruct,
                            assoc_variable->m_type, nullptr, dest_expr_tsn));
                    }
                    if( assoc_sym ) {
                        type_stmt_name_body.push_back(al, ASRUtils::STMT(ASRUtils::make_Associate_t_util(al,
                            type_stmt_name->base.base.loc, dest_expr_tsn, casted_selector_tsn)) );
                    }
                    std::string block_name = parent_scope->get_unique_name("~select_type_block_");
                    ASR::symbol_t* block_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Block_t(
                                                    al, type_stmt_name->base.base.loc,
                                                    current_scope, s2c(al, block_name),
                                                    nullptr, 0));
                    // Set up select_type_casts_map for direct selector variable access without assoc_name
                    ASR::symbol_t* selector_sym_for_map_tsn = nullptr;
                    if (!assoc_sym && ASR::is_a<ASR::Var_t>(*m_selector) && 
                            !ASRUtils::is_unlimited_polymorphic_type(m_selector)) {
                        selector_sym_for_map_tsn = ASR::down_cast<ASR::Var_t>(m_selector)->m_v;
                        ASR::ttype_t* cast_type = assoc_variable->m_type;
                        select_type_casts_map[selector_sym_for_map_tsn] = {ASR::cast_kindType::ClassToStruct, cast_type, sym};
                    }
                    transform_stmts(type_stmt_name_body, type_stmt_name->n_body, type_stmt_name->m_body);
                    // Clear the map entry
                    if (selector_sym_for_map_tsn) {
                        select_type_casts_map.erase(selector_sym_for_map_tsn);
                    }
                    ASR::Block_t* block_t_ = ASR::down_cast<ASR::Block_t>(block_sym);
                    block_t_->m_body = type_stmt_name_body.p;
                    block_t_->n_body = type_stmt_name_body.size();
                    parent_scope->add_symbol(block_name, block_sym);
                    Vec<ASR::stmt_t*> block_call_stmt;
                    block_call_stmt.reserve(al, 1);
                    block_call_stmt.push_back(al, ASRUtils::STMT(ASR::make_BlockCall_t(al, type_stmt_name->base.base.loc, -1, block_sym)));
                    select_type_body.push_back(al, ASR::down_cast<ASR::type_stmt_t>(ASR::make_TypeStmtName_t(al,
                        type_stmt_name->base.base.loc, sym, block_call_stmt.p, block_call_stmt.size())));
                    break;
                }
                case AST::type_stmtType::TypeStmtType: {
                    AST::TypeStmtType_t* type_stmt_type = AST::down_cast<AST::TypeStmtType_t>(x.m_body[i]);
                    ASR::ttype_t* selector_type = nullptr;
                    ASR::ttype_t* selector_ttype = nullptr;
                    // view_type is the guard type wrapped with array/pointer/allocatable
                    // from the selector. Used as the Cast target type.
                    ASR::ttype_t* view_type = nullptr;
                    // Whether the selector is an array — determines which path we use
                    bool is_selector_array = false;
                    ASR::symbol_t *type_declaration = nullptr;
                    // ClassToIntrinsic Cast target type for scalar selectors
                    ASR::ttype_t* cast_type = nullptr;
                    if( assoc_variable ) {
                        Vec<ASR::dimension_t> m_dims;
                        m_dims.reserve(al, 1);
                        std::string assoc_variable_name = std::string(assoc_variable->m_name);
                        selector_type = determine_type(type_stmt_type->base.base.loc,
                                                       assoc_variable_name,
                                                       type_stmt_type->m_vartype, false, false, m_dims,
                                                       nullptr,
                                                       type_declaration, ASR::abiType::Source);
                        cast_type = selector_type;
                        // Convert AssumedLength to DeferredLength for select type associate statements
                        if (ASRUtils::is_character(*selector_type)) {
                            ASR::String_t* str_type = ASR::down_cast<ASR::String_t>(
                                ASRUtils::extract_type(selector_type));
                            if (str_type->m_len_kind == ASR::string_length_kindType::AssumedLength) {
                                // The Cast is not a variable, so it keeps the
                                // assumed length: assignment through it blank-pads
                                // to the selector's length instead of reallocating
                                cast_type = selector_type;
                                selector_type = ASRUtils::with_changed<ASR::String_t>(al,
                                    selector_type, [](ASR::String_t &s) {
                                        s.m_len_kind = ASR::string_length_kindType::DeferredLength;
                                    });
                            }
                        }
                    }

                    // type is (derived) / type is (pdt(kind)): treat like TypeStmtName
                    // (ClassToStruct) so members are accessible on the associate name.
                    ASR::symbol_t* struct_sym = type_declaration
                        ? ASRUtils::symbol_get_past_external(type_declaration) : nullptr;
                    if (struct_sym && ASR::is_a<ASR::Struct_t>(*struct_sym)) {
                        ASR::symbol_t* sym = type_declaration;
                        if (assoc_variable) {
                            ASR::ttype_t* stype = ASRUtils::make_StructType_t_util(
                                al, sym->base.loc, sym, true);
                            if (selector_variable_type && ASRUtils::is_array(selector_variable_type)) {
                                stype = make_typed_selector_view_type(
                                    type_stmt_type->base.base.loc,
                                    ASRUtils::type_get_past_allocatable(selector_variable_type),
                                    stype);
                            } else if (!selector_variable_type
                                    || ASRUtils::is_pointer(selector_variable_type)
                                    || assoc_sym) {
                                stype = ASRUtils::make_Pointer_t_util(
                                    al, sym->base.loc, ASRUtils::extract_type(stype));
                            }
                            SetChar assoc_deps;
                            assoc_deps.reserve(al, 1);
                            ASRUtils::collect_variable_dependencies(al, assoc_deps, stype,
                                nullptr, nullptr, ASRUtils::symbol_name(struct_sym));
                            assoc_variable->m_dependencies = assoc_deps.p;
                            assoc_variable->n_dependencies = assoc_deps.size();
                            assoc_variable->m_type = stype;
                            assoc_variable->m_type_declaration = sym;
                        }
                        Vec<ASR::stmt_t*> type_stmt_name_body;
                        type_stmt_name_body.reserve(al, type_stmt_type->n_body);
                        ASR::expr_t* dest_expr_tsn = assoc_sym
                            ? ASRUtils::EXPR(ASR::make_Var_t(al, type_stmt_type->base.base.loc, assoc_sym))
                            : m_selector;
                        ASR::expr_t* casted_selector_tsn = m_selector;
                        if (!ASRUtils::is_unlimited_polymorphic_type(m_selector)) {
                            casted_selector_tsn = ASRUtils::EXPR(ASR::make_Cast_t(al,
                                type_stmt_type->base.base.loc, m_selector,
                                ASR::cast_kindType::ClassToStruct,
                                assoc_variable->m_type, nullptr, dest_expr_tsn));
                        }
                        if (assoc_sym) {
                            type_stmt_name_body.push_back(al, ASRUtils::STMT(
                                ASRUtils::make_Associate_t_util(al, type_stmt_type->base.base.loc,
                                    dest_expr_tsn, casted_selector_tsn)));
                        }
                        std::string block_name = parent_scope->get_unique_name("~select_type_block_");
                        ASR::symbol_t* block_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Block_t(
                            al, type_stmt_type->base.base.loc,
                            current_scope, s2c(al, block_name), nullptr, 0));
                        ASR::symbol_t* selector_sym_for_map_tsn = nullptr;
                        if (!assoc_sym && ASR::is_a<ASR::Var_t>(*m_selector) &&
                                !ASRUtils::is_unlimited_polymorphic_type(m_selector)) {
                            selector_sym_for_map_tsn = ASR::down_cast<ASR::Var_t>(m_selector)->m_v;
                            select_type_casts_map[selector_sym_for_map_tsn] = {
                                ASR::cast_kindType::ClassToStruct, assoc_variable->m_type, sym};
                        }
                        transform_stmts(type_stmt_name_body, type_stmt_type->n_body,
                            type_stmt_type->m_body);
                        if (selector_sym_for_map_tsn) {
                            select_type_casts_map.erase(selector_sym_for_map_tsn);
                        }
                        ASR::Block_t* block_t_ = ASR::down_cast<ASR::Block_t>(block_sym);
                        block_t_->m_body = type_stmt_name_body.p;
                        block_t_->n_body = type_stmt_name_body.size();
                        parent_scope->add_symbol(block_name, block_sym);
                        Vec<ASR::stmt_t*> block_call_stmt;
                        block_call_stmt.reserve(al, 1);
                        block_call_stmt.push_back(al, ASRUtils::STMT(ASR::make_BlockCall_t(
                            al, type_stmt_type->base.base.loc, -1, block_sym)));
                        // Prefer TypeStmtName so the branch carries the concrete Struct symbol
                        // (used by runtime type matching for monomorphized PDTs).
                        select_type_body.push_back(al, ASR::down_cast<ASR::type_stmt_t>(
                            ASR::make_TypeStmtName_t(al, type_stmt_type->base.base.loc, sym,
                                block_call_stmt.p, block_call_stmt.size())));
                        break;
                    }

                    if( assoc_variable ) {
                        selector_ttype = selector_variable ? selector_variable->m_type : nullptr;
                        if (selector_ttype) {
                            view_type = make_typed_selector_view_type(
                                type_stmt_type->base.base.loc, selector_ttype, selector_type);
                            is_selector_array = ASRUtils::is_array(
                                ASRUtils::type_get_past_allocatable(
                                    ASRUtils::type_get_past_pointer(view_type)));
                        } else {
                            view_type = selector_type;
                        }
                        if (is_selector_array) {
                            assoc_variable->m_type = view_type;
                        } else {
                            // Design (C): Do NOT rewrite assoc_variable->m_type to the guard type.
                            // The variable stays as class(*) in the ASR. Every use is
                            // wrapped in a ClassToIntrinsic Cast node via select_type_casts_map.
                            // For the assoc_sym path, set the type to the selector's polymorphic type,
                            // but strip Allocatable and wrap in Pointer since the assoc variable
                            // is an alias (not the owner of the allocation). This prevents the
                            // LLVM backend from deallocating it when the block goes out of scope.
                            // For the !assoc_sym path, assoc_variable IS selector_variable -- don't touch it.
                            if (assoc_sym) {
                                ASR::ttype_t* assoc_type = selector_ttype ? selector_ttype
                                    : ASRUtils::expr_type(m_selector);
                                assoc_type = ASRUtils::type_get_past_allocatable(assoc_type);
                                bool was_ptr = ASR::is_a<ASR::Pointer_t>(*assoc_type);
                                ASR::ttype_t* assoc_base = ASRUtils::type_get_past_pointer(assoc_type);
                                if (ASR::is_a<ASR::Array_t>(*assoc_base) &&
                                        ASR::down_cast<ASR::Array_t>(assoc_base)->m_physical_type ==
                                            ASR::array_physical_typeType::AssumedRankArray &&
                                        selector_variable) {
                                    auto it = assumed_rank_arrays.find(selector_variable->m_name);
                                    if (it != assumed_rank_arrays.end() && it->second == 0) {
                                        assoc_type = ASRUtils::extract_type(assoc_base);
                                        if (was_ptr) {
                                            assoc_type = ASRUtils::TYPE(ASR::make_Pointer_t(al,
                                                type_stmt_type->base.base.loc, assoc_type));
                                        }
                                    }
                                }
                                if (!ASR::is_a<ASR::Pointer_t>(*assoc_type)) {
                                    assoc_type = ASRUtils::make_Pointer_t_util(al,
                                        type_stmt_type->base.base.loc, assoc_type);
                                }
                                assoc_variable->m_type = assoc_type;
                            }
                        }
                        // Dependencies are still computed from the guard type.
                        SetChar assoc_deps;
                        assoc_deps.reserve(al, 1);
                        std::string assoc_variable_name = std::string(assoc_variable->m_name);
                        ASRUtils::collect_variable_dependencies(al, assoc_deps, view_type, nullptr, nullptr, assoc_variable_name);
                        assoc_variable->m_dependencies = assoc_deps.p;
                        assoc_variable->n_dependencies = assoc_deps.size();
                        if (is_selector_array) {
                            // For arrays, we rewrote m_type to the guard type, so use
                            // the type_declaration from determine_type().
                            assoc_variable->m_type_declaration = type_declaration;
                        } else {
                            // For scalars, the variable keeps class(*) type (StructType).
                            // The verifier requires StructType variables to have a type
                            // declaration, so use the selector's type declaration,
                            // imported into the current scope for modfile compatibility.
                            // import_struct_type only reaches a module
                            // scope; the type guard's block is not one.
                            assoc_variable->m_type_declaration =
                                ASRUtils::import_type_declaration(al,
                                    select_variable_m_type_declaration,
                                    current_scope);
                        }
                    }
                    Vec<ASR::stmt_t*> type_stmt_type_body;
                    type_stmt_type_body.reserve(al, type_stmt_type->n_body);
                    if( assoc_sym ) {
                        ASR::expr_t* assoc_value = m_selector;
                        if (is_selector_array) {
                            // For arrays, apply ArrayPhysicalCast if element types differ
                            bool needs_cast = selector_ttype &&
                                ASRUtils::extract_type(ASRUtils::expr_type(m_selector))->type !=
                                ASRUtils::extract_type(assoc_variable->m_type)->type;
                            if (needs_cast) {
                                ASR::ttype_t* assoc_base = ASRUtils::type_get_past_allocatable(
                                    ASRUtils::type_get_past_pointer(assoc_variable->m_type));
                                ASR::ttype_t* cast_type = assoc_variable->m_type;
                                if (ASR::is_a<ASR::Array_t>(*assoc_base) &&
                                    !ASRUtils::is_assumed_rank_array(ASRUtils::expr_type(m_selector))) {
                                    ASR::Array_t* assoc_arr = ASR::down_cast<ASR::Array_t>(assoc_base);
                                    Vec<ASR::dimension_t> dims;
                                    dims.reserve(al, assoc_arr->n_dims);
                                    for (size_t d = 0; d < assoc_arr->n_dims; d++) {
                                        ASR::dimension_t dim;
                                        dim.loc = type_stmt_type->base.base.loc;
                                        dim.m_start = ASRUtils::get_bound<SemanticAbort>(
                                            m_selector, (int)d + 1, "lbound", al, diag);
                                        dim.m_length = ASRUtils::get_size(
                                            m_selector, (int)d + 1, al);
                                        dims.push_back(al, dim);
                                    }
                                    cast_type = ASRUtils::make_Array_t_util(
                                        al, type_stmt_type->base.base.loc,
                                        assoc_arr->m_type, dims.p, dims.size(),
                                        ASR::abiType::Source, false, assoc_arr->m_physical_type, true);
                                }
                                ASR::array_physical_typeType old_ptype =
                                    ASRUtils::extract_physical_type(ASRUtils::expr_type(m_selector));
                                ASR::array_physical_typeType new_ptype =
                                    ASRUtils::extract_physical_type(assoc_variable->m_type);
                                assoc_value = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                                    al, type_stmt_type->base.base.loc, assoc_value,
                                    old_ptype, new_ptype, cast_type, nullptr));
                            }
                        }
                        // Do NOT wrap in ClassToIntrinsic at the Associate level.
                        type_stmt_type_body.push_back(al, ASRUtils::STMT(ASRUtils::make_Associate_t_util(al,
                            type_stmt_type->base.base.loc, ASRUtils::EXPR(ASR::make_Var_t(al,
                            type_stmt_type->base.base.loc, assoc_sym)), assoc_value)) );
                    }
                    std::string block_name = parent_scope->get_unique_name("~select_type_block_");
                    ASR::symbol_t* block_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Block_t(
                                                    al, type_stmt_type->base.base.loc,
                                                    current_scope, s2c(al, block_name),
                                                    nullptr, 0));
                    // Emit ClassToIntrinsic entries in select_type_casts_map for scalars only.
                    // For arrays, the old mechanism (change_symtab + select_type_context_map +
                    // load_unlimited_polymorphic_value) handles value extraction because
                    // ClassToIntrinsic wrapping would break ArrayItem creation.
                    // Use selector_type (raw guard type, e.g., integer(4)) as the Cast target,
                    // NOT view_type (which includes Allocatable/Pointer wrappers from the
                    // selector). The Cast handler manages allocatable/pointer indirection
                    // internally via LLVM::is_llvm_pointer on the source arg.
                    ASR::symbol_t* selector_sym_for_map_tst = nullptr;
                    if (!is_selector_array) {
                        if (!assoc_sym && ASR::is_a<ASR::Var_t>(*m_selector)) {
                            selector_sym_for_map_tst = ASR::down_cast<ASR::Var_t>(m_selector)->m_v;
                            select_type_casts_map[selector_sym_for_map_tst] = {
                                ASR::cast_kindType::ClassToIntrinsic, cast_type, nullptr};
                        }
                        if (assoc_sym) {
                            selector_sym_for_map_tst = assoc_sym;
                            select_type_casts_map[assoc_sym] = {
                                ASR::cast_kindType::ClassToIntrinsic, cast_type, nullptr};
                        }
                    }
                    transform_stmts(type_stmt_type_body, type_stmt_type->n_body, type_stmt_type->m_body);
                    // Clear the map entry
                    if (selector_sym_for_map_tst) {
                        select_type_casts_map.erase(selector_sym_for_map_tst);
                    }
                    ASR::Block_t* block_t_ = ASR::down_cast<ASR::Block_t>(block_sym);
                    block_t_->m_body = type_stmt_type_body.p;
                    block_t_->n_body = type_stmt_type_body.size();
                    parent_scope->add_symbol(block_name, block_sym);
                    Vec<ASR::stmt_t*> block_call_stmt;
                    block_call_stmt.reserve(al, 1);
                    block_call_stmt.push_back(al, ASRUtils::STMT(ASR::make_BlockCall_t(al, type_stmt_type->base.base.loc, -1, block_sym)));
                    select_type_body.push_back(al, ASR::down_cast<ASR::type_stmt_t>(ASR::make_TypeStmtType_t(al,
                        type_stmt_type->base.base.loc, selector_type, block_call_stmt.p, block_call_stmt.size())));
                    break;
                }
                case AST::type_stmtType::ClassDefault: {
                    AST::ClassDefault_t* class_default = AST::down_cast<AST::ClassDefault_t>(x.m_body[i]);
                    if( assoc_variable ) {
                        // A selector that is not a variable (e.g. an array
                        // element `a(1)`) has no selector variable; take
                        // the associate name's type from the expression.
                        ASR::ttype_t* target_type = ASRUtils::type_get_past_allocatable(
                            selector_variable ? selector_variable_type
                                : ASRUtils::expr_type(m_selector));
                        if (!ASR::is_a<ASR::Pointer_t>(*target_type) &&
                            !(ASRUtils::is_array(target_type) &&
                              ASRUtils::extract_physical_type(target_type) ==
                                  ASR::array_physical_typeType::UnboundedPointerArray)) {
                            target_type = ASRUtils::make_Pointer_t_util(al, class_default->base.base.loc, target_type);
                        }
                        assoc_variable->m_type = target_type;
                        assoc_variable->m_type_declaration =
                            ASRUtils::import_type_declaration(al,
                                select_variable_m_type_declaration,
                                current_scope);
                        SetChar assoc_deps;
                        assoc_deps.reserve(al, 1);
                        std::string assoc_variable_name = std::string(assoc_variable->m_name);
                        ASRUtils::collect_variable_dependencies(al, assoc_deps, target_type,
                            nullptr, nullptr, assoc_variable_name);
                        assoc_variable->m_dependencies = assoc_deps.p;
                        assoc_variable->n_dependencies = assoc_deps.size();
                    }
                    Vec<ASR::stmt_t*> class_default_body;
                    class_default_body.reserve(al, class_default->n_body);
                    if( assoc_sym && class_default->n_body > 0 ) {
                        class_default_body.push_back(al, ASRUtils::STMT(ASRUtils::make_Associate_t_util(al,
                            class_default->base.base.loc, ASRUtils::EXPR(ASR::make_Var_t(al,
                            class_default->base.base.loc, assoc_sym)), m_selector)) );
                    }
                    std::string block_name = parent_scope->get_unique_name("~select_type_block_");
                    ASR::symbol_t* block_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_Block_t(
                                                    al, class_default->base.base.loc,
                                                    current_scope, s2c(al, block_name),
                                                    nullptr, 0));
                    transform_stmts(class_default_body, class_default->n_body, class_default->m_body);
                    ASR::Block_t* block_t_ = ASR::down_cast<ASR::Block_t>(block_sym);
                    block_t_->m_body = class_default_body.p;
                    block_t_->n_body = class_default_body.size();
                    parent_scope->add_symbol(block_name, block_sym);
                    Vec<ASR::stmt_t*> block_call_stmt;
                    block_call_stmt.reserve(al, 1);
                    block_call_stmt.push_back(al, ASRUtils::STMT(ASR::make_BlockCall_t(al, class_default->base.base.loc, -1, block_sym)));
                    for( auto& stmt: block_call_stmt ) {
                        select_type_default.push_back(al, stmt);
                    }
                    break;
                }
                default: {
                    diag.add(Diagnostic(
                        std::to_string(x.m_body[i]->type) + " statement not supported yet in select type",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.m_body[i]->base.loc})
                        }));
                    throw SemanticAbort();
                }
            }
            current_scope = parent_scope;
        }

        if (selector_variable) {
            selector_variable->m_type = selector_variable_type;
            selector_variable->m_type_declaration = select_variable_m_type_declaration;
            selector_variable->m_dependencies = selector_variable_dependencies;
            selector_variable->n_dependencies = selector_variable_n_dependencies;
        }

        ASRUtils::order_select_type_guards(select_type_body.p, select_type_body.size());
        tmp = ASR::make_SelectType_t(al, x.base.base.loc, m_selector, select_assoc_name,
                                     select_type_body.p, select_type_body.size(),
                                     select_type_default.p, select_type_default.size());
    }

    template <typename T>
    void visit_SubmoduleModuleCommon(const T& x, const std::string &sym_name) {
        ImplicitNoneExternalScope implicit_none_external_scope(*this,
            x.m_items, x.n_items, true);
        SymbolTable *old_scope = current_scope;
        ASR::symbol_t *t = current_scope->get_symbol(sym_name);
        if (t == nullptr) {
            // The symbol table visitor skipped this program unit, which is only
            // possible with `--continue-compilation` and after it reported an
            // error. There is no symbol table to fill in, so skip the body.
            throw SemanticAbort();
        }
        ASR::Module_t *v = ASR::down_cast<ASR::Module_t>(t);
        current_module_dependencies.clear(al);
        current_scope = v->m_symtab;
        current_module = v;

        // Instantiations need bodies too; transform_stmts skips declarations.
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            if (x.m_items[i]->type == AST::decl_stmtType::Template ||
                x.m_items[i]->type == AST::decl_stmtType::Instantiate) {
                visit_decl_stmt(*x.m_items[i]);
            }
        }

        Vec<ASR::stmt_t*> body;
        body.reserve(al, x.n_items);
        auto& scope_data = data_structure[current_scope->counter];
        if (scope_data.size()>0) {
            for(auto it: scope_data) {
                body.push_back(al, it);
            }
        }
        scope_data.clear();

        transform_stmts(body, x.n_items, x.m_items);
        ElementalChecks::check_body(*v, diag, compiler_options);
        // We have to visit unit_decl_2 because in the example, the Template is directly inside the module and
        // Template is a unit_decl_2

        for (size_t i=0; i<x.n_contains; i++) {
            try {
                visit_program_unit(*x.m_contains[i]);
            } catch (const SemanticAbort &a) {
                if (!compiler_options.continue_compilation) {
                    throw a;
                }
            }
        }

        if( current_module_dependencies.size() > 0 ) {
            SetChar module_dependencies;
            module_dependencies.from_pointer_n_copy(al, v->m_dependencies, v->n_dependencies);
            for( size_t i = 0; i < current_module_dependencies.size(); i++ ) {
                module_dependencies.push_back(al, current_module_dependencies[i]);
            }
            v->m_dependencies = module_dependencies.p;
            v->n_dependencies = module_dependencies.size();
        }

        current_scope = old_scope;
        current_module = nullptr;
        tmp = nullptr;
    }

    void visit_Submodule(const AST::Submodule_t &x) {
        visit_SubmoduleModuleCommon(x, to_lower(x.m_id) + "@" + to_lower(x.m_name));
    }

    void visit_Module(const AST::Module_t &x) {
        visit_SubmoduleModuleCommon(x, to_lower(x.m_name));
    }

    void visit_Use(const AST::Use_t &x) {
        UsedModule used = used_module(x);
        std::string msym = used.name;
        SymbolTable *tu_symtab = current_scope->get_tu_scope();
        ASR::symbol_t *t = tu_symtab->resolve_symbol(msym);
        check_used_module(x, used, t);
        Str msym_c; msym_c.from_str_view(msym);
        char *msym_cc = msym_c.c_str(al);
        current_module_dependencies.push_back(al, msym_cc);

        if (!t) {
            std::set<std::string> loaded_submodules;
            t = (ASR::symbol_t*)(ASRUtils::load_module(al, tu_symtab,
                msym, x.base.base.loc, used.intrinsic, loaded_submodules, compiler_options.po, !diag.has_error(),
                [&](const std::string &msg, const Location &loc) {
                    diag.add(diag::Diagnostic(
                        msg, diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {loc})}));
                    throw SemanticAbort();
            }, lm, compiler_options.separate_compilation, false));
        }
        if (!ASR::is_a<ASR::Module_t>(*t)) {
            diag.add(diag::Diagnostic(
                "The symbol '" + msym + "' must be a module",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {x.base.base.loc})}));
            throw SemanticAbort();
        }
        ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(t);
        this->import_use_symbols(m, x);
    }
    void visit_Program(const AST::Program_t &x) {
        ImplicitNoneExternalScope implicit_none_external_scope(*this,
            x.m_items, x.n_items, true);
        program_count++;
        if (program_count >= 2) {
        return;  // Just skip 
        }
        SymbolTable *old_scope = current_scope;
        ASR::symbol_t *t = current_scope->get_symbol(to_lower(x.m_name));
        if (t == nullptr) {
            // The symbol table visitor skipped this program unit, see the
            // comment in `visit_SubmoduleModuleCommon()`.
            throw SemanticAbort();
        }
        ASR::Program_t *v = ASR::down_cast<ASR::Program_t>(t);
        current_scope = v->m_symtab;
        record_procedure_references(current_scope, x.m_items, x.n_items);
        starting_m_body = x.m_items;
        starting_n_body = x.n_items;
        collect_labels();

        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            if (AST::is_a<AST::DeclarationPragma_t>(*x.m_items[i])) continue;
            visit_decl_stmt(*x.m_items[i]);
        }

        Vec<ASR::stmt_t*> body;
        body.reserve(al, x.n_items);
        auto& scope_data_prog = data_structure[current_scope->counter];
        if (scope_data_prog.size()>0) {
            for(auto it: scope_data_prog) {
                body.push_back(al, it);
            }
        }
        scope_data_prog.clear();

        transform_stmts(body, x.n_items, x.m_items);
        check_omp_regions_ended();
        handle_format();
        v->m_body = body.p;
        v->n_body = body.size();

        replace_ArrayItem_in_SubroutineCall(al, compiler_options.legacy_array_sections, current_scope, compiler_options.po.default_integer_kind);
        ElementalChecks::check_body(*v, diag, compiler_options);

        for (size_t i=0; i<x.n_contains; i++) {
            try {
                visit_program_unit(*x.m_contains[i]);
            } catch (const SemanticAbort &a) {
                if (!compiler_options.continue_compilation) {
                    throw a;
                }
            }
        }

        ASRUtils::update_call_args(al, current_scope, compiler_options.implicit_interface);

        starting_m_body = nullptr;
        starting_n_body =  0;
        current_scope = old_scope;
        tmp = nullptr;
    }

    void visit_Entry(const AST::Entry_t& /*x*/) {
        tmp = nullptr;
    }

    void sync_entry_function_arg_types(std::string parent_function_name,
                                       std::string master_function_name) {
        ASR::symbol_t* master_sym = current_scope->resolve_symbol(master_function_name);
        ASR::Function_t* master_func = ASR::down_cast<ASR::Function_t>(master_sym);

        // Collect all entry/wrapper function names (parent + entries)
        std::vector<std::string> wrapper_names;
        wrapper_names.push_back(parent_function_name);
        for (auto &it: entry_functions[parent_function_name]) {
            wrapper_names.push_back(it.first);
        }

        // Identify which master function args have FunctionType
        std::map<size_t, std::string> func_type_args; // index -> arg name
        for (size_t i = 1; i < master_func->n_args; i++) {
            ASR::Var_t* master_var = ASR::down_cast<ASR::Var_t>(master_func->m_args[i]);
            if (!ASR::is_a<ASR::Variable_t>(*master_var->m_v)) continue;
            ASR::Variable_t* master_variable = ASR::down_cast<ASR::Variable_t>(master_var->m_v);
            if (ASR::is_a<ASR::FunctionType_t>(*master_variable->m_type)) {
                func_type_args[i] = ASRUtils::symbol_name(master_var->m_v);
            }
        }

        if (func_type_args.empty()) return;

        for (auto &wrapper_name: wrapper_names) {
            ASR::symbol_t* wrapper_sym = current_scope->resolve_symbol(wrapper_name);
            if (!wrapper_sym) continue;
            ASR::Function_t* wrapper_func = ASR::down_cast<ASR::Function_t>(wrapper_sym);

            // Step 1: Update variable types in wrapper scope
            for (auto &[idx, arg_name]: func_type_args) {
                ASR::Var_t* master_var = ASR::down_cast<ASR::Var_t>(master_func->m_args[idx]);
                ASR::Variable_t* master_variable = ASR::down_cast<ASR::Variable_t>(master_var->m_v);

                ASR::symbol_t* wrapper_arg_sym = wrapper_func->m_symtab->get_symbol(arg_name);
                if (wrapper_arg_sym && ASR::is_a<ASR::Variable_t>(*wrapper_arg_sym)) {
                    ASR::Variable_t* wrapper_var = ASR::down_cast<ASR::Variable_t>(wrapper_arg_sym);
                    if (!ASR::is_a<ASR::FunctionType_t>(*wrapper_var->m_type)) {
                        wrapper_var->m_type = master_variable->m_type;
                        wrapper_var->m_type_declaration = master_variable->m_type_declaration;
                    }
                    // The master procedure and this wrapper are siblings, so
                    // an interface declared in the master's scope is out of
                    // reach from here: give this scope its own copy and name
                    // that one.
                    ASR::symbol_t* iface = wrapper_var->m_type_declaration;
                    if (iface && !ASRUtils::is_visible_from(
                            iface, wrapper_func->m_symtab)) {
                        std::string iface_name = ASRUtils::symbol_name(iface);
                        if (!wrapper_func->m_symtab->get_symbol(iface_name)) {
                            ASRUtils::SymbolDuplicator sd(al);
                            sd.duplicate_symbol(iface, wrapper_func->m_symtab);
                        }
                        ASR::symbol_t* local_iface =
                            wrapper_func->m_symtab->get_symbol(iface_name);
                        if (local_iface) {
                            wrapper_var->m_type_declaration = local_iface;
                        }
                    }
                }
            }

            // Step 2: Update wrapper function signature arg types
            ASR::FunctionType_t* wrapper_ftype = ASR::down_cast<ASR::FunctionType_t>(
                wrapper_func->m_function_signature);
            ASR::FunctionType_t* master_ftype = ASR::down_cast<ASR::FunctionType_t>(
                master_func->m_function_signature);
            for (size_t i = 0; i < wrapper_func->n_args; i++) {
                ASR::Var_t* w_var = ASR::down_cast<ASR::Var_t>(wrapper_func->m_args[i]);
                std::string w_arg_name = ASRUtils::symbol_name(w_var->m_v);
                for (auto &[idx, arg_name]: func_type_args) {
                    if (w_arg_name == arg_name && i < wrapper_ftype->n_arg_types) {
                        if (idx - 1 < master_ftype->n_arg_types) {
                            wrapper_ftype->m_arg_types[i] = master_ftype->m_arg_types[idx - 1];
                        }
                        break;
                    }
                }
            }

            // Step 3: Fix call arguments in wrapper body
            // The wrapper body has a SubroutineCall to the master function.
            // Find it and fix the function-pointer args.
            for (size_t si = 0; si < wrapper_func->n_body; si++) {
                ASR::stmt_t* stmt = wrapper_func->m_body[si];
                ASR::call_arg_t* call_args = nullptr;
                size_t n_call_args = 0;

                if (ASR::is_a<ASR::SubroutineCall_t>(*stmt)) {
                    ASR::SubroutineCall_t* call = ASR::down_cast<ASR::SubroutineCall_t>(stmt);
                    if (call->m_name == master_sym) {
                        call_args = call->m_args;
                        n_call_args = call->n_args;
                    }
                }

                if (call_args && n_call_args > 0) {
                    for (auto &[idx, arg_name]: func_type_args) {
                        if (idx >= n_call_args) continue;
                        ASR::expr_t* arg_value = call_args[idx].m_value;
                        if (!arg_value) continue;
                        // If the arg is not already a function-type Var, replace it
                        ASR::ttype_t* arg_type = ASRUtils::expr_type(arg_value);
                        if (ASR::is_a<ASR::FunctionType_t>(*arg_type)) continue;

                        // Get or create the variable in wrapper scope
                        ASR::symbol_t* var_sym = wrapper_func->m_symtab->get_symbol(arg_name);
                        if (!var_sym) {
                            ASR::Var_t* master_var = ASR::down_cast<ASR::Var_t>(master_func->m_args[idx]);
                            ASR::Variable_t* master_variable = ASR::down_cast<ASR::Variable_t>(master_var->m_v);
                            ASR::asr_t* var_asr = ASRUtils::make_Variable_t_util(al,
                                stmt->base.loc, wrapper_func->m_symtab,
                                s2c(al, arg_name), nullptr, 0,
                                ASR::intentType::Local, nullptr, nullptr,
                                ASR::storage_typeType::Default,
                                master_variable->m_type,
                                master_variable->m_type_declaration,
                                ASR::abiType::Source, ASR::accessType::Public,
                                ASR::presenceType::Required, false);
                            var_sym = ASR::down_cast<ASR::symbol_t>(var_asr);
                            wrapper_func->m_symtab->add_or_overwrite_symbol(arg_name, var_sym);
                            if (master_variable->m_type_declaration) {
                                std::string iface_name = ASRUtils::symbol_name(master_variable->m_type_declaration);
                                if (!wrapper_func->m_symtab->get_symbol(iface_name)) {
                                    ASRUtils::SymbolDuplicator sd(al);
                                    sd.duplicate_symbol(master_variable->m_type_declaration, wrapper_func->m_symtab);
                                }
                            }
                        }
                        call_args[idx].m_value = ASRUtils::EXPR(
                            ASR::make_Var_t(al, stmt->base.loc, var_sym));
                    }
                }
            }
        }
    }

    void add_subroutine_call(const Location& loc, std::string entry_function_name, std::string parent_function_name,
                            int label) {
        ASR::symbol_t* entry_function_sym = current_scope->resolve_symbol(entry_function_name);
        if (entry_function_sym == nullptr) {
            diag.add(Diagnostic(
                "Entry function '" + entry_function_name + "' not defined",
                Level::Error, Stage::Semantic, {
                    Label("",{loc})
                }));
            throw SemanticAbort();
        }
        if (ASR::is_a<ASR::Variable_t>(*entry_function_sym)) {
            // we have to find the function symbol
            entry_function_sym = current_scope->parent->resolve_symbol(entry_function_name);
        }
        ASR::Function_t* entry_function = ASR::down_cast<ASR::Function_t>(entry_function_sym);

        std::string master_function_name = parent_function_name + "_main__lcompilers";
        ASR::symbol_t* master_function_sym = current_scope->resolve_symbol(master_function_name);
        if (master_function_sym == nullptr) {
            diag.add(Diagnostic(
                "Master function '" + master_function_name + "' not defined",
                Level::Error, Stage::Semantic, {
                    Label("",{loc})
                }));
            throw SemanticAbort();
        }
        ASR::Function_t* master_function = ASR::down_cast<ASR::Function_t>(master_function_sym);

        // iterate over argument mapping of entry function, keep only those arguments
        // which are present at vector<int> index, rest all are 0
        std::vector<int> indices = entry_function_arguments_mapping[entry_function_name];
        Vec<ASR::call_arg_t> args; args.reserve(al, master_function->n_args);

        for (size_t i = 0; i < master_function->n_args; i++) {
            ASR::expr_t* arg = nullptr;
            if (i == 0) {
                ASR::ttype_t *int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, compiler_options.po.default_integer_kind));
                arg = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, label, int_type));
            } else if (std::find(indices.begin(), indices.end(), i) != indices.end()) {
                ASR::expr_t* master_function_arg = master_function->m_args[i];
                ASR::symbol_t* sym = nullptr;
                if (ASR::is_a<ASR::Var_t>(*master_function_arg)) {
                    ASR::Var_t* var = ASR::down_cast<ASR::Var_t>(master_function_arg);
                    std::string sym_name = ASRUtils::symbol_name(var->m_v);
                    sym = entry_function->m_symtab->resolve_symbol(sym_name);
                }
                LCOMPILERS_ASSERT(sym != nullptr);
                // result variables of the same type are one variable
                if (entry_function->m_return_var && ASR::is_a<ASR::Variable_t>(*sym) &&
                        ASR::down_cast<ASR::Variable_t>(sym)->m_intent == ASR::intentType::Local &&
                        ASRUtils::types_equal(ASRUtils::symbol_type(sym),
                            ASRUtils::expr_type(entry_function->m_return_var), nullptr, nullptr)) {
                    sym = ASR::down_cast<ASR::Var_t>(entry_function->m_return_var)->m_v;
                }
                arg = ASRUtils::EXPR(ASR::make_Var_t(al, loc, sym));
            } else {
                ASR::expr_t* master_function_arg = master_function->m_args[i];
                ASR::ttype_t* type = ASRUtils::expr_type(master_function_arg);
                if (ASRUtils::is_array(type)) {
                    std::string sym_name = "";
                    ASR::symbol_t* type_decl = ASRUtils::get_struct_sym_from_struct_expr(master_function_arg);
                    if (ASR::is_a<ASR::Var_t>(*master_function_arg)) {
                        ASR::Var_t* var = ASR::down_cast<ASR::Var_t>(master_function_arg);
                        sym_name = ASRUtils::symbol_name(var->m_v);
                        if (ASR::is_a<ASR::Variable_t>(*var->m_v)) {
                            type_decl = ASR::down_cast<ASR::Variable_t>(var->m_v)->m_type_declaration;
                        }
                    }
                    if (type_decl && !ASRUtils::is_visible_from(type_decl, entry_function->m_symtab)) {
                        if (ASR::symbol_t* local_td = entry_function->m_symtab->resolve_symbol(
                                ASRUtils::symbol_name(type_decl))) {
                            type_decl = local_td;
                        }
                    }
                    ASR::Array_t* master_arr = ASR::down_cast<ASR::Array_t>(
                        ASRUtils::type_get_past_allocatable_pointer(type));
                    ASR::ttype_t* elem_type = master_arr->m_type;
                    bool is_alloc = ASRUtils::is_allocatable(type);
                    bool is_ptr = ASRUtils::is_pointer(type);
                    auto make_local_char_elem_type = [&](ASR::ttype_t* t) -> ASR::ttype_t* {
                        ASR::String_t* str_t = ASR::down_cast<ASR::String_t>(t);
                        ASR::ttype_t* int_t = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
                        ASR::expr_t* zero = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0, int_t));
                        return ASRUtils::TYPE(ASR::make_String_t(
                            al, t->base.loc, str_t->m_kind, zero,
                            ASR::string_length_kindType::ExpressionLength,
                            str_t->m_physical_type));
                    };
                    ASR::ttype_t* placeholder_type = nullptr;
                    if (!is_alloc && !is_ptr &&
                            master_arr->m_physical_type == ASR::array_physical_typeType::FixedSizeArray) {
                        // Use the same FixedSizeArray type as the master function
                        // to avoid ArrayPhysicalCast and spurious allocation checks
                        placeholder_type = type;
                    } else if (!is_alloc && !is_ptr &&
                            (master_arr->m_physical_type == ASR::array_physical_typeType::UnboundedPointerArray ||
                             master_arr->m_physical_type == ASR::array_physical_typeType::PointerArray ||
                             master_arr->m_physical_type == ASR::array_physical_typeType::StringArraySinglePointer)) {
                        if (ASRUtils::is_character(*elem_type)) {
                            // Local character arrays cannot use AssumedLength and
                            // are not pointer slots; use a 1-element zero-length
                            // data-only array of matching rank.
                            ASR::ttype_t* int_t = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
                            ASR::expr_t* one = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 1, int_t));
                            ASR::ttype_t* char_type = make_local_char_elem_type(elem_type);
                            Vec<ASR::dimension_t> dims;
                            dims.reserve(al, master_arr->n_dims);
                            for (size_t d = 0; d < master_arr->n_dims; d++) {
                                ASR::dimension_t dim;
                                dim.loc = loc;
                                dim.m_start = one;
                                dim.m_length = one;
                                dims.push_back(al, dim);
                            }
                            ASR::array_physical_typeType phys =
                                master_arr->m_physical_type == ASR::array_physical_typeType::StringArraySinglePointer
                                    ? ASR::array_physical_typeType::StringArraySinglePointer
                                    : ASR::array_physical_typeType::PointerArray;
                            placeholder_type = ASRUtils::TYPE(ASR::make_Array_t(
                                al, type->base.loc, char_type, dims.p, dims.n,
                                phys, master_arr->m_memory_space));
                        } else {
                            // Data-only dummy array (assumed-size or explicit-shape):
                            // use a local UnboundedPointerArray slot of matching rank
                            // so no descriptor dereference or runtime allocation occurs.
                            Vec<ASR::dimension_t> dims;
                            dims.reserve(al, master_arr->n_dims);
                            for (size_t d = 0; d < master_arr->n_dims; d++) {
                                ASR::dimension_t dim;
                                dim.loc = loc;
                                dim.m_start = nullptr;
                                dim.m_length = nullptr;
                                dims.push_back(al, dim);
                            }
                            placeholder_type = ASRUtils::TYPE(ASR::make_Array_t(
                                al, type->base.loc, elem_type, dims.p, dims.n,
                                ASR::array_physical_typeType::UnboundedPointerArray,
                                master_arr->m_memory_space));
                        }
                    } else {
                        ASR::ttype_t* desc_elem_type = elem_type;
                        if (ASRUtils::is_character(*elem_type)) {
                            ASR::String_t* str_t = ASR::down_cast<ASR::String_t>(elem_type);
                            if (!((is_alloc || is_ptr) &&
                                    str_t->m_len_kind == ASR::string_length_kindType::DeferredLength)) {
                                // Local descriptor placeholders cannot keep AssumedLength
                                // (left null by codegen) or length expressions referencing
                                // master_function's symbol table.
                                desc_elem_type = make_local_char_elem_type(elem_type);
                            }
                        }
                        size_t n_dims = master_arr->n_dims > 0 ? master_arr->n_dims : 1;
                        Vec<ASR::dimension_t> dims;
                        dims.reserve(al, n_dims);
                        for (size_t d = 0; d < n_dims; d++) {
                            ASR::dimension_t dim;
                            dim.loc = loc;
                            dim.m_start = nullptr;
                            dim.m_length = nullptr;
                            dims.push_back(al, dim);
                        }
                        ASR::ttype_t* arr_type = ASRUtils::TYPE(ASR::make_Array_t(
                            al, type->base.loc, desc_elem_type, dims.p, dims.n,
                            ASR::array_physical_typeType::DescriptorArray,
                            master_arr->m_memory_space));
                        placeholder_type = is_alloc
                            ? ASRUtils::TYPE(ASR::make_Allocatable_t(al, type->base.loc, arr_type))
                            : ASRUtils::TYPE(ASR::make_Pointer_t(al, type->base.loc, arr_type));
                    }
                    ASR::asr_t* var_asr = ASRUtils::make_Variable_t_util(al, master_function_arg->base.loc,
                                            entry_function->m_symtab, s2c(al, sym_name), nullptr, 0, ASR::intentType::Local,
                                            nullptr, nullptr, ASR::storage_typeType::Default, placeholder_type, type_decl, ASR::abiType::Source,
                                            ASR::accessType::Public, ASR::presenceType::Required, false);
                    ASR::symbol_t* var_sym = ASR::down_cast<ASR::symbol_t>(var_asr);
                    entry_function->m_symtab->add_or_overwrite_symbol(sym_name, var_sym);
                    arg = ASRUtils::EXPR(ASR::make_Var_t(al, loc, var_sym));
                } else {
                    ASR::ttype_t* raw_type = ASRUtils::type_get_past_array(type);

                    if (ASR::is_a<ASR::Real_t>(*raw_type)) {
                        arg = ASRUtils::EXPR(ASR::make_RealConstant_t(al, loc, 0.0, raw_type));
                    } else if (ASR::is_a<ASR::Integer_t>(*raw_type)) {
                        arg = ASRUtils::make_IntegerConstant_util(al, loc, 0, raw_type);
                    } else if (ASR::is_a<ASR::Logical_t>(*raw_type)) {
                        arg = ASRUtils::EXPR(ASR::make_LogicalConstant_t(al, loc, false, raw_type));
                    } else if (ASR::is_a<ASR::String_t>(*raw_type)) {
                        ASR::ttype_t* character_type = ASRUtils::TYPE(ASR::make_String_t(al, loc, 1,
                            ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0,
                                ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
                            ASR::string_length_kindType::ExpressionLength,
                            ASR::string_physical_typeType::DescriptorString));
                        arg = ASRUtils::EXPR(ASR::make_StringConstant_t(al, loc, s2c(al, ""), character_type));
                    } else if (ASR::is_a<ASR::FunctionType_t>(*raw_type)) {
                        // For function pointer args not present in this entry/subroutine,
                        // pass the variable from the scope (create if needed)
                        ASR::Var_t* mvar = ASR::down_cast<ASR::Var_t>(master_function_arg);
                        std::string sym_name = ASRUtils::symbol_name(mvar->m_v);
                        ASR::symbol_t* sym = entry_function->m_symtab->resolve_symbol(sym_name);
                        if (ASR::is_a<ASR::Function_t>(*mvar->m_v)) {
                            // Pass an unset procedure variable, not the global procedure that has the dummy's name.
                            std::string var_name = entry_function->m_symtab->get_unique_name(sym_name + "~absent");
                            ASR::asr_t* var_asr = ASRUtils::make_Variable_t_util(al, loc,
                                entry_function->m_symtab, s2c(al, var_name), nullptr, 0,
                                ASR::intentType::Local, nullptr, nullptr,
                                ASR::storage_typeType::Default, type,
                                entry_function->m_symtab->get_symbol(sym_name),
                                ASR::abiType::Source, ASR::accessType::Public,
                                ASR::presenceType::Required, false);
                            sym = ASR::down_cast<ASR::symbol_t>(var_asr);
                            entry_function->m_symtab->add_symbol(var_name, sym);
                        } else if (sym == nullptr) {
                            // Create a variable of the correct FunctionType in the entry function scope
                            ASR::Variable_t* master_var = ASR::down_cast<ASR::Variable_t>(mvar->m_v);
                            // The interface lives in the master procedure's scope,
                            // which this entry function is a sibling of, so give
                            // the entry its own copy and declare the variable with
                            // that one rather than reaching across.
                            ASR::symbol_t* iface = master_var->m_type_declaration;
                            if (iface) {
                                std::string iface_name = ASRUtils::symbol_name(iface);
                                if (!entry_function->m_symtab->get_symbol(iface_name)) {
                                    ASRUtils::SymbolDuplicator sd(al);
                                    sd.duplicate_symbol(iface, entry_function->m_symtab);
                                }
                                if (entry_function->m_symtab->get_symbol(iface_name)) {
                                    iface = entry_function->m_symtab->get_symbol(iface_name);
                                }
                            }
                            ASR::asr_t* var_asr = ASRUtils::make_Variable_t_util(al, loc,
                                entry_function->m_symtab, s2c(al, sym_name), nullptr, 0,
                                ASR::intentType::Local, nullptr, nullptr,
                                ASR::storage_typeType::Default, type,
                                iface,
                                ASR::abiType::Source, ASR::accessType::Public,
                                ASR::presenceType::Required, false);
                            sym = ASR::down_cast<ASR::symbol_t>(var_asr);
                            entry_function->m_symtab->add_or_overwrite_symbol(sym_name, sym);
                        }
                        arg = ASRUtils::EXPR(ASR::make_Var_t(al, loc, sym));
                    } else {
                        diag.add(Diagnostic(
                            "Argument type not supported yet",
                            Level::Error, Stage::Semantic, {
                                Label("",{loc})
                            }));
                        throw SemanticAbort();
                    }
                }
            }
            ASR::call_arg_t call_arg; call_arg.loc = loc; call_arg.m_value = arg; args.push_back(al, call_arg);
        }

        ASR::stmt_t* stmt = ASRUtils::STMT(ASRUtils::make_SubroutineCall_t_util(al,loc, master_function_sym,
                                    master_function_sym, args.p, args.n, nullptr, nullptr, compiler_options.implicit_argument_casting, entry_function->m_symtab, current_function_dependencies));

        Vec<ASR::stmt_t*> body; body.reserve(al, entry_function->n_body + 1);
        for (size_t i = 0; i < entry_function->n_body; i++) {
            body.push_back(al, entry_function->m_body[i]);
        }

        body.push_back(al, stmt);
        entry_function->m_body = body.p;
        entry_function->n_body = body.size();
        analyze_function_purity_local(*entry_function);

        // add master function to dependencies of entry function
        SetChar entry_function_dependencies;
        entry_function_dependencies.from_pointer_n_copy(al, entry_function->m_dependencies, entry_function->n_dependencies);
        entry_function_dependencies.push_back(al, s2c(al, master_function_name));
        entry_function->m_dependencies = entry_function_dependencies.p;
        entry_function->n_dependencies = entry_function_dependencies.size();
    }

    void visit_stmts_helper(std::vector<AST::decl_stmt_t*> ast_stmt_vector, std::vector<ASR::stmt_t*> &stmt_vector,
                            std::vector<ASR::stmt_t*> &after_return_stmt_entry_function, bool is_last = false, bool is_main_function = false) {
        bool return_encountered = false;
        bool entry_encountered = false;
        for (auto &ast_stmt: ast_stmt_vector) {
            bool is_pushed = false;
            int64_t label = stmt_label(ast_stmt);
            if (label != 0) {
                ASR::asr_t *l = ASR::make_GoToTarget_t(al, ast_stmt->base.loc, label,
                                    s2c(al, std::to_string(label)));
                // body.push_back(al, ASR::down_cast<ASR::stmt_t>(l));
                if (is_main_function && return_encountered && !entry_encountered) {
                    after_return_stmt_entry_function.push_back(ASRUtils::STMT(l));
                    is_pushed = true;
                } else if (is_main_function && entry_encountered && return_encountered) {
                    break;
                } else {
                    stmt_vector.push_back(ASRUtils::STMT(l));
                    is_pushed = true;
                }
                if (!is_main_function && !is_pushed) {
                    if (return_encountered && is_last) {
                        after_return_stmt_entry_function.push_back(ASRUtils::STMT(l));
                        is_pushed = true;
                    } else {
                        stmt_vector.push_back(ASRUtils::STMT(l));
                        is_pushed = true;
                    }
                }
            }
            if (ast_stmt->type == AST::decl_stmtType::Entry) {
                entry_encountered = true;
            }
            // Statements that the visitor adds before this one (temporaries,
            // an alternate-return call and its branches) must stay in front
            // of it in the same copy of the body, not before the dispatch.
            // A DATA statement or a statement-function definition is not
            // executed where it appears: the statements it adds (DATA
            // assignments, the association of a host dummy procedure) go to
            // `current_body`, the prologue before the dispatch, so that they
            // run for every entry point.
            bool is_specification_stmt =
                ast_stmt->type == AST::decl_stmtType::DataStmt
                || (ast_stmt->type == AST::decl_stmtType::Assignment
                    && is_statement_function(
                        *AST::down_cast<AST::Assignment_t>(ast_stmt)));
            Vec<ASR::stmt_t*> hoisted; hoisted.reserve(al, 1);
            {
                CurrentBodyScope body_scope(*this,
                    is_specification_stmt ? current_body : &hoisted,
                    current_body_scope);
                this->visit_decl_stmt(*ast_stmt);
            }
            if (tmp == nullptr && !this->tmp_vec.empty()) {
                std::vector<ASR::asr_t*> stmts;
                for (auto &s: hoisted) stmts.push_back(&s->base);
                this->tmp_vec.insert(this->tmp_vec.begin(), stmts.begin(), stmts.end());
            } else {
                for (auto &s: hoisted) {
                    if (is_main_function && return_encountered && !entry_encountered) {
                        after_return_stmt_entry_function.push_back(s);
                    } else if (!(is_main_function && entry_encountered && return_encountered)) {
                        stmt_vector.push_back(s);
                    }
                }
            }
            ASR::stmt_t* tmp_stmt = nullptr;
            if (tmp != nullptr) {
                tmp_stmt = ASRUtils::STMT(tmp);
                if (is_main_function && return_encountered && !entry_encountered) {
                    after_return_stmt_entry_function.push_back(tmp_stmt);
                    is_pushed = true;
                } else if (is_main_function && entry_encountered && return_encountered) {
                    break;
                } else {
                    stmt_vector.push_back(tmp_stmt);
                    is_pushed = true;
                }
                if (!is_main_function && !is_pushed) {
                    if (return_encountered && is_last) {
                        after_return_stmt_entry_function.push_back(tmp_stmt);
                    } else {
                        stmt_vector.push_back(tmp_stmt);
                    }
                }
                if (tmp_stmt->type == ASR::stmtType::Return) {
                    return_encountered = true;
                }
            } else if (!this->tmp_vec.empty()) {
                for(auto &x: this->tmp_vec) {
                    ASR::stmt_t* s = ASRUtils::STMT(x);
                    if (is_main_function && return_encountered && !entry_encountered) {
                        after_return_stmt_entry_function.push_back(s);
                    } else if (is_main_function && entry_encountered && return_encountered) {
                        break;
                    } else if (!is_main_function && return_encountered && is_last) {
                        after_return_stmt_entry_function.push_back(s);
                    } else {
                        stmt_vector.push_back(s);
                    }
                    if (s->type == ASR::stmtType::Return) {
                        return_encountered = true;
                    }
                }
                this->tmp_vec.clear();
            }
            tmp = nullptr;
        }
    }

    // A subprogram with ENTRY points is lowered into one master procedure whose
    // body holds several overlapping copies of the original body: one starting
    // at the main entry point and one starting at each ENTRY, plus synthetic
    // dispatch GoTo / GoToTarget pairs that jump to each copy.  Dispatch
    // labels must not collide with any user statement label in the procedure,
    // and a user statement label that lands in more than one copy would be
    // defined more than once while backends create one basic block per label
    // id.  First find the maximum label id already present in the procedure
    // body (including inside BLOCK and ASSOCIATE constructs), assign fresh
    // disjoint ids above that maximum to the ENTRY dispatch pairs, and then
    // keep each user label id in the first copy that defines it -- branches
    // from anywhere else still reach that copy -- while giving later copies
    // fresh ids so that each of them branches within itself.
    //
    // `copies` lists, in body order, the half-open ranges each copy occupies in
    // `stmts` and in `trailing_stmts`.
    void assign_and_renumber_entry_labels(
            Vec<ASR::stmt_t*> &prologue_stmts,
            std::vector<ASR::stmt_t*> &stmts,
            std::vector<ASR::stmt_t*> &trailing_stmts,
            const std::vector<ASR::GoTo_t*> &dispatch_gotos,
            const std::vector<ASR::GoToTarget_t*> &dispatch_targets,
            const std::vector<std::pair<std::pair<size_t, size_t>,
                                        std::pair<size_t, size_t>>> &copies) {
        LCOMPILERS_ASSERT(dispatch_gotos.size() == dispatch_targets.size());
        class LabelVisitor : public ASR::BaseWalkVisitor<LabelVisitor> {
            public:
            enum Mode { FindMax, CollectTargets, Rewrite };
            Allocator &al;
            Mode mode = FindMax;
            int64_t next_label = 0;
            std::set<int64_t> claimed;
            std::map<int64_t, int64_t> remap;

            LabelVisitor(Allocator &al_) : al(al_) {}

            void visit_GoToTarget(const ASR::GoToTarget_t &x) {
                ASR::GoToTarget_t *t = const_cast<ASR::GoToTarget_t*>(&x);
                if (mode == CollectTargets) {
                    if (!claimed.insert(t->m_id).second
                            && remap.find(t->m_id) == remap.end()) {
                        remap[t->m_id] = ++next_label;
                    }
                } else {
                    rewrite(t->m_id, t->m_name);
                }
            }

            void visit_GoTo(const ASR::GoTo_t &x) {
                ASR::GoTo_t *g = const_cast<ASR::GoTo_t*>(&x);
                if (mode != CollectTargets) {
                    rewrite(g->m_target_id, g->m_name);
                }
            }

            void visit_BlockCall(const ASR::BlockCall_t &x) {
                ASR::BlockCall_t *bc = const_cast<ASR::BlockCall_t*>(&x);
                if (bc->m_label != -1) {
                    if (mode == CollectTargets) {
                        if (!claimed.insert(bc->m_label).second
                                && remap.find(bc->m_label) == remap.end()) {
                            remap[bc->m_label] = ++next_label;
                        }
                    } else if (mode == FindMax) {
                        next_label = std::max(next_label, bc->m_label);
                    } else {
                        auto it = remap.find(bc->m_label);
                        if (it != remap.end()) {
                            bc->m_label = it->second;
                        }
                    }
                }
                ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(bc->m_m);
                for (size_t i = 0; i < block->n_body; i++) {
                    this->visit_stmt(*block->m_body[i]);
                }
            }

            void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
                ASR::AssociateBlock_t *block =
                    ASR::down_cast<ASR::AssociateBlock_t>(x.m_m);
                for (size_t i = 0; i < block->n_body; i++) {
                    this->visit_stmt(*block->m_body[i]);
                }
            }

            void visit_expr(const ASR::expr_t & /*x*/) {}
            void visit_ttype(const ASR::ttype_t & /*x*/) {}

            void rewrite(int64_t &id, char *&name) {
                if (mode == FindMax) {
                    next_label = std::max(next_label, id);
                    return;
                }
                auto it = remap.find(id);
                if (it != remap.end()) {
                    id = it->second;
                    name = s2c(al, std::to_string(it->second));
                }
            }
        };

        LabelVisitor v(al);
        for (size_t i = 0; i < prologue_stmts.size(); i++) {
            v.visit_stmt(*prologue_stmts[i]);
        }
        for (auto &s: stmts) v.visit_stmt(*s);
        for (auto &s: trailing_stmts) v.visit_stmt(*s);

        for (size_t i = 0; i < dispatch_gotos.size(); i++) {
            int64_t id = ++v.next_label;
            char *name = s2c(al, std::to_string(id));
            dispatch_gotos[i]->m_target_id = id;
            dispatch_gotos[i]->m_name = name;
            dispatch_targets[i]->m_id = id;
            dispatch_targets[i]->m_name = name;
            v.claimed.insert(id);
        }

        for (auto &copy: copies) {
            v.remap.clear();
            for (LabelVisitor::Mode mode: {LabelVisitor::CollectTargets,
                    LabelVisitor::Rewrite}) {
                if (mode == LabelVisitor::Rewrite && v.remap.empty()) break;
                v.mode = mode;
                for (size_t i = copy.first.first; i < copy.first.second; i++) {
                    v.visit_stmt(*stmts[i]);
                }
                for (size_t i = copy.second.first; i < copy.second.second; i++) {
                    v.visit_stmt(*trailing_stmts[i]);
                }
            }
        }
    }

    template <typename T>
    void populate_master_function(const T& x, const Location &loc, std::string master_function_name) {
        // populate master function
        std::string original_function_name = master_function_name.substr(0, master_function_name.find("_main__lcompilers"));
        ASR::symbol_t* master_function_sym = current_scope->resolve_symbol(master_function_name);
        ASR::Function_t* master_function = ASR::down_cast<ASR::Function_t>(master_function_sym);

        std::vector<ASR::stmt_t*> stmt_vector; std::vector<ASR::stmt_t*> after_return_stmt_entry_function;
        SetChar current_function_dependencies_copy = current_function_dependencies;
        current_function_dependencies.clear(al);

        // create if else statements for entry functions; dispatch label ids
        // are assigned after visiting all body copies so they never collide
        // with user statement labels.
        ASR::expr_t* left = nullptr;
        ASR::symbol_t* left_sym = master_function->m_symtab->resolve_symbol("entry__lcompilers");
        LCOMPILERS_ASSERT(left_sym != nullptr);
        left = ASRUtils::EXPR(ASR::make_Var_t(al, loc, left_sym));
        ASR::ttype_t *int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, compiler_options.po.default_integer_kind));
        ASR::ttype_t* logical_type = ASRUtils::TYPE(ASR::make_Logical_t(al, loc, compiler_options.po.default_integer_kind));
        size_t num_entry_functions = entry_functions[original_function_name].size();
        std::vector<ASR::GoTo_t*> dispatch_gotos;
        std::vector<ASR::GoToTarget_t*> dispatch_targets;
        dispatch_gotos.reserve(num_entry_functions + 1);
        dispatch_targets.reserve(num_entry_functions + 1);
        for(size_t i = 0; i < num_entry_functions + 1; i++) {
            ASR::stmt_t* if_stmt = nullptr;
            ASR::expr_t* right = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, i+1, int_type));
            ASR::expr_t* cmp = ASRUtils::EXPR(ASR::make_IntegerCompare_t(al, loc, left, ASR::cmpopType::Eq, right,
                                logical_type, nullptr));

            Vec<ASR::stmt_t*> if_body; if_body.reserve(al, 1);
            ASR::stmt_t* go_to_label = ASRUtils::STMT(ASR::make_GoTo_t(al, loc, 0, s2c(al, "")));
            dispatch_gotos.push_back(ASR::down_cast<ASR::GoTo_t>(go_to_label));
            if_body.push_back(al, go_to_label);

            if_stmt = ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr, cmp, if_body.p, if_body.size(), nullptr, 0));
            stmt_vector.push_back(if_stmt);
        }

        // handle subroutine
        ASR::stmt_t* go_to_target_stmt = ASRUtils::STMT(ASR::make_GoToTarget_t(al, loc, 0, s2c(al, "")));
        dispatch_targets.push_back(ASR::down_cast<ASR::GoToTarget_t>(go_to_target_stmt));
        stmt_vector.push_back(go_to_target_stmt);

        std::vector<AST::decl_stmt_t*> subroutine_stmt_vector;
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Statement)) continue;
            subroutine_stmt_vector.push_back(x.m_items[i]);
        }
        Vec<ASR::stmt_t*> master_function_body; master_function_body.reserve(al, stmt_vector.size());
        SymbolTable* old_scope = current_scope;
        current_scope = master_function->m_symtab;
        // The statements added to `current_body` form a prologue that runs
        // before the dispatch to the entry points.
        CurrentBodyScope body_scope(*this, &master_function_body, current_scope);
        record_procedure_references(current_scope, x.m_items, x.n_items);
        // The master function implements the procedure and its ENTRY points,
        // so its statements access their names like the procedure's own,
        // including the names that the procedure accesses for a declaration
        // that was left out, see `access_cell_procedure()`.
        std::set<std::string> &own_names =
            procedure_references[current_scope->counter];
        auto own = procedure_references.find(old_scope->counter);
        if (own != procedure_references.end()) {
            own_names.insert(own->second.begin(), own->second.end());
        }
        own_names.insert(original_function_name);
        for (auto &it: entry_functions[original_function_name]) {
            own_names.insert(it.first);
        }
        // Record where each copy of the body starts and ends, so that statement
        // labels repeated across copies can be told apart afterwards.
        std::vector<std::pair<std::pair<size_t, size_t>, std::pair<size_t, size_t>>> copies;
        // End each copy with a RETURN, so that it does not fall into the next copy.
        auto end_copy = [&]() {
            if (!ASR::is_a<ASR::Return_t>(*stmt_vector.back())) {
                stmt_vector.push_back(ASRUtils::STMT(ASR::make_Return_t(al, loc)));
            }
        };
        size_t stmt_start = stmt_vector.size();
        size_t trailing_start = after_return_stmt_entry_function.size();
        visit_stmts_helper(subroutine_stmt_vector, stmt_vector, after_return_stmt_entry_function, false, true);
        copies.push_back({{stmt_start, stmt_vector.size()},
            {trailing_start, after_return_stmt_entry_function.size()}});
        end_copy();

        // handle entry functions
        for (auto &it: entry_functions[original_function_name]) {
            go_to_target_stmt = ASRUtils::STMT(ASR::make_GoToTarget_t(al, loc, 0, s2c(al, "")));
            dispatch_targets.push_back(ASR::down_cast<ASR::GoToTarget_t>(go_to_target_stmt));
            stmt_vector.push_back(go_to_target_stmt);
            // check if it is last entry function
            bool is_last = it.first == entry_functions[original_function_name].rbegin()->first;
            stmt_start = stmt_vector.size();
            trailing_start = after_return_stmt_entry_function.size();
            visit_stmts_helper(it.second, stmt_vector, after_return_stmt_entry_function, is_last);
            copies.push_back({{stmt_start, stmt_vector.size()},
                {trailing_start, after_return_stmt_entry_function.size()}});
            end_copy();
        }
        // Every copy of the body has been visited, so all FORMAT statements of
        // the procedure are known.
        handle_format();
        assign_and_renumber_entry_labels(master_function_body, stmt_vector,
            after_return_stmt_entry_function, dispatch_gotos, dispatch_targets,
            copies);
        for (auto &it: stmt_vector) {
            master_function_body.push_back(al, it);
        }
        for (auto &it: after_return_stmt_entry_function) {
            master_function_body.push_back(al, it);
        }

        zero_alternate_return(master_function_body, loc);
        master_function->m_body = master_function_body.p;
        master_function->n_body = master_function_body.size();
        analyze_function_purity_local(*master_function);
        ElementalChecks::check_body(*master_function, diag, compiler_options);

        master_function->m_dependencies = current_function_dependencies.p;
        master_function->n_dependencies = current_function_dependencies.size();
        current_function_dependencies = current_function_dependencies_copy;

        current_scope = old_scope;
    }

    void visit_Procedure(const AST::Procedure_t &x) {
        ImplicitNoneExternalScope implicit_none_external_scope(*this,
            x.m_items, x.n_items, true);
        SubprogramSaveScope subprogram_save_scope(*this, x.m_items, x.n_items);
        SymbolTable* old_scope = current_scope;
        ASR::symbol_t* t = current_scope->get_symbol(to_lower(x.m_name));
        if (t == nullptr) {
            // The symbol table visitor skipped this program unit, see the
            // comment in `visit_SubmoduleModuleCommon()`.
            throw SemanticAbort();
        }
        starting_m_body = x.m_items;
        starting_n_body = x.n_items;
        collect_labels();

        ASR::Function_t* v = ASR::down_cast<ASR::Function_t>(t);
        current_scope = v->m_symtab;
        record_procedure_references(current_scope, x.m_items, x.n_items);
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            is_Function = true;
            if(x.m_items[i]->type == AST::decl_stmtType::Instantiate)
                visit_decl_stmt(*x.m_items[i]);
            is_Function = false;
        }

        Vec<ASR::stmt_t*> body;
        body.reserve(al, x.n_items);
        auto& scope_data_sub = data_structure[current_scope->counter];
        if (scope_data_sub.size()>0) {
            for(auto it: scope_data_sub) {
                body.push_back(al, it);
            }
        }
        scope_data_sub.clear();
        SetChar current_function_dependencies_copy = current_function_dependencies;
        current_function_dependencies.clear(al);
        bool old_deterministic = current_function_deterministic;
        bool old_side_effect_free = current_function_side_effect_free;
        current_function_deterministic = true;
        current_function_side_effect_free = true;
        transform_stmts(body, x.n_items, x.m_items);
        check_omp_regions_ended();
        handle_format();
        SetChar func_deps;
        func_deps.from_pointer_n_copy(al, v->m_dependencies, v->n_dependencies);
        for( auto& itr: current_function_dependencies ) {
            func_deps.push_back(al, s2c(al, itr));
        }
        current_function_dependencies = current_function_dependencies_copy;
        v->m_body = body.p;
        v->n_body = body.size();
        v->m_dependencies = func_deps.p;
        v->n_dependencies = func_deps.size();
        v->m_deterministic = current_function_deterministic;
        v->m_side_effect_free = current_function_side_effect_free;
        analyze_function_purity_local(*v);
        if (!current_function_deterministic) v->m_deterministic = false;
        if (!current_function_side_effect_free) v->m_side_effect_free = false;
        if (!is_template) {
            PureChecks::check_definition(*v, diag, compiler_options,
                implicit_call_procedures);
        }
        current_function_deterministic = old_deterministic;
        current_function_side_effect_free = old_side_effect_free;
        ElementalChecks::check_body(*v, diag, compiler_options);
        for (size_t i=0; i<x.n_contains; i++) {
            try {
                visit_program_unit(*x.m_contains[i]);
            } catch (const SemanticAbort &a) {
                if (!compiler_options.continue_compilation) {
                    throw a;
                }
            }
        }

        starting_m_body = nullptr;
        starting_n_body = 0;
        current_scope = old_scope;
        tmp = nullptr;
    }

    void visit_Subroutine(const AST::Subroutine_t &x) {
        ImplicitNoneExternalScope implicit_none_external_scope(*this,
            x.m_items, x.n_items, true);
        SubprogramSaveScope subprogram_save_scope(*this, x.m_items, x.n_items);
    // TODO: add SymbolTable::lookup_symbol(), which will automatically return
    // an error
    // TODO: add SymbolTable::get_symbol(), which will only check in Debug mode
        SymbolTable *old_scope = current_scope;
        ASR::symbol_t *t = current_scope->get_symbol(to_lower(x.m_name));
        if (t == nullptr) {
            // The symbol table visitor skipped this program unit, see the
            // comment in `visit_SubmoduleModuleCommon()`.
            throw SemanticAbort();
        }
        starting_m_body = x.m_items;
        starting_n_body = x.n_items;
        collect_labels();
        ASR::symbol_t *t_check = ASRUtils::symbol_get_past_external(t);
        if( t_check->type == ASR::symbolType::GenericProcedure ) {
            std::string subrout_name = to_lower(x.m_name) + "~genericprocedure";
            t = current_scope->get_symbol(subrout_name);
        }

        if (x.n_temp_args > 0) {
            t = ASRUtils::symbol_symtab(t)->get_symbol(to_lower(x.m_name));
        }

        ASR::Function_t *v = ASR::down_cast<ASR::Function_t>(t);
        current_scope = v->m_symtab;
        record_procedure_references(current_scope, x.m_items, x.n_items);
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            is_Function = true;
            if(x.m_items[i]->type == AST::decl_stmtType::Instantiate)
                visit_decl_stmt(*x.m_items[i]);
            is_Function = false;
        }
        std::string master_function_name = to_lower(v->m_name) + "_main__lcompilers";
        if (entry_functions.find(to_lower(v->m_name)) != entry_functions.end()
                && old_scope->get_symbol(master_function_name) != nullptr) {
            /*
                Subroutine is parent of entry function.
                For all template functions, create a subroutine call to master function and add it to the body
                of the subroutine.
            */
            int label = 1;
            add_subroutine_call(x.base.base.loc, v->m_name, v->m_name, label++);
            for (auto &it: entry_functions[v->m_name]) {
                add_subroutine_call(x.base.base.loc, it.first, v->m_name, label++);
            }
            // populate master function
            populate_master_function(x, x.base.base.loc, master_function_name);

            // Sync argument types from master function to entry functions
            sync_entry_function_arg_types(v->m_name, master_function_name);

            current_scope = old_scope;
            tmp = nullptr;
            return;
        }

        Vec<ASR::stmt_t*> body;
        SetChar current_function_dependencies_copy = current_function_dependencies;
        current_function_dependencies.clear(al);
        bool old_deterministic = current_function_deterministic;
        bool old_side_effect_free = current_function_side_effect_free;
        current_function_deterministic = true;
        current_function_side_effect_free = true;
        body.reserve(al, x.n_items);
        auto& scope_data_func = data_structure[current_scope->counter];
        if (scope_data_func.size()>0) {
            for(auto it: scope_data_func) {
                body.push_back(al, it);
            }
        }
        scope_data_func.clear();
        transform_stmts(body, x.n_items, x.m_items);
        check_omp_regions_ended();
        handle_format();
        SetChar func_deps;
        func_deps.from_pointer_n_copy(al, v->m_dependencies, v->n_dependencies);
        for( auto& itr: current_function_dependencies ) {
            func_deps.push_back(al, s2c(al, itr));
        }
        current_function_dependencies = current_function_dependencies_copy;
        zero_alternate_return(body, x.base.base.loc);
        v->m_body = body.p;
        v->n_body = body.size();
        v->m_dependencies = func_deps.p;
        v->n_dependencies = func_deps.size();
        v->m_deterministic = current_function_deterministic;
        v->m_side_effect_free = current_function_side_effect_free;
        analyze_function_purity_local(*v);
        if (!current_function_deterministic) v->m_deterministic = false;
        if (!current_function_side_effect_free) v->m_side_effect_free = false;
        if (!is_template) {
            PureChecks::check_definition(*v, diag, compiler_options,
                implicit_call_procedures);
        }
        current_function_deterministic = old_deterministic;
        current_function_side_effect_free = old_side_effect_free;

        replace_ArrayItem_in_SubroutineCall(al, compiler_options.legacy_array_sections, current_scope, compiler_options.po.default_integer_kind);
        ElementalChecks::check_body(*v, diag, compiler_options);

        for (size_t i=0; i<x.n_contains; i++) {
            try {
                visit_program_unit(*x.m_contains[i]);
            } catch (const SemanticAbort &a) {
                if (!compiler_options.continue_compilation) {
                    throw a;
                }
            }
        }

        ASRUtils::update_call_args(al, current_scope, compiler_options.implicit_interface);

        starting_m_body = nullptr;
        starting_n_body = 0;
        current_scope = old_scope;
        tmp = nullptr;
    }

    void visit_Function(const AST::Function_t &x) {
        ImplicitNoneExternalScope implicit_none_external_scope(*this,
            x.m_items, x.n_items, true);
        SubprogramSaveScope subprogram_save_scope(*this, x.m_items, x.n_items);
        starting_m_body = x.m_items;
        starting_n_body = x.n_items;
        collect_labels();
        SymbolTable *old_scope = current_scope;
        ASR::symbol_t *t = current_scope->get_symbol(to_lower(x.m_name));
        if (t == nullptr) {
            // The symbol table visitor skipped this program unit, see the
            // comment in `visit_SubmoduleModuleCommon()`.
            throw SemanticAbort();
        }
        ASR::symbol_t *t_check = ASRUtils::symbol_get_past_external(t);
        if( t_check->type == ASR::symbolType::GenericProcedure ) {
            t = current_scope->get_symbol(to_lower(x.m_name) + "~genericprocedure");
        }

        if (x.n_temp_args > 0) {
            t = ASRUtils::symbol_symtab(t)->get_symbol(to_lower(x.m_name));
        }

        ASR::Function_t *v = ASR::down_cast<ASR::Function_t>(t);
        current_scope = v->m_symtab;
        record_procedure_references(current_scope, x.m_items, x.n_items);
        std::string master_function_name = to_lower(v->m_name) + "_main__lcompilers";
        if (entry_functions.find(to_lower(v->m_name)) != entry_functions.end()
                && old_scope->get_symbol(master_function_name) != nullptr) {
            /*
                Subroutine is parent of entry function.
                For all template functions, create a subroutine call to master function and add it to the body
                of the subroutine.
            */
            int label = 1;
            add_subroutine_call(x.base.base.loc, v->m_name, v->m_name, label++);
            for (auto &it: entry_functions[v->m_name]) {
                add_subroutine_call(x.base.base.loc, it.first, v->m_name, label++);
            }
            // populate master function
            populate_master_function(x, x.base.base.loc, master_function_name);

            // Sync argument types from master function to entry functions
            sync_entry_function_arg_types(v->m_name, master_function_name);

            current_scope = old_scope;
            tmp = nullptr;
            return;
        }
        Vec<ASR::stmt_t*> body;
        body.reserve(al, x.n_items);
        auto& scope_data_func2 = data_structure[current_scope->counter];
        if (scope_data_func2.size()>0) {
            for(auto it: scope_data_func2) {
                body.push_back(al, it);
            }
        }
        scope_data_func2.clear();
        SetChar current_function_dependencies_copy = current_function_dependencies;
        current_function_dependencies.clear(al);
        bool old_deterministic = current_function_deterministic;
        bool old_side_effect_free = current_function_side_effect_free;
        current_function_deterministic = true;
        current_function_side_effect_free = true;
        transform_stmts(body, x.n_items, x.m_items);
        check_omp_regions_ended();
        handle_format();
        SetChar func_deps;
        func_deps.from_pointer_n_copy(al, v->m_dependencies, v->n_dependencies);
        for( auto& itr: current_function_dependencies ) {
            func_deps.push_back(al, s2c(al, itr));
        }
        current_function_dependencies = current_function_dependencies_copy;
        v->m_body = body.p;
        v->n_body = body.size();
        v->m_dependencies = func_deps.p;
        v->n_dependencies = func_deps.size();
        v->m_deterministic = current_function_deterministic;
        v->m_side_effect_free = current_function_side_effect_free;
        analyze_function_purity_local(*v);
        if (!current_function_deterministic) v->m_deterministic = false;
        if (!current_function_side_effect_free) v->m_side_effect_free = false;
        if (!is_template) {
            PureChecks::check_definition(*v, diag, compiler_options,
                implicit_call_procedures);
        }
        current_function_deterministic = old_deterministic;
        current_function_side_effect_free = old_side_effect_free;

        replace_ArrayItem_in_SubroutineCall(al, compiler_options.legacy_array_sections, current_scope, compiler_options.po.default_integer_kind);
        ElementalChecks::check_body(*v, diag, compiler_options);

        for (size_t i=0; i<x.n_contains; i++) {
            try {
                visit_program_unit(*x.m_contains[i]);
            } catch (const SemanticAbort &a) {
                if (!compiler_options.continue_compilation) {
                    throw a;
                }
            }
        }

        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            is_Function = true;
            if(x.m_items[i]->type == AST::decl_stmtType::Instantiate)
                visit_decl_stmt(*x.m_items[i]);
            is_Function = false;
        }

        ASRUtils::update_call_args(al, current_scope, compiler_options.implicit_interface);

        starting_m_body = nullptr;
        starting_n_body = 0;
        current_scope = old_scope;
        tmp = nullptr;
    }

    void visit_Assign(const AST::Assign_t &x) {
        std::string var_name = to_lower(std::string{x.m_variable});
        ASR::symbol_t *sym = resolve_symbol_in_enclosing_scopes(var_name);
        ASR::ttype_t *int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc, compiler_options.po.default_integer_kind));
        if (!sym) {
            labels.insert(var_name);
            Str a_var_name_f;
            a_var_name_f.from_str(al, var_name);
            SetChar variable_dependencies_vec;
            variable_dependencies_vec.reserve(al, 1);
            ASRUtils::collect_variable_dependencies(al, variable_dependencies_vec, int_type, nullptr, nullptr, var_name);
            ASR::asr_t* a_variable = ASRUtils::make_Variable_t_util(al, x.base.base.loc, current_scope, a_var_name_f.c_str(al),
                                                          variable_dependencies_vec.p, variable_dependencies_vec.size(),
                                                          ASR::intentType::Local, nullptr, nullptr,
                                                          ASR::storage_typeType::Default, int_type, nullptr,
                                                          ASR::abiType::Source, ASR::Public, ASR::presenceType::Optional, false);
            current_scope->add_symbol(var_name, ASR::down_cast<ASR::symbol_t>(a_variable));
            sym = ASR::down_cast<ASR::symbol_t>(a_variable);
        } else {
            // symbol found but we need to have consistent types
            if (!ASR::is_a<ASR::Variable_t>(*sym)) {
                diag.add(Diagnostic(
                        "Assign target needs to be a variable.",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
            }

            if (std::find(labels.begin(), labels.end(), var_name) == labels.end()) {
                labels.insert(var_name);
            }
            // ensure the precision is consistent
            auto v = ASR::down_cast<ASR::Variable_t>(sym);
            LCOMPILERS_ASSERT(ASR::is_a<ASR::Integer_t>(*v->m_type));
            v->m_type = ASRUtils::TYPE(ASR::make_Integer_t(al,
                v->m_type->base.loc, 4));
        }

        // ASSIGN XXX TO k -- XXX can only be integer for now.
        ASR::expr_t* target_var = ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc, sym));
        ASR::expr_t* tmp_expr = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, x.base.base.loc, x.m_assign_label, int_type));
        ASRUtils::make_ArrayBroadcast_t_util(al, x.base.base.loc, target_var, tmp_expr);
        tmp = (ASR::asr_t*)ASRUtils::STMT(ASRUtils::make_Assignment_t_util(al, x.base.base.loc, target_var, tmp_expr, nullptr, compiler_options.po.realloc_lhs_arrays, false));
    }

    /* Returns true if `x` is a statement function, false otherwise.
    Example of statement functions:
    integer :: A
    A(i,j) = i*j
    // implicit typing on
    A(i,j) = i*j
    Examples of non statement functions:
    integer :: A(3, 5)
    A(i,j) = i*j
    */
    bool is_statement_function( const AST::Assignment_t &x ) {
        if (AST::is_a<AST::FuncCallOrArray_t>(*x.m_target)) {
            // Look for the type of *x.m_target in symbol table, if it is an
            // intrinsic scalar type or nullptr then it is a statement function
            // unless it is being indexed as an array or substring
            AST::FuncCallOrArray_t *func_call_or_array = AST::down_cast<AST::FuncCallOrArray_t>(x.m_target);
            if (func_call_or_array->n_member > 0
                    || func_call_or_array->n_subargs > 0
                    || func_call_or_array->n_keywords > 0) {
                // This is part of a derived type, substring, or keyword call,
                // so it is not a statement function
                return false;
            }
            std::string var_name = func_call_or_array->m_func;
            var_name = to_lower(var_name);
            ASR::symbol_t *sym = resolve_symbol_in_enclosing_scopes(var_name);
            if (sym==nullptr) {
                if (compiler_options.implicit_typing) {
                    return true;
                } else {
                    return false;
                }
            } else {
                if (ASR::is_a<ASR::Variable_t>(*sym)) {
                    auto v = ASR::down_cast<ASR::Variable_t>(sym);
                    if (ASR::is_a<ASR::Integer_t>(*v->m_type) || ASR::is_a<ASR::Real_t>(*v->m_type) || ASR::is_a<ASR::Logical_t>(*v->m_type)
                        || ASR::is_a<ASR::Complex_t>(*v->m_type) || ASR::is_a<ASR::String_t>(*v->m_type)) {
                        if (ASRUtils::is_array(v->m_type)) {
                            return false;
                        } else {
                            bool no_array_sections = true;
                            bool constant_args = false;
                            for (size_t i = 0; i < func_call_or_array->n_args; i++) {
                                if (func_call_or_array->m_args[i].m_step != nullptr) {
                                    no_array_sections = false;
                                    break;
                                }
                                if ( func_call_or_array->m_args[i].m_end != nullptr &&
                                     AST::is_a<AST::Num_t>(*func_call_or_array->m_args[i].m_end) ) {
                                    constant_args = true;
                                    break;
                                }
                            }
                            if (constant_args) {
                                return false;
                            }
                            if (no_array_sections) {
                                return true;
                            } else {
                                return false;
                            }
                        }
                    } else {
                        return false;
                    }
                } else {
                    return false;
                }
            }
        } else {
            return false;
        }
    }

    void create_statement_function(const AST::Assignment_t &x) {
        std::string var_name = to_lower(AST::down_cast<AST::FuncCallOrArray_t>(x.m_target)->m_func);
        if (ASR::is_a<ASR::symbol_t>(*current_scope->asr_owner)) {
            ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(current_scope->asr_owner);
            if (ASR::is_a<ASR::Function_t>(*owner)
                    && var_name == to_lower(ASRUtils::symbol_name(owner))) {
                diag.add(Diagnostic(
                    "Statement function '" + var_name
                        + "' conflicts with function name",
                    Level::Error, Stage::Semantic, {
                        Label("", {x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
        }

        current_function_dependencies.clear(al);
        SymbolTable *parent_scope = current_scope;
        current_scope = al.make_new<SymbolTable>(parent_scope);

        if (compiler_options.implicit_typing && implicit_mapping.size() != 0) {
            implicit_dictionary = implicit_mapping[get_hash(parent_scope->asr_owner)];
        }

        //create a new function, and add it to the symbol table
        auto v = AST::down_cast<AST::FuncCallOrArray_t>(x.m_target);

        Vec<ASR::expr_t*> args;
        args.reserve(al, v->n_args);

        for (size_t i=0; i<v->n_args; i++) {
            visit_expr(*(v->m_args[i]).m_end);
            ASR::expr_t *end = ASRUtils::EXPR(tmp);
            ASR::Var_t* tmp_var;
            if (ASR::is_a<ASR::Var_t>(*end)) {
                tmp_var = ASR::down_cast<ASR::Var_t>(end);
            } else {
                diag.add(Diagnostic(
                    "Statement function can only contain variables as arguments.",
                    Level::Error, Stage::Semantic, {
                        Label("",{x.base.base.loc})
                    }));
                throw SemanticAbort();
            }

            ASR::Variable_t* variable = ASR::down_cast<ASR::Variable_t>(tmp_var->m_v);
            std::string arg_name = variable->m_name;
            arg_name = to_lower(arg_name);
            SetChar variable_dependencies_vec;
            variable_dependencies_vec.reserve(al, 1);
            ASRUtils::collect_variable_dependencies(al, variable_dependencies_vec, ASRUtils::expr_type(end), nullptr, nullptr, arg_name);
            ASR::asr_t *arg_var = ASRUtils::make_Variable_t_util(al, x.base.base.loc,
                current_scope, s2c(al, arg_name),
                variable_dependencies_vec.p, variable_dependencies_vec.size(),
                ASRUtils::intent_in, nullptr, nullptr,
                ASR::storage_typeType::Default, ASRUtils::expr_type(end), ASRUtils::get_struct_sym_from_struct_expr(end),
                ASR::abiType::Source, ASR::Public, ASR::presenceType::Required,
                false);
            if (compiler_options.implicit_typing) {
                current_scope->add_or_overwrite_symbol(arg_name, ASR::down_cast<ASR::symbol_t>(arg_var));
            } else {
                current_scope->add_symbol(arg_name, ASR::down_cast<ASR::symbol_t>(arg_var));
            }
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc,
                current_scope->get_symbol(arg_name))));
        }

        // extract the type of var_name from symbol table
        ASR::symbol_t *sym = resolve_symbol_in_enclosing_scopes(var_name);
        ASR::ttype_t *type = nullptr;

        if (sym==nullptr) {
            if (compiler_options.implicit_typing) {
                implicit_dictionary = implicit_mapping[get_hash(parent_scope->asr_owner)];
                type = implicit_dictionary[std::string(1, to_lower(var_name)[0])];
            } else {
                diag.add(Diagnostic(
                    "Statement function needs to be declared.",
                    Level::Error, Stage::Semantic, {
                        Label("",{x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
        } else {
            type = ASRUtils::symbol_type(sym);
        }

        // Assign where to_return
        std::string return_var_name = var_name + "_return_var_name";
        SetChar variable_dependencies_vec;
        variable_dependencies_vec.reserve(al, 1);
        ASRUtils::collect_variable_dependencies(al, variable_dependencies_vec, type, nullptr, nullptr, return_var_name);
        // Statement functions return intrinsic scalar types, so
        // m_type_declaration must be nullptr (not the variable being
        // replaced by this function).
        ASR::asr_t *return_var = ASRUtils::make_Variable_t_util(al, x.base.base.loc,
            current_scope, s2c(al, return_var_name),
            variable_dependencies_vec.p, variable_dependencies_vec.size(),
            ASRUtils::intent_return_var, nullptr, nullptr,
            ASR::storage_typeType::Default, type, nullptr,
            ASR::abiType::Source, ASR::Public, ASR::presenceType::Required,
            false);
        current_scope->add_symbol(return_var_name, ASR::down_cast<ASR::symbol_t>(return_var));
        ASR::expr_t* to_return = ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc,
            ASR::down_cast<ASR::symbol_t>(return_var)));

        tmp = ASRUtils::make_Function_t_util(
            al, x.base.base.loc,
            /* a_symtab */ current_scope,
            /* a_name */ s2c(al, var_name),
            /* m_dependency */ nullptr,
            /* n_dependency */ 0,
            /* a_args */ args.p,
            /* n_args */ args.size(),
            /* a_body */ nullptr,
            /* n_body */ 0,
            /* a_return_var */ to_return,
            ASR::abiType::Source, ASR::accessType::Public, ASR::deftypeType::Implementation,
            nullptr, false, true, false, false, false, nullptr, 0,
            false, false, true);
        ASR::symbol_t* fn_sym = ASR::down_cast<ASR::symbol_t>(tmp);
        parent_scope->add_or_overwrite_symbol(var_name, fn_sym);

        Vec<ASR::stmt_t*> body;
        body.reserve(al, 1);
        statement_function_parent_scope = parent_scope;
        statement_function_host_body = current_body;
        statement_function_host_body_scope = current_body_scope;
        {
            // The statements the expression needs run in the statement
            // function, before its result is assigned, not in the host.
            CurrentBodyScope body_scope(*this, &body, current_scope);
            this->visit_expr(*x.m_value);
        }
        statement_function_host_body = nullptr;
        statement_function_host_body_scope = nullptr;
        statement_function_parent_scope = nullptr;
        ASR::expr_t *value = ASRUtils::EXPR(tmp);
        ImplicitCastRules::set_converted_value(al, x.base.base.loc, &value,
                                        ASRUtils::expr_type(value),ASRUtils::expr_type(to_return), diag);
        if (!ASRUtils::check_equal_type(ASRUtils::expr_type(to_return),
                                    ASRUtils::expr_type(value), to_return, value)) {
            std::string ltype = ASRUtils::type_to_str_fortran_expr(ASRUtils::expr_type(to_return), to_return);
            std::string rtype = ASRUtils::type_to_str_fortran_expr(ASRUtils::expr_type(value), value);
            diag.semantic_error_label(
                "Type mismatch in statement function, the types must be compatible",
                {to_return->base.loc, value->base.loc},
                "type mismatch (" + ltype + " and " + rtype + ")"
            );
            throw SemanticAbort();
        }
        ASRUtils::make_ArrayBroadcast_t_util(al, x.base.base.loc, to_return, value);
        body.push_back(al, ASR::down_cast<ASR::stmt_t>(ASRUtils::make_Assignment_t_util(al, x.base.base.loc, to_return, value, nullptr, compiler_options.po.realloc_lhs_arrays, false)));

        ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(fn_sym);
        fn->m_body = body.p;
        fn->n_body = body.n;
        analyze_function_purity_local(*fn);
        fn->m_dependencies = current_function_dependencies.p;
        fn->n_dependencies = current_function_dependencies.n;
        current_function_dependencies.clear(al);
        current_scope = parent_scope;
    }

    /**
     * Checks compatibility between target and value arrays for assignment operations.
     *
     * This function verifies that the target and value arrays are compatible for assignment by ensuring
     * - they have the same rank and
     * - (if applicable) dimensions.
     * and throws a semantic error if otherwise
     */
    void check_ArrayAssignmentCompatibility(ASR::expr_t* target, ASR::expr_t* value, const AST::Assignment_t &x) {
        ASR::ttype_t *target_type = ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(target));
        ASR::ttype_t *value_type = ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(value));
        // we don't want to check by "check_equal_type" because we want to allow
        // real :: x(4); x = [1, 2, 3, 4] to be a valid assignment (as RHS is "integer array")
        // TODO: the only reason to not do this check for "reshape" is because
        // incorrect 'n_dims' and 'shape' returned for "reshape" currently
        if ( target_type != nullptr && value_type != nullptr && ASRUtils::is_array(target_type) && ASRUtils::is_array(value_type) ) {
            ASR::dimension_t* target_dims = nullptr;
            ASR::dimension_t* value_dims = nullptr;
            size_t target_rank = ASRUtils::extract_dimensions_from_ttype(target_type, target_dims);
            size_t value_rank = ASRUtils::extract_dimensions_from_ttype(value_type, value_dims);
            // ranks of LHS and RHS for an array assignment should
            // be same (including allocatable arrays)
            if (target_rank != value_rank) {
                diag.add(Diagnostic(
                    "Incompatible ranks " + std::to_string(target_rank) +
                   " and " + std::to_string(value_rank) + " in assignment",
                    Level::Error, Stage::Semantic, {
                        Label("",{x.base.base.loc})
                    }));
                throw SemanticAbort();
            } else if (ASRUtils::expr_type(target)->type == ASR::ttypeType::Array &&
                       target_dims->m_length != nullptr &&
                       !ASR::is_a<ASR::ArraySize_t>(*target_dims->m_length))
            {
                // if in any of the dimension, arrays have different size
                // raise an error
                bool is_array_concat = false;
                int64_t flat_size = 0;
                if( AST::is_a<AST::ArrayInitializer_t>(*x.m_value) &&
                    ASR::is_a<ASR::ArrayConstructor_t>(*value) ){
                    // The shape of the value is measured from the expression
                    // already built for this assignment: the elements of the
                    // array constructor are its arguments, in source order.
                    // Visiting the elements a second time would build that
                    // expression again, and an element which needs a statement
                    // of its own - the assignment of the temporary a structure
                    // constructor evaluates its parent component value into,
                    // for one - would have that statement run twice. An array
                    // constructor whose elements are all compile time
                    // constants is folded into a single constant whose type
                    // carries the flattened size already, and the check on the
                    // dimensions below covers that.
                    ASR::ArrayConstructor_t *value_constructor =
                        ASR::down_cast<ASR::ArrayConstructor_t>(value);
                    for(size_t i=0; i < value_constructor->n_args; i++){
                        ASR::expr_t *temp = value_constructor->m_args[i];
                        ASR::ttype_t* temp_type = ASRUtils::type_get_past_allocatable_pointer(
                            ASRUtils::expr_type(temp));
                        if( temp_type->type == ASR::ttypeType::Array ) {
                            int64_t arr_size = ASRUtils::get_fixed_size_of_array(temp_type);
                            if (ASR::is_a<ASR::ImpliedDoLoop_t>(*temp)) {
                                arr_size = compute_implied_do_element_count(
                                    ASR::down_cast<ASR::ImpliedDoLoop_t>(temp));
                            }
                            if (arr_size < 0) {
                                flat_size = -1;
                            } else if (flat_size >= 0) {
                                flat_size += arr_size;
                            }
                            is_array_concat = true;
                        } else {
                            if (flat_size >= 0) {
                                flat_size += 1;
                            }
                        }
                    }
                }
                if(!is_array_concat){
                    for (size_t i = 0; i < target_rank; i++) {
                        ASR::dimension_t dim_a = target_dims[i];
                        ASR::dimension_t dim_b = value_dims[i];
                        int64_t dim_a_int {-1};
                        int64_t dim_b_int {-1};
                        if (!dim_a.m_length) {
                            continue;
                        }
                        ASRUtils::extract_value(ASRUtils::expr_value(dim_a.m_length), dim_a_int);
                        if (dim_b.m_length) {
                            ASRUtils::extract_value(ASRUtils::expr_value(dim_b.m_length), dim_b_int);
                        } else if (ASR::is_a<ASR::ArraySection_t>(*value)) {
                            // Try to compute array section dimension size.
                            // A scalar subscript does not give the section a
                            // dimension, so dimension `i` of the section comes
                            // from its `i`-th subscript triplet or vector
                            // subscript, not from its `i`-th subscript.
                            ASR::ArraySection_t* arr_sec = ASR::down_cast<ASR::ArraySection_t>(value);
                            ASR::array_index_t* sec_arg = nullptr;
                            size_t sec_dim = 0;
                            for (size_t j = 0; j < arr_sec->n_args; j++) {
                                ASR::array_index_t &arg = arr_sec->m_args[j];
                                if (!arg.m_left && !arg.m_step && arg.m_right &&
                                        !ASRUtils::is_array(ASRUtils::expr_type(arg.m_right))) {
                                    continue;
                                }
                                if (sec_dim == i) {
                                    sec_arg = &arg;
                                    break;
                                }
                                sec_dim++;
                            }
                            if (sec_arg) {
                                ASR::expr_t* start = sec_arg->m_left;
                                ASR::expr_t* end = sec_arg->m_right;
                                ASR::expr_t* step = sec_arg->m_step;
                                if (start && end && step) {
                                    int64_t step_val = 0;
                                    if (ASRUtils::extract_value(ASRUtils::expr_value(step), step_val) && step_val != 0) {
                                        int64_t start_val = 0, end_val = 0;
                                        bool start_const = ASRUtils::extract_value(ASRUtils::expr_value(start), start_val);
                                        bool end_const = ASRUtils::extract_value(ASRUtils::expr_value(end), end_val);
                                        if (start_const && end_const) {
                                            // Both are constants: size = (end - start) / step + 1
                                            dim_b_int = (end_val - start_val) / step_val + 1;
                                        } else if ((ASR::is_a<ASR::Var_t>(*start) ||
                                                    ASR::is_a<ASR::IntegerConstant_t>(*start) ||
                                                    ASR::is_a<ASR::IntegerBinOp_t>(*start) ||
                                                    ASR::is_a<ASR::Cast_t>(*start)) &&
                                                   (ASR::is_a<ASR::Var_t>(*end) ||
                                                    ASR::is_a<ASR::IntegerConstant_t>(*end) ||
                                                    ASR::is_a<ASR::IntegerBinOp_t>(*end) ||
                                                    ASR::is_a<ASR::Cast_t>(*end)) &&
                                                   PassUtils::same_expression(start, end)) {
                                            // Same scalar index expression (e.g., x(i:i), x(i+1:i+1)):
                                            // the resulting section has extent 1.
                                            dim_b_int = 1;
                                        }
                                    }
                                }
                            }
                        }
                        if (dim_a_int > 0 && dim_b_int > 0 && dim_a_int != dim_b_int) {
                            diag.add(diag::Diagnostic(
                                "Different shape for array assignment on dimension "
                                + std::to_string(i + 1) + "(" + std::to_string(dim_a_int)
                                + " and " + std::to_string(dim_b_int) + ")",
                                diag::Level::Error, diag::Stage::Semantic, {
                                    diag::Label("", {x.base.base.loc})}));
                            throw SemanticAbort();
                        }
                    }
                } else {
                    //Case : C = [B, A] where B or A is Array
                    ASR::dimension_t dim_a = target_dims[0];
                    int64_t dim_a_int {-1};
                    ASRUtils::extract_value(ASRUtils::expr_value(dim_a.m_length), dim_a_int);
                    if (dim_a_int > 0 && flat_size > 0 && dim_a_int != flat_size) {
                        diag.add(Diagnostic(
                            "Different shape for array assignment on "
                            "dimension 1 (" + std::to_string(dim_a_int) + " and " +
                            std::to_string(flat_size) + ")",
                            Level::Error, Stage::Semantic, {
                                Label("",{x.base.base.loc})
                            }));
                        throw SemanticAbort();
                    }
                }
            }
        }
    }

    void visit_Assignment(const AST::Assignment_t &x) {
        visit_assignment(x);
    }

    void visit_assignment(const AST::Assignment_t &x, ASR::expr_t* previsited_value = nullptr) {
        if (is_statement_function(x)) {
            create_statement_function(x);
            tmp = nullptr;
            return;
        }
        if (AST::is_a<AST::ImpliedDoLoop_t>(*x.m_value) ||
                AST::is_a<AST::InferImpliedDoLoop_t>(*x.m_value)) {
            diag.add(Diagnostic(
                "Implied DO loop must be enclosed within array constructor "
                "brackets [...]; expected '[( ... )]' in assignment",
                Level::Error, Stage::Semantic, {
                    Label("", {x.m_value->base.loc})
                }));
            throw SemanticAbort();
        }
        if (compiler_options.infer_mode && AST::is_a<AST::Name_t>(*x.m_target)) {
            AST::Name_t* target_name = AST::down_cast<AST::Name_t>(x.m_target);
            std::string var_name = to_lower(target_name->m_id);
            if (current_scope->get_symbol(var_name) == nullptr) {
                if (!previsited_value) {
                    this->visit_expr(*x.m_value);
                    previsited_value = ASRUtils::EXPR(tmp);
                }
                infer_type_and_declare(target_name, x.m_value, previsited_value);
            }
        }
        SetChar current_function_dependencies_copy = current_function_dependencies;
        SetChar current_module_dependencies_copy = current_module_dependencies;
        // The loop of an assigned variable is forgotten while the target is
        // visited, which is not a read, and kept while the value is, which
        // may read it (`i = i + 1`)
        const char *assigned_name = AST::is_a<AST::Name_t>(*x.m_target)
            ? AST::down_cast<AST::Name_t>(x.m_target)->m_id : nullptr;
        const ASR::DoLoop_t *assigned_loop = assigned_name
            ? do_variable_assigned(assigned_name) : nullptr;
        assignment_target = x.m_target;
        this->visit_expr(*x.m_target);
        assignment_target = nullptr;
        ASR::expr_t *target = ASRUtils::EXPR(tmp);
        // A `where` assigns only the elements its mask selects, which the
        // lowering of a coindexed target cannot do yet.
        if (body_enclosing_where != nullptr && ASR::is_a<ASR::CoarrayRef_t>(*target)) {
            diag.add(Diagnostic(
                "assignment to a coindexed object in a `where` construct is not supported yet",
                Level::Error, Stage::Semantic, {Label("", {target->base.loc})}));
            throw SemanticAbort();
        }

        // Handle character array section with substring on LHS:
        if (ASR::is_a<ASR::ArrayConstructor_t>(*target)) {
            ASR::ArrayConstructor_t* ac = ASR::down_cast<ASR::ArrayConstructor_t>(target);
            if (ac->n_args == 1 && ASR::is_a<ASR::ImpliedDoLoop_t>(*ac->m_args[0])) {
                ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(ac->m_args[0]);
                if (idl->n_values == 1 && ASR::is_a<ASR::StringSection_t>(*idl->m_values[0])) {
                    ASR::expr_t* string_section_target = idl->m_values[0];

                    this->visit_expr(*x.m_value);
                    ASR::expr_t* value = ASRUtils::EXPR(tmp);
                    ASR::ttype_t* target_elem_type = ASRUtils::expr_type(string_section_target);
                    if (ASRUtils::is_array(ASRUtils::expr_type(value))) {
                        const Location& loc = x.base.base.loc;
                        ASRUtils::ASRBuilder b(al, loc);
                        ASR::ttype_t* val_elem_type = ASRUtils::duplicate_type(al,
                            ASRUtils::extract_type(ASRUtils::expr_type(value)));
                        if (ASR::is_a<ASR::String_t>(*val_elem_type)) {
                            ASR::String_t* st = ASR::down_cast<ASR::String_t>(val_elem_type);
                            if (st->m_len_kind == ASR::AssumedLength) {
                                val_elem_type = ASRUtils::TYPE(ASR::make_String_t(al, loc,
                                    st->m_kind, nullptr, ASR::DeferredLength, st->m_physical_type));
                            }
                        }
                        Vec<ASR::dimension_t> empty_dims;
                        empty_dims.reserve(al, 1);
                        ASR::dimension_t d;
                        d.loc = loc;
                        d.m_start = nullptr;
                        d.m_length = nullptr;
                        empty_dims.push_back(al, d);
                        ASR::ttype_t* tmp_arr_type = ASRUtils::TYPE(ASR::make_Allocatable_t(al, loc,
                            ASRUtils::TYPE(ASR::make_Array_t(al, loc, val_elem_type,
                                empty_dims.p, empty_dims.size(),
                                ASR::array_physical_typeType::DescriptorArray,
                                ASR::memory_spaceType::Global))));
                        std::string tmp_name = current_scope->get_unique_name("__libasr_str_sec_rhs");
                        ASR::expr_t* tmp_rhs = b.Variable(current_scope, tmp_name, tmp_arr_type,
                            ASR::intentType::Local);
                        current_body->push_back(al, ASRUtils::STMT(
                            ASRUtils::make_Assignment_t_util(al, loc, tmp_rhs, value,
                                nullptr, /*realloc_lhs=*/true, /*move_allocation=*/false)));
                        ASR::expr_t* offset = b.Sub(idl->m_var, idl->m_start);
                        if (idl->m_increment) {
                            int64_t step_val = 0;
                            if (!ASRUtils::extract_value(ASRUtils::expr_value(idl->m_increment), step_val) ||
                                    step_val != 1) {
                                offset = b.Div(offset, idl->m_increment);
                            }
                        }
                        int idx_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(offset));
                        ASR::expr_t* rhs_lb = b.ArrayLBound(tmp_rhs, 1, idx_kind);
                        ASR::expr_t* rhs_idx = b.Add(rhs_lb, offset);
                        Vec<ASR::array_index_t> idx_args;
                        idx_args.reserve(al, 1);
                        ASR::array_index_t ai;
                        ai.loc = loc;
                        ai.m_left = nullptr;
                        ai.m_right = rhs_idx;
                        ai.m_step = nullptr;
                        idx_args.push_back(al, ai);
                        value = ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(al, loc,
                            tmp_rhs, idx_args.p, idx_args.size(),
                            val_elem_type, ASR::arraystorageType::ColMajor, nullptr));
                    }
                    // Cast value to match element (scalar string) type if needed
                    ImplicitCastRules::set_converted_value(al, x.base.base.loc, &value,
                        ASRUtils::expr_type(value), target_elem_type, diag);

                    // Build the inner assignment: string_section_target = value
                    ASR::stmt_t* inner_assign = ASRUtils::STMT(
                        ASRUtils::make_Assignment_t_util(al, x.base.base.loc,
                            string_section_target, value, nullptr, false, false));

                    Vec<ASR::stmt_t*> body;
                    body.reserve(al, 1);
                    body.push_back(al, inner_assign);

                    // Build the DoLoop head
                    ASR::do_loop_head_t head;
                    head.loc = x.base.base.loc;
                    head.m_v = idl->m_var;
                    head.m_start = idl->m_start;
                    head.m_end = idl->m_end;
                    head.m_increment = idl->m_increment;

                    tmp = ASRUtils::make_DoLoop_t_util(al, x.base.base.loc, nullptr,
                        head, body.p, body.size(), nullptr, 0);
                    return;
                }
            }
        }
        if (ASRUtils::is_assumed_rank_array(ASRUtils::expr_type(target))) {
            std::string array_name = ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(target)->m_v);
            if (assumed_rank_arrays.find(array_name) == assumed_rank_arrays.end()) {
                diag.add(Diagnostic(
                    "Assumed-rank array '" + array_name + "' must be a dummy argument",
                    Level::Error, Stage::Semantic, {
                        Label("", {target->base.loc})
                    }
                ));
                throw SemanticAbort();
            } else {
                size_t rank = assumed_rank_arrays[array_name];
                ASR::ttype_t* target_type = ASRUtils::create_array_type_with_empty_dims(
                    al, rank, ASRUtils::extract_type(ASRUtils::expr_type(target)));
                ASR::expr_t* cast_expr = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(
                    al, target->base.loc, target, ASR::array_physical_typeType::AssumedRankArray, 
                    ASR::array_physical_typeType::DescriptorArray, target_type, nullptr));
                target = cast_expr;
            }
        }
        if (auto* v = ASRUtils::extract_ExternalSymbol_Variable(target)) {
            if (is_protected_in_current_scope(v)) {
                diag.add(Diagnostic(
                    "Variable " + std::string(v->m_name) + " is PROTECTED and cannot appear in LHS of assignment",
                    Level::Error, Stage::Semantic, {
                        Label("", {target->base.loc})
                    }
                ));
                throw SemanticAbort();
            }
        }
        // Handle Conversion from BOZ to Real Type for assign statements
        ASR::ttype_t* temp_current_variable_type_ = current_variable_type_;
        bool rhs_is_null_intrinsic = is_null_intrinsic_reference(x.m_value);
        if (AST::is_a<AST::BOZ_t>(*x.m_value)){
            //For assigning Scalar Variable
            if (ASR::is_a<ASR::Var_t>(*target)){
                ASR::Var_t* var = ASR::down_cast<ASR::Var_t>(target);
                ASR::symbol_t* sym = var->m_v;
                if (ASR::is_a<ASR::Variable_t>(*sym)){
                    ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
                    if (ASR::is_a<ASR::Real_t>(*v->m_type)){
                        current_variable_type_ = v->m_type;
                    }
                }
            }
            // For assigning Array Variable    
            else if (ASR::is_a<ASR::ArrayItem_t>(*target)) {
                ASR::ArrayItem_t *array_item = ASR::down_cast<ASR::ArrayItem_t>(target);
                if (ASR::is_a<ASR::Real_t>(*array_item->m_type)){
                    current_variable_type_ = array_item->m_type;
                }
            }
        }
        if (rhs_is_null_intrinsic) {
            current_variable_type_ = ASRUtils::expr_type(target);
        }
        if (assigned_loop) ended_do_loops.push_back({assigned_loop, current_body});
        if (previsited_value) {
            tmp = (ASR::asr_t*)previsited_value;
        } else {
            try {
                this->visit_expr(*x.m_value);
            } catch (const SemanticAbort &e) {
                if (!compiler_options.continue_compilation) throw e;
                // `tmp` may still hold a subexpression of the invalid value, so
                // skip the assignment, reporting only errors in its target.
                current_variable_type_ = temp_current_variable_type_;
                current_function_dependencies = current_function_dependencies_copy;
                current_module_dependencies = current_module_dependencies_copy;
                check_assignment_target(target, x.base.base.loc);
                throw e;
            }
        }
        current_variable_type_ = temp_current_variable_type_;
        if (assigned_loop) do_variable_assigned(assigned_name);
        if (tmp == nullptr) {
            current_function_dependencies = current_function_dependencies_copy;
            current_module_dependencies = current_module_dependencies_copy;
            throw SemanticAbort();
        }
        ASR::expr_t *value = ASRUtils::EXPR(tmp);
        if (rhs_is_null_intrinsic && !ASRUtils::is_pointer(ASRUtils::expr_type(target))) {
            diag.add(Diagnostic("null() cannot be assigned to an entity of type "
                + ASRUtils::type_to_str_fortran_expr(ASRUtils::expr_type(target), target)
                + ", which is not a pointer",
                Level::Error, Stage::Semantic, {
                    Label("", {x.m_value->base.loc})
                }));
            throw SemanticAbort();
        }
        if (ASRUtils::is_assumed_rank_array(ASRUtils::expr_type(value)) &&
                ASR::is_a<ASR::Var_t>(*value)) {
            std::string var_name = ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(value)->m_v);
            if (assumed_rank_arrays.find(var_name) != assumed_rank_arrays.end()) {
                size_t rank = assumed_rank_arrays[var_name];
                ASR::ttype_t* elem_type = ASRUtils::extract_type(ASRUtils::expr_type(value));
                // For rank 0, new_type is the scalar elem_type (create_array_type_with_empty_dims
                // returns elem_type directly when rank == 0); for rank >= 1 it is a DescriptorArray.
                ASR::ttype_t* new_type = ASRUtils::create_array_type_with_empty_dims(al, rank, elem_type);
                value = ASRUtils::EXPR(ASRUtils::make_ArrayPhysicalCast_t_util(al, value->base.loc,
                    value, ASR::array_physical_typeType::AssumedRankArray,
                    ASR::array_physical_typeType::DescriptorArray, new_type, nullptr));
            }
        }
        ASR::stmt_t *overloaded_stmt = nullptr;
        check_assignment_target(target, x.base.base.loc);
        if (ASR::is_a<ASR::Var_t>(*target)) {
            ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(target)->m_v;
            if (ASR::is_a<ASR::Function_t>(*sym)) {
                // Assigning to a function name (or ENTRY name inside a
                // FUNCTION) sets the return value.
                target = ASR::down_cast<ASR::Function_t>(sym)->m_return_var;
            }
        }
        if( ASRUtils::use_overloaded_assignment(target, value,
            current_scope, asr, al, x.base.base.loc, current_function_dependencies,
            current_module_dependencies,
            [&](const std::string &msg, const Location &loc) {
                diag.add(Diagnostic(
                    msg,
                    Level::Error, Stage::Semantic, {
                        Label("",{loc})
                    }));
                throw SemanticAbort();
                }) ) {
            overloaded_stmt = ASRUtils::STMT(asr);
        }
        // The value assigned to a complex part (`z%re = y`) is converted to
        // the real type of that part. A deferred type of a template has no
        // such conversion, so report the type mismatch instead.
        const Location complex_part_loc = target->base.loc;
        auto convert_to_complex_part = [&](ASR::expr_t *&y, ASR::ttype_t *real_type) {
            if (ASRUtils::is_type_parameter(*ASRUtils::expr_type(y))) {
                diag.semantic_error_label(
                    "Type mismatch in assignment, the types must be compatible",
                    {complex_part_loc, y->base.loc},
                    "type mismatch (" + ASRUtils::type_to_str_fortran_expr(real_type, nullptr)
                        + " and " + ASRUtils::type_to_str_fortran_expr(ASRUtils::expr_type(y), y) + ")"
                );
                throw SemanticAbort();
            }
            ImplicitCastRules::set_converted_value(al, x.base.base.loc, &y,
                ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(y)),
                real_type, diag);
        };
        if (ASR::is_a<ASR::Cast_t>(*target)) {
            ASR::Cast_t* cast = ASR::down_cast<ASR::Cast_t>(target);
            if (cast->m_kind == ASR::cast_kindType::ComplexToReal) {
                /*
                    Case: x%re = y
                    we do: x = cmplx(y, x%im)
                    i.e. target = x, value = cmplx(y, x%im)
                */
                target = cast->m_arg;
                ASR::expr_t* y = value;
                const Location& loc = x.base.base.loc;
                ASR::expr_t *val = target;

                ASR::ttype_t *real_type = ASRUtils::TYPE(ASR::make_Real_t(al, loc,
                    ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(val))));
                convert_to_complex_part(y, real_type);
                ASR::expr_t *im = ASRUtils::EXPR(ASR::make_ComplexIm_t(al, loc,
                    val, cast->m_type, nullptr));
                ASR::expr_t* cmplx = ASRUtils::EXPR(ASR::make_ComplexConstructor_t(
                    al, loc, y, im, ASRUtils::expr_type(target), nullptr));
                value = cmplx;
            }
        } else if ( ASR::is_a<ASR::ComplexRe_t>(*target) ||
                ASR::is_a<ASR::ComplexIm_t>(*target) ) {
            ASR::ttype_t *real_type = ASRUtils::TYPE(ASR::make_Real_t(al, x.base.base.loc,
                ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(target))));
            convert_to_complex_part(value, real_type);
        }

        ASR::ttype_t *target_type = ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(target));
        ASR::ttype_t *value_type = ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(value));
        // Shape conformance is a rule of intrinsic assignment only. A defined
        // assignment passes both sides as actual arguments, so the value may be
        // an array constructor assigned to a scalar, or an array of a different
        // rank or size than the target; the overload resolution above has
        // already matched it against the dummy arguments.
        if (overloaded_stmt == nullptr) {
            if (target->type == ASR::exprType::Var && !ASRUtils::is_array(target_type) &&
                value->type == ASR::exprType::ArrayConstant ) {
                diag.add(Diagnostic(
                    "ArrayInitalizer expressions can only be assigned array references",
                    Level::Error, Stage::Semantic, {
                        Label("",{x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
            if (ASRUtils::is_unlimited_polymorphic_to_specific_type(target_type, value_type)) {
                diag.semantic_error_label(
                    "Type mismatch in assignment, the types must be compatible",
                    {target->base.loc, value->base.loc},
                    "type mismatch (" + ASRUtils::type_to_str_fortran_expr(target_type, target)
                        + " and " + ASRUtils::type_to_str_fortran_expr(value_type, value) + ")"
                );
                throw SemanticAbort();
            }
            check_ArrayAssignmentCompatibility(target, value, x);
        }

        if( overloaded_stmt == nullptr ) {
            // An ArrayPhysicalCast target is the assumed-rank selector of
            // SELECT RANK viewed with the rank of its RANK block.
            bool lhs_supports_implicit_cast = (
                target->type == ASR::exprType::Var ||
                target->type == ASR::exprType::ArrayItem ||
                target->type == ASR::exprType::ArraySection ||
                target->type == ASR::exprType::StringSection ||
                target->type == ASR::exprType::ArrayPhysicalCast ||
                target->type == ASR::exprType::StructInstanceMember ||
                target->type == ASR::exprType::UnionInstanceMember ||
                (target->type == ASR::exprType::Cast &&
                 ASR::down_cast<ASR::Cast_t>(target)->m_kind == ASR::cast_kindType::ClassToIntrinsic) ||
                target->type == ASR::exprType::CoarrayRef
            );
            // A deferred type of a template has no implicit conversion to or
            // from any other type; the type check below reports the mismatch.
            if (lhs_supports_implicit_cast &&
                !ASRUtils::is_type_parameter(*target_type) &&
                !ASRUtils::is_type_parameter(*value_type) &&
                !ASRUtils::check_equal_type(target_type, value_type, target, value)) {
                if (value->type == ASR::exprType::ArrayConstant) {
                    ASR::ArrayConstant_t *ac = ASR::down_cast<ASR::ArrayConstant_t>(value);
                    int64_t size = ASRUtils::get_fixed_size_of_array(ac->m_type);
                    Vec<ASR::expr_t*> args; args.reserve(al, size);
                    for (size_t i = 0; i < (size_t) size; i++) {
                        ASR::expr_t* arg = ASRUtils::fetch_ArrayConstant_value(al, ac, i);
                        ImplicitCastRules::set_converted_value(al, x.base.base.loc, &arg,
                                                ASRUtils::expr_type(arg),
                                                ASRUtils::type_get_past_allocatable(target_type), diag);
                        if (!ASRUtils::check_equal_type(ASRUtils::expr_type(arg),
                                ASRUtils::type_get_past_array(target_type), arg, target)) {
                            std::string ltype = ASRUtils::type_to_str_fortran_expr(ASRUtils::expr_type(target), nullptr);
                            std::string rtype = ASRUtils::type_to_str_fortran_expr(ASRUtils::expr_type(value), nullptr);
                            diag.semantic_error_label(
                                "Type mismatch in assignment, the types must be compatible",
                                {target->base.loc, value->base.loc},
                                "type mismatch (" + ltype + " and " + rtype + ")"
                            );
                            throw SemanticAbort();
                        }
                        // ASRUtils::set_ArrayConstant_value(ac, arg, i);
                        args.push_back(al, arg);
                    }
                    ASR::expr_t* constructor = ASRUtils::EXPR(ASRUtils::make_ArrayConstructor_t_util(al, ac->base.base.loc,
                            args.p, args.n, ASRUtils::type_get_past_allocatable(ASRUtils::type_get_past_pointer(target_type)), ac->m_storage_format));
                    if (ASRUtils::expr_value(constructor) == nullptr) {
                        // The elements cannot be stored as the data of an
                        // ArrayConstant (real(10), complex(10)).
                        value = constructor;
                    } else {
                        ASR::ttype_t *source_type = ac->m_type;
                        ac = ASR::down_cast<ASR::ArrayConstant_t>(ASRUtils::expr_value(constructor));
                        // The folded array constructor is a rank-1 constant;
                        // the converted constant keeps the shape of `value`
                        ASR::dimension_t *source_dims = nullptr;
                        size_t source_rank = ASRUtils::extract_dimensions_from_ttype(
                            source_type, source_dims);
                        if (source_rank > 1) {
                            ASR::ttype_t *shaped_type = ASRUtils::TYPE(ASR::make_Array_t(al,
                                ac->base.base.loc, ASRUtils::extract_type(ac->m_type),
                                source_dims, source_rank,
                                ASRUtils::extract_physical_type(ac->m_type),
                                ASR::memory_spaceType::Global));
                            ac = ASR::down_cast<ASR::ArrayConstant_t>(ASRUtils::EXPR(
                                ASRUtils::make_ArrayConstant_t_util(al, ac->base.base.loc,
                                    ac->m_data, shaped_type, ac->m_storage_format)));
                        }
                        value = ASRUtils::EXPR((ASR::asr_t*) ac);
                        LCOMPILERS_ASSERT(ASRUtils::is_array(ac->m_type));
                        if( ASR::is_a<ASR::Array_t>(*ASRUtils::type_get_past_pointer(
                                ASRUtils::type_get_past_allocatable(ac->m_type))) ) {
                            ASR::ttype_t* element_type = ASRUtils::expr_type(
                                ASRUtils::fetch_ArrayConstant_value(al, ac, 0));
                            ac->m_type = ASRUtils::with_changed<ASR::Array_t>(al,
                                ac->m_type, [&](ASR::Array_t &a) {
                                    a.m_type = element_type;
                                });
                        }
                    }
                } else {
                    if (ASR::is_a<ASR::IntrinsicElementalFunction_t>(*value) &&
                          ASR::down_cast<ASR::IntrinsicElementalFunction_t>(value)->m_intrinsic_id == static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::Maskl) &&
                            ASRUtils::extract_kind_from_ttype_t(target_type) == 8) {
                        // Do return_type = kind(8)
                        ASR::ttype_t* int_64 = ASRUtils::TYPE(ASR::make_Integer_t(al, value->base.loc, 8));
                        ASR::IntrinsicElementalFunction_t* int_func = ASR::down_cast<ASR::IntrinsicElementalFunction_t>(value);
                        value = ASRUtils::EXPR(ASR::make_IntrinsicElementalFunction_t(al, value->base.loc, int_func->m_intrinsic_id,
                            int_func->m_args, int_func->n_args, int_func->m_overload_id, int_64, int_func->m_value));
                    } else {
                    if (ASR::is_a<ASR::ArrayReshape_t>(*value)) {
                        ASR::ArrayReshape_t* array_reshape = ASR::down_cast<ASR::ArrayReshape_t>(value);
                        if (ASR::is_a<ASR::ArrayConstructor_t>(*array_reshape->m_array) && ASR::is_a<ASR::ImpliedDoLoop_t>(**ASR::down_cast<ASR::ArrayConstructor_t>(array_reshape->m_array)->m_args)) {
                            ASR::Array_t* array_reshape_array_type = ASR::down_cast<ASR::Array_t>(array_reshape->m_type);
                            Vec<ASR::dimension_t> array_reshape_dims;
                            array_reshape_dims.reserve(al, array_reshape_array_type->n_dims);
                            for (size_t i=0;i<array_reshape_array_type->n_dims;i++) {
                                array_reshape_dims.push_back(al, array_reshape_array_type->m_dims[i]);
                            }
                            array_reshape->m_type = ASRUtils::duplicate_type(al, array_reshape->m_type, &array_reshape_dims, ASR::array_physical_typeType::DescriptorArray,true);
                        }
                    }
                    if (ASRUtils::is_logical(*value_type) && ASRUtils::is_integer(*target_type)) {
                        if (!compiler_options.logical_casting) {
                            diag.add(Diagnostic(
                                "Implicit casting from LOGICAL to INTEGER is not allowed by default. Use `--logical-casting` flag to enable it.",
                                Level::Error, Stage::Semantic, {
                                    Label("",{x.base.base.loc})
                                }));
                            throw SemanticAbort();
                        }
                    }
                    ImplicitCastRules::set_converted_value(al, x.base.base.loc, &value,
                                    ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(value)),target_type, diag);
                    }
                }
            }
            std::string ltype = ASRUtils::type_to_str_fortran_expr(ASRUtils::expr_type(target), target);
            std::string rtype = ASRUtils::type_to_str_fortran_expr(ASRUtils::expr_type(value), value);
            if (!ASRUtils::check_equal_type(ASRUtils::expr_type(target),
                                        ASRUtils::expr_type(value), target, value)) {
                if(value->type == ASR::exprType::ArrayConstant) {
                    ASR::ArrayConstant_t *ac = ASR::down_cast<ASR::ArrayConstant_t>(value);
                    for (size_t i = 0; i < (size_t) ASRUtils::get_fixed_size_of_array(ac->m_type); i++) {
                        ASR::expr_t* arr_const_val = ASRUtils::fetch_ArrayConstant_value(al, ac, i);
                        if(!ASRUtils::check_equal_type(ASRUtils::expr_type(arr_const_val), ASRUtils::expr_type(target), arr_const_val, target)) {
                            diag.semantic_error_label(
                                "Type mismatch in assignment, the types must be compatible",
                                {target->base.loc, value->base.loc},
                                "type mismatch (" + ltype + " and " + rtype + ")"
                            );
                            throw SemanticAbort();
                        }
                    }
                    LCOMPILERS_ASSERT(ASRUtils::is_array(ac->m_type));
                    if(!ASRUtils::check_equal_type(ac->m_type, ASRUtils::expr_type(target), value, target)) {
                        diag.semantic_error_label(
                            "Type mismatch in assignment, the types must be compatible",
                            {target->base.loc, value->base.loc},
                            "type mismatch (" + ltype + " and " + rtype + ")"
                        );
                        throw SemanticAbort();
                    }
                } else if(value->type == ASR::exprType::ArrayConstructor) {
                    ASR::ArrayConstructor_t *ac = ASR::down_cast<ASR::ArrayConstructor_t>(value);
                    for (size_t i = 0; i < ac->n_args; i++) {
                        if(!ASRUtils::check_equal_type(ASRUtils::expr_type(ac->m_args[i]), ASRUtils::expr_type(target), ac->m_args[i], target)) {
                            diag.semantic_error_label(
                                "Type mismatch in assignment, the types must be compatible",
                                {target->base.loc, value->base.loc},
                                "type mismatch (" + ltype + " and " + rtype + ")"
                            );
                            throw SemanticAbort();
                        }
                    }
                    LCOMPILERS_ASSERT(ASRUtils::is_array(ac->m_type));
                    if(!ASRUtils::check_equal_type(ac->m_type, ASRUtils::expr_type(target), value, target)) {
                        diag.semantic_error_label(
                            "Type mismatch in assignment, the types must be compatible",
                            {target->base.loc, value->base.loc},
                            "type mismatch (" + ltype + " and " + rtype + ")"
                        );
                        throw SemanticAbort();
                    }
                } else {
                        diag.semantic_error_label(
                            "Type mismatch in assignment, the types must be compatible",
                            {target->base.loc, value->base.loc},
                            "type mismatch (" + ltype + " and " + rtype + ")"
                        );
                        throw SemanticAbort();
                }
            }
            if (ASRUtils::is_class_type(ASRUtils::extract_type(target_type)) &&
                ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(value_type)) &&
                !ASRUtils::check_class_assignment_compatibility(target, value)) {
                std::string ltype_extracted = ASRUtils::type_to_str_fortran_expr(
                    ASRUtils::extract_type(ASRUtils::expr_type(target)), target);
                diag.semantic_error_label(
                    "Type mismatch in assignment, the types must be compatible",
                    {target->base.loc, value->base.loc},
                    "type mismatch (" + ltype_extracted + " and " + rtype + ")"
                );
                throw SemanticAbort();
            }
            if (ASRUtils::is_array(ASRUtils::expr_type(value)) &&
                !ASRUtils::is_array(ASRUtils::expr_type(target))) {
                    diag.semantic_error_label(
                        "Type mismatch in assignment, the types must be compatible",
                        {target->base.loc, value->base.loc},
                        "type mismatch (`" + ltype + "` and `" + rtype + "`)"
                    );
                    throw SemanticAbort();
            }

            // Check for strict type equality for non-polymorphic derived types
            if (ASRUtils::is_struct(*target_type) && !ASRUtils::is_class_type(target_type) && ASRUtils::is_struct(*value_type)) {
                ASR::symbol_t* target_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(target));
                ASR::symbol_t* value_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(value));
                bool same_struct = target_sym == value_sym ||
                    (target_sym && value_sym &&
                     ASR::is_a<ASR::Struct_t>(*target_sym) && ASR::is_a<ASR::Struct_t>(*value_sym) &&
                     ASRUtils::is_same_derived_type(
                         ASR::down_cast<ASR::Struct_t>(target_sym),
                         ASR::down_cast<ASR::Struct_t>(value_sym)));
                if (!same_struct) {
                    diag.semantic_error_label(
                        "Type mismatch in assignment, the types must be compatible",
                        {target->base.loc, value->base.loc},
                        "type mismatch (" + ltype + " and " + rtype + ")"
                    );
                    throw SemanticAbort();
                }
            }
            // A result that is finalized after the statement is returned into
            // a variable of its own and then assigned, which allocates the
            // target only if it is not allocated already: F2018 7.5.6.3 p1
            // finalizes the target only in that case, so it must not be
            // allocated beforehand.
            // An allocatable result is returned into the target, or into a
            // temporary that is then assigned, after deallocating it: the
            // target is not allocated beforehand either.
            bool result_assigned_from_own_variable =
                overloaded_stmt == nullptr &&
                ((!ASRUtils::is_class_type(
                    ASRUtils::type_get_past_allocatable_pointer(
                        ASRUtils::expr_type(target))) &&
                  ASRUtils::is_finalizable_function_reference(value)) ||
                 ASRUtils::is_allocatable(ASRUtils::expr_type(value)));
            if (!ASRUtils::is_array(ASRUtils::expr_type(target)) && ASRUtils::is_struct(*ASRUtils::expr_type(target)) && ASRUtils::is_allocatable(ASRUtils::expr_type(target)) && ASR::is_a<ASR::FunctionCall_t>(*value) && !result_assigned_from_own_variable) {
                // Allocate the target if the value is a function call returning an allocatable
                // array and the target is allocatable
                ASR::alloc_arg_t alloc_arg;
                alloc_arg.loc = x.base.base.loc;
                alloc_arg.m_a = target;
                alloc_arg.m_dims = nullptr;
                alloc_arg.n_dims = 0;
                alloc_arg.m_len_expr = nullptr;
                alloc_arg.m_sym_subclass = nullptr;
                alloc_arg.m_type = nullptr;
                alloc_arg.m_codims = nullptr;
                alloc_arg.n_codims = 0;
                Vec<ASR::alloc_arg_t> alloc_args;
                alloc_args.reserve(al, 1);
                alloc_args.push_back(al, alloc_arg);
                ASR::stmt_t* alloc_stmt = ASRUtils::STMT(ASR::make_Allocate_t(al, target->base.loc,
                                            alloc_args.p, alloc_args.n,
                                            nullptr, nullptr, nullptr));
                Vec<ASR::stmt_t*> if_body;
                if_body.reserve(al, 1);
                if_body.push_back(al, alloc_stmt);
                Vec<ASR::expr_t*> allocated_args;
                allocated_args.reserve(al, 1);
                allocated_args.push_back(al, target);
                ASR::expr_t* allocated_expr = ASRUtils::EXPR(ASR::make_IntrinsicImpureFunction_t(al, target->base.loc, static_cast<int64_t>(ASRUtils::IntrinsicImpureFunctions::Allocated), allocated_args.p, allocated_args.n, 0, ASRUtils::TYPE(ASR::make_Logical_t(al, target->base.loc, 4)), nullptr));
                ASR::expr_t* if_test_expr = ASRUtils::EXPR(ASR::make_LogicalNot_t(al, target->base.loc, allocated_expr, ASRUtils::TYPE(ASR::make_Logical_t(al, target->base.loc, 4)), nullptr));
                ASR::stmt_t* if_stmt = ASRUtils::STMT(ASR::make_If_t(al, target->base.loc, nullptr, if_test_expr, if_body.p, if_body.n, nullptr, 0));
                current_body->push_back(al, if_stmt);
            }
        }

        // Assigning a structure constructor to a scalar variable of derived
        // type is an intrinsic assignment, and an intrinsic assignment does
        // more than write the components: it finalizes the variable, and it
        // routes a component of derived type through that type's defined
        // assignment. Both act on the variable once the value exists, so the
        // constructor is evaluated into a temporary and the variable is
        // assigned from it. Written straight into the variable, as the
        // structure constructor is otherwise lowered, neither would happen.
        // An array or allocatable variable is already assigned from a
        // temporary, so only the scalar case is handled here.
        if( overloaded_stmt == nullptr &&
            ASR::is_a<ASR::StructConstructor_t>(*value) &&
            !ASRUtils::is_array(ASRUtils::expr_type(target)) &&
            !ASRUtils::is_allocatable(ASRUtils::expr_type(target)) &&
            ASRUtils::struct_assignment_is_more_than_a_copy(
                ASRUtils::get_struct_sym_from_struct_expr(target)) ) {
            ASR::expr_t* evaluated_value = evaluate_into_temporary(value);
            if( evaluated_value != nullptr ) {
                value = evaluated_value;
            }
        }

        ASRUtils::make_ArrayBroadcast_t_util(al, x.base.base.loc, target, value);
        value = ASRUtils::anchor_struct_constants(al, value, current_scope);

        tmp = ASRUtils::make_Assignment_t_util(al, x.base.base.loc, target, value,
                            overloaded_stmt, compiler_options.po.realloc_lhs_arrays, false);
    }

    ASR::asr_t* create_CFPointer(const AST::SubroutineCall_t& x) {
        Vec<ASR::expr_t*> args;
        std::vector<std::string> kwarg_names = {"cptr", "fptr", "shape"};
        handle_intrinsic_node_args<AST::SubroutineCall_t>(
            x, args, kwarg_names, 2, 3, std::string("c_f_ptr"));
        ASR::expr_t *cptr = args[0], *fptr = args[1], *shape = args[2];
        if( shape && ASR::is_a<ASR::ArrayConstant_t>(*shape) ) {
            ASR::ArrayConstant_t* shape_constant = ASR::down_cast<ASR::ArrayConstant_t>(shape);
            shape_constant->m_type = ASRUtils::with_changed<ASR::Array_t>(al,
                shape_constant->m_type, [](ASR::Array_t &a) {
                    a.m_physical_type = ASR::array_physical_typeType::PointerArray;
                });
        }
        ASR::ttype_t* fptr_type = ASRUtils::expr_type(fptr);
        bool is_fptr_array = ASRUtils::is_array(fptr_type);
        bool is_ptr = ASR::is_a<ASR::Pointer_t>(*fptr_type);
        if( !is_ptr ) {
            diag.add(Diagnostic(
                "fptr is not a pointer.",
                Level::Error, Stage::Semantic, {
                    Label("",{fptr->base.loc})
                }));
            throw SemanticAbort();
        }
        // F2023 18.2.3.3: FPTR shall not be polymorphic. The dynamic type of
        // the pointer target is not known at compile time, so the address of
        // the C object cannot be assigned to it.
        if( ASRUtils::is_polymorphic_entity(fptr) ) {
            diag.add(Diagnostic(
                "the fptr argument of c_f_pointer() shall not be polymorphic",
                Level::Error, Stage::Semantic, {
                    Label("",{fptr->base.loc})
                }));
            throw SemanticAbort();
        }
        if(!is_fptr_array && shape) {
            diag.add(diag::Diagnostic(
                                "shape argument specified in c_f_pointer "
                                "even though fptr is not an array.",
                                diag::Level::Error, diag::Stage::Semantic, {
                                    diag::Label("", {shape->base.loc})}));
            throw SemanticAbort();
        }
        if(is_fptr_array && !shape) {
            diag.add(Diagnostic(
                "shape argument not specified in c_f_pointer "
                "even though fptr is an array.",
                Level::Error, Stage::Semantic, {
                    Label("",{fptr->base.loc})
                }));
            throw SemanticAbort();
        }
        ASR::dimension_t* shape_dims;
        ASR::expr_t* lower_bounds = nullptr;
        if( shape ) {
            size_t shape_rank = ASRUtils::extract_dimensions_from_ttype(
                                ASRUtils::expr_type(shape),
                                shape_dims);
            if( shape_rank != 1 ) {
                diag.add(diag::Diagnostic(
                                "shape array passed to c_f_pointer "
                                "must be of rank 1 but given rank is " +
                                std::to_string(shape_rank),
                                diag::Level::Error, diag::Stage::Semantic, {
                                    diag::Label("", {shape->base.loc})}));
            throw SemanticAbort();
            }

            ASR::dimension_t* target_dims;
            size_t target_n_dims = ASRUtils::extract_dimensions_from_ttype(fptr_type, target_dims);
            if( target_n_dims > 0 ) {
                Vec<ASR::expr_t*> lbs;
                lbs.reserve(al, target_n_dims);
                bool success = true;
                for( size_t i = 0; i < target_n_dims; i++ ) {
                    if( target_dims->m_length == nullptr ) {
                        success = false;
                        break;
                    }
                    lbs.push_back(al, ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                        al, x.base.base.loc, 1, ASRUtils::TYPE(
                            ASR::make_Integer_t(al, x.base.base.loc, compiler_options.po.default_integer_kind)))));
                }
                if( success ) {
                    Vec<ASR::dimension_t> dims;
                    dims.reserve(al, 1);
                    ASR::dimension_t dim;  dim.m_length = nullptr; dim.m_start = nullptr;
                    dim.loc = x.base.base.loc;
                    dim.m_length = make_ConstantWithKind(make_IntegerConstant_t,
                        make_Integer_t, target_n_dims, compiler_options.po.default_integer_kind, dim.loc);
                    dim.m_start = make_ConstantWithKind(make_IntegerConstant_t,
                        make_Integer_t, 0, compiler_options.po.default_integer_kind, dim.loc);
                    dims.push_back(al, dim);
                    ASR::ttype_t* type = ASRUtils::make_Array_t_util(al, dim.loc,
                        ASRUtils::expr_type(lbs[0]), dims.p, dims.size(), ASR::abiType::Source,
                        false, ASR::array_physical_typeType::PointerArray, true);
                    lower_bounds = ASRUtils::EXPR(ASRUtils::make_ArrayConstructor_t_util(al,
                        x.base.base.loc, lbs.p, lbs.size(), type,
                        ASR::arraystorageType::RowMajor));
                }
            }
        }
        return ASR::make_CPtrToPointer_t(al, x.base.base.loc, cptr, fptr, shape, lower_bounds);
    }

    ASR::asr_t* create_CFProcPointer(const AST::SubroutineCall_t& x) {
        Vec<ASR::expr_t*> args;
        std::vector<std::string> kwarg_names = {"cptr", "fptr"};
        handle_intrinsic_node_args<AST::SubroutineCall_t>(x, args, kwarg_names, 2, 2, std::string("c_f_procpointer"));
        ASR::expr_t *cptr = args[0], *fptr = args[1];
        // Reusing CPtrToPointer for procedure pointers
        return ASR::make_CPtrToPointer_t(al, x.base.base.loc, cptr, fptr, nullptr, nullptr);
    }

    // Fortran 2023 (16.9.202) requires all integer arguments of system_clock
    // to have the same kind and at least the decimal exponent range of
    // default integer; earlier standards allow any integer kinds.
    void check_system_clock_f23_kinds(const Vec<ASR::expr_t*> &args) {
        const char* arg_names[] = {"count", "count_rate", "count_max"};
        bool has_error = false;
        int first_idx = -1;
        int first_kind = 0;
        for (int i = 0; i < (int) args.size() && i < 3; i++) {
            if (args[i] == nullptr || !ASRUtils::is_integer(*ASRUtils::expr_type(args[i]))) {
                continue;
            }
            int kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(args[i]));
            if (kind < compiler_options.po.default_integer_kind) {
                diag.add(Diagnostic(
                    "integer argument " + std::string(arg_names[i]) + " of system_clock "
                    "must have a decimal exponent range of at least that of default integer "
                    "in Fortran 2023: integer(" + std::to_string(kind) + ")",
                    Level::Error, Stage::Semantic, {
                        Label("", {args[i]->base.loc})
                    }));
                has_error = true;
            }
            if (first_idx == -1) {
                first_idx = i;
                first_kind = kind;
            } else if (kind != first_kind) {
                diag.add(Diagnostic(
                    "integer arguments of system_clock must have the same kind in Fortran 2023: "
                    + std::string(arg_names[first_idx]) + " is integer(" + std::to_string(first_kind)
                    + "), " + arg_names[i] + " is integer(" + std::to_string(kind) + ")",
                    Level::Error, Stage::Semantic, {
                        Label("", {args[i]->base.loc})
                    }));
                has_error = true;
            }
        }
        if (has_error && !compiler_options.continue_compilation) {
            throw SemanticAbort();
        }
    }

    ASR::asr_t* intrinsic_subroutine_as_node(const AST::SubroutineCall_t &x, std::string var_name) {
        if (is_intrinsic_registry_subroutine(var_name)) {
            if ( ASRUtils::IntrinsicImpureSubroutineRegistry::is_intrinsic_subroutine(var_name)) {
                if ((var_name == "atomic_define" || var_name == "atomic_ref")
                        && !compiler_options.po.coarray) {
                    diag.add(Diagnostic(
                        "`" + var_name + "` is only supported with --coarray=true",
                        Level::Error, Stage::Semantic, {
                            Label("", {x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                if (var_name == "tokenize") {
                    size_t total_args = x.n_args + x.n_keywords;
                    check_intrinsic_arg_count(x.base.base.loc, total_args, 3, 4, var_name);
                    bool has_form1_kw = false;
                    bool has_form2_kw = false;
                    for (size_t i = 0; i < x.n_keywords; i++) {
                        std::string kw = to_lower(x.m_keywords[i].m_arg);
                        if (kw == "tokens" || kw == "separator") {
                            has_form1_kw = true;
                        } else if (kw == "first" || kw == "last") {
                            has_form2_kw = true;
                        } else if (kw != "string" && kw != "set") {
                            diag.add(Diagnostic(
                                "unrecognized keyword argument '" + kw +
                                "' passed to 'tokenize' intrinsic",
                                Level::Error, Stage::Semantic, {
                                    Label("", {x.base.base.loc})
                                }));
                            throw SemanticAbort();
                        }
                    }
                    if (has_form1_kw && has_form2_kw) {
                        diag.add(Diagnostic(
                            "cannot mix 'tokens'/'separator' with 'first'/'last' "
                            "arguments in call to 'tokenize'",
                            Level::Error, Stage::Semantic, {
                                Label("", {x.base.base.loc})
                            }));
                        throw SemanticAbort();
                    }
                    Vec<ASR::expr_t*> form_args;
                    Vec<ASR::expr_t*> args;
                    args.reserve(al, 6);
                    for (size_t i = 0; i < 6; i++) args.push_back(al, nullptr);
                    if (has_form2_kw) {
                        std::vector<std::string> kw2 = {"string", "set", "first", "last"};
                        handle_intrinsic_node_args(x, form_args, kw2, 4, 4, var_name, true);
                        args.p[0] = form_args[0];
                        args.p[1] = form_args[1];
                        args.p[4] = form_args[2];
                        args.p[5] = form_args[3];
                    } else if (has_form1_kw || total_args == 3) {
                        std::vector<std::string> kw1 = {"string", "set", "tokens", "separator"};
                        handle_intrinsic_node_args(x, form_args, kw1, 3, 4, var_name, true);
                        args.p[0] = form_args[0];
                        args.p[1] = form_args[1];
                        args.p[2] = form_args[2];
                        args.p[3] = form_args[3];
                    } else {
                        // 4 arguments with no form-specific keywords: disambiguate by 3rd argument type.
                        std::vector<std::string> kw1 = {"string", "set", "tokens", "separator"};
                        handle_intrinsic_node_args(x, form_args, kw1, 4, 4, var_name, true);
                        args.p[0] = form_args[0];
                        args.p[1] = form_args[1];
                        if (ASRUtils::is_integer(*ASRUtils::expr_type(form_args[2]))) {
                            args.p[4] = form_args[2];
                            args.p[5] = form_args[3];
                        } else {
                            args.p[2] = form_args[2];
                            args.p[3] = form_args[3];
                        }
                    }
                    ASRUtils::create_intrinsic_subroutine create_func =
                        ASRUtils::IntrinsicImpureSubroutineRegistry::get_create_subroutine(var_name);
                    tmp = create_func(al, x.base.base.loc, args, diag);
                    if (tmp == nullptr) {
                        throw SemanticAbort();
                    }
                    return tmp;
                }
                IntrinsicSignature signature = get_intrinsic_signature(var_name);
                Vec<ASR::expr_t*> args;
                bool signature_matched = false;
                signature_matched = handle_intrinsic_node_args(
                    x, args, signature.kwarg_names,
                    signature.positional_args, signature.max_args,
                    var_name, true);

                if( !signature_matched ) {
                    diag.add(Diagnostic(
                        "No matching signature found for intrinsic " + var_name,
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                if( ASRUtils::IntrinsicImpureSubroutineRegistry::is_intrinsic_subroutine(var_name) ) {
                    fill_optional_kind_arg(var_name, args);
                    if (var_name == "system_clock" && compiler_options.std_f23_conformance) {
                        check_system_clock_f23_kinds(args);
                    }

                    ASRUtils::create_intrinsic_subroutine create_func =
                        ASRUtils::IntrinsicImpureSubroutineRegistry::get_create_subroutine(var_name);
                    tmp = create_func(al, x.base.base.loc, args, diag);
                    if (tmp == nullptr) {
                        // create_func has already reported a diagnostic; abort this
                        throw SemanticAbort();
                    }
                    if (var_name == "getcwd") {
                        warn_getcwd_extension(x.base.base.loc);
                    } else if (var_name == "chdir") {
                        warn_chdir_extension(x.base.base.loc);
                    } else if (var_name == "rename") {
                        warn_rename_extension(x.base.base.loc);
                    } else if (var_name == "etime") {
                        warn_etime_extension(x.base.base.loc);
                    } else if (var_name == "getlog") {
                        warn_getlog_extension(x.base.base.loc);
                    } else if (var_name == "itime") {
                        warn_itime_extension(x.base.base.loc);
                    } else if (var_name == "fdate") {
                        warn_fdate_extension(x.base.base.loc);
                    } else if (var_name == "hostnm") {
                        warn_hostnm_extension(x.base.base.loc);
                    } else if (var_name == "getenv") {
                        warn_getenv_extension(x.base.base.loc);
                    }
                    return tmp;
                }
            }
        } else if (startswith(var_name, "_lfortran_")) {
            // LFortran specific intrinsics
            
            IntrinsicSignature signature = get_intrinsic_signature(var_name);
            Vec<ASR::expr_t*> args;
            bool signature_matched = false;
            signature_matched = handle_intrinsic_node_args(
                x, args, signature.kwarg_names,
                signature.positional_args, signature.max_args,
                var_name, true);

            if( !signature_matched ) {
                diag.add(Diagnostic(
                    "No matching signature found for intrinsic " + var_name,
                    Level::Error, Stage::Semantic, {
                        Label("",{x.base.base.loc})
                    }));
                throw SemanticAbort();
            }

            if (var_name == "_lfortran_list_append") {
                if (!ASR::is_a<ASR::List_t>(*ASRUtils::expr_type(args[0]))) {
                    diag.add(Diagnostic(
                        "First argument of " + var_name + " must be of list type",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }

                ASR::List_t *list_type = ASR::down_cast<ASR::List_t>(ASRUtils::expr_type(args[0]));
                ASR::ttype_t *arg_type = ASRUtils::expr_type(args[1]);
                ASR::ttype_t *contained_type = ASRUtils::get_contained_type((ASR::ttype_t *)list_type);
                if (!ASRUtils::check_equal_type(contained_type, arg_type, nullptr, nullptr)) {
                    std::string contained_type_str = ASRUtils::type_to_str_fortran_expr(contained_type, nullptr);
                    std::string arg_type_str = ASRUtils::type_to_str_fortran_expr(arg_type, nullptr);
                    diag.add(Diagnostic(
                        "Type mismatch in " + var_name + ", the types must be compatible",
                        Level::Error, Stage::Semantic, {
                            Label("Types mismatch (found '" + 
                        arg_type_str + "', expected '" + contained_type_str +  "')",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }

                return ASR::make_ListAppend_t(al, x.base.base.loc, args[0], args[1]);

            } else if (var_name == "_lfortran_list_insert") {
                if (!ASR::is_a<ASR::List_t>(*ASRUtils::expr_type(args[0]))) {
                    diag.add(Diagnostic(
                        "First argument of " + var_name + " must be of list type",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                
                ASR::ttype_t *contained_type = ASRUtils::get_contained_type(ASRUtils::expr_type(args[0]));

                if (!ASRUtils::check_equal_type(contained_type, ASRUtils::expr_type(args[2]), nullptr, nullptr)) {
                    std::string contained_type_str = ASRUtils::type_to_str_fortran_expr(contained_type, nullptr);
                    std::string arg_type_str = ASRUtils::type_to_str_fortran_expr(ASRUtils::expr_type(args[2]), nullptr);
                    diag.add(Diagnostic(
                        "Type mismatch in " + var_name + ", the types must be compatible",
                        Level::Error, Stage::Semantic, {
                            Label("Types mismatch (found '" + 
                        arg_type_str + "', expected '" + contained_type_str +  "')",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                
                if (!ASR::is_a<ASR::Integer_t>(*ASRUtils::expr_type(args[1]))) {
                    std::string arg_type_str = ASRUtils::type_to_str_fortran_expr(ASRUtils::expr_type(args[1]), nullptr);
                    diag.add(Diagnostic("Index of a list must be an integer not '" + arg_type_str + "'",
                                    Level::Error, Stage::Semantic, {Label("", {x.base.base.loc})}));
                    throw SemanticAbort();
                } 

                return ASR::make_ListInsert_t(al, x.base.base.loc, args[0], args[1], args[2]);
            } else if (var_name == "_lfortran_list_remove") {
                if (!ASR::is_a<ASR::List_t>(*ASRUtils::expr_type(args[0]))) {
                    diag.add(Diagnostic(
                        "First argument of " + var_name + " must be of list type",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                
                ASR::ttype_t *contained_type = ASRUtils::get_contained_type(ASRUtils::expr_type(args[0]));

                if (!ASRUtils::check_equal_type(contained_type, ASRUtils::expr_type(args[1]), nullptr, nullptr)) {
                    std::string contained_type_str = ASRUtils::type_to_str_fortran_expr(contained_type, nullptr);
                    std::string arg_type_str = ASRUtils::type_to_str_fortran_expr(ASRUtils::expr_type(args[2]), nullptr);
                    diag.add(Diagnostic(
                        "Type mismatch in " + var_name + ", the types must be compatible",
                        Level::Error, Stage::Semantic, {
                            Label("Types mismatch (found '" + 
                        arg_type_str + "', expected '" + contained_type_str +  "')",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }

                return ASR::make_ListRemove_t(al, x.base.base.loc, args[0], args[1]);
            } else if (var_name == "_lfortran_list_reverse") {
                if (!ASR::is_a<ASR::List_t>(*ASRUtils::expr_type(args[0]))) {
                    diag.add(Diagnostic(
                        "First argument of " + var_name + " must be of list type",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }

                ASRUtils::create_intrinsic_function create_function =
                    ASRUtils::IntrinsicElementalFunctionRegistry::get_create_function("list.reverse");
                return create_function(al, x.base.base.loc, args, diag);
            } else if (var_name == "_lfortran_set_add") {
                if (!ASR::is_a<ASR::Set_t>(*ASRUtils::expr_type(args[0]))) {
                    diag.add(Diagnostic(
                        "First argument of " + var_name + " must be of set type",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }

                ASR::Set_t *set_type = ASR::down_cast<ASR::Set_t>(ASRUtils::expr_type(args[0]));
                ASR::ttype_t *arg_type = ASRUtils::expr_type(args[1]);
                ASR::ttype_t *contained_type = ASRUtils::get_contained_type((ASR::ttype_t *)set_type);
                if (!ASRUtils::check_equal_type(contained_type, arg_type, nullptr, nullptr)) {
                    std::string contained_type_str = ASRUtils::type_to_str_fortran_expr(contained_type, nullptr);
                    std::string arg_type_str = ASRUtils::type_to_str_fortran_expr(arg_type, nullptr);
                    diag.add(Diagnostic(
                        "Type mismatch in " + var_name + ", the types must be compatible",
                        Level::Error, Stage::Semantic, {
                            Label("Types mismatch (found '" + 
                        arg_type_str + "', expected '" + contained_type_str +  "')",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }

                ASRUtils::create_intrinsic_function create_function =
                    ASRUtils::IntrinsicElementalFunctionRegistry::get_create_function("set.add");
                return create_function(al, x.base.base.loc, args, diag);
            } else if (var_name == "_lfortran_set_item") {
                if (ASR::is_a<ASR::List_t>(*ASRUtils::expr_type(args[0]))) {
                    ASR::List_t *list_type = ASR::down_cast<ASR::List_t>(ASRUtils::expr_type(args[0]));
                    ASR::ttype_t *index_type = ASRUtils::expr_type(args[1]);
                    ASR::ttype_t *arg_type = ASRUtils::expr_type(args[2]);
                    ASR::ttype_t *contained_type = ASRUtils::get_contained_type((ASR::ttype_t *)list_type);

                    if (!ASRUtils::check_equal_type(contained_type, arg_type, nullptr, nullptr)) {
                        std::string contained_type_str = ASRUtils::type_to_str_fortran_expr(contained_type, nullptr);
                        std::string arg_type_str = ASRUtils::type_to_str_fortran_expr(arg_type, nullptr);
                        diag.add(Diagnostic(
                            "Type mismatch in " + var_name + ", the types must be compatible",
                            Level::Error, Stage::Semantic, {
                                Label("Types mismatch (found '" + 
                            arg_type_str + "', expected '" + contained_type_str +  "')",{x.base.base.loc})
                            }));
                        throw SemanticAbort();
                    }

                    if (!ASR::is_a<ASR::Integer_t>(*index_type)) {
                        std::string index_type_str = ASRUtils::type_to_str_fortran_expr(index_type, nullptr);
                        diag.add(Diagnostic("Index of a list must be an integer not '" + index_type_str + "'",
                                    Level::Error, Stage::Semantic, {Label("", {x.base.base.loc})}));
                        throw SemanticAbort();
                    }

                    return ASRUtils::make_Assignment_t_util(al, x.base.base.loc, 
                                        ASRUtils::EXPR(ASR::make_ListItem_t(al, x.base.base.loc, args[0], args[1],
                                                             contained_type, nullptr)), 
                                                            args[2], nullptr, false, false);
                } else if (ASR::is_a<ASR::Dict_t>(*ASRUtils::expr_type(args[0]))) {
                    ASR::Dict_t *dict_type = ASR::down_cast<ASR::Dict_t>(ASRUtils::expr_type(args[0]));
                    ASR::ttype_t *key_type = ASRUtils::expr_type(args[1]);
                    ASR::ttype_t *value_type = ASRUtils::expr_type(args[2]);

                    ASR::ttype_t *dict_key_type = dict_type->m_key_type;
                    ASR::ttype_t *dict_value_type = dict_type->m_value_type;
                    if (!ASRUtils::check_equal_type(dict_key_type, key_type, nullptr, nullptr)) {
                        std::string contained_type_str = ASRUtils::type_to_str_fortran_expr(dict_key_type, nullptr);
                        std::string arg_type_str = ASRUtils::type_to_str_fortran_expr(key_type, nullptr);
                        diag.add(Diagnostic(
                            "Type mismatch in " + var_name + ", the key types must be compatible",
                            Level::Error, Stage::Semantic, {
                                Label("Types mismatch (found '" + 
                            arg_type_str + "', expected '" + contained_type_str +  "')",{x.base.base.loc})
                            }));
                        throw SemanticAbort();
                    }

                    if (!ASRUtils::check_equal_type(dict_value_type, value_type, nullptr, nullptr)) {
                        std::string contained_type_str = ASRUtils::type_to_str_fortran_expr(dict_value_type, nullptr);
                        std::string arg_type_str = ASRUtils::type_to_str_fortran_expr(value_type, nullptr);
                        diag.add(Diagnostic(
                            "Type mismatch in " + var_name + ", the value types must be compatible",
                            Level::Error, Stage::Semantic, {
                                Label("Types mismatch (found '" + 
                            arg_type_str + "', expected '" + contained_type_str +  "')",{x.base.base.loc})
                            }));
                        throw SemanticAbort();
                    }

                    return ASR::make_DictInsert_t(al, x.base.base.loc, args[0], args[1], args[2]);
                } else {
                    std::string type_string = ASRUtils::type_to_str_fortran_expr(ASRUtils::expr_type(args[0]), nullptr);
                    diag.add(Diagnostic(
                        "First argument of type '"  + type_string + "' has not been implemented for " + var_name + " yet",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                return nullptr;
            } else if (var_name == "_lfortran_clear") {
                if (ASR::is_a<ASR::List_t>(*ASRUtils::expr_type(args[0]))) {
                    return ASR::make_ListClear_t(al, x.base.base.loc, args[0]);
                } /*else if (ASR::is_a<ASR::Dict_t>(*ASRUtils::expr_type(args[0]))) {
                    return ASR::make_DictClear_t(al, x.base.base.loc, args[0]);
                } else if (ASR::is_a<ASR::Set_t>(*ASRUtils::expr_type(args[0]))) { TODO: Set, Dict Clear is not implemented
                    return ASR::make_SetClear_t(al, x.base.base.loc, args[0]);
                } */ 
                else {
                    std::string type_string = ASRUtils::type_to_str_fortran_expr(ASRUtils::expr_type(args[0]), nullptr);
                    diag.add(Diagnostic(
                        "First argument of type '"  + type_string + "' has not been implemented for " + var_name + " yet",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                return nullptr;
            }
        }
        return nullptr;
    }

    /*
        Function to convert 'FLUSH' subroutine call to 'FLUSH' ASR node
    */
    void flush_subroutine_to_flush_statement(const AST::SubroutineCall_t &x) {
        LCOMPILERS_ASSERT(to_lower(x.m_name) == "flush")

        // for FLUSH subroutine call, the only argument 'unit' is optional
        ASR::expr_t* unit_flush = nullptr;
        if (x.n_args == 1 && x.n_keywords == 0) {
            visit_expr(*x.m_args[0].m_end);
            unit_flush = ASRUtils::EXPR(tmp);
        } else if (x.n_args == 0 && x.n_keywords == 1) {
            visit_expr(*x.m_keywords[0].m_value);
            unit_flush = ASRUtils::EXPR(tmp);
        } else if (x.n_args == 0 && x.n_keywords == 0) {
            // when 'FLUSH' intrinsic is called with no argument,
            // then all open units need to be 'FLUSH'ed
            ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc, 4));
            ASR::expr_t* one = ASRUtils::EXPR(
                ASR::make_IntegerConstant_t(
                    al, x.base.base.loc, 1, int_type
                )
            );
            ASR::expr_t* minus_one = ASRUtils::EXPR(
                ASR::make_IntegerConstant_t(
                    al, x.base.base.loc, -1, int_type
                )
            );
            // we assign an integer -1 unit to that
            unit_flush = ASRUtils::EXPR(
                ASR::make_IntegerUnaryMinus_t(
                    al, x.base.base.loc, one, int_type, minus_one
                )
            );
        } else {
            diag.add(Diagnostic(
                "Expected 0 or 1 arguments, got " + std::to_string(x.n_args + x.n_keywords) +
                " arguments instead.",
                Level::Error, Stage::Semantic, {
                    Label("",{x.base.base.loc})
                })
            );
            throw SemanticAbort();
        }
        // Unlike the `FLUSH` statement, the subroutine ignores a unit that is
        // not connected.
        tmp = ASR::make_Flush_t(
            al, x.base.base.loc, 0, unit_flush, nullptr,
            nullptr, nullptr, true
        );
        // encourage users to use `FLUSH` statement instead,
        // as 'FLUSH' subroutine call isn't in Fortran standard
        diag.semantic_warning_label(
            "The 'flush' intrinsic function is an LFortran extension",
            {x.base.base.loc},
            "help: use the 'flush' statement instead"
        );
    }

    /*
        visit passed args, and visit kwargs and sets "nopass" only for GenericProcedure
    */
    void process_call_args_and_kwargs(
        const AST::SubroutineCall_t &x,
        Vec<ASR::call_arg_t>& args,
        ASR::symbol_t*& original_sym,
        diag::Diagnostics& diag,
        ASR::expr_t* v_expr,
        Allocator& al,
        bool& nopass
    ) {
        visit_expr_list(x.m_args, x.n_args, args, original_sym, x.n_member > 0);
        ASR::symbol_t* f2 = ASRUtils::symbol_get_past_external(original_sym);

        // we handle kwargs here
        if (x.n_keywords > 0) {
            ASR::symbol_t* kw_sym = f2;
            bool is_nopass = false;
            if (ASR::is_a<ASR::Variable_t>(*f2)) {
                ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(f2);
                [[maybe_unused]] ASR::ttype_t* v_type = ASRUtils::type_get_past_pointer(v->m_type);
                LCOMPILERS_ASSERT(ASR::is_a<ASR::FunctionType_t>(*v_type));
                f2 = ASRUtils::symbol_get_past_external(v->m_type_declaration);
                is_nopass = (v->m_pass_attr == ASR::pass_attrType::NoPass ||
                             v->m_pass_attr == ASR::pass_attrType::NotMethod);
            }
            if (ASR::is_a<ASR::Function_t>(*f2)) {
                ASR::Function_t* f = ASR::down_cast<ASR::Function_t>(f2);
                Vec<ASR::expr_t*> explicit_dummies;
                ASR::Function_t explicit_interface = make_explicit_interface(
                    f, x.n_member > 0 && !is_nopass, kw_sym, explicit_dummies);
                diag::Diagnostics diags;
                visit_kwargs(args, x.m_keywords, x.n_keywords,
                             explicit_interface.m_args, explicit_interface.n_args,
                             x.base.base.loc, &explicit_interface, diags);
                if (diags.has_error()) {
                    diag.diagnostics.insert(diag.diagnostics.end(),
                                            diags.diagnostics.begin(), diags.diagnostics.end());
                    throw SemanticAbort();
                }
            } else if (ASR::is_a<ASR::StructMethodDeclaration_t>(*f2)) {
                ASR::StructMethodDeclaration_t* f3 = ASR::down_cast<ASR::StructMethodDeclaration_t>(f2);
                ASR::symbol_t* f4 = ASRUtils::symbol_get_past_external(f3->m_proc);
                bool is_nopass = f3->m_is_nopass;
                if (!ASR::is_a<ASR::Function_t>(*f4)) {
                    diag.add(Diagnostic(
                        std::string(f3->m_proc_name) + " is not a subroutine.",
                        Level::Error, Stage::Semantic, {
                            Label("", {x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                ASR::Function_t* f = ASR::down_cast<ASR::Function_t>(f4);
                Vec<ASR::expr_t*> explicit_dummies;
                ASR::Function_t explicit_interface = make_explicit_interface(
                    f, x.n_member > 0 && !is_nopass, f2, explicit_dummies);
                diag::Diagnostics diags;
                visit_kwargs(args, x.m_keywords, x.n_keywords,
                             explicit_interface.m_args, explicit_interface.n_args,
                             x.base.base.loc, &explicit_interface, diags);
                if (diags.has_error()) {
                    diag.diagnostics.insert(diag.diagnostics.end(),
                                            diags.diagnostics.begin(), diags.diagnostics.end());
                    throw SemanticAbort();
                }
            } else if (ASR::is_a<ASR::GenericProcedure_t>(*f2)) {
                // pass, this is handled below
            } else {
                diag.add(Diagnostic(
                    "Keyword arguments are not implemented for generic subroutines yet, symbol type: " + std::to_string(f2->type),
                    Level::Error, Stage::Semantic, {
                        Label("", {x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
        }

        // handle GenericProcedure
        if (ASR::is_a<ASR::GenericProcedure_t>(*f2)) {
            ASR::GenericProcedure_t* f3 = ASR::down_cast<ASR::GenericProcedure_t>(f2);
            std::string generic_name = f3->m_name;
            bool function_found = false;
            bool is_nopass = false;
            // F2023 15.5.5.2p4: a reference that matches no specific of the
            // generic is resolved with the host's generic of the same name.
            while (true) {
                // F2023 15.5.5.2: try non-elemental specifics before elemental ones
                // so a matching non-elemental specific with omitted optional dummies
                // wins over an earlier-declared elemental specific.
                for (bool want_elemental : {false, true}) {
                    for (size_t i = 0; i < f3->n_procs && !function_found; i++) {
                        if (ASRUtils::is_elemental(f3->m_procs[i]) != want_elemental) {
                            continue;
                        }
                        bool proc_is_nopass = false;
                        bool is_class_procedure = false;
                        ASR::symbol_t* f4 = ASRUtils::symbol_get_past_external(f3->m_procs[i]);
                        if (ASR::is_a<ASR::StructMethodDeclaration_t>(*f4)) {
                            ASR::StructMethodDeclaration_t* f5 = ASR::down_cast<ASR::StructMethodDeclaration_t>(f4);
                            f4 = ASRUtils::symbol_get_past_external(f5->m_proc);
                            proc_is_nopass = f5->m_is_nopass;
                            is_class_procedure = true;
                            is_nopass = proc_is_nopass;
                        }
                        if (!ASR::is_a<ASR::Function_t>(*f4)) {
                            diag.add(Diagnostic(
                                std::string(ASRUtils::symbol_name(f4)) + " is not a function/subroutine.",
                                Level::Error, Stage::Semantic, {
                                    Label("", {x.base.base.loc})
                                }));
                            throw SemanticAbort();
                        }

                        if (x.n_keywords > 0) {
                            ASR::Function_t* f = ASR::down_cast<ASR::Function_t>(f4);
                            diag::Diagnostics diags;
                            Vec<ASR::call_arg_t> args_;
                            args_.from_pointer_n_copy(al, args.p, args.size());
                            bool is_dt_present = is_class_procedure && x.n_member > 0 && v_expr != nullptr;
                            Vec<ASR::expr_t*> explicit_dummies;
                            ASR::Function_t explicit_interface = make_explicit_interface(
                                f, is_dt_present && !proc_is_nopass, f3->m_procs[i], explicit_dummies);
                            visit_kwargs(args_, x.m_keywords, x.n_keywords,
                                         explicit_interface.m_args, explicit_interface.n_args,
                                         x.base.base.loc, &explicit_interface, diags);
                            if (is_dt_present) {
                                ASR::call_arg_t this_arg;
                                this_arg.loc = x.m_member[0].loc;
                                this_arg.m_value = v_expr;
                                args_.push_front(al, this_arg);
                            }
                            if (!diags.has_error()) {
                                if (static_cast<size_t>(ASRUtils::select_generic_procedure(args_, *f3, x.base.base.loc,
                                    [&](const std::string& msg, const Location& loc) {
                                        diag.add(Diagnostic(
                                            msg,
                                            Level::Error, Stage::Semantic, {
                                                Label("", {loc})
                                            }));
                                        throw SemanticAbort();
                                    }, false, is_dt_present, &pending_implicit_dummy_procedure)) == i) {
                                    function_found = true;
                                    is_nopass = proc_is_nopass;
                                    args.n = 0;
                                    if (is_dt_present) {
                                        args.from_pointer_n_copy(al, args_.p + 1, args_.size() - 1);
                                    } else {
                                        args.from_pointer_n_copy(al, args_.p, args_.size());
                                    }
                                }
                            }
                        }
                    }
                    if (function_found) {
                        break;
                    }
                }
                if (function_found || x.n_keywords == 0 || x.n_member > 0) {
                    break;
                }
                ASR::symbol_t* host_sym = host_generic(original_sym,
                    to_lower(x.m_name), false);
                if (!host_sym) {
                    break;
                }
                original_sym = host_sym;
                f3 = ASR::down_cast<ASR::GenericProcedure_t>(
                    ASRUtils::symbol_get_past_external(host_sym));
            }
            if (!function_found && x.n_keywords > 0) {
                diag.add(Diagnostic(
                    "No matching function found for the call to generic procedure, " + generic_name,
                    Level::Error, Stage::Semantic, {
                        Label("", {x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
            nopass = is_nopass;
        }
    }

    void visit_InferAssignment(const AST::InferAssignment_t &x) {
        warn_inferred_declaration(x.base.base.loc);
        if (!AST::is_a<AST::Name_t>(*x.m_target)) {
            diag.add(Diagnostic(
                "`:=` can only be used with a simple variable name",
                Level::Error, Stage::Semantic, {
                    Label("expected a bare name", {x.m_target->base.loc})
                }
            ));
            throw SemanticAbort();
        }
        AST::Name_t* target_name = AST::down_cast<AST::Name_t>(x.m_target);
        check_inferred_variable_name(target_name->m_id, target_name->base.base.loc);
        if (AST::is_a<AST::ImpliedDoLoop_t>(*x.m_value) ||
                AST::is_a<AST::InferImpliedDoLoop_t>(*x.m_value)) {
            diag.add(Diagnostic(
                "Implied DO loop must be enclosed within array constructor "
                "brackets [...]; expected '[( ... )]' in assignment",
                Level::Error, Stage::Semantic, {
                    Label("", {x.m_value->base.loc})
                }));
            throw SemanticAbort();
        }
        this->visit_expr(*x.m_value);
        ASR::expr_t* inferred_value = ASRUtils::EXPR(tmp);
        infer_type_and_declare(target_name, x.m_value, inferred_value);
        // Delegate to visit_assignment for the actual assignment lowering
        AST::Assignment_t assignment;
        assignment.base.type = AST::decl_stmtType::Assignment;
        assignment.base.base.type = AST::astType::decl_stmt;
        assignment.base.base.loc = x.base.base.loc;
        assignment.m_label = x.m_label;
        assignment.m_target = x.m_target;
        assignment.m_value = x.m_value;
        assignment.m_trivia = x.m_trivia;
        visit_assignment(assignment, inferred_value);
    }

    // A conditional argument (R1526) of a subroutine reference. Unlike a name
    // followed by a parenthesized list in an expression, a `call` statement is
    // always a procedure reference, so an actual argument of the form
    // `( cond ? a : b )` is always a conditional argument here.
    //
    // The chosen consequent *is* the actual argument (15.5.2.3), so the
    // reference is duplicated into the arms of an If statement, one copy per
    // consequent. A variable consequent is then associated by reference and
    // stays definable, and `.nil.` leaves the dummy argument not present.
    // Visiting a copy expands the next conditional argument of the reference,
    // and the nested `: cond ? consequent` arms of this one.
    bool handle_conditional_arg_subroutine(const AST::SubroutineCall_t &x) {
        int64_t idx = first_conditional_arg(x.m_args, x.n_args, x.m_keywords,
            x.n_keywords);
        if (idx < 0) {
            return false;
        }
        AST::ConditionalExpr_t *c = AST::down_cast<AST::ConditionalExpr_t>(
            conditional_arg_at(x.m_args, x.n_args, x.m_keywords, idx));
        check_conditional_arg(c);
        check_conditional_arg_consequents(c);
        {
            ASR::symbol_t *s = current_scope->resolve_symbol(
                to_lower(x.m_name));
            if (s != nullptr && ASR::is_a<ASR::GenericProcedure_t>(
                    *ASRUtils::symbol_get_past_external(s))) {
                check_conditional_arg_generic(c);
            }
        }
        AST::expr_t *arms[2] = {c->m_body, c->m_orelse};
        AST::decl_stmt_t *calls[2];
        for (int i = 0; i < 2; i++) {
            AST::fnarg_t *new_args;
            AST::keyword_t *new_kwargs;
            copy_args_with_consequent(x.m_args, x.n_args, x.m_keywords,
                x.n_keywords, idx, arms[i], new_args, new_kwargs);
            calls[i] = AST::down_cast<AST::decl_stmt_t>(
                AST::make_SubroutineCall_t(al, x.base.base.loc, 0, x.m_name,
                    x.m_member, x.n_member, new_args, x.n_args, new_kwargs,
                    x.n_keywords, x.m_temp_args, x.n_temp_args, nullptr));
        }
        // The label of the reference belongs to the selection that replaces
        // it, so that a branch to it still reaches the whole thing.
        AST::If_t *selection = AST::down_cast2<AST::If_t>(AST::make_If_t(al,
            x.base.base.loc, x.m_label, nullptr, c->m_test, &calls[0], 1,
            &calls[1], 1, false, nullptr, nullptr, nullptr));
        this->visit_If(*selection);
        return true;
    }

    // The target of the call `call obj%component(args)` through the procedure
    // pointer component `component` of `obj` with an implicit interface: the
    // interface built from the call's actuals. `obj` is replaced by null and
    // `procedure` is set to the component's designator cast to that
    // interface, the call's `dt`, through which the call is made.
    ASR::symbol_t* implicit_component_call_target(const Location &loc,
            const std::string &name, ASR::symbol_t* component, ASR::expr_t*& obj,
            Vec<ASR::call_arg_t> &args, ASR::expr_t*& procedure) {
        ASR::expr_t* designator = ASRUtils::EXPR(ASR::make_StructInstanceMember_t(al,
            loc, obj, component, ASRUtils::import_procedure_type(al,
                ASRUtils::symbol_type(component), current_scope), nullptr));
        if (check_procedure_component_of_constant(designator, "called")) {
            // With --continue-compilation, drop the reported call.
            throw SemanticAbort();
        }
        obj = nullptr;
        ASR::symbol_t* iface = implicit_call_target(loc, name, component, args,
            nullptr, nullptr, true);
        procedure = component_call_procedure(designator, iface);
        return iface;
    }

    void visit_SubroutineCall(const AST::SubroutineCall_t &x) {
        if (handle_conditional_arg_subroutine(x)) {
            return;
        }
        std::string sub_name = to_lower(x.m_name);
        // Only treat as intrinsic if no user-defined callable procedure
        // with this name exists in scope (user procedures shadow intrinsics).
        // A call through a component (`call obj%name(...)`) is always a
        // type-bound or procedure-pointer call, never an intrinsic.
        bool user_procedure_found = x.n_member > 0;
        if (!user_procedure_found) {
            ASR::symbol_t *sym = current_scope->resolve_symbol(sub_name);
            if (sym && !is_undeclared_same_file_external(sym, sub_name)) {
                SymbolTable *sym_scope = ASRUtils::symbol_parent_symtab(sym);
                if (!has_explicit_intrinsic_before(sub_name, sym_scope)) {
                    ASR::symbol_t *s = ASRUtils::symbol_get_past_external(sym);
                    if (ASR::is_a<ASR::Function_t>(*s) ||
                        ASR::is_a<ASR::GenericProcedure_t>(*s) ||
                        ASRUtils::is_symbol_procedure_variable(s)) {
                        user_procedure_found = true;
                    }
                }
            }
        }
        if (!user_procedure_found) {
            ASR::asr_t* intrinsic_subroutine = intrinsic_subroutine_as_node(x, sub_name);
            if( intrinsic_subroutine ) {
                if (ASR::is_a<ASR::stmt_t>(*intrinsic_subroutine) &&
                        ASR::is_a<ASR::IntrinsicImpureSubroutine_t>(
                            *ASR::down_cast<ASR::stmt_t>(intrinsic_subroutine))) {
                    ASR::IntrinsicImpureSubroutine_t &iis =
                        *ASR::down_cast<ASR::IntrinsicImpureSubroutine_t>(
                            ASR::down_cast<ASR::stmt_t>(intrinsic_subroutine));
                    if (!ASR::is_side_effect_free_intrinsic_impure_subroutine(
                            iis.m_sub_intrinsic_id)) {
                        current_function_deterministic = false;
                        current_function_side_effect_free = false;
                    }
                }
                tmp = intrinsic_subroutine;
                return;
            }
        }
        if (x.n_temp_args > 0) {
            sub_name = handle_templated(x.m_name,
                ASRUtils::is_owned_by_template(current_scope),
                x.m_temp_args, x.n_temp_args, x.base.base.loc);
        }
        SymbolTable* scope = current_scope;
        ASR::symbol_t *original_sym;
        ASR::expr_t *v_expr = nullptr;
        // The `dt` of a call through a procedure pointer component with an
        // implicit interface, see implicit_component_call_target.
        ASR::expr_t *component_procedure = nullptr;
        bool is_external = check_is_external(sub_name);
        bool sub_contain_entry_function = entry_functions.find(sub_name) != entry_functions.end();
        if (!is_external && sub_contain_entry_function) {
            // there can be a chance that scope is new scope of master entry function
            // Then check if it is external procedure by checking all the external_procedures_mapping

            for(auto it: external_procedures_mapping) {
                std::vector<std::string> external_procedures_copy = it.second;
                if (std::find(external_procedures_copy.begin(), external_procedures_copy.end(), sub_name) != external_procedures_copy.end()) {
                    is_external = true;
                    break;
                }
            }
        }

        // If this is a type bound procedure (in a class) it won't be in the
        // main symbol table. Need to check n_member.
        if (x.n_member >= 1) {
            visit_NameUtil(x.m_member, x.n_member - 1,
                x.m_member[x.n_member - 1].m_name, x.base.base.loc, x.n_member);
            v_expr = resolve_selector_object(ASRUtils::EXPR(tmp), x.base.base.loc);
            original_sym = resolve_deriv_type_proc(x.base.base.loc, sub_name,
                            to_lower(x.m_member[x.n_member - 1].m_name), v_expr,
                            ASRUtils::type_get_past_pointer(ASRUtils::expr_type(v_expr)), scope);
            check_binding_accessible(original_sym, x.base.base.loc);
            check_component_accessible(original_sym, x.base.base.loc);
            original_sym = ASRUtils::import_class_procedure(al, x.base.base.loc,
                original_sym, current_scope);
        } else {
            original_sym = current_scope->resolve_symbol(sub_name);
            if (is_non_enclosing_module_or_program(original_sym)
                    || (original_sym && sub_name == "flush"
                        && (is_undeclared_same_file_external(original_sym, sub_name)
                            || has_explicit_intrinsic_before(sub_name,
                                ASRUtils::symbol_parent_symtab(original_sym))))) {
                original_sym = nullptr;
            }
        }
        if (original_sym && is_external) {
            ASR::symbol_t* sym_past_external = ASRUtils::symbol_get_past_external(original_sym);
            if (ASRUtils::is_symbol_procedure_variable(sym_past_external)) {
                is_external = false;
            }
        }
        if (compiler_options.implicit_interface && !is_external
                && is_implicit_interface_decl(original_sym)) {
            // Declared `external` with no interface: its argument list is
            // unknown, so infer the concrete interface from this call.
            is_external = true;
        }
        ASR::symbol_t *declared_sym = original_sym;
        if (!original_sym || (original_sym && is_external)) {
            if (to_lower(sub_name) == "flush" && !is_external) {
                // assigns 'tmp' to an ASR node
                flush_subroutine_to_flush_statement(x);
                return;
            }
            ASR::symbol_t* external_sym = is_external ? original_sym : nullptr;
            original_sym = resolve_intrinsic_function(x.base.base.loc, sub_name);
            if (!original_sym && compiler_options.implicit_interface) {
                // A declared external keeps its symbol; an undeclared name
                // becomes an opaque procedure. The call itself goes through
                // an interface built from its actuals below.
                if (external_sym && ASR::is_a<ASR::Function_t>(
                        *ASRUtils::symbol_get_past_external(external_sym))) {
                    original_sym = external_sym;
                } else {
                    original_sym = get_or_create_opaque_procedure(sub_name,
                        x.base.base.loc);
                }
            }
            // remove from external_procedures_mapping
            if (original_sym && is_external) {
                erase_from_external_mapping(sub_name);
            }

            // Update arguments if the symbol belonged to a function. In an
            // interactive cell the owner is the translation unit, not a symbol.
            if (ASR::is_a<ASR::symbol_t>(*current_scope->asr_owner)) {
                ASR::symbol_t* asr_owner_sym = ASR::down_cast<ASR::symbol_t>(current_scope->asr_owner);
                if (ASR::is_a<ASR::Function_t>(*asr_owner_sym)) {
                    ASR::Function_t *current_function = ASR::down_cast<ASR::Function_t>(asr_owner_sym);
                    for (size_t i = 0; i < current_function->n_args; i++) {
                        if (ASR::is_a<ASR::Var_t>(*current_function->m_args[i])) {
                            ASR::Var_t* var = ASR::down_cast<ASR::Var_t>(current_function->m_args[i]);
                            if (std::string(ASRUtils::symbol_name(var->m_v)) == sub_name) {
                                var->m_v = original_sym;
                            }
                        }
                    }
                }
            }
        }
        if (x.n_member == 0 && !is_external && !(original_sym
                && ASRUtils::is_intrinsic_symbol(original_sym))) {
            check_implicit_none_external(sub_name, declared_sym,
                x.base.base.loc);
        }
        original_sym = external_procedure_reference(original_sym, x.base.base.loc);
        ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(original_sym);
        ASR::Function_t *f = nullptr;
        if (ASR::is_a<ASR::Function_t>(*sym)) {
            f = ASR::down_cast<ASR::Function_t>(sym);
            if (ASRUtils::is_intrinsic_procedure(f)) {
                std::string orig_name = f->m_name;
                if (intrinsic_module_procedures_as_asr_nodes.find(orig_name) !=
                    intrinsic_module_procedures_as_asr_nodes.end()) {
                    if (orig_name == "c_f_pointer") {
                        tmp = create_CFPointer(x);
                    } else if (orig_name == "c_f_procpointer") {
                        tmp = create_CFProcPointer(x);
                    } else {
                        LCOMPILERS_ASSERT(false)
                    }
                    return;
                }
            }
        }

        Vec<ASR::call_arg_t> args;
        bool nopass = false;

        // Collect alternate return labels and filter them from the args
        std::vector<int64_t> alt_return_labels;
        bool has_alt_returns = false;
        std::string alt_ret_caller_name;
        for (size_t i = 0; i < x.n_args; i++) {
            if (x.m_args[i].m_end == nullptr && x.m_args[i].m_label != 0) {
                alt_return_labels.push_back(x.m_args[i].m_label);
                has_alt_returns = true;
            }
        }

        if (has_alt_returns) {
            // Build call args skipping alternate return positions
            args.reserve(al, x.n_args);
            for (size_t i = 0; i < x.n_args; i++) {
                if (x.m_args[i].m_end == nullptr && x.m_args[i].m_label != 0) {
                    continue;
                }
                LCOMPILERS_ASSERT(x.m_args[i].m_end != nullptr);
                this->visit_expr(*x.m_args[i].m_end);
                ASR::expr_t *expr = ASRUtils::EXPR(tmp);
                ASR::call_arg_t call_arg;
                call_arg.loc = expr->base.loc;
                call_arg.m_value = expr;
                args.push_back(al, call_arg);
            }
            // Add hidden alt-return variable as last arg
            alt_ret_caller_name = current_scope->get_unique_name("__lfortran_alt_ret");
            ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc,
                compiler_options.po.default_integer_kind));
            ASR::symbol_t* alt_ret_local = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(al,
                x.base.base.loc, current_scope, s2c(al, alt_ret_caller_name), nullptr, 0,
                ASR::intentType::Local, nullptr, nullptr, ASR::storage_typeType::Default,
                int_type, nullptr, ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required,
                false));
            current_scope->add_symbol(alt_ret_caller_name, alt_ret_local);
            ASR::expr_t *alt_ret_var = ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc, alt_ret_local));
            ASR::call_arg_t alt_call_arg;
            alt_call_arg.loc = x.base.base.loc;
            alt_call_arg.m_value = alt_ret_var;
            args.push_back(al, alt_call_arg);

            // Handle kwargs if any
            ASR::symbol_t* f2 = ASRUtils::symbol_get_past_external(original_sym);
            if (x.n_keywords > 0 && ASR::is_a<ASR::Function_t>(*f2)) {
                ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(f2);
                diag::Diagnostics diags;
                visit_kwargs(args, x.m_keywords, x.n_keywords,
                             fn->m_args, fn->n_args, x.base.base.loc, fn,
                             diags, x.n_member, false);
                if (diags.has_error()) {
                    diag.diagnostics.insert(diag.diagnostics.end(),
                                            diags.diagnostics.begin(), diags.diagnostics.end());
                    throw SemanticAbort();
                }
            }
        } else {
            process_call_args_and_kwargs(x, args, original_sym, diag, v_expr, al, nopass);
        }

        // checking for intent mismatch   
        if (f) { 
            for (size_t i = 0; i < args.size() && i < f->n_args; i++) {
                if (args[i].m_value == nullptr) continue;
                ASR::symbol_t* dummy_sym = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(f->m_args[i])->m_v);
                if (ASR::is_a<ASR::Variable_t>(*dummy_sym)) {
                    ASR::Variable_t* dummy_var = ASR::down_cast<ASR::Variable_t>(dummy_sym);
                    ASR::ttype_t* dummy_type = dummy_var->m_type;
                    ASR::ttype_t* actual_type = ASRUtils::expr_type(args[i].m_value);
                    // TODO: Dump this check and depend on our param/arg mismatch mechanism below
                    if ((dummy_var->m_intent == ASR::intentType::Out ||
                         dummy_var->m_intent == ASR::intentType::InOut) &&
                        !ASR::is_a<ASR::FunctionType_t>(*dummy_type) &&
                        args[i].m_value && ASR::is_a<ASR::Var_t>(*args[i].m_value)) {
                        ASR::symbol_t* passed_sym_check = ASRUtils::symbol_get_past_external(
                            ASR::down_cast<ASR::Var_t>(args[i].m_value)->m_v);
                        if (!ASR::is_a<ASR::Variable_t>(*passed_sym_check)) {
                            std::string param_type_str = ASRUtils::type_to_str_with_kind(
                                dummy_type, f->m_args[i]);
                            diag.add(diag::Diagnostic(
                                "Type mismatch: expected `" + param_type_str +
                                "` but a procedure was passed",
                                diag::Level::Error, diag::Stage::Semantic, {
                                    diag::Label("", {args[i].m_value->base.loc})
                                }));
                            throw SemanticAbort();
                        }
                    }
                    // An assumed-size actual has no extent for its last
                    // dimension, so it cannot be associated with a dummy
                    // that needs the full shape: a pointer/allocatable dummy
                    // (covers assumed-rank pointer/allocatable, which has no
                    // dimensions) or an assumed-shape dummy (empty dimensions
                    // lowered to a descriptor). Empty dimensions alone are not
                    // enough: assumed-size dummies and implicit-interface
                    // dummies also carry empty dimensions but legally accept
                    // assumed-size actuals, as do plain assumed-rank dummies.
                    if (ASRUtils::is_array(actual_type) && ASRUtils::is_array(dummy_type) &&
                        ASRUtils::extract_physical_type(actual_type) ==
                            ASR::array_physical_typeType::UnboundedPointerArray &&
                        (ASRUtils::is_pointer(dummy_type) ||
                         ASRUtils::is_allocatable(dummy_type) ||
                         (ASRUtils::is_dimension_empty(dummy_type) &&
                          ASRUtils::extract_physical_type(dummy_type) ==
                              ASR::array_physical_typeType::DescriptorArray))) {
                        diag.semantic_error_label(
                            "actual argument for '" + std::string(dummy_var->m_name) +
                            "' cannot be an assumed-size array",
                            {args[i].m_value->base.loc}, "");
                        throw SemanticAbort();
                    }
                    if (ASRUtils::is_allocatable(dummy_type)) {
                        ASR::ttype_t* dummy_type_unwrapped = ASRUtils::type_get_past_array(
                            ASRUtils::type_get_past_allocatable(dummy_type));
                        ASR::ttype_t* actual_type_unwrapped = ASRUtils::type_get_past_array(
                            ASRUtils::type_get_past_allocatable(actual_type));
                        if (ASR::is_a<ASR::String_t>(*dummy_type_unwrapped) && 
                            ASR::is_a<ASR::String_t>(*actual_type_unwrapped)) {
                            ASR::String_t* dummy_str = ASR::down_cast<ASR::String_t>(dummy_type_unwrapped);
                            ASR::String_t* actual_str = ASR::down_cast<ASR::String_t>(actual_type_unwrapped);
                            
                            if (dummy_str->m_len_kind == ASR::string_length_kindType::ExpressionLength &&
                                actual_str->m_len_kind == ASR::string_length_kindType::ExpressionLength &&
                                dummy_str->m_len != nullptr && actual_str->m_len != nullptr) {
                                
                                int64_t dummy_len = -1;
                                int64_t actual_len = -1;
                                
                                if (ASR::is_a<ASR::IntegerConstant_t>(*dummy_str->m_len)) {
                                    ASRUtils::extract_int64_from_constant(dummy_str->m_len, dummy_len);
                                }
                                if (ASR::is_a<ASR::IntegerConstant_t>(*actual_str->m_len)) {
                                    ASRUtils::extract_int64_from_constant(actual_str->m_len, actual_len);
                                }
                                
                                if (dummy_len > 0 && actual_len > 0 && dummy_len != actual_len) {
                                    std::string dummy_name = dummy_var->m_name;
                                    std::string error_msg = "Type mismatch: allocatable character dummy argument '" + 
                                        dummy_name + "' has length " + std::to_string(dummy_len) + 
                                        " but actual argument has length " + std::to_string(actual_len) + ".";
                                    diag.semantic_error_label(
                                        error_msg, {args[i].m_value->base.loc},
                                        "dummy argument '" + dummy_name + "' declared here");
                                    throw SemanticAbort();
                                }
                            }
                            
                            // Check deferred length consistency: dummy and actual must both
                            // have deferred length or both have non-deferred length
                            bool dummy_is_deferred = dummy_str->m_len_kind == ASR::string_length_kindType::DeferredLength;
                            bool actual_is_deferred = actual_str->m_len_kind == ASR::string_length_kindType::DeferredLength;
                            
                            if (dummy_is_deferred != actual_is_deferred) {
                                // std::string dummy_name = dummy_var->m_name;
                                std::string error_msg = "cannot pass unallocatable string to allocatable argument";
                                diag.semantic_error_label(
                                    error_msg, {args[i].m_value->base.loc},
                                    "make this expression allocatable");
                                throw SemanticAbort();
                            }
                        }
                    }
                }
            }
            ASRUtils::check_simple_intent_mismatch<SemanticAbort>(this->diag, f, args);
        }

        ASR::symbol_t *final_sym=nullptr;
        switch (original_sym->type) {
            case (ASR::symbolType::Function) : {
                final_sym = original_sym;
                original_sym = nullptr;
                if (compiler_options.implicit_interface
                        && ASRUtils::is_bare_implicit_interface(final_sym)) {
                    // A procedure with an implicit interface is called
                    // through an interface built from this call's actuals.
                    // Rules that need an explicit interface do not apply.
                    original_sym = final_sym;
                    final_sym = implicit_call_target(x.base.base.loc, sub_name,
                        final_sym, args, nullptr, nullptr);
                } else if (is_mismatched_external_procedure_call(final_sym, args)) {
                    original_sym = final_sym;
                    final_sym = implicit_call_target(x.base.base.loc, sub_name,
                        final_sym, args, nullptr, nullptr);
                } else {
                    // Array-section rewriting needs the Function symbol.
                    legacy_array_sections_helper(final_sym, args, x.base.base.loc);
                }
                break;
            }
            case (ASR::symbolType::GenericProcedure) : {
                ASR::GenericProcedure_t *p = ASR::down_cast<ASR::GenericProcedure_t>(original_sym);
                ASR::symbol_t* original_sym_owner = ASRUtils::get_asr_owner(original_sym);
                Vec<ASR::call_arg_t> args_with_mdt;
                // The specifics of a type-bound generic can mix `pass` and
                // `nopass`, so "this/self" is always appended as the first
                // argument and dropped while matching a `nopass` specific.
                bool is_dt_present = x.n_member >= 1 && v_expr != nullptr;
                if( x.n_member >= 1 ) {
                    args_with_mdt.reserve(al, args.size() + 1);
                    if (is_dt_present) {
                        ASR::call_arg_t v_expr_call_arg;
                        v_expr_call_arg.loc = v_expr->base.loc, v_expr_call_arg.m_value = v_expr;
                        args_with_mdt.push_back(al, v_expr_call_arg);
                    }
                    for( size_t i = 0; i < args.size(); i++ ) {
                        args_with_mdt.push_back(al, args[i]);
                    }
                }
                // The call names a generic bound to a type through an import
                // of it. Any other generic is a symbol of this scope or a host,
                // which for a statement of an interactive cell is the
                // translation unit, owned by no symbol.
                if( original_sym_owner != nullptr &&
                        ASR::is_a<ASR::Struct_t>(*original_sym_owner) ) {
                    std::string s_name = "1_" + std::string(p->m_name);
                    std::string original_sym_owner_name = ASRUtils::symbol_name(original_sym_owner);
                    if( current_scope->resolve_symbol(original_sym_owner_name) == nullptr ) {
                        std::string original_sym_owner_name_ = "1_" + original_sym_owner_name;
                        if( current_scope->resolve_symbol(original_sym_owner_name_) == nullptr ) {
                            ASR::symbol_t* module_ = ASRUtils::get_asr_owner(original_sym_owner);
                            if (module_ != nullptr && ASR::is_a<ASR::Module_t>(*module_)) {
                                original_sym_owner = ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(al,
                                                        x.base.base.loc, current_scope, s2c(al, original_sym_owner_name_),
                                                        original_sym_owner, ASRUtils::symbol_name(module_), nullptr, 0,
                                                        s2c(al, original_sym_owner_name), ASR::accessType::Private));
                                current_scope->add_or_overwrite_symbol(original_sym_owner_name_, original_sym_owner);
                                original_sym_owner_name = original_sym_owner_name_;
                            }
                        } else {
                            original_sym_owner_name = original_sym_owner_name_;
                        }
                    }
                    original_sym = ASRUtils::make_struct_member_external_symbol(al,
                        p->base.base.loc, current_scope, s_name, original_sym,
                        original_sym_owner_name, ASR::accessType::Private);
                    current_scope->add_or_overwrite_symbol(s_name, original_sym);
                    ASRUtils::insert_module_dependency(original_sym, al, current_module_dependencies);
                }

                int idx;
                if( x.n_member >= 1 ) {
                    idx = ASRUtils::select_generic_procedure(args_with_mdt, *p, x.base.base.loc,
                            [&](const std::string &msg, const Location &loc) {
                                diag.add(Diagnostic(
                                    msg,
                                    Level::Error, Stage::Semantic, {
                                        Label("",{loc})
                                    }));
                                throw SemanticAbort();
                                }, true, is_dt_present, &pending_implicit_dummy_procedure);
                } else {
                    auto select = [&](ASR::GenericProcedure_t* gp, bool raise_error) {
                        return ASRUtils::select_generic_procedure(args, *gp, x.base.base.loc,
                            [&](const std::string &msg, const Location &loc) {
                                diag.add(Diagnostic(
                                    msg,
                                    Level::Error, Stage::Semantic, {
                                        Label("",{loc})
                                    }));
                                throw SemanticAbort();
                                }, raise_error, false, &pending_implicit_dummy_procedure);
                    };
                    idx = select(p, false);
                    // F2023 15.5.5.2p4: a reference that matches no specific
                    // of the generic is resolved with the host's generic of
                    // the same name.
                    ASR::symbol_t* host_sym = original_sym;
                    while (idx == -1 && (host_sym = host_generic(host_sym,
                            sub_name, false)) != nullptr) {
                        ASR::GenericProcedure_t* host_p =
                            ASR::down_cast<ASR::GenericProcedure_t>(
                                ASRUtils::symbol_get_past_external(host_sym));
                        idx = select(host_p, false);
                        if (idx != -1) {
                            p = host_p;
                            original_sym = host_sym;
                        }
                    }
                    if (idx == -1) {
                        idx = select(p, true);
                    }
                }
                ASR::symbol_t* func_sym = p->m_procs[idx];

                // A generic binding names its specific binding, which the
                // type of the passed object may override, including when
                // the generic is inherited from a parent type.
                if (x.n_member >= 1) {
                    func_sym = generic_specific_binding(func_sym,
                        resolve_deriv_type_proc(x.base.base.loc,
                                    ASRUtils::symbol_name(ASRUtils::symbol_get_past_external(func_sym)),
                                    to_lower(x.m_member[x.n_member - 1].m_name), v_expr,
                                    ASRUtils::type_get_past_pointer(ASRUtils::expr_type(v_expr)), scope));
                    ASR::symbol_t* selected = ASRUtils::symbol_get_past_external(func_sym);
                    if (ASR::is_a<ASR::StructMethodDeclaration_t>(*selected)) {
                        nopass = ASR::down_cast<ASR::StructMethodDeclaration_t>(selected)->m_is_nopass;
                    }
                }
                // Create ExternalSymbol for procedures in different modules.
                if( ASR::is_a<ASR::Function_t>(*ASRUtils::symbol_get_past_external(func_sym)) ) {
                    f = ASR::down_cast<ASR::Function_t>(ASRUtils::symbol_get_past_external(func_sym));
                }
                final_sym = ASRUtils::import_class_procedure(al, x.base.base.loc,
                    func_sym, current_scope);
                break;
            }
            case (ASR::symbolType::StructMethodDeclaration) : {
                final_sym = original_sym;
                original_sym = nullptr;
                break;
            }
            case (ASR::symbolType::ExternalSymbol) : {
                ASR::ExternalSymbol_t *p = ASR::down_cast<ASR::ExternalSymbol_t>(original_sym);
                final_sym = p->m_external;
                // Enforced by verify(), but we ensure anyway that
                // ExternalSymbols are not chained:
                LCOMPILERS_ASSERT(!ASR::is_a<ASR::ExternalSymbol_t>(*final_sym))
                if (ASR::is_a<ASR::StructMethodDeclaration_t>(*final_sym)) {
                    ASR::StructMethodDeclaration_t* class_proc = ASR::down_cast<ASR::StructMethodDeclaration_t>(final_sym);
                    nopass = class_proc->m_is_nopass;
                    final_sym = original_sym;
                    original_sym = nullptr;
                    ASR::symbol_t* f4 = ASRUtils::symbol_get_past_external(class_proc->m_proc);
                    if (!ASR::is_a<ASR::Function_t>(*f4)) {
                        diag.add(Diagnostic(
                            std::string(class_proc->m_proc_name) + " is not a subroutine.",
                            Level::Error, Stage::Semantic, {
                                Label("",{x.base.base.loc})
                            }));
                        throw SemanticAbort();
                    }
                    f = ASR::down_cast<ASR::Function_t>(f4);
                } else if (ASR::is_a<ASR::Variable_t>(*final_sym)) {
                    if (compiler_options.implicit_interface &&
                            ASRUtils::is_opaque_procedure_type(
                                ASRUtils::symbol_type(final_sym))) {
                        // A procedure pointer variable or component of another
                        // module with an implicit interface is called through
                        // an interface built from this call's actuals.
                        if (v_expr != nullptr) {
                            final_sym = implicit_component_call_target(
                                x.base.base.loc, sub_name, original_sym, v_expr, args,
                                component_procedure);
                            original_sym = nullptr;
                            nopass = true;
                            break;
                        }
                        final_sym = implicit_call_target(x.base.base.loc, sub_name,
                            original_sym, args, nullptr, nullptr);
                        break;
                    }
                    // A procedure pointer component receives the passed
                    // object unless it is NOPASS.
                    nopass = ASRUtils::get_class_proc_nopass_val(final_sym);
                    final_sym = original_sym;
                    original_sym = nullptr;
                } else {
                    if (!ASR::is_a<ASR::Function_t>(*final_sym) &&
                        !ASR::is_a<ASR::StructMethodDeclaration_t>(*final_sym)) {
                        diag.add(Diagnostic(
                            "ExternalSymbol must point to a Subroutine",
                            Level::Error, Stage::Semantic, {
                                Label("",{x.base.base.loc})
                            }));
                        throw SemanticAbort();
                    }
                    if (compiler_options.implicit_interface
                            && ASRUtils::is_bare_implicit_interface(final_sym)) {
                        // A use-associated procedure with an implicit
                        // interface is called like a local one: through an
                        // interface built from this call's actuals.
                        final_sym = implicit_call_target(x.base.base.loc, sub_name,
                            original_sym, args, nullptr, nullptr);
                        break;
                    }
                    final_sym=original_sym;
                    original_sym = nullptr;
                    legacy_array_sections_helper(final_sym, args, x.base.base.loc);
                }
                break;
            }
            case (ASR::symbolType::Variable) : {
                if (compiler_options.implicit_interface &&
                    !ASRUtils::is_symbol_procedure_variable(original_sym)
                ) {
                    // In case of implicit_interface, a variable called as a
                    // subroutine is a procedure with an implicit interface.
                    // Example:
                    //
                    //     real :: x
                    //     call x(3, 4)
                    //
                    // or a dummy argument `f` declared `real :: f` by
                    // implicit typing and called as `call f(3, 4)`.
                    //
                    // TODO: We currently do not explictly handle the case
                    // of previously using the variable as a variable and now
                    // using it as a function. This will (eventually) fail
                    // in verify(). But we should give an error earlier as well.
                    ASR::symbol_t* canonical = replace_variable_with_opaque_procedure(
                        sub_name, original_sym, nullptr, x.base.base.loc);
                    final_sym = implicit_call_target(x.base.base.loc, sub_name,
                        canonical, args, nullptr, nullptr);
                    original_sym = canonical;
                    break;
                } else if (!ASRUtils::is_symbol_procedure_variable(original_sym)) {
                    // Calling a non-procedure variable without implicit-interface
                    diag.add(Diagnostic(
                        "Cannot call '" + sub_name + "' as a procedure; it is a variable. "
                        "Use --implicit-interface to enable implicit procedure interfaces.",
                        Level::Error, Stage::Semantic, {
                            Label("",{x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
                if (compiler_options.implicit_interface &&
                        ASRUtils::is_opaque_procedure_type(
                            ASRUtils::symbol_type(original_sym))) {
                    // A procedure variable with an implicit interface
                    // (`procedure()`, an external pointer) is called through
                    // an interface built from this call's actuals.
                    if (v_expr != nullptr) {
                        final_sym = implicit_component_call_target(x.base.base.loc,
                            sub_name, original_sym, v_expr, args, component_procedure);
                        original_sym = nullptr;
                        nopass = true;
                        break;
                    }
                    final_sym = implicit_call_target(x.base.base.loc, sub_name,
                        original_sym, args, nullptr, nullptr);
                    break;
                }
                final_sym = original_sym;
                original_sym = nullptr;
                break;
            }
            default : {
                diag.add(Diagnostic(
                    "Symbol type not supported",
                    Level::Error, Stage::Semantic, {
                        Label("",{x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
        }
        if (ASRUtils::symbol_parent_symtab(final_sym)->get_counter() != current_scope->get_counter()
            && !ASR::is_a<ASR::Variable_t>(*final_sym)) {
            // check if asr owner is associate block.
            ADD_ASR_DEPENDENCIES(current_scope, final_sym, current_function_dependencies);
        }
        ASRUtils::insert_module_dependency(final_sym, al, current_module_dependencies);
        // A call through a procedure variable, including a procedure pointer
        // component or a FunctionPointerCast temp, is checked against its
        // explicit interface, which associates the actuals with its dummies.
        if (ASR::is_a<ASR::Variable_t>(*ASRUtils::symbol_get_past_external(final_sym))) {
            ASR::Variable_t* fv = ASR::down_cast<ASR::Variable_t>(
                ASRUtils::symbol_get_past_external(final_sym));
            if (fv->m_type_declaration) {
                ASR::symbol_t* td = ASRUtils::symbol_get_past_external(
                    fv->m_type_declaration);
                if (ASR::is_a<ASR::Function_t>(*td) && !ASRUtils::is_bare_implicit_interface(
                        *ASR::down_cast<ASR::Function_t>(td))) {
                    f = ASR::down_cast<ASR::Function_t>(td);
                }
            }
        }
        if (f) {
            bool has_passed_object = (v_expr != nullptr && !nopass);
            Vec<ASR::expr_t*> explicit_dummies;
            ASR::Function_t explicit_interface = make_explicit_interface(
                f, has_passed_object, final_sym, explicit_dummies);
            if (args.size() > explicit_interface.n_args) {
                const Location args_loc { ASRUtils::get_vec_loc(args) };
                diag.add(diag::Diagnostic(
                    "More actual than formal arguments in procedure call",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {args_loc})}));
                    throw SemanticAbort();
            }

            // Validate required arguments are provided
            for (size_t i = 0; i < explicit_interface.n_args; i++) {
                ASR::Var_t* var = ASR::down_cast<ASR::Var_t>(explicit_interface.m_args[i]);

                // An optional dummy procedure is a Variable_t, so a dummy
                // procedure that is still a Function_t is always required.
                bool is_required = ASR::is_a<ASR::Function_t>(*var->m_v) ||
                    (ASR::is_a<ASR::Variable_t>(*var->m_v) &&
                     ASR::down_cast<ASR::Variable_t>(var->m_v)->m_presence
                        != ASR::presenceType::Optional);
                if (is_required && i >= args.size()) {
                    std::string arg_name = ASRUtils::symbol_name(var->m_v);
                    if (args.empty()) {
                        diag.add(diag::Diagnostic(
                            "Required argument `" + arg_name +
                            "` is missing in procedure call",
                            diag::Level::Error, diag::Stage::Semantic, {
                                diag::Label("", {x.base.base.loc})
                            }));
                        throw SemanticAbort();
                    }

                    const Location args_loc { ASRUtils::get_vec_loc(args) };
                    diag.add(diag::Diagnostic(
                        "Required argument `" + arg_name +
                        "` at position " + std::to_string(i + 1) +
                        " is missing in procedure call",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {args_loc})
                        }));
                    throw SemanticAbort();
                }

                if (ASR::is_a<ASR::Variable_t>(*var->m_v)) {
                    ASR::Variable_t* v = ASRUtils::EXPR2VAR(explicit_interface.m_args[i]);
                    if (i < args.size() && args[i].m_value != nullptr) {
                        ASR::expr_t* passed_arg = args[i].m_value;
                        ASR::ttype_t* passed_type = ASRUtils::expr_type(passed_arg);
                        ASR::ttype_t* param_type = v->m_type;
                        // Check if parameter expects a procedure type
                        if (ASR::is_a<ASR::FunctionType_t>(*ASRUtils::type_get_past_array(param_type))){
                            if (!ASR::is_a<ASR::FunctionType_t>(*ASRUtils::type_get_past_pointer(
                                    ASRUtils::type_get_past_array(passed_type)))){
                                std::string passed_str =ASRUtils::type_to_str_fortran_expr(passed_type, nullptr);
                                diag.add(diag::Diagnostic(
                                    "Type mismatch in argument `" + std::string(v->m_name) +
                                    "`: expected a procedure but got `" + passed_str + "`",
                                    diag::Level::Error, diag::Stage::Semantic, {
                                        diag::Label("", {passed_arg->base.loc})
                                    }));
                                throw SemanticAbort();
                            }
                            // A procedure actual of another type than the dummy
                            // is cast to the dummy's type.
                            passed_arg = cast_procedure_actual(passed_arg, explicit_interface.m_args[i]);
                            args.p[i].m_value = passed_arg;
                        } else if (ASR::is_a<ASR::FunctionType_t>(
                                *ASRUtils::type_get_past_pointer(param_type))) {
                            check_procedure_component_of_constant(passed_arg,
                                "an actual argument");
                        }
                        check_call_actual_type(passed_arg, explicit_interface.m_args[i],
                            has_passed_object, ASRUtils::is_elemental(final_sym));
                        check_definable_actual_if_needed(passed_arg, *v);
                    }
                } else if (ASR::is_a<ASR::Function_t>(*var->m_v)) {
                    // A procedure actual of another type than the dummy
                    // procedure is cast to the dummy's type.
                    if (i < args.size() && args[i].m_value != nullptr) {
                        args.p[i].m_value = cast_procedure_actual(args.p[i].m_value,
                            explicit_interface.m_args[i]);
                    }
                }
            }

            ASRUtils::set_absent_optional_arguments_to_null(args, &explicit_interface, al);
        }
        ASR::stmt_t* cast_stmt = nullptr;
        ASR::call_arg_t* call_args = args.p;
        size_t n_call_args = args.size();
        if (check_procedure_component_of_constant(v_expr, final_sym,
                x.base.base.loc, "called")) {
            // With --continue-compilation, drop the reported call.
            throw SemanticAbort();
        }
        check_passed_object_definable(final_sym, v_expr);
        ASRUtils::insert_self_arg(al, final_sym, call_args, n_call_args, v_expr);
        tmp = ASRUtils::make_SubroutineCall_t_util(al, x.base.base.loc,
                final_sym, original_sym, call_args, n_call_args, v_expr, &cast_stmt, compiler_options.implicit_argument_casting, current_scope, current_function_dependencies);
        if (component_procedure != nullptr) {
            ASR::down_cast2<ASR::SubroutineCall_t>(tmp)->m_dt = component_procedure;
        }

        if (final_sym) {
            ASR::symbol_t* callee = ASRUtils::symbol_get_past_external(final_sym);
            if (ASR::is_a<ASR::Function_t>(*callee)) {
                ASR::Function_t* callee_func = ASR::down_cast<ASR::Function_t>(callee);
                if (!callee_func->m_deterministic) {
                    current_function_deterministic = false;
                }
                if (!callee_func->m_side_effect_free) {
                    current_function_side_effect_free = false;
                }
            }
        }

        if (cast_stmt != nullptr) {
            current_body->push_back(al, cast_stmt);
        }

        if (has_alt_returns) {
            // Push the SubroutineCall to current_body and generate if-goto for alternate returns
            ASR::stmt_t* call_stmt = ASRUtils::STMT(tmp);
            current_body->push_back(al, call_stmt);
            // Generate: if (alt_ret == 1) goto label1; if (alt_ret == 2) goto label2; ...
            ASR::symbol_t* alt_ret_local = current_scope->get_symbol(alt_ret_caller_name);
            ASR::expr_t *alt_ret_var = ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc, alt_ret_local));
            ASR::ttype_t* int_type = ASRUtils::expr_type(alt_ret_var);
            ASR::ttype_t* log_type = ASRUtils::TYPE(ASR::make_Logical_t(al, x.base.base.loc, 4));
            for (size_t i = 0; i < alt_return_labels.size(); i++) {
                ASR::expr_t *idx = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, x.base.base.loc,
                    (int64_t)(i + 1), int_type));
                ASR::expr_t *cmp = ASRUtils::EXPR(ASR::make_IntegerCompare_t(al, x.base.base.loc,
                    alt_ret_var, ASR::cmpopType::Eq, idx, log_type, nullptr));
                Vec<ASR::stmt_t*> if_body;
                if_body.reserve(al, 1);
                int64_t label = alt_return_labels[i];
                ASR::stmt_t *go_to = ASRUtils::STMT(ASR::make_GoTo_t(al, x.base.base.loc,
                    label, s2c(al, std::to_string(label))));
                if_body.push_back(al, go_to);
                Vec<ASR::stmt_t*> else_body;
                else_body.reserve(al, 0);
                ASR::stmt_t *if_stmt = ASRUtils::STMT(ASR::make_If_t(al, x.base.base.loc,
                    nullptr, cmp, if_body.p, if_body.size(), else_body.p, else_body.size()));
                current_body->push_back(al, if_stmt);
            }
            tmp = nullptr;
        }
    }

    // Changes argument `sub_name` to the new symbol from the current symbol
    // table of the function `x`.
    void redo_function_argument(ASR::Function_t &x, const std::string &sub_name) {
        for (size_t i=0; i<x.n_args; i++) {
            ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(x.m_args[i])->m_v;
            std::string arg_s = ASRUtils::symbol_name(sym);
            if (arg_s == sub_name) {
                ASR::symbol_t *var = x.m_symtab->get_symbol(arg_s);
                x.m_args[i] = ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc, var));
                return;
            }
        }
        throw LCompilersException("Argument not found");
    }

    ASR::asr_t* construct_leading_space(const Location &loc) {
        ASR::ttype_t *str_type_len_0 = ASRUtils::TYPE(ASR::make_String_t(
            al, loc, 1,
            ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 0,
                ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
            ASR::string_length_kindType::ExpressionLength,
            ASR::string_physical_typeType::DescriptorString));
        ASR::expr_t *empty_string = ASRUtils::EXPR(ASR::make_StringConstant_t(
            al, loc, s2c(al, ""), str_type_len_0));
        ASR::ttype_t *str_type_len_1 = ASRUtils::TYPE(ASR::make_String_t(
            al, loc, 1,
            ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, 1,
                ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))),
            ASR::string_length_kindType::ExpressionLength,
            ASR::string_physical_typeType::DescriptorString));
        ASR::expr_t *space = ASRUtils::EXPR(ASR::make_StringConstant_t(
            al, loc, s2c(al, " "), str_type_len_1));
        Vec<ASR::expr_t*> args;
        args.reserve(al, 1);
        args.push_back(al, space);
        return ASR::make_FileWrite_t(al, loc, 0, nullptr, nullptr,
            nullptr, nullptr, args.p, args.size(), nullptr, empty_string, nullptr, true, nullptr, nullptr, nullptr, nullptr, nullptr, nullptr);
    }

    void check_io_item_not_function(ASR::expr_t *expr) {
        ASR::ttype_t *t = ASRUtils::type_get_past_pointer(ASRUtils::expr_type(expr));
        if (!ASR::is_a<ASR::FunctionType_t>(*t)) {
            return;
        }
        std::string name;
        if (ASR::is_a<ASR::Var_t>(*expr)) {
            name = " '" + std::string(ASRUtils::symbol_name(
                ASR::down_cast<ASR::Var_t>(expr)->m_v)) + "'";
        }
        diag.add(Diagnostic("Procedure" + name + " requires an argument list",
            Level::Error, Stage::Semantic, {
            Label("", {expr->base.loc})
        }));
        throw SemanticAbort();
    }

    // An input item that is the real or imaginary part of a complex array
    // with a vector subscript, `w(iv)%re`, cannot be read yet: it would be
    // read into a copy of the selected elements.
    void check_read_item_not_vector_subscripted_complex_part(ASR::expr_t *expr) {
        if (ASR::is_a<ASR::ImpliedDoLoop_t>(*expr)) {
            ASR::ImpliedDoLoop_t *idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(expr);
            for (size_t i = 0; i < idl->n_values; i++) {
                check_read_item_not_vector_subscripted_complex_part(idl->m_values[i]);
            }
            return;
        }
        if (!ASR::is_a<ASR::ComplexRe_t>(*expr) && !ASR::is_a<ASR::ComplexIm_t>(*expr)) {
            return;
        }
        ASR::expr_t *designator = ASR::is_a<ASR::ComplexRe_t>(*expr)
            ? ASR::down_cast<ASR::ComplexRe_t>(expr)->m_arg
            : ASR::down_cast<ASR::ComplexIm_t>(expr)->m_arg;
        bool vector_subscript = false;
        while (designator && !vector_subscript) {
            designator = ASRUtils::get_past_array_physical_cast(designator);
            ASR::array_index_t *args = nullptr;
            size_t n_args = 0;
            if (ASR::is_a<ASR::ArrayItem_t>(*designator)) {
                ASR::ArrayItem_t *item = ASR::down_cast<ASR::ArrayItem_t>(designator);
                args = item->m_args;
                n_args = item->n_args;
                designator = item->m_v;
            } else if (ASR::is_a<ASR::ArraySection_t>(*designator)) {
                ASR::ArraySection_t *section = ASR::down_cast<ASR::ArraySection_t>(designator);
                args = section->m_args;
                n_args = section->n_args;
                designator = section->m_v;
            } else if (ASR::is_a<ASR::StructInstanceMember_t>(*designator)) {
                designator = ASR::down_cast<ASR::StructInstanceMember_t>(designator)->m_v;
            } else {
                designator = nullptr;
            }
            vector_subscript = ASRUtils::is_array_indexed_with_array_indices(
                args, n_args);
        }
        if (!vector_subscript) {
            return;
        }
        diag.add(Diagnostic("reading into the real or imaginary part of a "
            "complex array with a vector subscript is not supported yet",
            Level::Error, Stage::Semantic, {
            Label("", {expr->base.loc})
        }));
        throw SemanticAbort();
    }

    // An input item shall not be the variable of an implied-do loop that
    // contains it (F2018 12.6.3). `loop_vars` are the variables of the loops
    // around `expr`.
    void check_read_item_not_implied_do_var(ASR::expr_t *expr,
            std::vector<ASR::symbol_t*> &loop_vars) {
        if (ASR::is_a<ASR::ImpliedDoLoop_t>(*expr)) {
            ASR::ImpliedDoLoop_t *idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(expr);
            loop_vars.push_back(ASR::down_cast<ASR::Var_t>(idl->m_var)->m_v);
            for (size_t i = 0; i < idl->n_values; i++) {
                check_read_item_not_implied_do_var(idl->m_values[i], loop_vars);
            }
            loop_vars.pop_back();
            return;
        }
        if (!ASR::is_a<ASR::Var_t>(*expr) || std::find(loop_vars.begin(),
                loop_vars.end(), ASR::down_cast<ASR::Var_t>(expr)->m_v)
                == loop_vars.end()) {
            return;
        }
        diag.add(Diagnostic("input item cannot be the variable of an "
            "implied-do loop that contains it",
            Level::Error, Stage::Semantic, {
            Label("", {expr->base.loc})
        }));
        throw SemanticAbort();
    }

    // An internal file (F2018 R1203), an input item (R1216) and an
    // io-implied-do variable (R1220) are variables, which a named constant or
    // a subobject of one is not.
    void check_io_variable_not_named_constant(ASR::expr_t *expr,
            const std::string &message) {
        if (!ASRUtils::is_named_constant_designator(expr)) {
            return;
        }
        diag.add(Diagnostic(message,
            Level::Error, Stage::Semantic, {
            Label("", {expr->base.loc})
        }));
        throw SemanticAbort();
    }

    // An I/O statement defines its IOSTAT=, IOMSG= and SIZE= specifiers, so
    // each must be a variable.
    void check_io_specifier_is_variable(ASR::expr_t *expr,
            const std::string &name) {
        if (expr == nullptr) {
            return;
        }
        check_association_definable(expr);
        if (ASRUtils::is_variable(expr)) {
            return;
        }
        diag.add(Diagnostic("non-variable expression for `" + name + "`",
            Level::Error, Stage::Semantic, {
            Label("", {expr->base.loc})
        }));
        throw SemanticAbort();
    }

    void check_io_item_definable(ASR::expr_t *item, bool input) {
        if (ASR::is_a<ASR::ImpliedDoLoop_t>(*item)) {
            auto *loop = ASR::down_cast<ASR::ImpliedDoLoop_t>(item);
            check_association_definable(loop->m_var);
            for (size_t i = 0; i < loop->n_values; i++) {
                check_io_item_definable(loop->m_values[i], input);
            }
        } else if (input) {
            check_association_definable(item);
        }
    }

    void check_io_item_not_named_constant(ASR::expr_t *expr, bool is_input) {
        if (!ASR::is_a<ASR::ImpliedDoLoop_t>(*expr)) {
            if (is_input) {
                check_io_variable_not_named_constant(expr,
                    "input item must be a variable, not a named constant");
            }
            return;
        }
        ASR::ImpliedDoLoop_t *idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(expr);
        check_io_variable_not_named_constant(idl->m_var,
            "implied-do variable cannot be a named constant");
        for (size_t i = 0; i < idl->n_values; i++) {
            check_io_item_not_named_constant(idl->m_values[i], is_input);
        }
    }

    // Inside a `rank (n)` block of `select rank`, an assumed-rank input or
    // output item is the selector viewed as a rank n descriptor (a scalar
    // for `rank (0)`).
    ASR::expr_t* cast_assumed_rank_io_item(ASR::expr_t* expr,
            const Location& loc, const std::string& statement) {
        if (!ASRUtils::is_assumed_rank_array(ASRUtils::expr_type(expr))) {
            return expr;
        }
        ASR::Var_t* v = ASR::down_cast<ASR::Var_t>(expr);
        ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(v->m_v);
        std::string var_name = var->m_name;
        if (assumed_rank_arrays.find(var_name) == assumed_rank_arrays.end()) {
            diag.add(diag::Diagnostic(
                "Assumed-rank arrays are not supported in " + statement + " statements",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {expr->base.loc})
                }));
            throw SemanticAbort();
        }
        int rank = assumed_rank_arrays[var_name];
        Vec<ASR::dimension_t> dims; dims.reserve(al, rank);
        for (int r = 0; r < rank; r++) {
            ASR::dimension_t dim;
            dim.loc = loc;
            dim.m_start = nullptr;
            dim.m_length = nullptr;
            dims.push_back(al, dim);
        }
        ASR::ttype_t* elem_type = ASRUtils::extract_type(ASRUtils::expr_type(expr));
        ASR::ttype_t* desc_type = ASRUtils::make_Array_t_util(al, loc,
            elem_type, dims.p, dims.size(), ASR::abiType::Source, false,
            ASR::array_physical_typeType::DescriptorArray, false, false, true
        );
        ASR::asr_t* array_cast = ASRUtils::make_ArrayPhysicalCast_t_util(
            al, expr->base.loc, expr, ASR::array_physical_typeType::AssumedRankArray,
            ASR::array_physical_typeType::DescriptorArray, desc_type, nullptr
        );
        return ASRUtils::EXPR(array_cast);
    }

    void visit_Print(const AST::Print_t &x) {
        mark_IO_side_effect();
        Vec<ASR::expr_t*> body;
        body.reserve(al, x.n_values);
        ASR::expr_t *fmt=nullptr;
        if (x.m_fmt != nullptr) {
            if (AST::is_a<AST::Name_t>(*x.m_fmt) && x.n_values == 0) {
                AST::Name_t *name = AST::down_cast<AST::Name_t>(x.m_fmt);
                ASR::symbol_t *sym = current_scope->resolve_symbol(name->m_id);
                if (sym && ASR::is_a<ASR::Namelist_t>(*ASRUtils::symbol_get_past_external(sym))) {
                    tmp = ASR::make_FileWrite_t(al, x.base.base.loc, x.m_label,
                        nullptr, nullptr, nullptr, nullptr, nullptr, 0,
                        nullptr, nullptr, nullptr, false, sym, nullptr, nullptr, nullptr, nullptr, nullptr);
                    return;
                }
            }
            this->visit_expr(*x.m_fmt);
            fmt = ASRUtils::EXPR(tmp);
            //check if fmt is integer variable
            ASR::ttype_t* fmt_type = ASRUtils::expr_type(fmt);
            if (ASR::is_a<ASR::Integer_t>(*ASRUtils::type_get_past_pointer(fmt_type)) &&
                ASR::is_a<ASR::Var_t>(*fmt)) {
                diag.add(Diagnostic(
                    "Assigned format (using integer variable as format specifier) is not supported. "
                    "Use character variables instead.",
                    Level::Error, Stage::Semantic, {
                        Label("", {x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
            if (!ASRUtils::is_character(*fmt_type) && !(ASR::is_a<ASR::IntegerConstant_t>(*fmt)
                    && AST::is_a<AST::Num_t>(*x.m_fmt))) {
                diag.add(Diagnostic(
                    "Format specifier in print statement must be of type default character",
                    Level::Error, Stage::Semantic, {
                        Label("", {x.m_fmt->base.loc})
                    }));
                throw SemanticAbort();
            }
            
            if (ASR::is_a<ASR::StringConstant_t>(*fmt)) {
                ASR::StringConstant_t *fmt_const = ASR::down_cast<ASR::StringConstant_t>(fmt);
                std::string fmt_str = std::string(fmt_const->m_s);
                validate_format_string(fmt_str, fmt->base.loc, diag);
            }
        }
        // List-directed output starts with a blank when at least one item is
        // written, which is only known at run time.
        bool list_directed_leading_blank = !fmt && compiler_options.print_leading_space;

        for (size_t i=0; i<x.n_values; i++) {
            this->visit_expr(*x.m_values[i]);
            ASR::expr_t *expr = ASRUtils::EXPR(tmp);
            check_io_item_not_function(expr);
            check_io_item_not_named_constant(expr, false);
            check_io_item_definable(expr, false);
            expr = cast_assumed_rank_io_item(expr, x.base.base.loc, "print");
            check_mixed_derived_type_output_implied_do(expr, false);
            body.push_back(al, expr);
        }
        // Each derived-type item that has a defined output procedure is
        // written by it, to unit 6, when the item meets a DT edit descriptor,
        // or, for list-directed output, when the formatter reaches the item.
        Vec<ASR::dtio_binding_t> dtio_bindings;
        dtio_bindings.reserve(al, 1);
        ASR::expr_t* dtio_unit = nullptr;
        build_dtio_write_bindings(body, dtio_bindings, x.base.base.loc);
        if (dtio_bindings.size() > 0) {
            dtio_unit = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al,
                x.base.base.loc, 6, ASRUtils::TYPE(ASR::make_Integer_t(al,
                    x.base.base.loc, 4))));
        }
        if (fmt && ASR::is_a<ASR::IntegerConstant_t>(*fmt)) {
            int64_t label = 0;
            if (!ASRUtils::extract_int64_from_constant(fmt, label)) {
                diag.add(Diagnostic(
                    "format label out of range",
                    Level::Error, Stage::Semantic, {Label("", {fmt->base.loc})}));
                throw SemanticAbort();
            }
            if (format_statements.find(label) == format_statements.end()) {
                ASR::ttype_t *char_type = ASRUtils::TYPE(ASR::make_Allocatable_t(al, x.base.base.loc,
                    ASRUtils::TYPE(ASR::make_String_t(
                        al, x.base.base.loc, 1, nullptr,
                        ASR::string_length_kindType::DeferredLength,
                        ASR::string_physical_typeType::DescriptorString))));
                tmp =  ASR::make_Print_t(al, x.base.base.loc,
                    ASRUtils::EXPR(ASR::make_StringFormat_t(al, x.base.base.loc, nullptr, body.p, body.size(),
                    ASR::string_format_kindType::FormatFortran, dtio_bindings.p,
                    dtio_bindings.size(), dtio_unit, char_type, nullptr)));
                print_statements[tmp] = std::make_pair(&x.base,label);
                return;
            }
            ASR::ttype_t *fmt_type = ASRUtils::TYPE(ASR::make_String_t(
                al, fmt->base.loc, 1,
                ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, fmt->base.loc,
                    format_statements[label].size(),
                    ASRUtils::TYPE(ASR::make_Integer_t(al, fmt->base.loc, 4)))),
                ASR::string_length_kindType::ExpressionLength,
                ASR::string_physical_typeType::DescriptorString));
            ASR::expr_t *fmt_constant = ASRUtils::EXPR(ASR::make_StringConstant_t(
                al, fmt->base.loc, s2c(al, format_statements[label]), fmt_type));
            ASR::ttype_t *type = ASRUtils::TYPE(ASR::make_Allocatable_t(al, x.base.base.loc,
                ASRUtils::TYPE(ASR::make_String_t(
                    al, x.base.base.loc, 1, nullptr,
                    ASR::string_length_kindType::DeferredLength,
                    ASR::string_physical_typeType::DescriptorString))));
            ASR::expr_t* string_format = ASRUtils::EXPR(ASRUtils::make_StringFormat_t_util(al, fmt->base.loc,
                fmt_constant, body.p, body.size(), ASR::string_format_kindType::FormatFortran,
                dtio_bindings.p, dtio_bindings.size(), dtio_unit, type, nullptr));


            tmp = ASR::make_Print_t(al, x.base.base.loc, string_format);
        } else if (!fmt && body.size() == 1
                        && ASR::is_a<ASR::String_t>(*ASRUtils::expr_type(body[0]))
                        && !ASR::is_a<ASR::ImpliedDoLoop_t>(*body[0])
                        ) {
            // A single character item is printed directly, not through a
            // StringFormat, so the leading blank is printed on its own.
            if (list_directed_leading_blank) {
                current_body->push_back(al, ASRUtils::STMT(construct_leading_space(x.base.base.loc)));
            }
            tmp = ASR::make_Print_t(al, x.base.base.loc, body[0]);
        } else {
            ASR::ttype_t *type = ASRUtils::TYPE(ASR::make_Allocatable_t(al, x.base.base.loc,
                ASRUtils::TYPE(ASR::make_String_t(
                    al, x.base.base.loc, 1, nullptr,
                    ASR::string_length_kindType::DeferredLength,
                    ASR::string_physical_typeType::DescriptorString))));
            ASR::string_format_kindType kind = list_directed_leading_blank
                ? ASR::string_format_kindType::FormatFortranLeadingBlank
                : ASR::string_format_kindType::FormatFortran;
            ASR::expr_t* string_format = ASRUtils::EXPR(ASRUtils::make_StringFormat_t_util(al, fmt?fmt->base.loc:x.base.base.loc,
                fmt, body.p, body.size(), kind,
                dtio_bindings.p, dtio_bindings.size(), dtio_unit, type, nullptr));

            Vec<ASR::expr_t*> print_args;
            print_args.reserve(al, 1);
            print_args.push_back(al, string_format);

            tmp = ASR::make_Print_t(al, x.base.base.loc, string_format);
        }
    }

    void visit_If(const AST::If_t &x) {
        all_loops_blocks_nesting++;
        visit_expr(*x.m_test);
        ASR::expr_t *test = cast_assumed_rank_selector(ASRUtils::EXPR(tmp));
        ASR::ttype_t *test_type = ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(test));
        if (!ASR::is_a<ASR::Logical_t>(*test_type)) {
            diag.add(diag::Diagnostic("Expected logical expression in if statement, but recieved " +
                ASRUtils::type_to_str_with_kind(test_type, test) + " instead",
                diag::Level::Error, diag::Stage::Semantic, {
                diag::Label(ASRUtils::type_to_str_with_kind(test_type, test) + " expression, expected logical", {test->base.loc})}));
            all_loops_blocks_nesting--;
            throw SemanticAbort();
        }
        Vec<ASR::stmt_t*> body;
        body.reserve(al, x.n_body);
        transform_stmts(body, x.n_body, x.m_body);
        Vec<ASR::stmt_t*> orelse;
        orelse.reserve(al, x.n_orelse);
        transform_stmts(orelse, x.n_orelse, x.m_orelse);
        tmp = ASR::make_If_t(al, x.base.base.loc, x.m_stmt_name, test, body.p,
                body.size(), orelse.p, orelse.size());
        all_loops_blocks_nesting--;
    }

    void visit_IfArithmetic(const AST::IfArithmetic_t &x) {
        visit_expr(*x.m_test);
        ASR::expr_t *test_int = ASRUtils::EXPR(tmp);
        ASR::ttype_t *test_int_type = ASRUtils::type_get_past_allocatable_pointer(
            ASRUtils::expr_type(test_int));
        bool is_int  = ASR::is_a<ASR::Integer_t>(*test_int_type);
        bool is_real = ASR::is_a<ASR::Real_t>(*test_int_type);
        if (!is_int && !is_real) {
            diag.add(diag::Diagnostic(
                "Arithmetic if (x) requires an integer or real for `x`",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {test_int->base.loc})}));
            throw SemanticAbort();
        }
        if (ASRUtils::contains_function_reference(test_int)) {
            // The test is evaluated once (F2008 8.2.4), so the functions it
            // references are invoked once, and their results are finalized
            // after that (F2018 7.5.6.3 p5): the two comparisons below would
            // otherwise each evaluate the reference.
            std::string tmp_name = current_scope->get_unique_name(
                "__lfortran_arithmetic_if_test");
            ASR::asr_t* tmp_sym = ASRUtils::make_Variable_t_util(
                al, test_int->base.loc, current_scope, s2c(al, tmp_name),
                nullptr, 0, ASR::intentType::Local, nullptr, nullptr,
                ASR::storage_typeType::Default,
                ASRUtils::duplicate_type(al, test_int_type), nullptr,
                current_procedure_abi_type, ASR::Public,
                ASR::presenceType::Required, false);
            current_scope->add_symbol(tmp_name,
                ASR::down_cast<ASR::symbol_t>(tmp_sym));
            ASR::expr_t* tmp_var = ASRUtils::EXPR(ASR::make_Var_t(
                al, test_int->base.loc, ASR::down_cast<ASR::symbol_t>(tmp_sym)));
            current_body->push_back(al, ASRUtils::STMT(
                ASRUtils::make_Assignment_t_util(al, test_int->base.loc,
                    tmp_var, test_int, nullptr, false, false)));
            test_int = tmp_var;
        }
        ASR::expr_t *test_lt, *test_gt;
        int kind = ASRUtils::extract_kind_from_ttype_t(test_int_type);
        if (is_int) {
            ASR::ttype_t *type0 = ASRUtils::TYPE(
                ASR::make_Integer_t(al, x.base.base.loc, kind));
            ASR::expr_t *right = ASRUtils::make_IntegerConstant_util(al,
                x.base.base.loc, 0, type0);
            ASR::ttype_t *type = ASRUtils::TYPE(
                ASR::make_Logical_t(al, x.base.base.loc, compiler_options.po.default_integer_kind));
            ASR::expr_t *value = nullptr;
            test_lt = ASRUtils::EXPR(ASR::make_IntegerCompare_t(al, test_int->base.loc,
                test_int, ASR::cmpopType::Lt, right, type, value));
            test_gt = ASRUtils::EXPR(ASR::make_IntegerCompare_t(al, test_int->base.loc,
                test_int, ASR::cmpopType::Gt, right, type, value));
        } else {
            ASR::ttype_t *type0 = ASRUtils::TYPE(
                ASR::make_Real_t(al, x.base.base.loc, kind));
            ASR::expr_t *right = ASRUtils::EXPR(ASR::make_RealConstant_t(al,
                x.base.base.loc, 0, type0));
            ASR::ttype_t *type = ASRUtils::TYPE(
                ASR::make_Logical_t(al, x.base.base.loc, compiler_options.po.default_integer_kind));
            ASR::expr_t *value = nullptr;
            test_lt = ASRUtils::EXPR(ASR::make_RealCompare_t(al, test_int->base.loc,
                test_int, ASR::cmpopType::Lt, right, type, value));
            test_gt = ASRUtils::EXPR(ASR::make_RealCompare_t(al, test_int->base.loc,
                test_int, ASR::cmpopType::Gt, right, type, value));
        }
        Vec<ASR::stmt_t*> body;
        body.reserve(al, 1);
        body.push_back(al, ASRUtils::STMT(
            ASR::make_GoTo_t(al, x.base.base.loc, x.m_lt_label,
                s2c(al, std::to_string(x.m_lt_label)))));
        Vec<ASR::stmt_t*> orelse;
        orelse.reserve(al, 1);

        Vec<ASR::stmt_t*> body_gt;
        body_gt.reserve(al, 1);
        body_gt.push_back(al, ASRUtils::STMT(
            ASR::make_GoTo_t(al, x.base.base.loc, x.m_gt_label,
                s2c(al, std::to_string(x.m_gt_label)))));
        Vec<ASR::stmt_t*> orelse_gt;
        orelse_gt.reserve(al, 1);
        orelse_gt.push_back(al, ASRUtils::STMT(
            ASR::make_GoTo_t(al, x.base.base.loc, x.m_eq_label,
                s2c(al, std::to_string(x.m_eq_label)))));

        orelse.push_back(al, ASRUtils::STMT(
            ASR::make_If_t(al, x.base.base.loc, x.m_stmt_name, test_gt, body_gt.p,
                body_gt.size(), orelse_gt.p, orelse_gt.size())));
        tmp = ASR::make_If_t(al, x.base.base.loc, x.m_stmt_name, test_lt, body.p,
                body.size(), orelse.p, orelse.size());
    }

    void visit_Where(const AST::Where_t &x) {
        visit_expr(*x.m_test);
        ASR::expr_t *test = ASRUtils::EXPR(tmp);
        // The bodies below run only for the elements the mask selects, so a
        // statement they need which must run whatever the mask selects is
        // emitted into the body that holds this construct. A nested `where`
        // is masked too, so the outermost one is the one to remember.
        Vec<ASR::stmt_t*>* body_enclosing_where_copy = body_enclosing_where;
        if (body_enclosing_where == nullptr) {
            body_enclosing_where = current_body;
        }
        Vec<ASR::stmt_t*> body;
        body.reserve(al, x.n_body);
        transform_stmts(body, x.n_body, x.m_body);
        Vec<ASR::stmt_t*> orelse;
        orelse.reserve(al, x.n_orelse);
        transform_stmts(orelse, x.n_orelse, x.m_orelse);
        body_enclosing_where = body_enclosing_where_copy;
        if (ASRUtils::is_array(ASRUtils::expr_type(test))) {
            ASR::ttype_t *test_type = ASRUtils::type_get_past_allocatable_pointer(
                ASRUtils::expr_type(test));
            if (ASR::is_a<ASR::Logical_t>(*ASRUtils::extract_type(test_type))) {
                // verify that `test` is *not* the ttype of an expression as we then
                // are sure that it is a single standalone logical array
                if  (!ASR::is_a<ASR::IntegerCompare_t>(*test)
                    && !ASR::is_a<ASR::RealCompare_t>(*test)
                    && !ASR::is_a<ASR::LogicalBinOp_t>(*test)) {
                        // Rewrite into a form "X == true" as a workaround
                        // until https://github.com/lfortran/lfortran/issues/4330 is fixed
                        int logical_kind = ASRUtils::extract_kind_from_ttype_t(test_type);
                        ASR::expr_t* logical_true = ASRUtils::EXPR(
                                                        ASR::make_LogicalConstant_t(al, x.base.base.loc, true,
                                                        ASRUtils::TYPE(ASR::make_Logical_t(al, x.base.base.loc, logical_kind))));
                        test = ASRUtils::EXPR(ASR::make_LogicalBinOp_t(al, x.base.base.loc, test,
                                    ASR::logicalbinopType::Eqv, logical_true, test_type, nullptr));
                }
            } else {
                diag.add(Diagnostic(
                    "the first array argument to `where` must be of type logical",
                    Level::Error, Stage::Semantic, {
                        Label("",{test->base.loc})
                    }));
                throw SemanticAbort();
            }
        } else {
            diag.add(Diagnostic(
                "the argument to `where` must be an array",
                Level::Error, Stage::Semantic, {
                    Label("",{test->base.loc})
                }));
            throw SemanticAbort();
        }
        tmp = ASR::make_Where_t(al, x.base.base.loc, test, body.p, body.size(), orelse.p, orelse.size());
    }

    void visit_WhileLoop(const AST::WhileLoop_t &x) {
        all_loops_blocks_nesting += 1;
        LoopScope loop_scope(in_loop, in_do_concurrent, enclosing_loops,
            x.m_stmt_name, false);
        // Statements the condition needs (e.g. associating the
        // procedure-pointer temporary of a call through an implicit
        // interface) must run before every evaluation of the condition.
        Vec<ASR::stmt_t*> test_stmts;
        test_stmts.reserve(al, 1);
        {
            CurrentBodyScope body_scope(*this, &test_stmts, current_scope);
            visit_expr(*x.m_test);
        }
        ASR::expr_t *test = cast_assumed_rank_selector(ASRUtils::EXPR(tmp));
        Vec<ASR::stmt_t*> body;
        body.reserve(al, x.n_body + test_stmts.size() + 1);
        if (test_stmts.size() > 0) {
            // do while (.true.)
            //     <test_stmts>
            //     if (.not. test) exit
            //     <body>
            // end do
            const Location &loc = test->base.loc;
            ASR::ttype_t* logical_type = ASRUtils::expr_type(test);
            for (size_t i = 0; i < test_stmts.size(); i++) {
                body.push_back(al, test_stmts[i]);
            }
            Vec<ASR::stmt_t*> exit_body;
            exit_body.reserve(al, 1);
            exit_body.push_back(al, ASRUtils::STMT(ASR::make_Exit_t(al, loc, x.m_stmt_name)));
            ASR::expr_t* not_test = ASRUtils::EXPR(ASR::make_LogicalNot_t(al, loc, test,
                ASRUtils::expr_type(test), nullptr));
            body.push_back(al, ASRUtils::STMT(ASR::make_If_t(al, loc, nullptr, not_test,
                exit_body.p, exit_body.size(), nullptr, 0)));
            test = ASRUtils::EXPR(ASR::make_LogicalConstant_t(al, loc, true, logical_type));
        }
        transform_stmts(body, x.n_body, x.m_body);
        tmp = ASR::make_WhileLoop_t(al, x.base.base.loc, x.m_stmt_name, test, body.p,
                body.size(), nullptr, 0);
        all_loops_blocks_nesting -= 1;
    }

    #define cast_as_loop_var(conv_candidate) \
        ASR::ttype_t *des_type = ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(var)); \
        ASR::ttype_t *src_type = ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(*conv_candidate)); \
        ImplicitCastRules::set_converted_value(al, x.base.base.loc, conv_candidate, src_type, des_type, diag);

    void visit_DoLoop(const AST::DoLoop_t &x) {
        visit_do_loop(x, false);
    }

    void visit_InferDoLoop(const AST::InferDoLoop_t &x) {
        visit_do_loop(x, true);
    }

    template <typename Loop>
    void visit_do_loop(const Loop &x, bool infer) {
        char* loop_name = x.m_stmt_name;
        if (loop_name) {
            std::string loop_name_str = to_lower(loop_name);
            if (current_scope->get_symbol(loop_name_str) != nullptr) {
                diag.add(Diagnostic(
                    "DO loop label '" + loop_name_str + "' already defined",
                    Level::Error, Stage::Semantic, {
                        Label("",{x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
        }
        ASR::expr_t *var, *start, *end;
        ASR::ttype_t* type = nullptr;
        var = start = end = nullptr;
        if (infer) {
            warn_inferred_declaration(x.base.base.loc);
            const Location &var_loc = x.m_var_loc ? *x.m_var_loc : x.base.base.loc;
            check_inferred_variable_name(x.m_var, var_loc);
            visit_expr(*x.m_start);
            start = ASRUtils::EXPR(tmp);
            check_inferred_loop_start(start);
            auto* name = AST::down_cast2<AST::Name_t>(AST::make_Name_t(
                al, var_loc, x.m_var, nullptr, 0));
            infer_type_and_declare(name, x.m_start, start);
        }
        LoopScope loop_scope(in_loop, in_do_concurrent, enclosing_loops,
            loop_name, false);
        all_loops_blocks_nesting += 1;
        if (x.m_var) {
            const Location &var_loc = x.m_var_loc ? *x.m_var_loc : x.base.base.loc;
            var = ASRUtils::EXPR(resolve_variable(var_loc, to_lower(x.m_var)));
        }
        // A deferred type of a template has no conversion to or from the
        // integer type of the loop control, so reject it before the loop
        // control expressions are converted to the type of the DO variable.
        auto check_loop_control_type = [&](ASR::expr_t *e, const std::string &what) {
            ASR::ttype_t *e_type = ASRUtils::expr_type(e);
            if (ASRUtils::is_type_parameter(*e_type)) {
                diag.semantic_error_label(
                    what + " must be integer, not "
                        + ASRUtils::type_to_str_fortran_expr(e_type, e),
                    {e->base.loc}, "");
                all_loops_blocks_nesting -= 1;
                throw SemanticAbort();
            }
        };
        if (var) {
            check_loop_control_type(var, "DO variable");
        }
        if (x.m_start) {
            if (!start) {
                visit_expr(*x.m_start);
                start = ASRUtils::EXPR(tmp);
            }
            check_loop_control_type(start, "start expression in DO loop");
            type = ASRUtils::type_get_past_allocatable_pointer(
                ASRUtils::expr_type(start));
            if (!ASR::is_a<ASR::Integer_t>(*type)) {
                diag.semantic_warning_label(
                    "Start expression in DO loop must be integer",
                    {start->base.loc},
                    ""
                );
            }
            cast_as_loop_var(&start);
        }
        if (x.m_end) {
            visit_expr(*x.m_end);
            end = ASRUtils::EXPR(tmp);
            check_loop_control_type(end, "end expression in DO loop");
            type = ASRUtils::type_get_past_allocatable_pointer(
                ASRUtils::expr_type(end));
            if (!ASR::is_a<ASR::Integer_t>(*type)) {
                diag.semantic_warning_label(
                    "End expression in DO loop must be integer",
                    {end->base.loc},
                    ""
                );
            }
            cast_as_loop_var(&end);
        }

        ASR::expr_t* increment;
        if (x.m_increment) {
            visit_expr(*x.m_increment);
            increment = ASRUtils::EXPR(tmp);
            check_loop_control_type(increment, "step expression in DO loop");
            // Check that the increment is not zero
            if (ASR::is_a<ASR::IntegerConstant_t>(*increment)) {
                if (lf_i128_is_zero(ASRUtils::extract_int128_value(increment))) {
                    diag.add(Diagnostic(
                        "Step expression (Increment) in DO loop cannot be zero",
                        Level::Error, Stage::Semantic, {
                            Label("",{increment->base.loc})
                        }));
                    throw SemanticAbort();
                }
            } else {
                type = ASRUtils::type_get_past_allocatable_pointer(
                    ASRUtils::expr_type(increment));
                if (!ASR::is_a<ASR::Integer_t>(*type)) {
                    diag.semantic_warning_label(
                        "Step expression (increment) in DO loop must be integer",
                        {increment->base.loc},
                        ""
                    );
                }
            }
            cast_as_loop_var(&increment);
        } else {
            increment = nullptr;
        }

        if (var) {
            do_variable_assigned(x.m_var);
            if (ASR::is_a<ASR::Var_t>(*var)) {
                ASR::Var_t* loop_var = ASR::down_cast<ASR::Var_t>(var);
                ASR::symbol_t* loop_var_sym = loop_var->m_v;
                do_loop_variables.push_back(loop_var_sym);
            }
        }
        Vec<ASR::stmt_t*> body;
        body.reserve(al, x.n_body);
        transform_stmts(body, x.n_body, x.m_body);
        if (x.m_do_label != 0) {
            // Legacy `DO <label> ... <label> CONTINUE` (and the equivalent
            // `DO ... <label> END DO`) are normalised at the AST level to
            // a DoLoop carrying `do_label = <label>` with the trailing
            // `<label> CONTINUE` dropped from the body. Append a GoToTarget
            // at the end of the loop body so any `GO TO <label>` (or other
            // branch reference to that label) resolves to a point inside
            // the active DO range, preserving cycle semantics
            // (F2018 §11.1.7.5).
            //
            // Skip this when the body already ends with a statement that
            // carries `m_do_label` (e.g. legacy DO termination on a
            // non-CONTINUE statement: `do 10 k=0,n / ... / 10 dy(k)=...`):
            // `transform_stmts` already inserted a `GoToTarget(do_label)`
            // before that labelled statement, so a second one here would
            // re-define the same label.
            bool already_targeted = false;
            for (size_t i=0; i<x.n_body; i++) {
                if (!AST::is_kind(*x.m_body[i], AST::DeclStmtKind::Statement)) continue;
                if (stmt_label(x.m_body[i]) == x.m_do_label) {
                    already_targeted = true;
                    break;
                }
            }
            if (!already_targeted && x.n_body > 0) {
                AST::decl_stmt_t *last_stmt = x.m_body[x.n_body - 1];
                // A DO WHILE loop has the shared label on a statement at the
                // end of its body
                while (last_stmt->type == AST::decl_stmtType::WhileLoop) {
                    AST::WhileLoop_t *inner_while = AST::down_cast<AST::WhileLoop_t>(last_stmt);
                    if (inner_while->n_body == 0) break;
                    last_stmt = inner_while->m_body[inner_while->n_body - 1];
                    if (stmt_label(last_stmt) == x.m_do_label) {
                        already_targeted = true;
                        break;
                    }
                }
                if (last_stmt->type == AST::decl_stmtType::DoLoop) {
                    AST::DoLoop_t *inner_do = AST::down_cast<AST::DoLoop_t>(last_stmt);
                    if (inner_do->m_do_label == x.m_do_label) {
                        // The inner loop shares this label and will emit the target.
                        // Flag it true so the outer loop doesn't emit a duplicate!
                        already_targeted = true; 
                    }
                }
            }
            
            if (!already_targeted) {
                ASR::asr_t *gt = ASR::make_GoToTarget_t(al, x.base.base.loc,
                    x.m_do_label, s2c(al, std::to_string(x.m_do_label)));
                body.push_back(al, ASR::down_cast<ASR::stmt_t>(gt));
            }
        }
        
        ASR::do_loop_head_t head;
        head.m_v = var;
        head.m_start = start;
        head.m_end = end;
        head.m_increment = increment;
        if (head.m_v != nullptr && ASRUtils::is_real(
                *ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(head.m_v)))) {
            // Legacy Fortran 77/90 real-valued DO loop:
            //   m1 = start; m2 = end; m3 = step (default 1.0)
            //   cnt = max(int((m2 - m1 + m3) / m3, kind=8), 0_8)
            //   var = m1
            //   do idx = 1_8, cnt
            //       if (idx > 1_8) var = var + m3
            //       <body>
            //   end do
            //   if (cnt > 0_8 .and. idx > cnt) var = var + m3
            const Location &loc = x.base.base.loc;
            ASR::ttype_t *real_type = ASRUtils::type_get_past_allocatable_pointer(
                ASRUtils::expr_type(head.m_v));
            ASR::ttype_t *i64_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 8));
            ASRUtils::ASRBuilder b(al, loc);
            ASRUtils::ExprStmtDuplicator dup(al);

            ASR::expr_t *m1 = b.Variable(current_scope,
                current_scope->get_unique_name("__do_real_start"), real_type, ASRUtils::intent_local);
            ASR::expr_t *m2 = b.Variable(current_scope,
                current_scope->get_unique_name("__do_real_end"), real_type, ASRUtils::intent_local);
            ASR::expr_t *m3 = b.Variable(current_scope,
                current_scope->get_unique_name("__do_real_step"), real_type, ASRUtils::intent_local);
            ASR::expr_t *cnt = b.Variable(current_scope,
                current_scope->get_unique_name("__do_real_count"), i64_type, ASRUtils::intent_local);
            ASR::expr_t *idx = b.Variable(current_scope,
                current_scope->get_unique_name("__do_real_idx"), i64_type, ASRUtils::intent_local);

            ASR::expr_t *step_expr = head.m_increment
                ? head.m_increment
                : ASRUtils::EXPR(ASR::make_RealConstant_t(al, loc, 1.0, real_type));
            tmp_vec.push_back((ASR::asr_t*)b.Assignment(m1, head.m_start));
            tmp_vec.push_back((ASR::asr_t*)b.Assignment(m2, head.m_end));
            tmp_vec.push_back((ASR::asr_t*)b.Assignment(m3, step_expr));

            ASR::expr_t *num = b.Add(b.Sub(m2, m1), m3);
            ASR::expr_t *quot = b.Div(num, m3);
            ASR::expr_t *cnt_expr = ASRUtils::EXPR(ASR::make_Cast_t(
                al, loc, quot, ASR::cast_kindType::RealToInteger, i64_type, nullptr, nullptr));
            tmp_vec.push_back((ASR::asr_t*)b.Assignment(cnt, cnt_expr));
            tmp_vec.push_back((ASR::asr_t*)b.If(b.Lt(cnt, b.i64(0)), {
                b.Assignment(cnt, b.i64(0))
            }, {}));
            tmp_vec.push_back((ASR::asr_t*)b.Assignment(dup.duplicate_expr(head.m_v), m1));

            Vec<ASR::stmt_t*> new_body;
            new_body.reserve(al, body.size() + 1);
            new_body.push_back(al, b.If(b.Gt(idx, b.i64(1)), {
                b.Assignment(dup.duplicate_expr(head.m_v),
                    b.Add(dup.duplicate_expr(head.m_v), m3))
            }, {}));
            for (size_t i = 0; i < body.size(); i++) {
                new_body.push_back(al, body[i]);
            }

            ASR::do_loop_head_t int_head;
            int_head.loc = head.m_v->base.loc;
            int_head.m_v = idx;
            int_head.m_start = b.i64(1);
            int_head.m_end = cnt;
            int_head.m_increment = nullptr;
            ASR::asr_t *loop_asr = ASRUtils::make_DoLoop_t_util(al, loc, x.m_stmt_name,
                int_head, new_body.p, new_body.size(), nullptr, 0);
            do_loop_ended(*ASR::down_cast2<ASR::DoLoop_t>(loop_asr));
            tmp_vec.push_back(loop_asr);

            tmp_vec.push_back((ASR::asr_t*)b.If(b.And(b.Gt(cnt, b.i64(0)), b.Gt(idx, cnt)), {
                b.Assignment(dup.duplicate_expr(head.m_v),
                    b.Add(dup.duplicate_expr(head.m_v), m3))
            }, {}));

            if (do_loop_variables.size() > 0) {
                do_loop_variables.pop_back();
            }
            tmp = nullptr;
        } else if (head.m_v != nullptr) {
            head.loc = head.m_v->base.loc;
            tmp = ASRUtils::make_DoLoop_t_util(al, x.base.base.loc, x.m_stmt_name,
                head, body.p, body.size(), nullptr, 0);
            do_loop_ended(*ASR::down_cast2<ASR::DoLoop_t>(tmp));
            if (do_loop_variables.size() > 0) {
                do_loop_variables.pop_back();
            }
        } else {
            ASR::ttype_t* cond_type
                = ASRUtils::TYPE(ASR::make_Logical_t(al, x.base.base.loc, compiler_options.po.default_integer_kind));
            ASR::expr_t* cond = ASRUtils::EXPR(
                ASR::make_LogicalConstant_t(al, x.base.base.loc, true, cond_type));
            tmp = ASR::make_WhileLoop_t(al, x.base.base.loc, x.m_stmt_name, cond, body.p, body.size(), nullptr, 0);
        }
        all_loops_blocks_nesting -= 1;
    }

    // Lower the optional scalar mask of a FORALL / DO CONCURRENT header into an
    // `if` wrapped around the loop body, so that the body only executes for the
    // index values that satisfy the mask.
    ASR::stmt_t* mask_to_if(AST::expr_t &ast_mask, Vec<ASR::stmt_t*> &body) {
        visit_expr(ast_mask);
        ASR::expr_t *test = ASRUtils::EXPR(tmp);
        ASR::ttype_t *test_type = ASRUtils::type_get_past_allocatable_pointer(
            ASRUtils::expr_type(test));
        if (!ASR::is_a<ASR::Logical_t>(*test_type)) {
            diag.add(diag::Diagnostic("Expected logical expression as mask, but received " +
                ASRUtils::type_to_str_with_kind(test_type, test) + " instead",
                diag::Level::Error, diag::Stage::Semantic, {
                diag::Label(ASRUtils::type_to_str_with_kind(test_type, test) +
                    " expression, expected logical", {test->base.loc})}));
            throw SemanticAbort();
        }
        return ASRUtils::STMT(ASR::make_If_t(al, test->base.loc, nullptr, test,
            body.p, body.size(), nullptr, 0));
    }

    ASR::stmt_t* mask_to_if(AST::expr_t &ast_mask, ASR::stmt_t *stmt) {
        Vec<ASR::stmt_t*> body;
        body.reserve(al, 1);
        body.push_back(al, stmt);
        return mask_to_if(ast_mask, body);
    }

    // Replace `body` with the single `if` statement guarding it.
    void apply_mask(AST::expr_t &ast_mask, Vec<ASR::stmt_t*> &body) {
        ASR::stmt_t *if_stmt = mask_to_if(ast_mask, body);
        Vec<ASR::stmt_t*> masked_body;
        masked_body.reserve(al, 1);
        masked_body.push_back(al, if_stmt);
        body = masked_body;
    }

    void visit_DoConcurrentLoop(const AST::DoConcurrentLoop_t &x) {
        all_loops_blocks_nesting += 1;
        LoopScope loop_scope(in_loop, in_do_concurrent, enclosing_loops,
            x.m_stmt_name, true);
        Vec<ASR::do_loop_head_t> heads;  // Create a vector of loop heads
        heads.reserve(al,x.n_control);
        AST::decl_attribute_t *current_type = nullptr;
        std::vector<std::pair<std::string, ASR::symbol_t*>> index_bindings;
        for(size_t i=0;i<x.n_control;i++) {
            AST::ConcurrentControl_t &h = *(AST::ConcurrentControl_t*) x.m_control[i];
            if (! h.m_var) {
                diag.add(Diagnostic(
                    "Do loop: loop variable is required for now",
                    Level::Error, Stage::Semantic, {
                        Label("",{x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
            if (! h.m_start) {
                diag.add(Diagnostic(
                    "Do loop: start condition required for now",
                    Level::Error, Stage::Semantic, {
                        Label("",{x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
            if (! h.m_end) {
                diag.add(Diagnostic(
                    "Do loop: end condition required for now",
                    Level::Error, Stage::Semantic, {
                        Label("",{x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
            std::string var_name = to_lower(h.m_var);
            if (h.m_type) {
                current_type = h.m_type;
            }
            // The index-name has the scope of the construct (F2018 19.4), so
            // it is a new variable, distinct from any entity of the same name
            // in the enclosing scope. Without a type-spec it has the type the
            // name has in the enclosing scope.
            ASR::ttype_t *index_type = nullptr;
            if (current_type) {
                Vec<ASR::dimension_t> dims;
                dims.reserve(al, 1);
                ASR::symbol_t *type_declaration;
                index_type = determine_type(x.base.base.loc, var_name, current_type, false, false,
                                            dims, nullptr, type_declaration, ASR::abiType::Source);
            } else {
                ASR::expr_t *outer_var = ASRUtils::EXPR(resolve_variable(x.base.base.loc, var_name));
                index_type = ASRUtils::duplicate_type(al,
                    ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(outer_var)));
            }
            // Keep the internal binding outside the source identifier
            // namespace: even an undeclared, implicitly typed name must not
            // resolve to it. Assign a printable name after all bodies.
            std::string index_name = current_scope->get_unique_name("~" + var_name + "__dc", false);
            ASR::symbol_t *index_sym = ASR::down_cast<ASR::symbol_t>(
                ASRUtils::make_Variable_t_util(al, x.base.base.loc, current_scope, s2c(al, index_name),
                    nullptr, 0, ASR::intentType::Local, nullptr, nullptr, ASR::storage_typeType::Default,
                    index_type, nullptr, ASR::abiType::Source, ASR::Public, ASR::presenceType::Required, false));
            current_scope->add_symbol(index_name, index_sym);
            index_bindings.push_back({var_name, index_sym});
            dc_index_source_names[index_sym] = var_name;
            dc_indices.push_back(ASR::down_cast<ASR::Variable_t>(index_sym));
            ASR::expr_t *var = ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc, index_sym));
            visit_expr(*h.m_start);
            ASR::expr_t *start = ASRUtils::EXPR(tmp);
            visit_expr(*h.m_end);
            ASR::expr_t *end = ASRUtils::EXPR(tmp);
            ASR::expr_t *increment;
            if (h.m_increment) {
                visit_expr(*h.m_increment);
                increment = ASRUtils::EXPR(tmp);
            } else {
                increment = nullptr;
            }
            ASR::ttype_t *var_type = ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(var));
            ASR::ttype_t *start_type = ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(start));
            ImplicitCastRules::set_converted_value(al, x.base.base.loc, &start, start_type, var_type, diag);
            ASR::ttype_t *end_type = ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(end));
            ImplicitCastRules::set_converted_value(al, x.base.base.loc, &end, end_type, var_type, diag);
            if (increment) {
                ASR::ttype_t *inc_type = ASRUtils::type_get_past_allocatable(ASRUtils::expr_type(increment));
                ImplicitCastRules::set_converted_value(al, x.base.base.loc, &increment, inc_type, var_type, diag);
            }
            ASR::do_loop_head_t head;
            head.m_v = var;
            head.m_start = start;
            head.m_end = end;
            head.m_increment = increment;
            head.loc = head.m_v->base.loc;
            heads.push_back(al, head);
        }
        // Inside the construct (body, mask and locality specs) the index
        // names refer to the new index variables.
        ConstructNameBindings index_scope(current_scope, index_bindings);
        Vec<ASR::stmt_t*> body;
        body.reserve(al, x.n_body);
        transform_stmts(body, x.n_body, x.m_body);
        if (x.m_mask) {
            apply_mask(*x.m_mask, body);
        }
        Vec<ASR::reduction_expr_t> reductions; reductions.reserve(al, 1);
        Vec<ASR::expr_t*> shared_expr; shared_expr.reserve(al, 1);
        Vec<ASR::expr_t*> local_expr; local_expr.reserve(al, 1);
        for (size_t i = 0; i < x.n_locality; i++ ) {
            AST::concurrent_locality_t *locality = x.m_locality[i];
            if ( locality->type == AST::concurrent_localityType::ConcurrentReduce ) {
                AST::ConcurrentReduce_t *reduce = AST::down_cast<AST::ConcurrentReduce_t>(locality);
                AST::reduce_opType op = reduce->m_op;
                for ( size_t j = 0; j < reduce->n_vars; j++ ) {
                    ASR::reduction_expr_t red; red.loc = x.base.base.loc;
                    if ( op == AST::reduce_opType::ReduceAdd ) {
                        red.m_op = ASR::reduction_opType::ReduceAdd;
                    } else if ( op == AST::reduce_opType::ReduceMAX ) {
                        red.m_op = ASR::reduction_opType::ReduceMAX;
                    } else if ( op == AST::reduce_opType::ReduceMIN ) {
                        red.m_op = ASR::reduction_opType::ReduceMIN;
                    } else if ( op == AST::reduce_opType::ReduceMul ) {
                        red.m_op = ASR::reduction_opType::ReduceMul;
                    } else if ( op == AST::reduce_opType::ReduceIAND ) {
                        red.m_op = ASR::reduction_opType::ReduceIAND;
                    } else if ( op == AST::reduce_opType::ReduceIOR ) {
                        red.m_op = ASR::reduction_opType::ReduceIOR;
                    } else if ( op == AST::reduce_opType::ReduceIEOR ) {
                        red.m_op = ASR::reduction_opType::ReduceIEOR;
                    } else if ( op == AST::reduce_opType::ReduceAND ) {
                        red.m_op = ASR::reduction_opType::ReduceAND;
                    } else if ( op == AST::reduce_opType::ReduceOR ) {
                        red.m_op = ASR::reduction_opType::ReduceOR;
                    } else if ( op == AST::reduce_opType::ReduceEQV ) {
                        red.m_op = ASR::reduction_opType::ReduceEQV;
                    } else if ( op == AST::reduce_opType::ReduceNEQV ) {
                        red.m_op = ASR::reduction_opType::ReduceNEQV;
                    } else {
                        diag.add(Diagnostic(
                            "Unknown reduction operation",
                            Level::Error, Stage::Semantic, {
                                Label("",{x.base.base.loc})
                            }));
                        throw SemanticAbort();
                    }
                    ASR::symbol_t *red_sym = current_scope->resolve_symbol(to_lower(reduce->m_vars[j]));
                    red.m_arg = ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc, red_sym));
                    std::string logical_op;
                    if ( op == AST::reduce_opType::ReduceAND ) {
                        logical_op = ".and.";
                    } else if ( op == AST::reduce_opType::ReduceOR ) {
                        logical_op = ".or.";
                    } else if ( op == AST::reduce_opType::ReduceEQV ) {
                        logical_op = ".eqv.";
                    } else if ( op == AST::reduce_opType::ReduceNEQV ) {
                        logical_op = ".neqv.";
                    }
                    ASR::ttype_t *red_type = red_sym ? ASRUtils::expr_type(red.m_arg) : nullptr;
                    if ( !logical_op.empty() && red_type && !ASRUtils::is_logical(*red_type) ) {
                        diag.add(Diagnostic(
                            "reduction variable '" + std::string(reduce->m_vars[j])
                            + "' for operator " + logical_op
                            + " must be of type logical, found "
                            + ASRUtils::type_to_str_with_kind(red_type, red.m_arg),
                            Level::Error, Stage::Semantic, {
                                Label("", {reduce->base.base.loc})
                            }));
                        continue;
                    }
                    reductions.push_back(al, red);
                }
            } else if ( locality->type == AST::concurrent_localityType::ConcurrentShared ) {
                AST::ConcurrentShared_t *shared = AST::down_cast<AST::ConcurrentShared_t>(locality);
                for ( size_t j = 0; j < shared->n_vars; j++ ) {
                    shared_expr.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc, current_scope->resolve_symbol(to_lower(shared->m_vars[j])))));
                }
            } else if ( locality->type == AST::concurrent_localityType::ConcurrentLocal ) {
                AST::ConcurrentLocal_t *private_ = AST::down_cast<AST::ConcurrentLocal_t>(locality);
                for ( size_t j = 0; j < private_->n_vars; j++ ) {
                    // check if loop variable is part of local expr
                    for(size_t k=0;k<x.n_control;k++) {
                        AST::ConcurrentControl_t &h = *(AST::ConcurrentControl_t*) x.m_control[k];
                        ASR::expr_t *var = ASRUtils::EXPR(resolve_variable(x.base.base.loc, to_lower(h.m_var)));
                        if (current_scope->resolve_symbol(to_lower(private_->m_vars[j])) == ASR::down_cast<ASR::Var_t>(var)->m_v ) {
                            diag.add(Diagnostic(
                                "Do concurrent loop variable `" + std::string(private_->m_vars[j]) + "` cannot be part of local expression",
                                Level::Error, Stage::Semantic, {
                                    Label("",{private_->base.base.loc})
                                }));
                            throw SemanticAbort();
                        }
                    }
                    local_expr.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc, current_scope->resolve_symbol(to_lower(private_->m_vars[j])))));
                }
            }
        }
        tmp = ASRUtils::make_DoConcurrentLoop_t_util(al, x.base.base.loc, heads.p, heads.n, shared_expr.p, shared_expr.n, local_expr.p, local_expr.n, reductions.p, reductions.n, body.p,
                body.size());
        all_loops_blocks_nesting -= 1;
    }

    void visit_ForAllSingle(const AST::ForAllSingle_t &x) {
        all_loops_blocks_nesting += 1;
        for (size_t i = 0; i < x.n_control; i++) {
            AST::ConcurrentControl_t &h = *(AST::ConcurrentControl_t*) x.m_control[i];
            if (! h.m_var) {
                diag.add(Diagnostic(
                    "Forall statement: loop variable is required",
                    Level::Error, Stage::Semantic, {
                        Label("",{x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
            if (! h.m_start) {
                diag.add(Diagnostic(
                    "Forall statement: start condition is required",
                    Level::Error, Stage::Semantic, {
                        Label("",{x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
            if (! h.m_end) {
                diag.add(Diagnostic(
                    "Forall statement: end condition is required",
                    Level::Error, Stage::Semantic, {
                        Label("",{x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
        }
        for (size_t i = 0; i < x.n_control; i++) {
            do_variable_assigned(((AST::ConcurrentControl_t*) x.m_control[i])->m_var);
        }

        // Build the innermost assignment statement
        this->visit_decl_stmt(*x.m_assign);
        LCOMPILERS_ASSERT(tmp) // TODO Handle constant array
        ASR::stmt_t* inner_stmt = ASRUtils::STMT(tmp);

        // The mask guards the assignment, inside all the index loops
        if (x.m_mask) {
            inner_stmt = mask_to_if(*x.m_mask, inner_stmt);
        }

        // Nest ForAllSingle nodes from innermost to outermost
        for (size_t i = x.n_control; i-- > 0;) {
            AST::ConcurrentControl_t &h = *(AST::ConcurrentControl_t*) x.m_control[i];
            ASR::expr_t *var = ASRUtils::EXPR(
                resolve_variable(x.base.base.loc, to_lower(h.m_var))
            );
            visit_expr(*h.m_start);
            ASR::expr_t *start = ASRUtils::EXPR(tmp);
            visit_expr(*h.m_end);
            ASR::expr_t *end = ASRUtils::EXPR(tmp);
            ASR::expr_t *increment;
            if (h.m_increment) {
                visit_expr(*h.m_increment);
                increment = ASRUtils::EXPR(tmp);
            } else {
                increment = nullptr;
            }
            ASR::do_loop_head_t head;
            head.m_v = var;
            head.m_start = start;
            head.m_end = end;
            head.m_increment = increment;
            head.loc = head.m_v->base.loc;
            tmp = ASRUtils::make_ForAllSingle_t_util(al, x.base.base.loc, head, inner_stmt);
            inner_stmt = ASRUtils::STMT(tmp);
        }
        all_loops_blocks_nesting -= 1;
    }

    void visit_ForAll(const AST::ForAll_t &x) {
        all_loops_blocks_nesting += 1;
        for (size_t i = 0; i < x.n_control; i++) {
            AST::ConcurrentControl_t &h = *(AST::ConcurrentControl_t*) x.m_control[i];
            if (!h.m_var) {
                diag.add(Diagnostic(
                    "Forall block: loop variable is required",
                    Level::Error, Stage::Semantic, {
                        Label("", {x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
            if (!h.m_start) {
                diag.add(Diagnostic(
                    "Forall block: start condition is required",
                    Level::Error, Stage::Semantic, {
                        Label("", {x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
            if (!h.m_end) {
                diag.add(Diagnostic(
                    "Forall block: end condition is required",
                    Level::Error, Stage::Semantic, {
                        Label("", {x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
        }
        for (size_t i = 0; i < x.n_control; i++) {
            do_variable_assigned(((AST::ConcurrentControl_t*) x.m_control[i])->m_var);
        }

        Vec<ASR::do_loop_head_t> heads;
        heads.reserve(al, x.n_control);
        for (size_t i = 0; i < x.n_control; i++) {
            AST::ConcurrentControl_t &h = *(AST::ConcurrentControl_t*) x.m_control[i];
            ASR::expr_t *var = ASRUtils::EXPR(resolve_variable(x.base.base.loc, to_lower(h.m_var)));
            visit_expr(*h.m_start);
            ASR::expr_t *start = ASRUtils::EXPR(tmp);
            visit_expr(*h.m_end);
            ASR::expr_t *end = ASRUtils::EXPR(tmp);
            ASR::expr_t *increment;
            if (h.m_increment) {
                visit_expr(*h.m_increment);
                increment = ASRUtils::EXPR(tmp);
            } else {
                increment = nullptr;
            }
            ASR::do_loop_head_t head;
            head.m_v = var;
            head.m_start = start;
            head.m_end = end;
            head.m_increment = increment;
            head.loc = head.m_v->base.loc;
            heads.push_back(al, head);
        }

        if (x.n_body == 1) {
            this->visit_decl_stmt(*x.m_body[0]);
            ASR::stmt_t* stmt = ASRUtils::STMT(tmp);
            if (x.m_mask) {
                stmt = mask_to_if(*x.m_mask, stmt);
            }
            for (size_t i = heads.size(); i-- > 0;) {
                tmp = ASRUtils::make_ForAllSingle_t_util(al, x.base.base.loc, heads.p[i], stmt);
                stmt = ASRUtils::STMT(tmp);
            }
        } else {
            Vec<ASR::stmt_t*> body;
            body.reserve(al, x.n_body);
            transform_stmts(body, x.n_body, x.m_body);
            if (x.m_mask) {
                apply_mask(*x.m_mask, body);
            }
            tmp = ASRUtils::make_DoConcurrentLoop_t_util(al, x.base.base.loc, heads.p, heads.n,
                nullptr, 0, nullptr, 0, nullptr, 0, body.p, body.size());
        }
        all_loops_blocks_nesting -= 1;
    }

    void visit_Exit(const AST::Exit_t &x) {
        if (x.m_stmt_name == nullptr) {
            // Without a construct name, EXIT belongs to the innermost
            // enclosing DO construct; BLOCK, IF, SELECT, ... do not count.
            if (!in_loop) {
                diag.add(Diagnostic("`exit` statements without a construct name cannot be outside of loops",
                                    Level::Error,
                                    Stage::Semantic,
                                    { Label("", { x.base.base.loc }) }));
                throw SemanticAbort();
            }
            if (in_do_concurrent) {
                diag.add(Diagnostic("`exit` statements cannot leave a `do concurrent` loop",
                                    Level::Error,
                                    Stage::Semantic,
                                    { Label("", { x.base.base.loc }) }));
                throw SemanticAbort();
            }
        } else if (all_loops_blocks_nesting == 0) {
            diag.add(Diagnostic("`exit` statements cannot be outside of loops or blocks",
                                Level::Error,
                                Stage::Semantic,
                                { Label("", { x.base.base.loc }) }));
            throw SemanticAbort();
        }
        tmp = ASR::make_Exit_t(al, x.base.base.loc, x.m_stmt_name);
    }

    void visit_Cycle(const AST::Cycle_t &x) {
        if (!in_loop) {
            diag.add(Diagnostic("`cycle` statements cannot be outside of loops",
                                Level::Error,
                                Stage::Semantic,
                                { Label("", { x.base.base.loc }) }));
            throw SemanticAbort();
        }
        if (x.m_stmt_name) {
            // A CYCLE statement belongs to the loop it names; it may not
            // leave a DO CONCURRENT construct nested in that loop (C1139).
            std::string name = to_lower(x.m_stmt_name);
            bool leaves_do_concurrent = false;
            for (auto it = enclosing_loops.rbegin();
                    it != enclosing_loops.rend(); ++it) {
                if (it->first == name) {
                    if (leaves_do_concurrent) {
                        diag.add(Diagnostic("`cycle` statements cannot leave a `do concurrent` loop",
                                            Level::Error,
                                            Stage::Semantic,
                                            { Label("", { x.base.base.loc }) }));
                        throw SemanticAbort();
                    }
                    break;
                }
                leaves_do_concurrent = leaves_do_concurrent || it->second;
            }
        }
        tmp = ASR::make_Cycle_t(al, x.base.base.loc, x.m_stmt_name);
    }

    void visit_Continue(const AST::Continue_t &/*x*/) {
        // TODO: add a check here that we are inside a While loop
        // Nothing to generate, we return a null pointer
        tmp = nullptr;
    }

    void visit_GoTo(const AST::GoTo_t &x) {
        if (x.m_goto_label) {
            if (AST::is_a<AST::Num_t>(*x.m_goto_label)) {
                int64_t goto_label = AST::down_cast<AST::Num_t>(x.m_goto_label)->m_n;
                if (labels.find(std::to_string(goto_label)) == labels.end()) {
                    diag.add(Diagnostic(
                        "Label " + std::to_string(goto_label) + " is not defined",
                        Level::Error, Stage::Semantic, {
                            Label("", {x.base.base.loc})
                        }));
                    if (!compiler_options.continue_compilation) {
                        throw SemanticAbort();
                    }
                }
                tmp = ASR::make_GoTo_t(al, x.base.base.loc, goto_label,
                        s2c(al, std::to_string(goto_label)));
            } else {
                this->visit_expr(*x.m_goto_label);
                ASR::expr_t *goto_label = ASRUtils::EXPR(tmp);

                // n_labels GOTO
                Vec<ASR::case_stmt_t*> a_body_vec;
                a_body_vec.reserve(al, x.n_labels);

                // 1 label SELECT
                Vec<ASR::stmt_t*> def_body;
                def_body.reserve(al, 1);
                for (size_t i = 0; i < x.n_labels; ++i) {
                    if (!AST::is_a<AST::Num_t>(*x.m_labels[i])) {
                        diag.add(Diagnostic(
                            "Only integer labels are supported in GOTO.",
                            Level::Error, Stage::Semantic, {
                                Label("",{x.base.base.loc})
                            }));
                        throw SemanticAbort();
                    } else {
                        auto l = AST::down_cast<AST::Num_t>(x.m_labels[i]); // l->m_n gets the target -> if l->m_n == (i+1) ...
                        Vec<ASR::stmt_t*> body;
                        body.reserve(al, 1);
                        body.push_back(al, ASRUtils::STMT(ASR::make_GoTo_t(al, x.base.base.loc, l->m_n, s2c(al, std::to_string(l->m_n)))));
                        Vec<ASR::expr_t*> comparator_one;
                        comparator_one.reserve(al, 1);
                        ASR::ttype_t *int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc, compiler_options.po.default_integer_kind));
                        comparator_one.push_back(al, ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, x.base.base.loc, i+1, int_type)));
                        a_body_vec.push_back(al, ASR::down_cast<ASR::case_stmt_t>(ASR::make_CaseStmt_t(al, x.base.base.loc, comparator_one.p, 1, body.p, 1, false)));
                    }
                }
                tmp = ASR::make_Select_t(al, x.base.base.loc, nullptr, goto_label, a_body_vec.p,
                           a_body_vec.size(), def_body.p, def_body.size(), false);
            }
        } else if (x.m_int_var) {
            std::string label{x.m_int_var};
            if (std::find(labels.begin(), labels.end(), label) == labels.end()) {
                diag.add(Diagnostic(
                    "Cannot GOTO unknown label",
                    Level::Error, Stage::Semantic, {
                        Label("",{x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
            auto sym = current_scope->resolve_symbol(label);

            if(starting_m_body == nullptr) {
                diag.add(Diagnostic(
                    "Cannot compute GOTO.",
                    Level::Error, Stage::Semantic, {
                        Label("",{x.base.base.loc})
                    }));
                throw SemanticAbort();
            }

            // n_labels GOTO
            Vec<ASR::case_stmt_t*> a_body_vec;
            a_body_vec.reserve(al, x.n_labels);
            // 1 label SELECT
            Vec<ASR::stmt_t*> def_body;
            def_body.reserve(al, 1);

            auto is_integer = [] (const std::string & s) {
                    return !s.empty() && std::all_of(s.begin(), s.end(), [](char c) {
                        return ::isdigit(c) || c == ' ';
                    });
            };

            // if there are no labels to iterate over, iterate over _all_ labels available in current scope
            if (!x.n_labels) {
                for (const auto &label : labels) {
                    if (!is_integer(label)) continue;
                    int32_t num = std::stoi(label);
                    Vec<ASR::stmt_t*> body;
                    body.reserve(al, 1);
                    ASR::stmt_t *branch = ASRUtils::STMT(ASR::make_GoTo_t(al,
                        x.base.base.loc, num, s2c(al, std::to_string(num))));
                    assigned_goto_branches.insert(branch);
                    body.push_back(al, branch);
                    Vec<ASR::expr_t*> comparator_one;
                    comparator_one.reserve(al, 1);
                    ASR::ttype_t *int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc, compiler_options.po.default_integer_kind));
                    comparator_one.push_back(al, ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, x.base.base.loc, num, int_type)));
                    a_body_vec.push_back(al, ASR::down_cast<ASR::case_stmt_t>(ASR::make_CaseStmt_t(al, x.base.base.loc, comparator_one.p, 1, body.p, 1, false)));
                }
            } else {
                for (size_t i = 0; i < x.n_labels; ++i) {
                    if (!AST::is_a<AST::Num_t>(*x.m_labels[i])) {
                        diag.add(Diagnostic(
                            "Only integer labels are supported in GOTO.",
                            Level::Error, Stage::Semantic, {
                                Label("",{x.base.base.loc})
                            }));
                        throw SemanticAbort();
                    } else {
                        auto l = AST::down_cast<AST::Num_t>(x.m_labels[i]);
                        Vec<ASR::stmt_t*> body;
                        body.reserve(al, 1);
                        body.push_back(al, ASRUtils::STMT(ASR::make_GoTo_t(al, x.base.base.loc, l->m_n, s2c(al, std::to_string(l->m_n)))));
                        Vec<ASR::expr_t*> comparator_one;
                        comparator_one.reserve(al, 1);
                        ASR::ttype_t *int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc, compiler_options.po.default_integer_kind));
                        comparator_one.push_back(al, ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, x.base.base.loc, l->m_n, int_type)));
                        a_body_vec.push_back(al, ASR::down_cast<ASR::case_stmt_t>(ASR::make_CaseStmt_t(al, x.base.base.loc, comparator_one.p, 1, body.p, 1, false)));
                    }
                }
            }
            ASR::expr_t* var_expr = ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc, sym));
            tmp = ASR::make_Select_t(al, x.base.base.loc, nullptr, var_expr, a_body_vec.p,
                           a_body_vec.size(), def_body.p, def_body.size(), false);
        } else {
            diag.add(Diagnostic(
                "There must be a target to GOTO.",
                Level::Error, Stage::Semantic, {
                    Label("",{x.base.base.loc})
                }));
            throw SemanticAbort();
        }
    }

    // F2023 11.4: the stop code of STOP and ERROR STOP is a scalar default
    // character expression or a scalar integer expression.
    void check_stop_code(ASR::expr_t *code, const std::string &stmt_name) {
        ASR::ttype_t *code_type = ASRUtils::expr_type(code);
        if (ASRUtils::is_array(code_type) ||
                !(ASRUtils::is_integer(*code_type) ||
                  (ASRUtils::is_character(*code_type) &&
                   ASRUtils::extract_kind_from_ttype_t(code_type) == 1))) {
            ASR::ttype_t *element_type = ASRUtils::type_get_past_array(
                ASRUtils::type_get_past_allocatable_pointer(code_type));
            std::string found = ASRUtils::type_to_str_with_kind(
                element_type, code);
            if (ASRUtils::is_array(code_type)) {
                found += " array";
            }
            diag.add(Diagnostic(
                "`" + stmt_name + "` code must be a scalar integer or default "
                "character expression, found " + found,
                Level::Error, Stage::Semantic, {
                    Label("", {code->base.loc})
                }));
            throw SemanticAbort();
        }
    }

    void visit_Stop(const AST::Stop_t &x) {
        ASR::expr_t *code;
        if (x.m_code) {
            visit_expr(*x.m_code);
            code = ASRUtils::EXPR(tmp);
            check_stop_code(code, "stop");
            code = cast_stop_code_to_int32(code, x.base.base.loc);
        } else {
            code = nullptr;
        }
        tmp = ASR::make_Stop_t(al, x.base.base.loc, code);
    }

    void visit_ErrorStop(const AST::ErrorStop_t &x) {
        ASR::expr_t *code;
        if (x.m_code) {
            visit_expr(*x.m_code);
            code = ASRUtils::EXPR(tmp);
            check_stop_code(code, "error stop");
            code = cast_stop_code_to_int32(code, x.base.base.loc);
        } else {
            code = nullptr;
        }
        tmp = ASR::make_ErrorStop_t(al, x.base.base.loc, code);
    }

    void visit_Pause(const AST::Pause_t &x) {
        diag.add(Diagnostic(
            "the `pause` statement is a deleted feature (deleted in Fortran 95)",
            Level::Warning, Stage::Semantic, {
                Label("", {x.base.base.loc})
            }));
        Vec<ASR::expr_t*> args;
        args.reserve(al, 1);
        if (x.m_code) {
            visit_expr(*x.m_code);
            ASR::expr_t *code = ASRUtils::EXPR(tmp);
            ASR::ttype_t *code_type = ASRUtils::expr_type(code);
            if (ASRUtils::is_array(code_type) ||
                    !(ASRUtils::is_integer(*code_type) ||
                      (ASRUtils::is_character(*code_type) &&
                       ASRUtils::extract_kind_from_ttype_t(code_type) == 1))) {
                ASR::ttype_t *element_type = ASRUtils::type_get_past_array(
                    ASRUtils::type_get_past_allocatable_pointer(code_type));
                std::string found = ASRUtils::type_to_str_with_kind(
                    element_type, code);
                if (ASRUtils::is_array(code_type)) {
                    found += " array";
                }
                diag.add(Diagnostic(
                    "`pause` code must be a scalar integer or default character "
                    "expression, found " + found,
                    Level::Error, Stage::Semantic, {
                        Label("", {code->base.loc})
                    }));
                throw SemanticAbort();
            }
            args.push_back(al, code);
        }
        tmp = ASR::make_IntrinsicImpureSubroutine_t(al, x.base.base.loc,
            static_cast<int64_t>(ASRUtils::IntrinsicImpureSubroutines::Pause),
            args.p, args.n, 0);
    }

    // `previous` is what an earlier specifier `name` of the same image
    // control statement set, or null if there was none.
    void check_specifier_once(ASR::expr_t *previous, const std::string &name,
            const Location &loc, const std::string &stmt_name) {
        if (previous) {
            diag.add(Diagnostic(
                "`" + name + "` specifier of `" + stmt_name + "` must not appear more than once",
                Level::Error, Stage::Semantic, {Label("", {loc})}));
            throw SemanticAbort();
        }
    }

    void check_stat(AST::event_attribute_t *attr, const Location &loc, const std::string &stmt_name, ASR::expr_t *&stat) {
        check_specifier_once(stat, "stat", attr->base.loc, stmt_name);
        auto *s = AST::down_cast<AST::AttrStat_t>(attr);
        stat = ASRUtils::EXPR(resolve_variable(loc, to_lower(s->m_variable)));
        check_stat_type(stat, loc, stmt_name);
    }

    void check_stat_type(ASR::expr_t *stat, const Location &loc, const std::string &stmt_name) {
        ASR::ttype_t *stat_type = ASRUtils::expr_type(stat);
        if (ASRUtils::is_array(stat_type)) {
            diag.add(Diagnostic(
                "`stat` argument of `" + stmt_name + "` must be scalar",
                Level::Error, Stage::Semantic,
                {Label("", {loc})}));
            throw SemanticAbort();
        }
        if (!ASRUtils::is_integer(*stat_type)) {
            diag.add(Diagnostic(
                "`stat` argument of `" + stmt_name +
                "` must be of type integer, found " +
                ASRUtils::type_to_str_fortran_expr(stat_type, stat),
                Level::Error, Stage::Semantic,
                {Label("", {loc})}));
            throw SemanticAbort();
        }
    }

    void check_errmsg(AST::event_attribute_t *attr, const Location &loc, const std::string &stmt_name, ASR::expr_t *&errmsg) {
        check_specifier_once(errmsg, "errmsg", attr->base.loc, stmt_name);
        auto *e = AST::down_cast<AST::AttrErrmsg_t>(attr);
        errmsg = ASRUtils::EXPR(resolve_variable(loc, to_lower(e->m_variable)));
        check_errmsg_type(errmsg, loc, stmt_name);
    }

    void check_errmsg_type(ASR::expr_t *errmsg, const Location &loc, const std::string &stmt_name) {
        ASR::ttype_t *errmsg_type = ASRUtils::expr_type(errmsg);
        if (ASRUtils::is_array(errmsg_type)) {
            diag.add(Diagnostic(
                "`errmsg` argument of `" + stmt_name + "` must be scalar",
                Level::Error, Stage::Semantic,
                {Label("", {loc})}));
            throw SemanticAbort();
        }
        if (!ASRUtils::is_character(*errmsg_type)) {
            diag.add(Diagnostic(
                "`errmsg` argument of `" + stmt_name +
                "` must be of type character, found " +
                ASRUtils::type_to_str_fortran_expr(errmsg_type, errmsg),
                Level::Error, Stage::Semantic,
                {Label("", {loc})}));
            throw SemanticAbort();
        }
    }

    void check_newindex(AST::event_attribute_t *attr, const Location &loc, const std::string &stmt_name, ASR::expr_t *&new_index) {
        check_specifier_once(new_index, "new_index", attr->base.loc, stmt_name);
        auto *n = AST::down_cast<AST::AttrNewIndex_t>(attr);
        visit_expr(*n->m_value);
        new_index = ASRUtils::EXPR(tmp);
        ASR::ttype_t *new_index_type = ASRUtils::expr_type(new_index);
        if (ASRUtils::is_array(new_index_type)) {
            diag.add(Diagnostic(
                "`new_index` argument of `" + stmt_name + "` must be scalar",
                Level::Error, Stage::Semantic,
                {Label("", {loc})}));
            throw SemanticAbort();
        }
        if (!ASRUtils::is_integer(*new_index_type)) {
            diag.add(Diagnostic(
                "`new_index` argument of `" + stmt_name +
                "` must be of type integer, found " +
                ASRUtils::type_to_str_fortran_expr(new_index_type, new_index),
                Level::Error, Stage::Semantic,
                {Label("", {loc})}));
            throw SemanticAbort();
        }
    }

    void resolve_stat_errmsg(AST::event_attribute_t **attrs, size_t n_attrs, const Location &loc, 
        const std::string &stmt_name, ASR::expr_t *&stat, ASR::expr_t *&errmsg)
    {
        stat = nullptr;
        errmsg = nullptr;
        for (size_t i = 0; i < n_attrs; i++) {
            AST::event_attribute_t *attr = attrs[i];
            if (AST::is_a<AST::AttrStat_t>(*attr)) {
                check_stat(attr, loc, stmt_name, stat);
            } else if (AST::is_a<AST::AttrErrmsg_t>(*attr)) {
                check_errmsg(attr, loc, stmt_name, errmsg);
            } else {
                diag.add(Diagnostic(
                    "`new_index` is not a valid specifier of `" + stmt_name + "`",
                    Level::Error, Stage::Semantic, {Label("", {attr->base.loc})}));
                throw SemanticAbort();
            }
        }
    }

    void resolve_stat_errmsg_newindex(AST::event_attribute_t **attrs, size_t n_attrs, const Location &loc, 
        const std::string &stmt_name, ASR::expr_t *&stat, ASR::expr_t *&errmsg, ASR::expr_t *&new_index)
    {
        stat = nullptr;
        errmsg = nullptr;
        new_index = nullptr;
        for (size_t i = 0; i < n_attrs; i++) {
            AST::event_attribute_t *attr = attrs[i];
            if (AST::is_a<AST::AttrStat_t>(*attr)) {
                check_stat(attr, loc, stmt_name, stat);
            } else if (AST::is_a<AST::AttrErrmsg_t>(*attr)) {
                check_errmsg(attr, loc, stmt_name, errmsg);
            } else if (AST::is_a<AST::AttrNewIndex_t>(*attr)) {
                check_newindex(attr, loc, stmt_name, new_index);
            } else {
                LCOMPILERS_ASSERT(false);
            }
        }
    }
    void visit_SyncAll(const AST::SyncAll_t &x) {
        ASR::expr_t *stat = nullptr;
        ASR::expr_t *errmsg = nullptr;
        resolve_stat_errmsg(x.m_stat, x.n_stat, x.base.base.loc, "sync all", stat, errmsg);
        tmp = ASR::make_SyncAll_t(al, x.base.base.loc, stat, errmsg);
    }

    void visit_SyncImages(const AST::SyncImages_t &x) {
        ASR::expr_t *image_set = nullptr;
        if (x.m_image_set) {
            visit_expr(*x.m_image_set);
            image_set = ASRUtils::EXPR(tmp);
            ASR::ttype_t *image_set_type = ASRUtils::expr_type(image_set);
            if (ASRUtils::is_array(image_set_type)) {
                if (ASRUtils::extract_n_dims_from_ttype(image_set_type) != 1) {
                    diag.add(Diagnostic(
                        "`image_set` argument of `sync images` must be a scalar or rank-1 integer array",
                        Level::Error, Stage::Semantic, {
                            Label("", {x.base.base.loc})
                        }));
                    throw SemanticAbort();
                }
            }
            if (!ASRUtils::is_integer(*ASRUtils::extract_type(image_set_type))) {
                diag.add(Diagnostic(
                    "`image_set` argument of `sync images` must be of type integer, found "
                    + ASRUtils::type_to_str_fortran_expr(image_set_type, image_set),
                    Level::Error, Stage::Semantic, {
                        Label("",{x.base.base.loc})
                    }));
                throw SemanticAbort();
            }
            int kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::type_get_past_array(image_set_type));
            if (kind != 4) {
                LCOMPILERS_ASSERT_MSG(false, "Only 32-bit integers are yet supported for `image_set` argument of `sync images`");
            }
        } else if (x.m_sym != AST::symbolType::Asterisk) {
            diag.add(Diagnostic(
                "`sync images` requires either an image_set or *",
                Level::Error, Stage::Semantic, {
                    Label("",{x.base.base.loc})
                }));
            throw SemanticAbort();
        }

        ASR::expr_t *stat = nullptr;
        ASR::expr_t *errmsg = nullptr;
        resolve_stat_errmsg(x.m_stat, x.n_stat, x.base.base.loc, "sync images", stat, errmsg);
        if (x.m_sym == AST::symbolType::Asterisk) {
            tmp = ASR::make_SyncImages_t(al, x.base.base.loc, nullptr, stat, errmsg);
        } else {
            tmp = ASR::make_SyncImages_t(al, x.base.base.loc, image_set, stat, errmsg);
        }
    }

    void visit_SyncMemory(const AST::SyncMemory_t &x) {
        ASR::expr_t *stat = nullptr;
        ASR::expr_t *errmsg = nullptr;
        resolve_stat_errmsg(x.m_stat, x.n_stat, x.base.base.loc, "sync memory", stat, errmsg);
        tmp = ASR::make_SyncMemory_t(al, x.base.base.loc, stat, errmsg);
    }

    void visit_SyncTeam(const AST::SyncTeam_t &x) {
        LCOMPILERS_ASSERT(x.m_value != nullptr);
        visit_expr(*x.m_value);
        ASR::expr_t *team = ASRUtils::EXPR(tmp);
        check_intrinsic_team_value(team, x.base.base.loc,
            "team_value", "sync team");
        ASR::expr_t *stat = nullptr;
        ASR::expr_t *errmsg = nullptr;
        resolve_stat_errmsg(x.m_stat, x.n_stat, x.base.base.loc, "sync team", stat, errmsg);
        tmp = ASR::make_SyncTeam_t(al, x.base.base.loc, team, stat, errmsg);
    }


    // Collects the statement labels defined in a block of statements,
    // including those of nested constructs.
    struct StmtLabelCollector
            : public AST::BaseWalkVisitor<StmtLabelCollector> {
        std::set<int64_t> labels;

        void visit_decl_stmt(const AST::decl_stmt_t &x) {
            int64_t label = stmt_label(const_cast<AST::decl_stmt_t*>(&x));
            if (label != 0) labels.insert(label);
            AST::BaseWalkVisitor<StmtLabelCollector>::visit_decl_stmt(x);
        }

        void visit_DoLoop(const AST::DoLoop_t &x) {
            if (x.m_do_label != 0) labels.insert(x.m_do_label);
            AST::BaseWalkVisitor<StmtLabelCollector>::visit_DoLoop(x);
        }
    };

    // Enforces C1111 and C1112 (F2023): the body of a CHANGE TEAM
    // construct must not contain a RETURN statement, nor a branch, EXIT or
    // CYCLE whose target is outside the construct. A branch to a label in
    // the body, which includes a label on END TEAM, and an EXIT that names
    // the CHANGE TEAM construct itself stay inside it.
    struct ChangeTeamBranchChecker
            : public AST::BaseWalkVisitor<ChangeTeamBranchChecker> {
        typedef AST::BaseWalkVisitor<ChangeTeamBranchChecker> Base;
        diag::Diagnostics &diag;
        const std::set<int64_t> &labels;
        // Names of the enclosing constructs inside the CHANGE TEAM body,
        // innermost last, and whether each is a loop.
        std::vector<std::pair<std::string, bool>> constructs;
        int loop_depth = 0;

        ChangeTeamBranchChecker(diag::Diagnostics &diag,
                const std::set<int64_t> &labels)
            : diag{diag}, labels{labels} {}

        void check_label(int64_t label, const Location &loc) {
            if (labels.find(label) == labels.end()) {
                diag.add(Diagnostic("branch to label " + std::to_string(label)
                    + " outside of a `change team` construct is not allowed",
                    Level::Error, Stage::Semantic, {Label("", {loc})}));
            }
        }

        bool has_construct(const char *name, bool loops_only) {
            std::string n = to_lower(name);
            for (auto &c : constructs) {
                if (c.first == n && (c.second || !loops_only)) return true;
            }
            return false;
        }

        void enter(const char *name, bool is_loop) {
            constructs.push_back({name ? to_lower(name) : std::string(),
                is_loop});
            if (is_loop) loop_depth++;
        }

        void leave() {
            if (constructs.back().second) loop_depth--;
            constructs.pop_back();
        }

        void visit_DoLoop(const AST::DoLoop_t &x) {
            enter(x.m_stmt_name, true); Base::visit_DoLoop(x); leave();
        }
        void visit_DoConcurrentLoop(const AST::DoConcurrentLoop_t &x) {
            enter(x.m_stmt_name, true); Base::visit_DoConcurrentLoop(x); leave();
        }
        void visit_WhileLoop(const AST::WhileLoop_t &x) {
            enter(x.m_stmt_name, true); Base::visit_WhileLoop(x); leave();
        }
        void visit_AssociateBlock(const AST::AssociateBlock_t &x) {
            enter(x.m_stmt_name, false); Base::visit_AssociateBlock(x); leave();
        }
        void visit_Block(const AST::Block_t &x) {
            enter(x.m_stmt_name, false); Base::visit_Block(x); leave();
        }
        // A nested CHANGE TEAM construct is checked by its own visit: any
        // branch that leaves the outer construct also leaves the nested one.
        void visit_ChangeTeam(const AST::ChangeTeam_t &/*x*/) {}
        // The body visitor does not support the CRITICAL construct yet; it
        // is tracked here so that the check is already correct once it does.
        void visit_Critical(const AST::Critical_t &x) {
            enter(x.m_stmt_name, false); Base::visit_Critical(x); leave();
        }
        void visit_If(const AST::If_t &x) {
            enter(x.m_stmt_name, false); Base::visit_If(x); leave();
        }
        void visit_Select(const AST::Select_t &x) {
            enter(x.m_stmt_name, false); Base::visit_Select(x); leave();
        }
        void visit_SelectRank(const AST::SelectRank_t &x) {
            enter(x.m_stmt_name, false); Base::visit_SelectRank(x); leave();
        }
        void visit_SelectType(const AST::SelectType_t &x) {
            enter(x.m_stmt_name, false); Base::visit_SelectType(x); leave();
        }

        void visit_Return(const AST::Return_t &x) {
            diag.add(Diagnostic("`return` statement is not allowed in a "
                "`change team` construct",
                Level::Error, Stage::Semantic, {Label("", {x.base.base.loc})}));
        }

        void visit_Exit(const AST::Exit_t &x) {
            if (x.m_stmt_name) {
                if (!has_construct(x.m_stmt_name, false)) {
                    diag.add(Diagnostic("`exit` from a construct outside of a "
                        "`change team` construct is not allowed",
                        Level::Error, Stage::Semantic, {Label("", {x.base.base.loc})}));
                }
            } else if (loop_depth == 0) {
                diag.add(Diagnostic("`exit` from a loop outside of a `change team` "
                    "construct is not allowed",
                    Level::Error, Stage::Semantic, {Label("", {x.base.base.loc})}));
            }
        }

        void visit_Cycle(const AST::Cycle_t &x) {
            if (x.m_stmt_name) {
                if (!has_construct(x.m_stmt_name, true)) {
                    diag.add(Diagnostic("`cycle` of a loop outside of a `change team` "
                        "construct is not allowed",
                        Level::Error, Stage::Semantic, {Label("", {x.base.base.loc})}));
                }
            } else if (loop_depth == 0) {
                diag.add(Diagnostic("`cycle` of a loop outside of a `change team` "
                    "construct is not allowed",
                    Level::Error, Stage::Semantic, {Label("", {x.base.base.loc})}));
            }
        }

        void visit_GoTo(const AST::GoTo_t &x) {
            if (x.m_goto_label && AST::is_a<AST::Num_t>(*x.m_goto_label)) {
                check_label(AST::down_cast<AST::Num_t>(x.m_goto_label)->m_n,
                    x.base.base.loc);
            }
            for (size_t i = 0; i < x.n_labels; i++) {
                if (AST::is_a<AST::Num_t>(*x.m_labels[i])) {
                    check_label(AST::down_cast<AST::Num_t>(x.m_labels[i])->m_n,
                        x.base.base.loc);
                }
            }
        }

        void visit_IfArithmetic(const AST::IfArithmetic_t &x) {
            check_label(x.m_lt_label, x.base.base.loc);
            check_label(x.m_eq_label, x.base.base.loc);
            check_label(x.m_gt_label, x.base.base.loc);
        }
    };

    // Declare, in `assoc_scope`, the associate name of each coarray
    // association of a CHANGE TEAM statement. The selectors and cobounds are
    // resolved in the scope enclosing the construct, where the associate
    // names are not visible.
    void lower_coarray_associations(const AST::ChangeTeam_t &x,
            SymbolTable *assoc_scope, Vec<ASR::coarray_association_t> &assocs) {
        assocs.reserve(al, x.n_coarray_assoc);
        for (size_t i = 0; i < x.n_coarray_assoc; i++) {
            AST::CoarrayAssociation_t *ca = AST::down_cast<AST::CoarrayAssociation_t>(
                x.m_coarray_assoc[i]);
            LCOMPILERS_ASSERT(AST::is_a<AST::CoarrayRef_t>(*ca->m_coarray));
            const AST::CoarrayRef_t &name_ast = *AST::down_cast<AST::CoarrayRef_t>(
                ca->m_coarray);
            std::string name = to_lower(name_ast.m_name);
            if (assoc_scope->get_symbol(name) != nullptr) {
                diag.add(Diagnostic(
                    "`" + name + "` appears more than once as a coarray name "
                    "in the coarray association list of `change team`",
                    Level::Error, Stage::Semantic, {
                        Label("", {name_ast.base.base.loc})
                    }));
                throw SemanticAbort();
            }

            visit_expr(*ca->m_selector);
            ASR::expr_t *selector = ASRUtils::EXPR(tmp);
            ASR::Variable_t *selector_var = nullptr;
            if (ASR::is_a<ASR::Var_t>(*selector)) {
                ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(selector)->m_v);
                if (ASR::is_a<ASR::Variable_t>(*sym)) {
                    selector_var = ASR::down_cast<ASR::Variable_t>(sym);
                }
            }
            if (selector_var == nullptr || selector_var->n_codims == 0) {
                diag.add(Diagnostic(
                    "the selector of a coarray association must be a named "
                    "coarray that is not coindexed",
                    Level::Error, Stage::Semantic, {
                        Label("", {selector->base.loc})
                    }));
                throw SemanticAbort();
            }

            Vec<ASR::codimension_t> codims;
            lower_coarray_codims(name_ast, codims);

            // The associate name has the type, type parameters and shape of
            // the selector, but neither the allocatable attribute nor the
            // codimensions of it. It has no POINTER attribute either
            // (F2023 11.1.3.3), but it is associated with the selector's
            // storage when the construct starts, so ASR represents it as a
            // pointer, as it does the associate name of an ASSOCIATE construct
            // with a variable selector. Registering it in
            // `associate_variables` makes semantics treat it as a nonpointer
            // (pointer assignment, NULLIFY, ALLOCATE and DEALLOCATE reject
            // it). The selector is a pointer itself when it is the associate
            // name of an enclosing CHANGE TEAM construct.
            ASR::ttype_t *type = ASRUtils::duplicate_type_with_empty_dims(al,
                ASRUtils::type_get_past_allocatable_pointer(selector_var->m_type));
            type = ASRUtils::TYPE(ASR::make_Pointer_t(al, type->base.loc, type));
            SetChar dependencies;
            dependencies.reserve(al, 1);
            ASRUtils::collect_variable_dependencies(al, dependencies, type,
                nullptr, nullptr, name);
            ASR::symbol_t *struct_sym = ASRUtils::import_struct_sym_as_external(
                al, selector, current_scope);
            ASR::symbol_t *assoc_sym = ASR::down_cast<ASR::symbol_t>(
                ASRUtils::make_Variable_t_util(al, name_ast.base.base.loc,
                    assoc_scope, s2c(al, name), dependencies.p, dependencies.size(),
                    ASR::intentType::Local, nullptr, nullptr,
                    ASR::storage_typeType::Default, type, struct_sym,
                    ASR::abiType::Source, ASR::accessType::Private,
                    ASR::presenceType::Required, false, false, false,
                    nullptr, false, false, false, ASR::pass_attrType::NotMethod,
                    nullptr, codims.p, codims.size()));
            assoc_scope->add_symbol(name, assoc_sym);
            associate_variables.insert(assoc_sym);

            ASR::coarray_association_t assoc;
            assoc.loc = ca->base.base.loc;
            assoc.m_associate_name = ASRUtils::EXPR(ASR::make_Var_t(al,
                name_ast.base.base.loc, assoc_sym));
            assoc.m_selector = selector;
            assocs.push_back(al, assoc);
        }
    }

    void visit_ChangeTeam(const AST::ChangeTeam_t &x) {
        LCOMPILERS_ASSERT(x.m_team_value != nullptr);
        visit_expr(*x.m_team_value);
        ASR::expr_t *team_value = ASRUtils::EXPR(tmp);
        check_intrinsic_team_value(team_value, x.base.base.loc,
            "team_value", "change team");

        ASR::expr_t *stat = nullptr;
        ASR::expr_t *errmsg = nullptr;
        resolve_stat_errmsg(x.m_sync, x.n_sync, x.base.base.loc, "change team", stat, errmsg);

        StmtLabelCollector label_collector;
        for (size_t i = 0; i < x.n_body; i++) {
            label_collector.visit_decl_stmt(*x.m_body[i]);
        }
        size_t n_diagnostics = diag.diagnostics.size();
        ChangeTeamBranchChecker branch_checker(diag, label_collector.labels);
        // An EXIT that names this construct is allowed (F2023 11.1.12).
        branch_checker.enter(x.m_stmt_name, false);
        for (size_t i = 0; i < x.n_body; i++) {
            branch_checker.visit_decl_stmt(*x.m_body[i]);
        }
        if (diag.diagnostics.size() > n_diagnostics
                && !compiler_options.continue_compilation) {
            throw SemanticAbort();
        }

        // The associate names of a coarray association list are construct
        // entities, so the construct gets a scope of its own: an associate
        // block whose body is the CHANGE TEAM statement.
        ASR::asr_t *assoc_block = nullptr;
        SymbolTable *parent_scope = current_scope;
        Vec<ASR::coarray_association_t> assocs;
        assocs.reserve(al, 0);
        if (x.n_coarray_assoc > 0) {
            SymbolTable *assoc_scope = al.make_new<SymbolTable>(parent_scope);
            assoc_block = ASR::make_AssociateBlock_t(al, x.base.base.loc,
                assoc_scope, s2c(al, parent_scope->get_unique_name("change_team_block")),
                nullptr, 0);
            lower_coarray_associations(x, assoc_scope, assocs);
            current_scope = assoc_scope;
        }

        Vec<ASR::stmt_t*> body;
        body.reserve(al, x.n_body);
        // An EXIT that names this construct may appear in its body.
        all_loops_blocks_nesting++;
        transform_stmts(body, x.n_body, x.m_body);
        all_loops_blocks_nesting--;
        if (assoc_block != nullptr) {
            for (auto &item: current_scope->get_scope()) {
                associate_variables.erase(item.second);
            }
        }
        current_scope = parent_scope;

        ASR::expr_t *end_stat = nullptr;
        ASR::expr_t *end_errmsg = nullptr;
        resolve_stat_errmsg(x.m_sync_stat, x.n_sync_stat, x.base.base.loc, "end team", end_stat, end_errmsg);

        tmp = ASR::make_ChangeTeam_t(al, x.base.base.loc, x.m_stmt_name,
            team_value, assocs.p, assocs.size(), stat, errmsg,
            body.p, body.size(), end_stat, end_errmsg);
        if (assoc_block != nullptr) {
            ASR::AssociateBlock_t *block = ASR::down_cast<ASR::AssociateBlock_t>(
                ASR::down_cast<ASR::symbol_t>(assoc_block));
            Vec<ASR::stmt_t*> block_body;
            block_body.reserve(al, 1);
            block_body.push_back(al, ASRUtils::STMT(tmp));
            block->m_body = block_body.p;
            block->n_body = block_body.size();
            parent_scope->add_symbol(block->m_name, ASR::down_cast<ASR::symbol_t>(assoc_block));
            tmp = ASR::make_AssociateBlockCall_t(al, x.base.base.loc,
                ASR::down_cast<ASR::symbol_t>(assoc_block));
        }
    }

    void visit_FormTeam(const AST::FormTeam_t &x) {
        LCOMPILERS_ASSERT(x.m_team_number != nullptr);
        visit_expr(*x.m_team_number);
        ASR::expr_t *team_number = ASRUtils::EXPR(tmp);
        ASR::ttype_t *team_number_type = ASRUtils::expr_type(team_number);
        if (ASRUtils::is_array(team_number_type)) {
            diag.add(Diagnostic(
                "`team_number` argument of `form team` must be scalar",
                Level::Error, Stage::Semantic,
                {Label("", {x.base.base.loc})}));
            throw SemanticAbort();
        }
        if (!ASRUtils::is_integer(*team_number_type)) {
            diag.add(Diagnostic(
                "`team_number` argument of `form team` must be of type integer, found " +
                ASRUtils::type_to_str_fortran_expr(team_number_type, team_number),
                Level::Error, Stage::Semantic,
                {Label("", {x.base.base.loc})}));
            throw SemanticAbort();
        }

        LCOMPILERS_ASSERT(x.m_team_var != nullptr);
        visit_expr(*x.m_team_var);
        ASR::expr_t *team = ASRUtils::EXPR(tmp);
        check_intrinsic_team_value(team, x.base.base.loc,
            "team_variable", "form team");
        
        ASR::expr_t *new_index = nullptr;
        ASR::expr_t *stat = nullptr;
        ASR::expr_t *errmsg = nullptr;
        
        resolve_stat_errmsg_newindex(x.m_sync_stat, x.n_sync_stat, x.base.base.loc, "form team", stat, errmsg, new_index);

        tmp = ASR::make_FormTeam_t(al, x.base.base.loc, team_number, team, new_index, stat, errmsg);
    }

    // The checks shared by EVENT POST and EVENT WAIT: the event variable
    // is a scalar of type event_type from iso_fortran_env that is a coarray,
    // an element of one, or, only if `allow_coindexed`, coindexed.
    ASR::expr_t* resolve_event_variable(AST::expr_t *ast_event_var,
            const Location &loc, const std::string &stmt_name, bool allow_coindexed) {
        if (!compiler_options.po.coarray) {
            diag.add(Diagnostic(
                "`" + stmt_name + "` is only supported with --coarray=true",
                Level::Error, Stage::Semantic, {Label("", {loc})}));
            throw SemanticAbort();
        }
        visit_expr(*ast_event_var);
        ASR::expr_t *event_var = ASRUtils::EXPR(tmp);
        ASR::ttype_t *event_type = ASRUtils::expr_type(event_var);
        if (ASRUtils::is_array(event_type)
                || !is_intrinsic_iso_fortran_env_type(event_var, "event_type")) {
            diag.add(Diagnostic(
                "event variable of `" + stmt_name + "` must be a scalar of type "
                "`event_type` from `iso_fortran_env`, found "
                + ASRUtils::type_to_str_fortran_expr(event_type, event_var),
                Level::Error, Stage::Semantic,
                {Label("", {ast_event_var->base.loc})}));
            throw SemanticAbort();
        }
        ASR::expr_t *base = event_var;
        if (ASR::is_a<ASR::CoarrayRef_t>(*base)) {
            if (!allow_coindexed) {
                diag.add(Diagnostic(
                    "event variable of `" + stmt_name + "` must not be coindexed",
                    Level::Error, Stage::Semantic,
                    {Label("", {ast_event_var->base.loc})}));
                throw SemanticAbort();
            }
            base = ASR::down_cast<ASR::CoarrayRef_t>(base)->m_var;
        }
        if (ASR::is_a<ASR::ArrayItem_t>(*base)) {
            base = ASR::down_cast<ASR::ArrayItem_t>(base)->m_v;
        }
        bool is_coarray = false;
        if (ASR::is_a<ASR::Var_t>(*base)) {
            ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(base)->m_v);
            is_coarray = ASR::is_a<ASR::Variable_t>(*sym)
                && ASR::down_cast<ASR::Variable_t>(sym)->n_codims > 0;
        }
        if (!is_coarray) {
            diag.add(Diagnostic(
                "event variable of `" + stmt_name + "` that is not a coarray "
                "or an element of one is not supported yet",
                Level::Error, Stage::Semantic,
                {Label("", {ast_event_var->base.loc})}));
            throw SemanticAbort();
        }
        return event_var;
    }

    // Resolves the STAT= and ERRMSG= of EVENT POST and the STAT=, ERRMSG=
    // and, if `until_count` is not null, UNTIL_COUNT= of EVENT WAIT.
    void resolve_event_specifiers(AST::event_attribute_t **attrs, size_t n_attrs,
            const std::string &stmt_name, ASR::expr_t *&stat, ASR::expr_t *&errmsg,
            ASR::expr_t **until_count) {
        stat = nullptr;
        errmsg = nullptr;
        for (size_t i = 0; i < n_attrs; i++) {
            AST::event_attribute_t *attr = attrs[i];
            const Location &loc = attr->base.loc;
            if (AST::is_a<AST::AttrStat_t>(*attr)) {
                check_stat(attr, loc, stmt_name, stat);
            } else if (AST::is_a<AST::AttrErrmsg_t>(*attr)) {
                check_errmsg(attr, loc, stmt_name, errmsg);
            } else if (AST::is_a<AST::AttrEventWaitKwArg_t>(*attr)) {
                auto *kw = AST::down_cast<AST::AttrEventWaitKwArg_t>(attr);
                std::string name = to_lower(kw->m_id);
                visit_expr(*kw->m_value);
                ASR::expr_t *value = ASRUtils::EXPR(tmp);
                if (name == "stat") {
                    check_specifier_once(stat, name, loc, stmt_name);
                    check_stat_type(value, loc, stmt_name);
                    stat = value;
                } else if (name == "errmsg") {
                    check_specifier_once(errmsg, name, loc, stmt_name);
                    check_errmsg_type(value, loc, stmt_name);
                    errmsg = value;
                } else if (name == "until_count" && until_count) {
                    check_specifier_once(*until_count, name, loc, stmt_name);
                    ASR::ttype_t *value_type = ASRUtils::expr_type(value);
                    if (ASRUtils::is_array(value_type) || !ASRUtils::is_integer(*value_type)) {
                        diag.add(Diagnostic(
                            "`until_count` argument of `" + stmt_name
                            + "` must be a scalar integer, found "
                            + ASRUtils::type_to_str_fortran_expr(value_type, value),
                            Level::Error, Stage::Semantic, {Label("", {loc})}));
                        throw SemanticAbort();
                    }
                    *until_count = value;
                } else {
                    diag.add(Diagnostic(
                        "`" + name + "` is not a valid specifier of `" + stmt_name + "`",
                        Level::Error, Stage::Semantic, {Label("", {loc})}));
                    throw SemanticAbort();
                }
            } else {
                diag.add(Diagnostic(
                    "`new_index` is not a valid specifier of `" + stmt_name + "`",
                    Level::Error, Stage::Semantic, {Label("", {loc})}));
                throw SemanticAbort();
            }
        }
    }

    void visit_EventPost(const AST::EventPost_t &x) {
        ASR::expr_t *event_var = resolve_event_variable(x.m_variable,
            x.base.base.loc, "event post", true);
        ASR::expr_t *stat = nullptr;
        ASR::expr_t *errmsg = nullptr;
        resolve_event_specifiers(x.m_stat, x.n_stat, "event post", stat, errmsg, nullptr);
        tmp = ASR::make_EventPost_t(al, x.base.base.loc, event_var, stat, errmsg);
    }

    void visit_EventWait(const AST::EventWait_t &x) {
        ASR::expr_t *event_var = resolve_event_variable(x.m_variable,
            x.base.base.loc, "event wait", false);
        ASR::expr_t *until_count = nullptr;
        ASR::expr_t *stat = nullptr;
        ASR::expr_t *errmsg = nullptr;
        resolve_event_specifiers(x.m_spec, x.n_spec, "event wait", stat, errmsg, &until_count);
        tmp = ASR::make_EventWait_t(al, x.base.base.loc, event_var, until_count, stat, errmsg);
    }

    void visit_Nullify(const AST::Nullify_t &x) {
        Vec<ASR::expr_t*> arg_vec;
        arg_vec.reserve(al, x.n_args);
        for( size_t i = 0; i < x.n_args; i++ ) {
            this->visit_expr(*(x.m_args[i]));
            ASR::expr_t* tmp_expr = ASRUtils::EXPR(tmp);
            bool is_invalid = check_assignment_to_constant_variable(
                extract_assignment_base_symbol(tmp_expr), tmp_expr->base.loc);
            if (!is_invalid) {
                check_association_definable(tmp_expr, /*pointer_association=*/true);
                check_intent_in_pointer_or_alloc_target(tmp_expr, "nullify");
                if (is_associate_name_var(tmp_expr)) {
                    diag.add(Diagnostic(
                        "an associate name does not have the pointer attribute",
                        Level::Error, Stage::Semantic, {
                            Label("", {tmp_expr->base.loc})
                        }));
                    throw SemanticAbort();
                }
            }
            if (ASRUtils::is_pointer(ASRUtils::expr_type(tmp_expr)) || ASR::is_a<ASR::FunctionType_t>(*ASRUtils::expr_type(tmp_expr))) {
                if(ASR::is_a<ASR::StructInstanceMember_t>(*tmp_expr) || ASR::is_a<ASR::Var_t>(*tmp_expr)) {
                    arg_vec.push_back(al, tmp_expr);
                }
                else {
                    diag.add(Diagnostic(
                    "Pointer must be of Variable type or StructInstanceMember type in order to get nullified.",
                    Level::Error, Stage::Semantic, {
                        Label("",{tmp_expr->base.loc})
                    }));
                throw SemanticAbort();
                }
            } else {
                diag.add(Diagnostic(
                    "Only a pointer variable symbol "
                    "can be nullified.",
                    Level::Error, Stage::Semantic, {
                        Label("",{tmp_expr->base.loc})
                    }));
                throw SemanticAbort();
            }
        }
        tmp = ASR::make_Nullify_t(al, x.base.base.loc, arg_vec.p, arg_vec.size());
    }

    void visit_Requirement(const AST::Requirement_t /*&x*/) {

    }

    void visit_Require(const AST::Require_t /*&x*/) {

    }

    void collect_omp_body(ASR::omp_region_typeType region_type) {
        if (omp_region_body.size() > 0) {
            Vec<ASR::stmt_t*> last_pragma_body;
            last_pragma_body.reserve(al,0);
            //Collect till we encounter the innermost open OMPRegion of region_type
            while(!omp_region_body.empty() && !(omp_region_body.back()->type == ASR::stmtType::OMPRegion && (ASR::down_cast<ASR::OMPRegion_t>(omp_region_body.back())->m_region == region_type)
                    && closed_omp_regions.find(ASR::down_cast<ASR::OMPRegion_t>(omp_region_body.back())) == closed_omp_regions.end())) {
                last_pragma_body.push_back(al, omp_region_body.back());
                omp_region_body.pop_back();
            }
            // Reverse the vector of body to maintain the order
            Vec<ASR::stmt_t*> tmp_body;
            tmp_body.reserve(al, 0);
            for(size_t i=0; i<last_pragma_body.size(); i++) {
                tmp_body.push_back(al, last_pragma_body[last_pragma_body.size()-i-1]);
            }
            ASR::OMPRegion_t* omp_region = ASR::down_cast<ASR::OMPRegion_t>(omp_region_body.back());
            omp_region->m_body = tmp_body.p;
            omp_region->n_body = tmp_body.size();
            if (region_type == ASR::omp_region_typeType::Simd && omp_region->n_body > 0
                    && !ASR::is_a<ASR::DoLoop_t>(*omp_region->m_body[0])) {
                diag.add(Diagnostic("a simd directive must be followed by a DO loop",
                    Level::Error, Stage::Semantic, {Label("", {omp_region->base.base.loc})}));
                throw SemanticAbort();
            }
            closed_omp_regions.insert(omp_region);
        }
    }

    static bool omp_construct_allows_default(const std::string &construct) {
        return construct == "parallel"
            || construct == "parallel do"
            || construct == "parallel do simd"
            || construct == "parallel sections"
            || construct == "parallel workshare"
            || construct == "task"
            || construct == "taskloop"
            || construct == "teams"
            || construct == "teams distribute"
            || construct == "distribute parallel do";
    }

    static bool is_symbol_in_enclosing_scope(SymbolTable *region_scope,
            SymbolTable *sym_scope) {
        for (SymbolTable *s = region_scope; s != nullptr; s = s->parent) {
            if (s == sym_scope) return true;
        }
        return false;
    }

    static bool omp_region_is_nested_data_env(ASR::omp_region_typeType r) {
        switch (r) {
            case ASR::omp_region_typeType::Parallel:
            case ASR::omp_region_typeType::ParallelDo:
            case ASR::omp_region_typeType::ParallelSections:
            case ASR::omp_region_typeType::Task:
            case ASR::omp_region_typeType::Taskloop:
            case ASR::omp_region_typeType::Teams:
            case ASR::omp_region_typeType::TeamsDistribute:
            case ASR::omp_region_typeType::DistributeParallelDo:
            case ASR::omp_region_typeType::Target:
                return true;
            default:
                return false;
        }
    }

    class OMPDefaultVarCollector :
        public ASRUtils::BlockBodyWalkVisitor<OMPDefaultVarCollector>
    {
    public:
        SymbolTable *region_scope;
        const ASR::OMPRegion_t *root_region = nullptr;
        bool in_nested_data_env = false;
        bool visit_spec_types = false;
        std::set<ASR::symbol_t*> excluded_targets;
        std::set<ASR::symbol_t*> predetermined_private_targets;
        std::set<ASR::symbol_t*> seen_targets;
        std::vector<ASR::symbol_t*> collected_vars;

        explicit OMPDefaultVarCollector(SymbolTable *region_scope_)
            : region_scope(region_scope_) {
            visit_compile_time_value = false;
        }

        // Do not traverse types attached to expressions (e.g. Array dimensions
        // or String lengths), which may reference specification variables that
        // are not themselves referenced in the OpenMP region body. Only
        // traverse declaration types explicitly requested for local BLOCK
        // variables.
        void visit_ttype(const ASR::ttype_t &x) {
            if (visit_spec_types) {
                ASRUtils::BlockBodyWalkVisitor<OMPDefaultVarCollector>::visit_ttype(x);
            }
        }

        void visit_expr(const ASR::expr_t &x) {
            bool saved = visit_spec_types;
            visit_spec_types = false;
            ASRUtils::BlockBodyWalkVisitor<OMPDefaultVarCollector>::visit_expr(x);
            visit_spec_types = saved;
        }

        void record_predetermined_private(const ASR::expr_t *expr) {
            if (in_nested_data_env || expr == nullptr
                    || !ASR::is_a<ASR::Var_t>(*expr)) {
                return;
            }
            ASR::symbol_t *sym = ASR::down_cast<ASR::Var_t>(expr)->m_v;
            if (!sym || !is_symbol_in_enclosing_scope(
                    region_scope, ASRUtils::symbol_parent_symtab(sym))) {
                return;
            }
            ASR::symbol_t *target = ASRUtils::symbol_get_past_external(sym);
            if (!target || !ASR::is_a<ASR::Variable_t>(*target)) {
                return;
            }
            if (excluded_targets.count(target)) {
                return;
            }
            predetermined_private_targets.insert(target);
        }

        void visit_OMPRegion(const ASR::OMPRegion_t &x) {
            if (root_region == nullptr) {
                root_region = &x;
                for (size_t i = 0; i < x.n_body; i++) {
                    visit_stmt(*x.m_body[i]);
                }
            } else {
                bool saved = in_nested_data_env;
                if (omp_region_is_nested_data_env(x.m_region)) {
                    in_nested_data_env = true;
                }
                ASRUtils::BlockBodyWalkVisitor<OMPDefaultVarCollector>::visit_OMPRegion(x);
                in_nested_data_env = saved;
            }
        }

        void visit_do_loop_head(const ASR::do_loop_head_t &x) {
            record_predetermined_private(x.m_v);
            ASRUtils::BlockBodyWalkVisitor<OMPDefaultVarCollector>::visit_do_loop_head(x);
        }

        void visit_ImpliedDoLoop(const ASR::ImpliedDoLoop_t &x) {
            record_predetermined_private(x.m_var);
            ASRUtils::BlockBodyWalkVisitor<OMPDefaultVarCollector>::visit_ImpliedDoLoop(x);
        }

        void visit_BlockCall(const ASR::BlockCall_t &x) {
            ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_m);
            if (s == nullptr || !ASR::is_a<ASR::Block_t>(*s)) return;
            ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(s);
            for (auto &kv : block->m_symtab->get_scope()) {
                if (ASR::is_a<ASR::Variable_t>(*kv.second)) {
                    ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(kv.second);
                    if (v->m_storage == ASR::storage_typeType::Parameter) {
                        continue;
                    }
                    if (v->m_symbolic_value) {
                        visit_expr(*v->m_symbolic_value);
                    }
                    if (v->m_type) {
                        bool saved = visit_spec_types;
                        visit_spec_types = true;
                        visit_ttype(*v->m_type);
                        visit_spec_types = saved;
                    }
                    for (size_t i = 0; i < v->n_codims; i++) {
                        visit_codimension(v->m_codims[i]);
                    }
                }
            }
            ASRUtils::BlockBodyWalkVisitor<OMPDefaultVarCollector>::visit_BlockCall(x);
        }

        void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
            ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_m);
            if (s == nullptr || !ASR::is_a<ASR::AssociateBlock_t>(*s)) return;
            ASR::AssociateBlock_t *block = ASR::down_cast<ASR::AssociateBlock_t>(s);
            for (auto &kv : block->m_symtab->get_scope()) {
                if (ASR::is_a<ASR::Variable_t>(*kv.second)) {
                    ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(kv.second);
                    if (v->m_symbolic_value) {
                        visit_expr(*v->m_symbolic_value);
                    }
                }
            }
            ASRUtils::BlockBodyWalkVisitor<OMPDefaultVarCollector>::visit_AssociateBlockCall(x);
        }

        void visit_Var(const ASR::Var_t &x) {
            ASR::symbol_t *sym = x.m_v;
            if (!sym || !is_symbol_in_enclosing_scope(
                    region_scope, ASRUtils::symbol_parent_symtab(sym))) {
                return;
            }
            ASR::symbol_t *target = ASRUtils::symbol_get_past_external(sym);
            if (!target || !ASR::is_a<ASR::Variable_t>(*target)) {
                return;
            }
            if (excluded_targets.count(target) || seen_targets.count(target)) {
                return;
            }
            ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(target);
            if (var->m_storage == ASR::storage_typeType::Parameter) {
                return;
            }
            bool is_threadprivate = var->m_common_block != nullptr
                ? ASR::down_cast<ASR::CommonBlock_t>(var->m_common_block)->m_storage
                    == ASR::storage_typeType::Threadprivate
                : var->m_storage == ASR::storage_typeType::Threadprivate;
            if (is_threadprivate) {
                return;
            }
            if (ASRUtils::is_assumed_size_array(var->m_type)) {
                return;
            }
            if (ASR::is_a<ASR::FunctionType_t>(*var->m_type)) {
                return;
            }
            seen_targets.insert(target);
            collected_vars.push_back(sym);
        }
    };

    void apply_omp_default_clause(ASR::OMPRegion_t *region) {
        auto it = omp_region_defaults.find(region);
        if (it == omp_region_defaults.end()) {
            return;
        }
        OMPDefaultKind kind = it->second;
        omp_region_defaults.erase(it);
        if (kind != OMPDefaultKind::Private && kind != OMPDefaultKind::FirstPrivate) {
            return;
        }
        OMPDefaultVarCollector collector(current_scope);
        auto add_excluded = [&](ASR::expr_t **vars, size_t n_vars) {
            for (size_t j = 0; j < n_vars; j++) {
                ASR::expr_t *e = ASRUtils::get_past_array_physical_cast(vars[j]);
                if (ASR::is_a<ASR::ArraySection_t>(*e)) {
                    e = ASRUtils::get_past_array_physical_cast(
                        ASR::down_cast<ASR::ArraySection_t>(e)->m_v);
                }
                if (ASR::is_a<ASR::Var_t>(*e)) {
                    collector.excluded_targets.insert(
                        ASRUtils::symbol_get_past_external(
                            ASR::down_cast<ASR::Var_t>(e)->m_v));
                }
            }
        };
        for (size_t i = 0; i < region->n_clauses; i++) {
            switch (region->m_clauses[i]->type) {
                case ASR::omp_clauseType::OMPPrivate: {
                    auto *c = ASR::down_cast<ASR::OMPPrivate_t>(region->m_clauses[i]);
                    add_excluded(c->m_vars, c->n_vars);
                    break;
                }
                case ASR::omp_clauseType::OMPShared: {
                    auto *c = ASR::down_cast<ASR::OMPShared_t>(region->m_clauses[i]);
                    add_excluded(c->m_vars, c->n_vars);
                    break;
                }
                case ASR::omp_clauseType::OMPFirstPrivate: {
                    auto *c = ASR::down_cast<ASR::OMPFirstPrivate_t>(region->m_clauses[i]);
                    add_excluded(c->m_vars, c->n_vars);
                    break;
                }
                case ASR::omp_clauseType::OMPLastPrivate: {
                    auto *c = ASR::down_cast<ASR::OMPLastPrivate_t>(region->m_clauses[i]);
                    add_excluded(c->m_vars, c->n_vars);
                    break;
                }
                case ASR::omp_clauseType::OMPReduction: {
                    auto *c = ASR::down_cast<ASR::OMPReduction_t>(region->m_clauses[i]);
                    add_excluded(c->m_vars, c->n_vars);
                    break;
                }
                default:
                    break;
            }
        }
        collector.visit_OMPRegion(*region);
        if (collector.collected_vars.empty()) {
            return;
        }
        Location loc = region->base.base.loc;
        Vec<ASR::expr_t*> priv_vars;
        priv_vars.reserve(al, collector.collected_vars.size());
        Vec<ASR::expr_t*> firstpriv_vars;
        firstpriv_vars.reserve(al, collector.collected_vars.size());
        for (ASR::symbol_t *sym : collector.collected_vars) {
            ASR::symbol_t *target = ASRUtils::symbol_get_past_external(sym);
            ASR::expr_t *var = ASRUtils::EXPR(ASR::make_Var_t(al, loc, sym));
            if (kind == OMPDefaultKind::Private
                    || collector.predetermined_private_targets.count(target)) {
                priv_vars.push_back(al, var);
            } else {
                firstpriv_vars.push_back(al, var);
            }
        }
        size_t extra_clauses = (priv_vars.size() > 0 ? 1 : 0)
            + (firstpriv_vars.size() > 0 ? 1 : 0);
        if (extra_clauses == 0) {
            return;
        }
        Vec<ASR::omp_clause_t*> new_clauses;
        new_clauses.reserve(al, region->n_clauses + extra_clauses);
        for (size_t i = 0; i < region->n_clauses; i++) {
            new_clauses.push_back(al, region->m_clauses[i]);
        }
        if (priv_vars.size() > 0) {
            new_clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
                ASR::make_OMPPrivate_t(al, loc, priv_vars.p, priv_vars.n)));
        }
        if (firstpriv_vars.size() > 0) {
            new_clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
                ASR::make_OMPFirstPrivate_t(al, loc, firstpriv_vars.p, firstpriv_vars.n)));
        }
        region->m_clauses = new_clauses.p;
        region->n_clauses = new_clauses.size();
    }

    // Hands the region just collected over to the region or block that
    // encloses it, or to the statement list through `tmp` if it is outermost.
    // `open_regions` is the number of open regions before it ended.
    void finish_omp_region(int open_regions) {
        if (!omp_region_body.empty() && ASR::is_a<ASR::OMPRegion_t>(*omp_region_body.back())) {
            apply_omp_default_clause(ASR::down_cast<ASR::OMPRegion_t>(omp_region_body.back()));
        }
        for (int i = pragma_nesting_level_2; i < open_regions &&
                !open_omp_region_bodies.empty(); i++) {
            open_omp_region_bodies.pop_back();
        }
        // A region that ends inside a region opened in the same statement list
        // is a statement of that region, not of the enclosing statement list.
        if (!in_current_omp_region() && !omp_region_body.empty()) {
            tmp = (ASR::asr_t*)(ASR::down_cast<ASR::OMPRegion_t>(omp_region_body.back()));
            omp_region_body.pop_back();
        }
    }

    // The end directive of these constructs is optional: the construct
    // ends with the statement that follows its directive, the DO loop
    // (with the loops it collapses nested in it) or the atomic statement
    static bool omp_end_directive_is_optional(ASR::omp_region_typeType region) {
        switch (region) {
            case ASR::omp_region_typeType::Do:
            case ASR::omp_region_typeType::ParallelDo:
            case ASR::omp_region_typeType::Taskloop:
            case ASR::omp_region_typeType::Distribute:
            case ASR::omp_region_typeType::TeamsDistribute:
            case ASR::omp_region_typeType::DistributeParallelDo:
            case ASR::omp_region_typeType::Atomic:
            case ASR::omp_region_typeType::Simd:
                return true;
            default:
                return false;
        }
    }

    static std::string omp_construct_name(ASR::omp_region_typeType region) {
        switch (region) {
            case ASR::omp_region_typeType::Do: return "do";
            case ASR::omp_region_typeType::ParallelDo: return "parallel do";
            case ASR::omp_region_typeType::Taskloop: return "taskloop";
            case ASR::omp_region_typeType::Distribute: return "distribute";
            case ASR::omp_region_typeType::TeamsDistribute: return "teams distribute";
            case ASR::omp_region_typeType::DistributeParallelDo: return "distribute parallel do";
            case ASR::omp_region_typeType::Atomic: return "atomic";
            case ASR::omp_region_typeType::Simd: return "simd";
            default: return "";
        }
    }

    static bool is_omp_end_directive(const AST::decl_stmt_t *stmt,
            ASR::omp_region_typeType region) {
        if (stmt->type != AST::decl_stmtType::Pragma) return false;
        const AST::Pragma_t *pragma = AST::down_cast<AST::Pragma_t>(stmt);
        if (pragma->m_type != AST::OMPPragma || !pragma->m_end) return false;
        std::string name = to_lower(pragma->m_construct_name);
        if (name == omp_construct_name(region)) return true;
        if (region == ASR::omp_region_typeType::ParallelDo
                && name == "parallel do simd") return true;
        if (region == ASR::omp_region_typeType::Do
                && name == "do simd") return true;
        return false;
    }

    // `m_body[i]` is a statement of `region`, a construct whose end directive
    // is optional and that was opened in this statement list. Ends the
    // construct, which is put in `body` if it is outermost, unless its end
    // directive or, for the two statements of an atomic capture, a second
    // statement and the end directive follow. Returns whether it ended.
    bool end_omp_region_without_end_directive(ASR::OMPRegion_t *region,
            Vec<ASR::stmt_t*> &body, AST::decl_stmt_t **m_body, size_t n_body,
            size_t i) {
        if (i + 1 < n_body && is_omp_end_directive(m_body[i + 1], region->m_region)) {
            return false;
        }
        if (region->m_region == ASR::omp_region_typeType::Atomic
                && i + 2 < n_body && m_body[i + 1]->type != AST::decl_stmtType::Pragma
                && is_omp_end_directive(m_body[i + 2], region->m_region)) {
            return false;
        }
        int open_regions = pragma_nesting_level_2;
        pragma_nesting_level_2--;
        collect_omp_body(region->m_region);
        finish_omp_region(open_regions);
        if (tmp) {
            body.push_back(al, ASRUtils::STMT(tmp));
            tmp = nullptr;
        }
        return true;
    }

    // A construct without its required end directive must not swallow the
    // statements of the program units that follow
    void check_omp_regions_ended() {
        if (omp_region_body.empty()) return;
        for (auto it = omp_region_body.rbegin(); it != omp_region_body.rend(); ++it) {
            if (!ASR::is_a<ASR::OMPRegion_t>(**it)) continue;
            ASR::OMPRegion_t *region = ASR::down_cast<ASR::OMPRegion_t>(*it);
            // A stand-alone directive and a section have no end directive;
            // report the construct that needs it
            if (region->m_region != ASR::omp_region_typeType::Barrier
                    && region->m_region != ASR::omp_region_typeType::Taskwait
                    && region->m_region != ASR::omp_region_typeType::OMPFlush
                    && region->m_region != ASR::omp_region_typeType::Section
                    && closed_omp_regions.find(region) == closed_omp_regions.end()) {
                diag.add(Diagnostic("the end directive of this OpenMP construct is missing",
                    Level::Error, Stage::Semantic, {Label("", {region->base.base.loc})}));
                break;
            }
        }
        omp_region_body.clear();
        closed_omp_regions.clear();
        omp_region_defaults.clear();
        open_omp_region_bodies.clear();
        pragma_nesting_level_2 = 0;
    }

    static std::string trim_omp_ws(std::string s) {
        size_t first = s.find_first_not_of(" \t\r\n");
        if (first == std::string::npos) return "";
        s.erase(0, first);
        LCompilers::rtrim(s);
        return s;
    }

    ASR::expr_t* parse_omp_integer_expr(const std::string &raw_expr,
            const std::string &clause_name, const Location &loc) {
        std::string expr_str = raw_expr;
        size_t first = expr_str.find_first_not_of(" \t\r\n");
        if (first == std::string::npos) {
            diag.add(Diagnostic("missing integer expression in OpenMP `" + clause_name + "` clause",
                Level::Error, Stage::Semantic, {Label("", {loc})}));
            throw SemanticAbort();
        }
        expr_str.erase(0, first);
        LCompilers::rtrim(expr_str);

        CompilerOptions expr_co = compiler_options;
        expr_co.interactive = true;
        expr_co.fixed_form = false;
        expr_co.continue_compilation = false;
        expr_co.openmp = false;
        diag::Diagnostics expr_diag;
        Result<AST::TranslationUnit_t*> res = parse(al, "(" + expr_str + ")\n",
            expr_diag, expr_co, loc.first);
        if (!res.ok || expr_diag.has_error() || res.result->n_items != 1
                || res.result->m_items[0]->type != AST::astType::expr) {
            diag.add(Diagnostic("invalid integer expression `" + expr_str
                + "` in OpenMP `" + clause_name + "` clause",
                Level::Error, Stage::Semantic, {Label("", {loc})}));
            throw SemanticAbort();
        }

        ASR::asr_t* saved_tmp = tmp;
        tmp = nullptr;
        visit_expr(*AST::down_cast<AST::expr_t>(res.result->m_items[0]));
        ASR::asr_t* result = tmp;
        tmp = saved_tmp;
        if (!result || !ASR::is_a<ASR::expr_t>(*result)) {
            diag.add(Diagnostic("invalid integer expression `" + expr_str
                + "` in OpenMP `" + clause_name + "` clause",
                Level::Error, Stage::Semantic, {Label("", {loc})}));
            throw SemanticAbort();
        }

        ASR::expr_t* expr = ASRUtils::EXPR(result);
        ASR::ttype_t* expr_type = ASRUtils::type_get_past_allocatable_pointer(
            ASRUtils::expr_type(expr));
        if (!ASR::is_a<ASR::Integer_t>(*expr_type) || ASRUtils::is_array(expr_type)) {
            diag.add(Diagnostic("the `" + clause_name
                + "` clause expression must be a scalar integer",
                Level::Error, Stage::Semantic, {Label("", {loc})}));
            throw SemanticAbort();
        }
        return expr;
    }

    ASR::symbol_t* resolve_omp_clause_variable(const Location &loc,
            const std::string &var_name, bool allow_implicit) {
        ASR::symbol_t *sym = current_scope->resolve_symbol(var_name);
        if (sym && (is_inaccessible_external_procedure(sym, var_name)
                || is_non_enclosing_module_or_program(sym))) {
            sym = nullptr;
        }
        if (!sym && allow_implicit && is_valid_fortran_identifier(var_name)
                && !check_is_explicit_intrinsic(var_name)) {
            sym = try_declare_implicit_variable(loc, var_name);
        }
        return sym;
    }

    Vec<ASR::omp_clause_t*> get_clauses(const AST::Pragma_t &x,
            OMPDefaultKind *default_kind = nullptr) {
        Location loc = x.base.base.loc;
        Vec<ASR::omp_clause_t*> clauses;
        clauses.reserve(al, x.n_clauses);
        bool has_if_clause = false;
        bool has_proc_bind_clause = false;
        bool has_default_clause = false;

        for (size_t i = 0; i < x.n_clauses; i++) {
            std::string clause = AST::down_cast<AST::String_t>(x.m_clauses[i])->m_s;
            size_t lparen = clause.find('(');
            size_t rparen = clause.rfind(')');
            std::string clause_name = trim_omp_ws(clause.substr(0, lparen));
            if (clause_name == "lastprivate") {
                std::string construct = to_lower(x.m_construct_name);
                if (construct != "do" && construct != "do simd"
                        && construct != "parallel do"
                        && construct != "parallel do simd") {
                    diag.add(Diagnostic(
                        "the clause lastprivate is not supported for " + construct,
                        Level::Error, Stage::Semantic, {Label("", {loc})}));
                    throw SemanticAbort();
                }
            }
            if (clause_name == "private" || clause_name == "lastprivate" || clause_name == "reduction" || clause_name == "shared" || clause_name == "firstprivate" || clause_name == "collapse" || clause_name == "num_teams" || clause_name == "thread_limit" || clause_name == "schedule" || clause_name == "num_threads" || clause_name == "map" || clause_name == "device") {
                if (lparen == std::string::npos || rparen == std::string::npos
                        || rparen < lparen || !trim_omp_ws(clause.substr(rparen + 1)).empty()) {
                    diag.add(Diagnostic("missing parenthesized argument in OpenMP `" + clause_name + "` clause",
                        Level::Error, Stage::Semantic, {Label("", {loc})}));
                    throw SemanticAbort();
                }
                std::string list = trim_omp_ws(clause.substr(lparen + 1, rparen - lparen - 1));
                Vec<ASR::expr_t*> vars;
                vars.reserve(al, 1);
                ASR::reduction_opType op = ASR::reduction_opType::ReduceAdd;
                ASR::map_typeType map_type = ASR::map_typeType::To;
                if (clause_name == "reduction") {
                    size_t colon = list.find(':');
                    std::string reduction_op = to_lower(trim_omp_ws(
                        colon == std::string::npos ? list : list.substr(0, colon)));
                    if ( reduction_op == "+" ) {
                        op = ASR::reduction_opType::ReduceAdd;
                    } else if ( reduction_op == "-" ) {
                        op = ASR::reduction_opType::ReduceSub;
                    } else if ( reduction_op == "*" ) {
                        op = ASR::reduction_opType::ReduceMul;
                    } else if ( reduction_op == "max" ) {
                        op = ASR::reduction_opType::ReduceMAX;
                    } else if ( reduction_op == "min" ) {
                        op = ASR::reduction_opType::ReduceMIN;
                    } else if ( reduction_op == ".and." ) {
                        op = ASR::reduction_opType::ReduceAND;
                    } else if ( reduction_op == ".or." ) {
                        op = ASR::reduction_opType::ReduceOR;
                    } else if ( reduction_op == ".eqv." ) {
                        op = ASR::reduction_opType::ReduceEQV;
                    } else if ( reduction_op == ".neqv." ) {
                        op = ASR::reduction_opType::ReduceNEQV;
                    } else {
                        diag.add(Diagnostic(
                            "The reduction operator "+ reduction_op
                            +" is not supported yet",
                            Level::Error, Stage::Semantic, {
                                Label("",{loc})
                            }));
                        throw SemanticAbort();
                    }
                    list = colon == std::string::npos ? "" : trim_omp_ws(list.substr(colon + 1));
                } else if (clause_name == "map") {
                    size_t colon = list.find(':');
                    std::string map_str = trim_omp_ws(
                        colon == std::string::npos ? list : list.substr(0, colon));
                    if (map_str == "to") {
                        map_type = ASR::map_typeType::To;
                    } else if (map_str == "from") {
                        map_type = ASR::map_typeType::From;
                    } else if (map_str == "tofrom") {
                        map_type = ASR::map_typeType::ToFrom;
                    } else {
                        diag.add(Diagnostic("The map type `" + map_str + "` is not supported", Level::Error, Stage::Semantic, {Label("", {loc})}));
                        throw SemanticAbort();
                    }
                    list = colon == std::string::npos ? "" : trim_omp_ws(list.substr(colon + 1));
                } else if (clause_name == "collapse") {
                    int collapse_value = std::stoi(list); // Get the value of N
                    clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(ASR::make_OMPCollapse_t(al, loc, ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, collapse_value, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))))));
                    continue;
                } else if (clause_name == "num_threads") {
                    ASR::expr_t* nt_expr = parse_omp_integer_expr(list, "num_threads", loc);
                    ASR::ttype_t* nt_type = ASRUtils::type_get_past_allocatable_pointer(ASRUtils::expr_type(nt_expr));
                    if (ASRUtils::extract_kind_from_ttype_t(nt_type) != 4) {
                        ASRUtils::ASRBuilder b(al, loc);
                        nt_expr = b.i2i_t(nt_expr, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)));
                    }
                    clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
                        ASR::make_OMPNumThreads_t(al, loc, nt_expr)));
                    continue;
                } else if (clause_name == "thread_limit") {
                    int thread_limit = std::stoi(list); // Get the value of N
                    clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(ASR::make_OMPThreadLimit_t(al, loc, ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, thread_limit, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))))));
                    continue;
                } else if (clause_name == "num_teams") {
                    int num_teams = std::stoi(list); // Get the value of N
                    clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(ASR::make_OMPNumTeams_t(al, loc, ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, num_teams, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))))));
                    continue;
                } else if (clause_name == "device") {
                    int dev = std::stoi(list); // Get the value of N
                    clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(ASR::make_OMPDevice_t(al, loc, ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, loc, dev, ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4)))))));
                    continue;
                } else if (clause_name == "schedule") {
                    ASR::schedule_typeType schedule_type;
                    size_t comma = list.find(',');
                    std::string schedule_kind = trim_omp_ws(
                        comma == std::string::npos ? list : list.substr(0, comma));
                    if (schedule_kind == "static") {
                        schedule_type = ASR::schedule_typeType::Static;
                    } else if (schedule_kind == "dynamic") {
                        schedule_type = ASR::schedule_typeType::Dynamic;
                    } else if (schedule_kind == "guided") {
                        schedule_type = ASR::schedule_typeType::Guided;
                    } else if (schedule_kind == "auto") {
                        schedule_type = ASR::schedule_typeType::Auto;
                    } else if (schedule_kind == "runtime") {
                        schedule_type = ASR::schedule_typeType::Runtime;
                    } else {
                        diag.add(Diagnostic("The schedule type `" + schedule_kind + "` is not supported", Level::Error, Stage::Semantic, {Label("", {loc})}));
                        throw SemanticAbort();
                    }
                    ASR::expr_t* chunk_expr = nullptr;
                    if (comma != std::string::npos) {
                        chunk_expr = parse_omp_integer_expr(list.substr(comma + 1), "schedule", loc);
                    }
                    clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
                        ASR::make_OMPSchedule_t(al, loc, schedule_type, chunk_expr)));
                    continue;
                }
                for (auto &s : LCompilers::string_split(list, ",", false)) {
                    s = trim_omp_ws(s);
                    bool is_array_section = false;
                    std::string section;
                    if (!s.empty() && s.back() == ')') {
                        size_t pos = s.find('(');
                        if (pos != std::string::npos && pos != s.size() - 1) {
                            section = trim_omp_ws(s.substr(pos + 1, s.size() - pos - 2));
                            s = trim_omp_ws(s.substr(0, pos));
                            is_array_section = true;
                        } else {
                            diag.add(Diagnostic("The clause variable `" + s + "` is not declared or not a variable", Level::Error, Stage::Semantic, {Label("", {loc})}));
                            throw SemanticAbort();
                        }
                    }
                    ASR::symbol_t *sym = resolve_omp_clause_variable(
                        loc, to_lower(s), !is_array_section);
                    ASR::symbol_t *sym_target = sym ? ASRUtils::symbol_get_past_external(sym) : nullptr;
                    if (!sym_target || !ASR::is_a<ASR::Variable_t>(*sym_target)) {
                        diag.add(Diagnostic("The clause variable `" + s + "` is not declared or not a variable", Level::Error, Stage::Semantic, {Label("", {loc})}));
                        throw SemanticAbort();
                    }
                    if(is_array_section) {
                        ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(sym_target);
                        if (!ASRUtils::is_array(var->m_type)) {
                            diag.add(Diagnostic("The clause variable `" + s + "` is not an array", Level::Error, Stage::Semantic, {Label("", {loc})}));
                            throw SemanticAbort();
                        } else {
                            Vec<ASR::array_index_t> args;
                            ASRUtils::ASRBuilder b(al, loc);
                            args.reserve(al, 1);
                            size_t colon = section.find(':');
                            std::string start = trim_omp_ws(section.substr(0, colon));
                            std::string end = trim_omp_ws(section.substr(colon + 1));
                            ASR::array_index_t idx;
                            idx.loc = loc;
                            idx.m_left = b.i32(stoi(start));
                            idx.m_right = b.i32(stoi(end));
                            idx.m_step = b.i32(1);
                            args.push_back(al, idx);
                            vars.push_back(al, ASRUtils::EXPR(ASR::make_ArraySection_t(al, loc, ASRUtils::EXPR(ASR::make_Var_t(al, loc, sym)),
                                args.p, args.n, ASRUtils::type_get_past_allocatable(var->m_type), nullptr)));
                        }
                    } else {
                        vars.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, sym)));
                    }
                }
                if (clause_name == "private") {
                    clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
                        ASR::make_OMPPrivate_t(al, loc, vars.p, vars.n)));
                } else if (clause_name == "shared") {
                    clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
                        ASR::make_OMPShared_t(al, loc, vars.p, vars.n)));
                } else if (clause_name == "firstprivate") {
                    clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
                        ASR::make_OMPFirstPrivate_t(al, loc, vars.p, vars.n)));
                } else if (clause_name == "lastprivate") {
                    clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
                        ASR::make_OMPLastPrivate_t(al, loc, vars.p, vars.n)));
                } else if (clause_name == "map") {
                    clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
                        ASR::make_OMPMap_t(al, loc, map_type, vars.p, vars.n)));
                } else {
                    if (op == ASR::reduction_opType::ReduceAND
                            || op == ASR::reduction_opType::ReduceOR
                            || op == ASR::reduction_opType::ReduceEQV
                            || op == ASR::reduction_opType::ReduceNEQV) {
                        for (size_t k = 0; k < vars.size(); k++) {
                            ASR::ttype_t* var_type = ASRUtils::type_get_past_allocatable_pointer(
                                ASRUtils::expr_type(vars[k]));
                            if (!ASRUtils::is_logical(*var_type)) {
                                diag.add(Diagnostic(
                                    "reduction variable must be of type logical, found "
                                    + ASRUtils::type_to_str_with_kind(var_type, vars[k]),
                                    Level::Error, Stage::Semantic, {
                                        Label("", {loc})
                                    }));
                                throw SemanticAbort();
                            }
                        }
                    }
                    clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
                        ASR::make_OMPReduction_t(al, loc, op, vars.p, vars.n)));
                }
            } else if (clause_name == "if") {
                std::string construct = to_lower(x.m_construct_name);
                if (construct != "parallel" && construct != "parallel do"
                        && construct != "parallel sections"
                        && construct != "task") {
                    diag.add(Diagnostic(
                        "the if clause is not supported for " + construct,
                        Level::Error, Stage::Semantic, {Label("", {loc})}));
                    throw SemanticAbort();
                }
                if (has_if_clause) {
                    diag.add(Diagnostic(
                        "duplicate if clause in openmp directive",
                        Level::Error, Stage::Semantic, {Label("", {loc})}));
                    throw SemanticAbort();
                }
                has_if_clause = true;
                size_t open_pos = clause.find('(');
                if (open_pos == std::string::npos || clause.back() != ')') {
                    diag.add(Diagnostic(
                        "expected scalar logical expression in openmp if clause",
                        Level::Error, Stage::Semantic, {Label("", {loc})}));
                    throw SemanticAbort();
                }
                std::string inner = clause.substr(
                    open_pos + 1, clause.size() - open_pos - 2);
                size_t colon_pos = std::string::npos;
                size_t paren_depth = 0;
                char in_quote = 0;
                for (size_t k = 0; k < inner.size(); k++) {
                    char ch = inner[k];
                    if (in_quote) {
                        if (ch == in_quote) in_quote = 0;
                    } else if (ch == '\'' || ch == '"') {
                        in_quote = ch;
                    } else if (ch == '(') {
                        paren_depth++;
                    } else if (ch == ')' && paren_depth > 0) {
                        paren_depth--;
                    } else if (ch == ':' && paren_depth == 0) {
                        colon_pos = k;
                        break;
                    }
                }
                std::string expr_str = inner;
                if (colon_pos != std::string::npos) {
                    std::string modifier = inner.substr(0, colon_pos);
                    size_t m_start = modifier.find_first_not_of(" \t");
                    if (m_start == std::string::npos) {
                        modifier.clear();
                    } else {
                        modifier.erase(0, m_start);
                        LCompilers::rtrim(modifier);
                    }
                    std::string expected_modifier =
                        (construct == "task") ? "task" : "parallel";
                    if (modifier != expected_modifier) {
                        diag.add(Diagnostic(
                            "the if clause modifier `" + modifier + "` is not supported for " + construct,
                            Level::Error, Stage::Semantic, {Label("", {loc})}));
                        throw SemanticAbort();
                    }
                    expr_str = inner.substr(colon_pos + 1);
                }
                size_t e_start = expr_str.find_first_not_of(" \t");
                if (e_start == std::string::npos) {
                    expr_str.clear();
                } else {
                    expr_str.erase(0, e_start);
                    LCompilers::rtrim(expr_str);
                }
                if (expr_str.empty()) {
                    diag.add(Diagnostic(
                        "expected scalar logical expression in openmp if clause",
                        Level::Error, Stage::Semantic, {Label("", {loc})}));
                    throw SemanticAbort();
                }
                CompilerOptions expr_co = compiler_options;
                expr_co.interactive = true;
                expr_co.fixed_form = false;
                expr_co.openmp = false;
                expr_co.c_preprocessor = false;
                expr_co.continue_compilation = false;
                diag::Diagnostics expr_diag;
                Result<AST::TranslationUnit_t*> parsed = parse(
                    al, expr_str, expr_diag, expr_co, loc.first);
                if (!parsed.ok || parsed.result->n_items != 1
                        || parsed.result->m_items[0]->type != AST::astType::expr) {
                    diag.add(Diagnostic(
                        "invalid expression in openmp if clause: `" + expr_str + "`",
                        Level::Error, Stage::Semantic, {Label("", {loc})}));
                    throw SemanticAbort();
                }
                AST::expr_t *ast_cond = AST::down_cast<AST::expr_t>(
                    parsed.result->m_items[0]);
                this->visit_expr(*ast_cond);
                ASR::expr_t *cond_expr = ASRUtils::EXPR(tmp);
                tmp = nullptr;
                ASR::ttype_t *cond_type = ASRUtils::type_get_past_allocatable_pointer(
                    ASRUtils::expr_type(cond_expr));
                if (!ASR::is_a<ASR::Logical_t>(*cond_type) || ASRUtils::is_array(cond_type)) {
                    diag.add(Diagnostic(
                        "expected scalar logical expression in openmp if clause, but received " +
                        ASRUtils::type_to_str_with_kind(cond_type, cond_expr) + " instead",
                        Level::Error, Stage::Semantic, {Label("", {loc})}));
                    throw SemanticAbort();
                }
                clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
                    ASR::make_OMPIf_t(al, loc, cond_expr)));
                continue;
            } else if (clause_name == "proc_bind") {
                std::string construct = to_lower(x.m_construct_name);
                if (construct != "parallel" && construct != "parallel do"
                        && construct != "parallel do simd"
                        && construct != "parallel sections"
                        && construct != "parallel workshare"
                        && construct != "distribute parallel do") {
                    diag.add(Diagnostic(
                        "the clause proc_bind is not supported for " + construct,
                        Level::Error, Stage::Semantic, {Label("", {loc})}));
                    throw SemanticAbort();
                }
                if (has_proc_bind_clause) {
                    diag.add(Diagnostic(
                        "duplicate proc_bind clause in openmp directive",
                        Level::Error, Stage::Semantic, {Label("", {loc})}));
                    throw SemanticAbort();
                }
                has_proc_bind_clause = true;
                std::string kind;
                if (lparen != std::string::npos && rparen != std::string::npos
                        && rparen > lparen
                        && trim_omp_ws(clause.substr(rparen + 1)).empty()) {
                    kind = trim_omp_ws(clause.substr(lparen + 1, rparen - lparen - 1));
                }
                ASR::proc_bind_kindType proc_bind_kind;
                if (kind == "primary" || kind == "master") {
                    proc_bind_kind = ASR::proc_bind_kindType::ProcBindPrimary;
                } else if (kind == "close") {
                    proc_bind_kind = ASR::proc_bind_kindType::ProcBindClose;
                } else if (kind == "spread") {
                    proc_bind_kind = ASR::proc_bind_kindType::ProcBindSpread;
                } else {
                    diag.add(Diagnostic(
                        "the proc_bind clause expects one of primary, master, close or spread",
                        Level::Error, Stage::Semantic, {Label("", {loc})}));
                    throw SemanticAbort();
                }
                clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
                    ASR::make_OMPProcBind_t(al, loc, proc_bind_kind)));
                continue;
            } else if (clause_name == "default") {
                std::string construct = to_lower(x.m_construct_name);
                if (!omp_construct_allows_default(construct)) {
                    diag.add(Diagnostic(
                        "the default clause is not supported for " + construct,
                        Level::Error, Stage::Semantic, {Label("", {loc})}));
                    throw SemanticAbort();
                }
                if (has_default_clause) {
                    diag.add(Diagnostic(
                        "duplicate default clause in openmp directive",
                        Level::Error, Stage::Semantic, {Label("", {loc})}));
                    throw SemanticAbort();
                }
                has_default_clause = true;
                std::string kind;
                if (lparen != std::string::npos && rparen != std::string::npos
                        && rparen > lparen
                        && trim_omp_ws(clause.substr(rparen + 1)).empty()) {
                    kind = to_lower(trim_omp_ws(clause.substr(lparen + 1, rparen - lparen - 1)));
                }
                if (kind == "shared" || kind == "none") {
                    // A variable that no data-sharing clause names is shared,
                    // which is what default(shared) asks for. default(none)
                    // only requires every such variable to be named, so a
                    // valid program means the same without the clause.
                    continue;
                } else if (kind == "private") {
                    if (default_kind != nullptr) {
                        *default_kind = OMPDefaultKind::Private;
                    }
                    continue;
                } else if (kind == "firstprivate") {
                    if (default_kind != nullptr) {
                        *default_kind = OMPDefaultKind::FirstPrivate;
                    }
                    continue;
                } else {
                    diag.add(Diagnostic("the default clause expects one of shared, none, private or firstprivate", Level::Error, Stage::Semantic, {Label("", {loc})}));
                    throw SemanticAbort();
                }
            } else if (clause_name == "simdlen"
                    && (to_lower(x.m_construct_name) == "simd"
                        || to_lower(x.m_construct_name) == "do simd"
                        || to_lower(x.m_construct_name) == "parallel do simd")) {
                // simdlen only suggests how many iterations to run
                // concurrently in SIMD lanes and does not change what the
                // program means, so it is not needed to lower the construct.
                continue;
            } else if (clause_name == "safelen"
                    && (to_lower(x.m_construct_name) == "simd"
                        || to_lower(x.m_construct_name) == "do simd"
                        || to_lower(x.m_construct_name) == "parallel do simd")) {
                // safelen limits how many iterations may run concurrently.
                // Running them in order satisfies it, but a simd region can
                // also be offloaded with every iteration concurrent, so the
                // limit cannot be dropped.
                diag.add(Diagnostic("the safelen clause is not supported yet",
                    Level::Error, Stage::Semantic, {Label("", {loc})}));
                throw SemanticAbort();
            } else if (clause_name == "hint" &&
                    (LCompilers::startswith(to_lower(x.m_construct_name), "critical") ||
                     to_lower(x.m_construct_name) == "atomic")) {
                // A hint only suggests how to implement the mutual exclusion
                // and does not change what the program means, so it is
                // not needed to lower the construct.
                continue;
            } else if (to_lower(x.m_construct_name) == "atomic" &&
                    clause == clause_name &&
                    (clause_name == "read" || clause_name == "write" ||
                     clause_name == "update" || clause_name == "capture" ||
                     clause_name == "seq_cst" || clause_name == "acq_rel" ||
                     clause_name == "acquire" || clause_name == "release" ||
                     clause_name == "relaxed")) {
                // The OpenMP pass lowers every atomic construct with
                // GOMP_atomic_start/GOMP_atomic_end around its statement(s),
                // providing sequentially consistent mutual exclusion for
                // read, write, update, capture, and all memory-order clauses.
                continue;
            } else {
                diag.add(Diagnostic("the clause " + clause_name + " is not supported for " + to_lower(x.m_construct_name), Level::Error, Stage::Semantic, {Label("", {loc})}));
                throw SemanticAbort();
            }
        }
        return clauses;
    }

    void append_omp_end_nowait(const AST::Pragma_t &x, const Location &loc) {
        if (omp_region_body.empty() || !ASR::is_a<ASR::OMPRegion_t>(*omp_region_body.back())) {
            return;
        }
        bool has_nowait = false;
        for (size_t i = 0; i < x.n_clauses; i++) {
            std::string clause = to_lower(AST::down_cast<AST::String_t>(x.m_clauses[i])->m_s);
            if (clause == "nowait") {
                has_nowait = true;
                break;
            }
        }
        if (!has_nowait) return;
        ASR::OMPRegion_t* omp_region = ASR::down_cast<ASR::OMPRegion_t>(omp_region_body.back());
        Vec<ASR::omp_clause_t*> new_clauses;
        new_clauses.reserve(al, omp_region->n_clauses + 1);
        for (size_t i = 0; i < omp_region->n_clauses; i++) {
            new_clauses.push_back(al, omp_region->m_clauses[i]);
        }
        new_clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
            ASR::make_OMPNowait_t(al, loc)));
        omp_region->m_clauses = new_clauses.p;
        omp_region->n_clauses = new_clauses.size();
    }

    void visit_Pragma(const AST::Pragma_t &x) {
        if ( !compiler_options.openmp ) {
            return;
        }
        Location loc = x.base.base.loc;
        if (x.m_type == AST::OMPPragma) {
            int open_regions = pragma_nesting_level_2;
            if (x.m_end) {
                pragma_nesting_level_2--;
                if (LCompilers::startswith(x.m_construct_name, "parallel sections")) {
                    // Collect the body of the previous section
                    pragma_nesting_level_2--;
                    collect_omp_body(ASR::omp_region_typeType::Section);
                    // Now collect stmts of all Sections inside the parallel sections and add it in body of ParallelSections OMPRegion_t
                    collect_omp_body(ASR::omp_region_typeType::ParallelSections);
                } else if (LCompilers::startswith(x.m_construct_name, "sections")) {
                    // Collect the body of the previous section
                    pragma_nesting_level_2--;
                    collect_omp_body(ASR::omp_region_typeType::Section);
                    // Now collect stmts of all Sections inside the parallel sections and add it in body of ParallelSections OMPRegion_t
                    collect_omp_body(ASR::omp_region_typeType::Sections);
                } else if (LCompilers::startswith(x.m_construct_name, "single") ||
                           LCompilers::startswith(x.m_construct_name, "workshare")) {
                    collect_omp_body(ASR::omp_region_typeType::Single);
                    append_omp_end_nowait(x, loc);
                } else if (LCompilers::startswith(x.m_construct_name, "master")) {
                    collect_omp_body(ASR::omp_region_typeType::Master);
                } else if (LCompilers::startswith(x.m_construct_name, "taskloop")) {
                    collect_omp_body(ASR::omp_region_typeType::Taskloop);
                } else if (LCompilers::startswith(x.m_construct_name, "task")) {
                    collect_omp_body(ASR::omp_region_typeType::Task);
                } else if (LCompilers::startswith(x.m_construct_name, "parallel do")) {
                    collect_omp_body(ASR::omp_region_typeType::ParallelDo);
                } else if (LCompilers::startswith(x.m_construct_name, "parallel workshare")) {
                    collect_omp_body(ASR::omp_region_typeType::Parallel);
                    if (!omp_region_body.empty() && ASR::is_a<ASR::OMPRegion_t>(*omp_region_body.back())) {
                        ASR::OMPRegion_t* parallel_region = ASR::down_cast<ASR::OMPRegion_t>(omp_region_body.back());
                        bool parallelized = false;
                        if (parallel_region->n_body == 1 &&
                                ASR::is_a<ASR::Assignment_t>(*parallel_region->m_body[0])) {
                            ASR::Assignment_t* assign = ASR::down_cast<ASR::Assignment_t>(parallel_region->m_body[0]);
                            ASR::ttype_t* lhs_type = ASRUtils::expr_type(assign->m_target);
                            int rank = ASRUtils::is_array(lhs_type)
                                ? ASRUtils::extract_n_dims_from_ttype(lhs_type) : 0;
                            auto is_plain_scalar_elem = [](ASR::ttype_t* t) -> bool {
                                ASR::ttype_t* et = ASRUtils::extract_type(t);
                                return et && (ASR::is_a<ASR::Integer_t>(*et) ||
                                              ASR::is_a<ASR::Real_t>(*et) ||
                                              ASR::is_a<ASR::Complex_t>(*et) ||
                                              ASR::is_a<ASR::Logical_t>(*et));
                            };
                            auto is_simple_arr_designator = [&](ASR::expr_t* e) -> bool {
                                e = ASRUtils::get_past_array_physical_cast(e);
                                if (ASR::is_a<ASR::Var_t>(*e)) return true;
                                if (ASR::is_a<ASR::StructInstanceMember_t>(*e)) {
                                    auto* sm = ASR::down_cast<ASR::StructInstanceMember_t>(e);
                                    return !ASRUtils::is_array(ASRUtils::expr_type(sm->m_v));
                                }
                                if (ASR::is_a<ASR::ArraySection_t>(*e)) {
                                    auto* sec = ASR::down_cast<ASR::ArraySection_t>(e);
                                    ASR::expr_t* base = ASRUtils::get_past_array_physical_cast(sec->m_v);
                                    if (!ASR::is_a<ASR::Var_t>(*base) &&
                                        !(ASR::is_a<ASR::StructInstanceMember_t>(*base) &&
                                          !ASRUtils::is_array(ASRUtils::expr_type(
                                              ASR::down_cast<ASR::StructInstanceMember_t>(base)->m_v)))) {
                                        return false;
                                    }
                                    for (size_t k = 0; k < sec->n_args; k++) {
                                        if (sec->m_args[k].m_step != nullptr) {
                                            ASR::expr_t* sv = ASRUtils::expr_value(sec->m_args[k].m_step);
                                            if (!sv || !ASR::is_a<ASR::IntegerConstant_t>(*sv) ||
                                                ASR::down_cast<ASR::IntegerConstant_t>(sv)->m_n != 1) {
                                                return false;
                                            }
                                        }
                                    }
                                    return true;
                                }
                                return false;
                            };
                            std::function<bool(ASR::expr_t*)> is_eligible_ws_expr = [&](ASR::expr_t* e) -> bool {
                                if (!e) return false;
                                ASR::ttype_t* et = ASRUtils::expr_type(e);
                                if (!is_plain_scalar_elem(et)) return false;
                                if (!ASRUtils::is_array(et)) {
                                    switch (e->type) {
                                        case ASR::exprType::IntegerConstant:
                                        case ASR::exprType::RealConstant:
                                        case ASR::exprType::ComplexConstant:
                                        case ASR::exprType::LogicalConstant:
                                        case ASR::exprType::Var:
                                            return true;
                                        case ASR::exprType::StructInstanceMember:
                                            return !ASRUtils::is_array(ASRUtils::expr_type(
                                                ASR::down_cast<ASR::StructInstanceMember_t>(e)->m_v));
                                        case ASR::exprType::Cast:
                                            return is_eligible_ws_expr(ASR::down_cast<ASR::Cast_t>(e)->m_arg);
                                        case ASR::exprType::IntegerBinOp: {
                                            auto* b = ASR::down_cast<ASR::IntegerBinOp_t>(e);
                                            return is_eligible_ws_expr(b->m_left) && is_eligible_ws_expr(b->m_right);
                                        }
                                        case ASR::exprType::RealBinOp: {
                                            auto* b = ASR::down_cast<ASR::RealBinOp_t>(e);
                                            return is_eligible_ws_expr(b->m_left) && is_eligible_ws_expr(b->m_right);
                                        }
                                        case ASR::exprType::ComplexBinOp: {
                                            auto* b = ASR::down_cast<ASR::ComplexBinOp_t>(e);
                                            return is_eligible_ws_expr(b->m_left) && is_eligible_ws_expr(b->m_right);
                                        }
                                        case ASR::exprType::IntegerUnaryMinus:
                                            return is_eligible_ws_expr(ASR::down_cast<ASR::IntegerUnaryMinus_t>(e)->m_arg);
                                        case ASR::exprType::RealUnaryMinus:
                                            return is_eligible_ws_expr(ASR::down_cast<ASR::RealUnaryMinus_t>(e)->m_arg);
                                        case ASR::exprType::ComplexUnaryMinus:
                                            return is_eligible_ws_expr(ASR::down_cast<ASR::ComplexUnaryMinus_t>(e)->m_arg);
                                        case ASR::exprType::ComplexConstructor: {
                                            auto* cc = ASR::down_cast<ASR::ComplexConstructor_t>(e);
                                            return is_eligible_ws_expr(cc->m_re) && is_eligible_ws_expr(cc->m_im);
                                        }
                                        default:
                                            return false;
                                    }
                                }
                                if (ASRUtils::extract_n_dims_from_ttype(et) != rank) return false;
                                switch (e->type) {
                                    case ASR::exprType::Var:
                                    case ASR::exprType::StructInstanceMember:
                                    case ASR::exprType::ArraySection:
                                        return is_simple_arr_designator(e);
                                    case ASR::exprType::ArrayPhysicalCast:
                                        return is_eligible_ws_expr(ASR::down_cast<ASR::ArrayPhysicalCast_t>(e)->m_arg);
                                    case ASR::exprType::ArrayBroadcast:
                                        return is_eligible_ws_expr(ASR::down_cast<ASR::ArrayBroadcast_t>(e)->m_array);
                                    case ASR::exprType::Cast:
                                        return is_eligible_ws_expr(ASR::down_cast<ASR::Cast_t>(e)->m_arg);
                                    case ASR::exprType::IntegerBinOp: {
                                        auto* b = ASR::down_cast<ASR::IntegerBinOp_t>(e);
                                        return is_eligible_ws_expr(b->m_left) && is_eligible_ws_expr(b->m_right);
                                    }
                                    case ASR::exprType::RealBinOp: {
                                        auto* b = ASR::down_cast<ASR::RealBinOp_t>(e);
                                        return is_eligible_ws_expr(b->m_left) && is_eligible_ws_expr(b->m_right);
                                    }
                                    case ASR::exprType::ComplexBinOp: {
                                        auto* b = ASR::down_cast<ASR::ComplexBinOp_t>(e);
                                        return is_eligible_ws_expr(b->m_left) && is_eligible_ws_expr(b->m_right);
                                    }
                                    case ASR::exprType::LogicalBinOp: {
                                        auto* b = ASR::down_cast<ASR::LogicalBinOp_t>(e);
                                        return is_eligible_ws_expr(b->m_left) && is_eligible_ws_expr(b->m_right);
                                    }
                                    case ASR::exprType::IntegerUnaryMinus:
                                        return is_eligible_ws_expr(ASR::down_cast<ASR::IntegerUnaryMinus_t>(e)->m_arg);
                                    case ASR::exprType::RealUnaryMinus:
                                        return is_eligible_ws_expr(ASR::down_cast<ASR::RealUnaryMinus_t>(e)->m_arg);
                                    case ASR::exprType::ComplexUnaryMinus:
                                        return is_eligible_ws_expr(ASR::down_cast<ASR::ComplexUnaryMinus_t>(e)->m_arg);
                                    case ASR::exprType::LogicalNot:
                                        return is_eligible_ws_expr(ASR::down_cast<ASR::LogicalNot_t>(e)->m_arg);
                                    case ASR::exprType::ComplexRe:
                                        return is_eligible_ws_expr(ASR::down_cast<ASR::ComplexRe_t>(e)->m_arg);
                                    case ASR::exprType::ComplexIm:
                                        return is_eligible_ws_expr(ASR::down_cast<ASR::ComplexIm_t>(e)->m_arg);
                                    case ASR::exprType::ComplexConstructor: {
                                        auto* cc = ASR::down_cast<ASR::ComplexConstructor_t>(e);
                                        return is_eligible_ws_expr(cc->m_re) && is_eligible_ws_expr(cc->m_im);
                                    }
                                    case ASR::exprType::IntrinsicElementalFunction: {
                                        auto* f = ASR::down_cast<ASR::IntrinsicElementalFunction_t>(e);
                                        for (size_t k = 0; k < f->n_args; k++) {
                                            if (f->m_args[k] && !is_eligible_ws_expr(f->m_args[k])) return false;
                                        }
                                        return true;
                                    }
                                    default:
                                        return false;
                                }
                            };

                            if (assign->m_overloaded == nullptr && !assign->m_move_allocation &&
                                    rank >= 1 && rank <= 3 &&
                                    !ASRUtils::is_allocatable(lhs_type) &&
                                    is_plain_scalar_elem(lhs_type) &&
                                    is_simple_arr_designator(assign->m_target) &&
                                    is_eligible_ws_expr(assign->m_value)) {
                                ASRUtils::ASRBuilder b(al, assign->base.base.loc);
                                ASRUtils::ExprStmtDuplicator dup(al);
                                ASR::ttype_t* i32_t = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, 4));
                                std::vector<ASR::expr_t*> idx_vars;
                                idx_vars.reserve(rank);
                                for (int d = 0; d < rank; d++) {
                                    std::string vname = current_scope->get_unique_name("__omp_ws_i");
                                    ASR::symbol_t* vsym = ASR::down_cast<ASR::symbol_t>(
                                        ASRUtils::make_Variable_t_util(al, loc, current_scope, s2c(al, vname),
                                            nullptr, 0, ASR::intentType::Local, nullptr, nullptr,
                                            ASR::storage_typeType::Default, i32_t, nullptr,
                                            ASR::abiType::Source, ASR::accessType::Public,
                                            ASR::presenceType::Required, false));
                                    current_scope->add_symbol(vname, vsym);
                                    idx_vars.push_back(ASRUtils::EXPR(ASR::make_Var_t(al, loc, vsym)));
                                }
                                auto make_arr_item = [&](ASR::expr_t* arr_expr) -> ASR::expr_t* {
                                    arr_expr = ASRUtils::get_past_array_physical_cast(arr_expr);
                                    ASR::ttype_t* elem_t = ASRUtils::extract_type(ASRUtils::expr_type(arr_expr));
                                    Vec<ASR::array_index_t> indices;
                                    if (ASR::is_a<ASR::ArraySection_t>(*arr_expr)) {
                                        auto* sec = ASR::down_cast<ASR::ArraySection_t>(arr_expr);
                                        ASR::expr_t* base = dup.duplicate_expr(
                                            ASRUtils::get_past_array_physical_cast(sec->m_v));
                                        indices.reserve(al, sec->n_args);
                                        int slice_d = 0;
                                        for (size_t k = 0; k < sec->n_args; k++) {
                                            ASR::array_index_t ai;
                                            ai.loc = loc;
                                            ai.m_left = nullptr;
                                            ai.m_step = nullptr;
                                            if (sec->m_args[k].m_left == nullptr && sec->m_args[k].m_step == nullptr) {
                                                ai.m_right = dup.duplicate_expr(sec->m_args[k].m_right);
                                            } else {
                                                ASR::expr_t* lb = sec->m_args[k].m_left
                                                    ? dup.duplicate_expr(sec->m_args[k].m_left)
                                                    : ASRUtils::EXPR(ASR::make_ArrayBound_t(al, loc,
                                                        dup.duplicate_expr(ASRUtils::get_past_array_physical_cast(sec->m_v)),
                                                        b.i32(k + 1), i32_t, ASR::arrayboundType::LBound, nullptr));
                                                if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(lb)) != 4) {
                                                    lb = ASRUtils::EXPR(ASR::make_Cast_t(al, loc, lb,
                                                        ASR::cast_kindType::IntegerToInteger, i32_t, nullptr, nullptr));
                                                }
                                                ai.m_right = b.Add(lb, idx_vars[slice_d++]);
                                            }
                                            indices.push_back(al, ai);
                                        }
                                        return ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(
                                            al, loc, base, indices.p, indices.n, elem_t,
                                            ASR::arraystorageType::ColMajor, nullptr));
                                    }
                                    ASR::expr_t* base = dup.duplicate_expr(arr_expr);
                                    indices.reserve(al, rank);
                                    for (int d = 0; d < rank; d++) {
                                        ASR::expr_t* lb = ASRUtils::EXPR(ASR::make_ArrayBound_t(al, loc,
                                            dup.duplicate_expr(arr_expr), b.i32(d + 1),
                                            i32_t, ASR::arrayboundType::LBound, nullptr));
                                        ASR::array_index_t ai;
                                        ai.loc = loc;
                                        ai.m_left = nullptr;
                                        ai.m_step = nullptr;
                                        ai.m_right = b.Add(lb, idx_vars[d]);
                                        indices.push_back(al, ai);
                                    }
                                    return ASRUtils::EXPR(ASRUtils::make_ArrayItem_t_util(
                                        al, loc, base, indices.p, indices.n, elem_t,
                                        ASR::arraystorageType::ColMajor, nullptr));
                                };
                                std::function<ASR::expr_t*(ASR::expr_t*)> index_ws_expr = [&](ASR::expr_t* e) -> ASR::expr_t* {
                                    ASR::ttype_t* et = ASRUtils::expr_type(e);
                                    if (!ASRUtils::is_array(et)) {
                                        return dup.duplicate_expr(e);
                                    }
                                    ASR::ttype_t* scalar_t = ASRUtils::extract_type(et);
                                    switch (e->type) {
                                        case ASR::exprType::Var:
                                        case ASR::exprType::StructInstanceMember:
                                        case ASR::exprType::ArraySection:
                                            return make_arr_item(e);
                                        case ASR::exprType::ArrayPhysicalCast:
                                            return index_ws_expr(ASR::down_cast<ASR::ArrayPhysicalCast_t>(e)->m_arg);
                                        case ASR::exprType::ArrayBroadcast:
                                            return index_ws_expr(ASR::down_cast<ASR::ArrayBroadcast_t>(e)->m_array);
                                        case ASR::exprType::Cast: {
                                            auto* c = ASR::down_cast<ASR::Cast_t>(e);
                                            return ASRUtils::EXPR(ASR::make_Cast_t(al, loc,
                                                index_ws_expr(c->m_arg), c->m_kind, scalar_t, nullptr, nullptr));
                                        }
                                        case ASR::exprType::IntegerBinOp: {
                                            auto* op = ASR::down_cast<ASR::IntegerBinOp_t>(e);
                                            return ASRUtils::EXPR(ASR::make_IntegerBinOp_t(al, loc,
                                                index_ws_expr(op->m_left), op->m_op, index_ws_expr(op->m_right),
                                                scalar_t, nullptr));
                                        }
                                        case ASR::exprType::RealBinOp: {
                                            auto* op = ASR::down_cast<ASR::RealBinOp_t>(e);
                                            return ASRUtils::EXPR(ASR::make_RealBinOp_t(al, loc,
                                                index_ws_expr(op->m_left), op->m_op, index_ws_expr(op->m_right),
                                                scalar_t, nullptr));
                                        }
                                        case ASR::exprType::ComplexBinOp: {
                                            auto* op = ASR::down_cast<ASR::ComplexBinOp_t>(e);
                                            return ASRUtils::EXPR(ASR::make_ComplexBinOp_t(al, loc,
                                                index_ws_expr(op->m_left), op->m_op, index_ws_expr(op->m_right),
                                                scalar_t, nullptr));
                                        }
                                        case ASR::exprType::LogicalBinOp: {
                                            auto* op = ASR::down_cast<ASR::LogicalBinOp_t>(e);
                                            return ASRUtils::EXPR(ASR::make_LogicalBinOp_t(al, loc,
                                                index_ws_expr(op->m_left), op->m_op, index_ws_expr(op->m_right),
                                                scalar_t, nullptr));
                                        }
                                        case ASR::exprType::IntegerUnaryMinus:
                                            return ASRUtils::EXPR(ASR::make_IntegerUnaryMinus_t(al, loc,
                                                index_ws_expr(ASR::down_cast<ASR::IntegerUnaryMinus_t>(e)->m_arg),
                                                scalar_t, nullptr));
                                        case ASR::exprType::RealUnaryMinus:
                                            return ASRUtils::EXPR(ASR::make_RealUnaryMinus_t(al, loc,
                                                index_ws_expr(ASR::down_cast<ASR::RealUnaryMinus_t>(e)->m_arg),
                                                scalar_t, nullptr));
                                        case ASR::exprType::ComplexUnaryMinus:
                                            return ASRUtils::EXPR(ASR::make_ComplexUnaryMinus_t(al, loc,
                                                index_ws_expr(ASR::down_cast<ASR::ComplexUnaryMinus_t>(e)->m_arg),
                                                scalar_t, nullptr));
                                        case ASR::exprType::LogicalNot:
                                            return ASRUtils::EXPR(ASR::make_LogicalNot_t(al, loc,
                                                index_ws_expr(ASR::down_cast<ASR::LogicalNot_t>(e)->m_arg),
                                                scalar_t, nullptr));
                                        case ASR::exprType::ComplexRe:
                                            return ASRUtils::EXPR(ASR::make_ComplexRe_t(al, loc,
                                                index_ws_expr(ASR::down_cast<ASR::ComplexRe_t>(e)->m_arg),
                                                scalar_t, nullptr));
                                        case ASR::exprType::ComplexIm:
                                            return ASRUtils::EXPR(ASR::make_ComplexIm_t(al, loc,
                                                index_ws_expr(ASR::down_cast<ASR::ComplexIm_t>(e)->m_arg),
                                                scalar_t, nullptr));
                                        case ASR::exprType::ComplexConstructor: {
                                            auto* cc = ASR::down_cast<ASR::ComplexConstructor_t>(e);
                                            return ASRUtils::EXPR(ASR::make_ComplexConstructor_t(al, loc,
                                                index_ws_expr(cc->m_re), index_ws_expr(cc->m_im),
                                                scalar_t, nullptr));
                                        }
                                        case ASR::exprType::IntrinsicElementalFunction: {
                                            auto* f = ASR::down_cast<ASR::IntrinsicElementalFunction_t>(e);
                                            Vec<ASR::expr_t*> new_args;
                                            new_args.reserve(al, f->n_args);
                                            for (size_t k = 0; k < f->n_args; k++) {
                                                new_args.push_back(al, f->m_args[k] ? index_ws_expr(f->m_args[k]) : nullptr);
                                            }
                                            return ASRUtils::EXPR(ASR::make_IntrinsicElementalFunction_t(al, loc,
                                                f->m_intrinsic_id, new_args.p, new_args.n, f->m_overload_id,
                                                scalar_t, nullptr));
                                        }
                                        default:
                                            return dup.duplicate_expr(e);
                                    }
                                };

                                ASR::expr_t* scalar_lhs = make_arr_item(assign->m_target);
                                ASR::expr_t* scalar_rhs = index_ws_expr(assign->m_value);
                                ASR::stmt_t* inner_stmt = ASRUtils::STMT(ASRUtils::make_Assignment_t_util(
                                    al, loc, scalar_lhs, scalar_rhs, nullptr, false, false));

                                // Compute extent along each dimension of lhs
                                ASR::expr_t* lhs_unwrapped = ASRUtils::get_past_array_physical_cast(assign->m_target);
                                std::vector<ASR::expr_t*> extents(rank, nullptr);
                                if (ASR::is_a<ASR::ArraySection_t>(*lhs_unwrapped)) {
                                    auto* sec = ASR::down_cast<ASR::ArraySection_t>(lhs_unwrapped);
                                    int slice_d = 0;
                                    for (size_t k = 0; k < sec->n_args; k++) {
                                        if (sec->m_args[k].m_left == nullptr && sec->m_args[k].m_step == nullptr) continue;
                                        ASR::expr_t* lb = sec->m_args[k].m_left
                                            ? dup.duplicate_expr(sec->m_args[k].m_left)
                                            : ASRUtils::EXPR(ASR::make_ArrayBound_t(al, loc,
                                                dup.duplicate_expr(ASRUtils::get_past_array_physical_cast(sec->m_v)),
                                                b.i32(k + 1), i32_t, ASR::arrayboundType::LBound, nullptr));
                                        ASR::expr_t* ub = sec->m_args[k].m_right
                                            ? dup.duplicate_expr(sec->m_args[k].m_right)
                                            : ASRUtils::EXPR(ASR::make_ArrayBound_t(al, loc,
                                                dup.duplicate_expr(ASRUtils::get_past_array_physical_cast(sec->m_v)),
                                                b.i32(k + 1), i32_t, ASR::arrayboundType::UBound, nullptr));
                                        if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(lb)) != 4) {
                                            lb = ASRUtils::EXPR(ASR::make_Cast_t(al, loc, lb,
                                                ASR::cast_kindType::IntegerToInteger, i32_t, nullptr, nullptr));
                                        }
                                        if (ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(ub)) != 4) {
                                            ub = ASRUtils::EXPR(ASR::make_Cast_t(al, loc, ub,
                                                ASR::cast_kindType::IntegerToInteger, i32_t, nullptr, nullptr));
                                        }
                                        extents[slice_d++] = b.Sub(ub, lb);
                                    }
                                } else {
                                    for (int d = 0; d < rank; d++) {
                                        ASR::expr_t* lb = ASRUtils::EXPR(ASR::make_ArrayBound_t(al, loc,
                                            dup.duplicate_expr(lhs_unwrapped), b.i32(d + 1),
                                            i32_t, ASR::arrayboundType::LBound, nullptr));
                                        ASR::expr_t* ub = ASRUtils::EXPR(ASR::make_ArrayBound_t(al, loc,
                                            dup.duplicate_expr(lhs_unwrapped), b.i32(d + 1),
                                            i32_t, ASR::arrayboundType::UBound, nullptr));
                                        extents[d] = b.Sub(ub, lb);
                                    }
                                }

                                ASR::stmt_t* loop_stmt = inner_stmt;
                                for (int d = 0; d < rank; d++) {
                                    ASR::do_loop_head_t head;
                                    head.loc = loc;
                                    head.m_v = idx_vars[d];
                                    head.m_start = b.i32(0);
                                    head.m_end = extents[d];
                                    head.m_increment = b.i32(1);
                                    Vec<ASR::stmt_t*> body;
                                    body.reserve(al, 1);
                                    body.push_back(al, loop_stmt);
                                    loop_stmt = ASRUtils::STMT(ASR::make_DoLoop_t(
                                        al, loc, nullptr, head, body.p, body.n, nullptr, 0));
                                }

                                // Add loop index variables to PRIVATE clauses
                                Vec<ASR::expr_t*> priv_vars;
                                priv_vars.reserve(al, rank);
                                for (int d = 0; d < rank; d++) {
                                    priv_vars.push_back(al, idx_vars[d]);
                                }
                                ASR::omp_clause_t* priv_clause = ASR::down_cast<ASR::omp_clause_t>(
                                    ASR::make_OMPPrivate_t(al, loc, priv_vars.p, priv_vars.n));
                                Vec<ASR::omp_clause_t*> new_clauses;
                                new_clauses.reserve(al, parallel_region->n_clauses + 1);
                                for (size_t k = 0; k < parallel_region->n_clauses; k++) {
                                    new_clauses.push_back(al, parallel_region->m_clauses[k]);
                                }
                                new_clauses.push_back(al, priv_clause);
                                parallel_region->m_clauses = new_clauses.p;
                                parallel_region->n_clauses = new_clauses.size();
                                parallel_region->m_region = ASR::omp_region_typeType::ParallelDo;
                                Vec<ASR::stmt_t*> wrapped_body;
                                wrapped_body.reserve(al, 1);
                                wrapped_body.push_back(al, loop_stmt);
                                parallel_region->m_body = wrapped_body.p;
                                parallel_region->n_body = wrapped_body.size();
                                parallelized = true;
                            }
                        }
                        if (!parallelized) {
                            Vec<ASR::omp_clause_t*> single_clauses;
                            single_clauses.reserve(al, 1);
                            single_clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
                                ASR::make_OMPNowait_t(al, loc)));
                            ASR::stmt_t* single_region = ASRUtils::STMT(ASR::make_OMPRegion_t(
                                al, parallel_region->base.base.loc, ASR::omp_region_typeType::Single,
                                single_clauses.p, single_clauses.n,
                                parallel_region->m_body, parallel_region->n_body,
                                ASR::exec_targetType::ExecAuto));
                            Vec<ASR::stmt_t*> wrapped_body;
                            wrapped_body.reserve(al, 1);
                            wrapped_body.push_back(al, single_region);
                            parallel_region->m_body = wrapped_body.p;
                            parallel_region->n_body = wrapped_body.size();
                        }
                    }
                } else if (LCompilers::startswith(x.m_construct_name, "parallel")) {
                    collect_omp_body(ASR::omp_region_typeType::Parallel);
                } else if(LCompilers::startswith(x.m_construct_name, "do")) {
                    collect_omp_body(ASR::omp_region_typeType::Do);
                    append_omp_end_nowait(x, loc);
                } else if (LCompilers::startswith(x.m_construct_name, "critical")) {
                    collect_omp_body(ASR::omp_region_typeType::Critical);
                } else if (LCompilers::startswith(x.m_construct_name, "teams distribute")) {
                    collect_omp_body(ASR::omp_region_typeType::TeamsDistribute);
                } else if (LCompilers::startswith(x.m_construct_name, "teams")) {
                    collect_omp_body(ASR::omp_region_typeType::Teams);
                } else if (LCompilers::startswith(x.m_construct_name, "distribute parallel do")) {
                    collect_omp_body(ASR::omp_region_typeType::DistributeParallelDo);
                } else if (LCompilers::startswith(x.m_construct_name, "distribute")) {
                    collect_omp_body(ASR::omp_region_typeType::Distribute);
                } else if (LCompilers::startswith(x.m_construct_name, "atomic")) {
                    collect_omp_body(ASR::omp_region_typeType::Atomic);
                } else if (LCompilers::startswith(x.m_construct_name, "target")) {
                    collect_omp_body(ASR::omp_region_typeType::Target);
                } else if (LCompilers::startswith(x.m_construct_name, "simd")) {
                    collect_omp_body(ASR::omp_region_typeType::Simd);
                }
                finish_omp_region(open_regions);
                return;
            }

            if (to_lower(x.m_construct_name) == "target" && x.n_clauses > 0) {
                std::string first_clause = to_lower(
                    AST::down_cast<AST::String_t>(x.m_clauses[0])->m_s);
                if (first_clause == "enter" || first_clause == "exit"
                        || first_clause == "update") {
                    return;
                }
            }

            if (to_lower(x.m_construct_name) == "declare" && x.n_clauses > 0) {
                std::string first_clause = to_lower(
                    AST::down_cast<AST::String_t>(x.m_clauses[0])->m_s);
                if (first_clause == "simd"
                        || LCompilers::startswith(first_clause, "simd(")) {
                    // `declare simd` only allows the procedure to also be
                    // compiled for SIMD calls, it does not change its meaning
                    return;
                }
            }

            std::string construct_name_lower = to_lower(x.m_construct_name);
            if (construct_name_lower == "barrier"
                    || construct_name_lower == "taskwait") {
                Vec<ASR::omp_clause_t*> clauses = get_clauses(x);
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                ASR::omp_region_typeType region_type =
                    construct_name_lower == "barrier"
                        ? ASR::omp_region_typeType::Barrier
                        : ASR::omp_region_typeType::Taskwait;
                ASR::asr_t *region = ASR::make_OMPRegion_t(
                    al, loc, region_type, clauses.p, clauses.n,
                    body.p, body.n, ASR::exec_targetType::ExecAuto);
                // Standalone directives have no body and no end directive:
                // attach directly to the active OpenMP region body only when
                // statements at this point belong to it; otherwise emit into
                // the current statement list via `tmp`.
                if (in_current_omp_region() && !omp_region_body.empty()) {
                    omp_region_body.push_back(ASRUtils::STMT(region));
                } else {
                    tmp = region;
                }
                return;
            }

            OMPDefaultKind default_kind = OMPDefaultKind::None;
            if (to_lower(x.m_construct_name) == "parallel") {
                pragma_nesting_level_2++;
                Vec<ASR::omp_clause_t*> clauses;
                clauses = get_clauses(x, &default_kind);

                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                omp_region_body.push_back(ASRUtils::STMT(
                    ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::Parallel, clauses.p, clauses.n, body.p, body.n, ASR::exec_targetType::ExecAuto)));
            } else if ( to_lower(x.m_construct_name) == "do"
                    || to_lower(x.m_construct_name) == "do simd" ) {
                pragma_nesting_level_2++;
                Vec<ASR::omp_clause_t*> clauses;
                clauses = get_clauses(x, &default_kind);
                
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                omp_region_body.push_back(ASRUtils::STMT(
                    ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::Do, clauses.p, clauses.n, body.p, body.n, ASR::exec_targetType::ExecAuto)));
            } else if (to_lower(x.m_construct_name) == "parallel do"
                    || to_lower(x.m_construct_name) == "parallel do simd") {
                pragma_nesting_level_2++;
                Vec<ASR::omp_clause_t*> clauses;
                clauses = get_clauses(x, &default_kind);
                
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                omp_region_body.push_back(ASRUtils::STMT(
                    ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::ParallelDo, clauses.p, clauses.n, body.p, body.n, ASR::exec_targetType::ExecAuto)));
            } else if (to_lower(x.m_construct_name) == "sections") {
                pragma_nesting_level_2++;
                Vec<ASR::omp_clause_t*> clauses;
                clauses = get_clauses(x, &default_kind);
                is_first_section = true;
                
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                omp_region_body.push_back(ASRUtils::STMT(
                    ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::Sections, clauses.p, clauses.n, body.p, body.n, ASR::exec_targetType::ExecAuto)));
            } else if (to_lower(x.m_construct_name) == "parallel sections") {
                pragma_nesting_level_2++;
                is_first_section = true;
                // Initialize OMPRegion for parallel sections
                // Get Clauses
                Vec<ASR::omp_clause_t*> clauses;
                clauses = get_clauses(x, &default_kind);

                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                omp_region_body.push_back(ASRUtils::STMT(
                    ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::ParallelSections, clauses.p, clauses.n, body.p, body.n, ASR::exec_targetType::ExecAuto)));
            } else if (to_lower(x.m_construct_name) == "section") {
                pragma_nesting_level_2++;
                if(!is_first_section){
                    // Collect body of previous section and put it in its OMPRegion
                    pragma_nesting_level_2--;
                    collect_omp_body(ASR::omp_region_typeType::Section);
                } else {
                    is_first_section = false;
                }
                // Add OMPRegion of Current Section
                ASR::asr_t* section = ASR::make_OMPRegion_t(
                    al, x.base.base.loc, ASR::omp_region_typeType::Section,
                    nullptr, 0, nullptr, 0, ASR::exec_targetType::ExecAuto);
                omp_region_body.push_back(ASRUtils::STMT(section));
            } else if(to_lower(x.m_construct_name) == "single" ||
                      to_lower(x.m_construct_name) == "workshare") {
                pragma_nesting_level_2++;
                Vec<ASR::omp_clause_t*> clauses;
                clauses = get_clauses(x, &default_kind);
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                omp_region_body.push_back(ASRUtils::STMT(
                    ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::Single, clauses.p, clauses.n, body.p, body.n, ASR::exec_targetType::ExecAuto)));
            } else if (to_lower(x.m_construct_name) == "parallel workshare") {
                pragma_nesting_level_2++;
                Vec<ASR::omp_clause_t*> clauses;
                clauses = get_clauses(x, &default_kind);
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                omp_region_body.push_back(ASRUtils::STMT(
                    ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::Parallel, clauses.p, clauses.n, body.p, body.n, ASR::exec_targetType::ExecAuto)));
            
            } else if(to_lower(x.m_construct_name) == "master") {
                pragma_nesting_level_2++;
                Vec<ASR::omp_clause_t*> clauses;
                clauses = get_clauses(x, &default_kind);
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                omp_region_body.push_back(ASRUtils::STMT(
                    ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::Master, clauses.p, clauses.n, body.p, body.n, ASR::exec_targetType::ExecAuto)));
            } else if (to_lower(x.m_construct_name) == "task") {
                pragma_nesting_level_2++;
                Vec<ASR::omp_clause_t*> clauses;
                clauses = get_clauses(x, &default_kind);
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                omp_region_body.push_back(ASRUtils::STMT(
                    ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::Task, clauses.p, clauses.n, body.p, body.n, ASR::exec_targetType::ExecAuto)));
            } else if (to_lower(x.m_construct_name) == "critical" ||
                    LCompilers::startswith(to_lower(x.m_construct_name), "critical(")) {
                pragma_nesting_level_2++;
                Vec<ASR::omp_clause_t*> clauses;
                clauses = get_clauses(x);
                std::string construct_name = to_lower(x.m_construct_name);
                if (construct_name != "critical") {
                    // `critical (name)`: critical constructs with the same
                    // name exclude each other, and only them
                    std::string name = construct_name.substr(
                        std::string("critical(").size());
                    if (!name.empty() && name.back() == ')') {
                        name.pop_back();
                    }
                    name.erase(0, name.find_first_not_of(" \t"));
                    LCompilers::rtrim(name);
                    bool valid_name = !name.empty() && std::isalpha(
                        static_cast<unsigned char>(name[0]));
                    for (char c : name) {
                        if (!std::isalnum(static_cast<unsigned char>(c)) && c != '_') {
                            valid_name = false;
                        }
                    }
                    if (!valid_name) {
                        diag.add(Diagnostic("the name of a critical construct must be an identifier",
                            Level::Error, Stage::Semantic, {Label("", {loc})}));
                        throw SemanticAbort();
                    }
                    clauses.push_back(al, ASR::down_cast<ASR::omp_clause_t>(
                        ASR::make_OMPCriticalName_t(al, loc, s2c(al, name))));
                }
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                omp_region_body.push_back(ASRUtils::STMT(
                    ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::Critical, clauses.p, clauses.n, body.p, body.n, ASR::exec_targetType::ExecAuto)));
            } else if (to_lower(x.m_construct_name) == "flush" ||
                    LCompilers::startswith(to_lower(x.m_construct_name), "flush(")) {
                std::string construct_name = to_lower(x.m_construct_name);
                if (construct_name != "flush") {
                    if (x.n_clauses > 0) {
                        diag.add(Diagnostic("flush with a list cannot have clauses",
                            Level::Error, Stage::Semantic, {Label("", {loc})}));
                        throw SemanticAbort();
                    }
                    if (construct_name.back() != ')') {
                        diag.add(Diagnostic("missing closing parenthesis in flush list",
                            Level::Error, Stage::Semantic, {Label("", {loc})}));
                        throw SemanticAbort();
                    }
                    std::string list = construct_name.substr(
                        std::string("flush(").size());
                    list.pop_back();
                    if (list.find_first_not_of(" \t") == std::string::npos) {
                        diag.add(Diagnostic("the flush list must not be empty",
                            Level::Error, Stage::Semantic, {Label("", {loc})}));
                        throw SemanticAbort();
                    }
                    for (std::string item : LCompilers::string_split(list, ",", false)) {
                        size_t s = item.find_first_not_of(" \t");
                        if (s == std::string::npos) {
                            diag.add(Diagnostic("invalid variable in flush list",
                                Level::Error, Stage::Semantic, {Label("", {loc})}));
                            throw SemanticAbort();
                        }
                        item.erase(0, s);
                        LCompilers::rtrim(item);
                        if (item.size() > 2 && item.front() == '/' && item.back() == '/') {
                            continue;
                        }
                        ASR::symbol_t *sym = resolve_omp_clause_variable(
                            loc, item, /*allow_implicit=*/true);
                        if (!sym || !ASR::is_a<ASR::Variable_t>(
                                *ASRUtils::symbol_get_past_external(sym))) {
                            diag.add(Diagnostic("the flush list item `" + item
                                + "` is not a declared variable",
                                Level::Error, Stage::Semantic, {Label("", {loc})}));
                            throw SemanticAbort();
                        }
                    }
                } else {
                    for (size_t i = 0; i < x.n_clauses; i++) {
                        std::string clause = to_lower(
                            AST::down_cast<AST::String_t>(x.m_clauses[i])->m_s);
                        if (clause != "seq_cst" && clause != "acq_rel"
                                && clause != "release" && clause != "acquire") {
                            diag.add(Diagnostic("the clause `" + clause
                                + "` is not supported for flush",
                                Level::Error, Stage::Semantic, {Label("", {loc})}));
                            throw SemanticAbort();
                        }
                    }
                }
                Vec<ASR::omp_clause_t*> clauses;
                clauses.reserve(al, 0);
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                omp_region_body.push_back(ASRUtils::STMT(
                    ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::OMPFlush,
                        clauses.p, clauses.n, body.p, body.n, ASR::exec_targetType::ExecAuto)));
                finish_omp_region(open_regions);
            } else if (to_lower(x.m_construct_name) == "taskloop") {
                pragma_nesting_level_2++;
                Vec<ASR::omp_clause_t*> clauses;
                clauses = get_clauses(x, &default_kind);
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                omp_region_body.push_back(ASRUtils::STMT(
                    ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::Taskloop, clauses.p, clauses.n, body.p, body.n, ASR::exec_targetType::ExecAuto)));
            } else if (to_lower(x.m_construct_name) == "teams") {
                pragma_nesting_level_2++;
                Vec<ASR::omp_clause_t*> clauses;
                clauses = get_clauses(x, &default_kind);
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                omp_region_body.push_back(ASRUtils::STMT(
                    ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::Teams, clauses.p, clauses.n, body.p, body.n, ASR::exec_targetType::ExecAuto)));
            } else if (to_lower(x.m_construct_name) == "distribute") {
                pragma_nesting_level_2++;
                Vec<ASR::omp_clause_t*> clauses;
                clauses = get_clauses(x, &default_kind);
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                omp_region_body.push_back(ASRUtils::STMT(
                    ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::Distribute, clauses.p, clauses.n, body.p, body.n, ASR::exec_targetType::ExecAuto)));
            } else if (to_lower(x.m_construct_name) == "teams distribute") {
                pragma_nesting_level_2++;
                Vec<ASR::omp_clause_t*> clauses;
                clauses = get_clauses(x, &default_kind);
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                omp_region_body.push_back(ASRUtils::STMT(
                    ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::TeamsDistribute, clauses.p, clauses.n, body.p, body.n, ASR::exec_targetType::ExecAuto)));
            } else if (to_lower(x.m_construct_name) == "atomic") {
                pragma_nesting_level_2++;
                Vec<ASR::omp_clause_t*> clauses;
                clauses = get_clauses(x, &default_kind);
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                omp_region_body.push_back(ASRUtils::STMT(
                    ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::Atomic, clauses.p, clauses.n, body.p, body.n, ASR::exec_targetType::ExecAuto)));
            } else if (to_lower(x.m_construct_name) == "target") {
                pragma_nesting_level_2++;
                Vec<ASR::omp_clause_t*> clauses;
                clauses = get_clauses(x, &default_kind);
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                omp_region_body.push_back(ASRUtils::STMT(
                    ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::Target, clauses.p, clauses.n, body.p, body.n, ASR::exec_targetType::ExecAuto)));
            } else if (to_lower(x.m_construct_name) == "distribute parallel do") {
                pragma_nesting_level_2++;
                Vec<ASR::omp_clause_t*> clauses;
                clauses = get_clauses(x, &default_kind);
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                omp_region_body.push_back(ASRUtils::STMT(
                    ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::DistributeParallelDo, clauses.p, clauses.n, body.p, body.n, ASR::exec_targetType::ExecAuto)));
            } else if (to_lower(x.m_construct_name) == "simd") {
                pragma_nesting_level_2++;
                Vec<ASR::omp_clause_t*> clauses;
                clauses = get_clauses(x, &default_kind);
                Vec<ASR::stmt_t*> body;
                body.reserve(al, 0);
                omp_region_body.push_back(ASRUtils::STMT(
                    ASR::make_OMPRegion_t(al, loc, ASR::omp_region_typeType::Simd, clauses.p, clauses.n, body.p, body.n, ASR::exec_targetType::ExecAuto)));
            } else {
                diag.add(Diagnostic(
                    "The construct "+ std::string(x.m_construct_name)
                    +" is not supported yet",
                    Level::Error, Stage::Semantic, {
                        Label("",{loc})
                    }));
                throw SemanticAbort();
            }
            if (default_kind != OMPDefaultKind::None && !omp_region_body.empty()
                    && ASR::is_a<ASR::OMPRegion_t>(*omp_region_body.back())) {
                omp_region_defaults[ASR::down_cast<ASR::OMPRegion_t>(omp_region_body.back())] = default_kind;
            }
            if (pragma_nesting_level_2 > open_regions) {
                open_omp_region_bodies.push_back(current_body);
            }
        } else {
            diag.add(Diagnostic(
                "The pragma type is not supported yet",
                Level::Error, Stage::Semantic, {
                    Label("",{loc})
                }));
            throw SemanticAbort();
        }
    }

    void visit_Template(const AST::Template_t &x){
        // A template whose specification failed has no symbol: the symbol table
        // visitor adds it only once the whole template is built, and with
        // --continue-compilation an error inside it is reported and the abort
        // swallowed. That diagnostic is already recorded, so there is nothing
        // to do here but skip the body.
        ASR::symbol_t* t = current_scope->get_symbol(to_lower(x.m_name));
        if (t == nullptr || !ASR::is_a<ASR::Template_t>(*t)) {
            return;
        }

        is_template = true;

        SymbolTable* old_scope = current_scope;
        ASR::Template_t* v = ASR::down_cast<ASR::Template_t>(t);
        current_scope = v->m_symtab;
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            if (AST::is_a<AST::DeclarationPragma_t>(*x.m_items[i])) continue;
            this->visit_decl_stmt(*x.m_items[i]);
        }
        for (size_t i=0; i<x.n_contains; i++) {
            try {
                this->visit_program_unit(*x.m_contains[i]);
            } catch (const SemanticAbort &a) {
                if (!compiler_options.continue_compilation) {
                    throw a;
                }
            }
        }
        current_scope = old_scope;

        is_template = false;
    }

};

namespace {

// The body of a DO loop, which a statement label can terminate (a DO
// without loop control is a WhileLoop).
bool labeled_loop_body(const ASR::stmt_t *s, ASR::stmt_t **&body,
        size_t &n_body) {
    if (ASR::is_a<ASR::DoLoop_t>(*s)) {
        const ASR::DoLoop_t *loop = ASR::down_cast<ASR::DoLoop_t>(s);
        body = loop->m_body;
        n_body = loop->n_body;
        return true;
    }
    if (ASR::is_a<ASR::WhileLoop_t>(*s)) {
        const ASR::WhileLoop_t *loop = ASR::down_cast<ASR::WhileLoop_t>(s);
        body = loop->m_body;
        n_body = loop->n_body;
        return true;
    }
    return false;
}

std::string construct_description(const ASR::stmt_t *s) {
    switch (s->type) {
        case ASR::stmtType::DoConcurrentLoop: return "DO CONCURRENT construct";
        case ASR::stmtType::BlockCall: return "BLOCK construct";
        case ASR::stmtType::AssociateBlockCall: return "ASSOCIATE construct";
        case ASR::stmtType::ChangeTeam: return "CHANGE TEAM construct";
        default: return "DO loop";
    }
}

// For the labels and the given branches of a procedure body, the statement
// blocks (the bodies of IF, SELECT, loops and the other constructs) that
// contain them, outermost first. Passes may wrap any construct in a BLOCK,
// so a branch is safe from becoming one into a construct only if it does
// not enter any statement block.
class StatementBlocks : public ASR::ASRPassBaseWalkVisitor<StatementBlocks> {
public:
    const std::set<const ASR::stmt_t*> &branches;
    std::vector<const void*> enclosing;
    std::map<uint64_t, std::vector<const void*>> targets;
    std::map<const ASR::stmt_t*, std::vector<const void*>> branch_blocks;

    StatementBlocks(const std::set<const ASR::stmt_t*> &branches)
        : branches{branches} {}

    void transform_stmts(ASR::stmt_t **&m_body, size_t &n_body) {
        enclosing.push_back(m_body);
        for (size_t i = 0; i < n_body; i++) {
            visit_stmt(*m_body[i]);
        }
        enclosing.pop_back();
    }

    void visit_GoToTarget(const ASR::GoToTarget_t &x) {
        targets[x.m_id] = enclosing;
    }

    void visit_GoTo(const ASR::GoTo_t &x) {
        if (branches.find(&x.base) != branches.end()) {
            branch_blocks[&x.base] = enclosing;
        }
    }

    void visit_BlockCall(const ASR::BlockCall_t &x) {
        // The label of the BLOCK statement is outside the construct.
        if (x.m_label != -1) {
            targets[x.m_label] = enclosing;
        }
        ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(x.m_m);
        transform_stmts(block->m_body, block->n_body);
    }

    void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
        ASR::AssociateBlock_t *block = ASR::down_cast<ASR::AssociateBlock_t>(
            x.m_m);
        transform_stmts(block->m_body, block->n_body);
    }

    void visit_expr(const ASR::expr_t & /*x*/) {}
    void visit_ttype(const ASR::ttype_t & /*x*/) {}
};

// Finds the branches of a procedure body that enter a construct (see
// ASRUtils::ConstructNestingVisitor), which no branch may do, and decides
// what becomes of each:
// * the branches that an assigned GO TO without a label list makes to every
//   label of the procedure are dropped where they would enter a statement
//   block (see StatementBlocks), which the GO TO cannot branch to;
// * a branch from the range of a DO loop to the terminal statement that it
//   shares with the loops nested in it, as in
//       DO 10 I = 1, N
//       IF (I .EQ. 2) GO TO 10
//       DO 10 J = 1, M
//    10 CONTINUE
//   is a legacy idiom that ends the iteration of that DO loop, as GFortran
//   has it, so it becomes a CYCLE of that loop;
// * any other is an error.
class BranchesIntoConstructs :
        public ASRUtils::ConstructNestingVisitor<BranchesIntoConstructs> {
public:
    Allocator &al;
    diag::Diagnostics &diagnostics;
    const std::set<const ASR::stmt_t*> &assigned_goto_branches;
    // The replacement of each branch found; nullptr drops it.
    std::map<const ASR::stmt_t*, ASR::stmt_t*> replacements;

    BranchesIntoConstructs(Allocator &al, diag::Diagnostics &diagnostics,
            const std::set<const ASR::stmt_t*> &assigned_goto_branches)
        : al{al}, diagnostics{diagnostics},
          assigned_goto_branches{assigned_goto_branches} {}

    // The procedures of `scope` and the ones nested in them.
    void visit_procedures(SymbolTable *scope) {
        for (auto &item : scope->get_scope()) {
            ASR::symbol_t *s = item.second;
            if (ASR::is_a<ASR::Program_t>(*s)) {
                ASR::Program_t *p = ASR::down_cast<ASR::Program_t>(s);
                visit_procedure_body(p->m_body, p->n_body);
                visit_procedures(p->m_symtab);
            } else if (ASR::is_a<ASR::Function_t>(*s)) {
                ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(s);
                visit_procedure_body(f->m_body, f->n_body);
                visit_procedures(f->m_symtab);
            } else if (ASR::is_a<ASR::Module_t>(*s)) {
                visit_procedures(ASR::down_cast<ASR::Module_t>(s)->m_symtab);
            }
        }
    }

    void visit_procedure_body(ASR::stmt_t **body, size_t n_body) {
        StatementBlocks blocks(assigned_goto_branches);
        blocks.transform_stmts(body, n_body);
        for (auto &branch : blocks.branch_blocks) {
            const ASR::GoTo_t *x = ASR::down_cast<ASR::GoTo_t>(branch.first);
            auto target = blocks.targets.find(x->m_target_id);
            if (target != blocks.targets.end() && target->second.size()
                    > common_prefix(branch.second, target->second)) {
                replacements[branch.first] = nullptr;
            }
        }
        scopes.clear();
        ASRUtils::GoToTargetScopes target_scopes(scopes);
        for (size_t i = 0; i < n_body; i++) {
            target_scopes.visit_stmt(*body[i]);
        }
        for (size_t i = 0; i < n_body; i++) {
            visit_stmt(*body[i]);
        }
    }

    void visit_GoTo(const ASR::GoTo_t &x) {
        auto target = scopes.find(x.m_target_id);
        if (target == scopes.end()) return;
        const std::vector<const ASR::stmt_t*> &to = target->second;
        size_t kept = ASRUtils::common_construct_depth(enclosing, to);
        if (kept == to.size()) return;
        // An assigned GO TO's branch that enters a construct also enters a
        // statement block, and is dropped already.
        if (replacements.find(&x.base) != replacements.end()) return;
        if (const ASR::stmt_t *loop = shared_termination_loop(
                x.m_target_id, to, kept)) {
            replacements[&x.base] = cycle(x, loop);
            return;
        }
        std::string label = std::to_string(x.m_target_id);
        std::string construct = construct_description(to[kept]);
        diagnostics.add(diag::Diagnostic(
            "branch to label " + label + " enters a " + construct
                + " from outside it",
            diag::Level::Error, diag::Stage::Semantic, {
                diag::Label("", {x.base.base.loc}),
                diag::Label("label " + label + " is inside this " + construct,
                    {to[kept]->base.loc}, false)
            }));
    }

private:
    std::map<uint64_t, std::vector<const ASR::stmt_t*>> scopes;

    static size_t common_prefix(const std::vector<const void*> &a,
            const std::vector<const void*> &b) {
        size_t n = 0;
        while (n < a.size() && n < b.size() && a[n] == b[n]) n++;
        return n;
    }

    // The DO loop that contains the branch and whose terminal statement,
    // labeled `label` (the end of the constructs `to`), is shared with the
    // DO loops nested in it, or nullptr.
    const ASR::stmt_t *shared_termination_loop(int64_t label,
            const std::vector<const ASR::stmt_t*> &to, size_t kept) {
        if (kept == 0) return nullptr;
        const ASR::stmt_t *construct = to[kept - 1];
        for (size_t i = kept; i <= to.size(); i++) {
            ASR::stmt_t **body;
            size_t n_body;
            if (!labeled_loop_body(construct, body, n_body) || n_body == 0) {
                return nullptr;
            }
            const ASR::stmt_t *last = body[n_body - 1];
            if (i == to.size()) {
                bool terminal = ASR::is_a<ASR::GoToTarget_t>(*last) &&
                    ASR::down_cast<ASR::GoToTarget_t>(last)->m_id == label;
                return terminal ? to[kept - 1] : nullptr;
            }
            if (last != to[i]) return nullptr;
            construct = to[i];
        }
        return nullptr;
    }

    // A CYCLE of `loop` in place of the branch `x`, naming the loop if
    // another one is nested between them.
    ASR::stmt_t *cycle(const ASR::GoTo_t &x, const ASR::stmt_t *loop) {
        const ASR::stmt_t *innermost = nullptr;
        for (auto it = enclosing.rbegin(); it != enclosing.rend(); ++it) {
            if (ASR::is_a<ASR::DoLoop_t>(**it) ||
                    ASR::is_a<ASR::WhileLoop_t>(**it) ||
                    ASR::is_a<ASR::DoConcurrentLoop_t>(**it)) {
                innermost = *it;
                break;
            }
        }
        char *name = nullptr;
        if (innermost != loop) {
            ASR::stmt_t *named = const_cast<ASR::stmt_t*>(loop);
            char *&loop_name = ASR::is_a<ASR::DoLoop_t>(*named)
                ? ASR::down_cast<ASR::DoLoop_t>(named)->m_name
                : ASR::down_cast<ASR::WhileLoop_t>(named)->m_name;
            if (loop_name == nullptr) {
                loop_name = s2c(al, "lfortran_do_"
                    + std::to_string(x.m_target_id));
            }
            name = loop_name;
        }
        return ASRUtils::STMT(ASR::make_Cycle_t(al, x.base.base.loc, name));
    }
};

// Replaces or drops the branches that BranchesIntoConstructs found.
class ReplaceBranches : public ASR::ASRPassBaseWalkVisitor<ReplaceBranches> {
public:
    Allocator &al;
    const std::map<const ASR::stmt_t*, ASR::stmt_t*> &replacements;

    ReplaceBranches(Allocator &al,
            const std::map<const ASR::stmt_t*, ASR::stmt_t*> &replacements)
        : al{al}, replacements{replacements} {}

    void transform_stmts(ASR::stmt_t **&m_body, size_t &n_body) {
        Vec<ASR::stmt_t*> body;
        body.reserve(al, n_body);
        bool changed = false;
        for (size_t i = 0; i < n_body; i++) {
            auto r = replacements.find(m_body[i]);
            if (r != replacements.end()) {
                changed = true;
                if (r->second) body.push_back(al, r->second);
                continue;
            }
            visit_stmt(*m_body[i]);
            body.push_back(al, m_body[i]);
        }
        if (changed) {
            m_body = body.p;
            n_body = body.size();
        }
    }

    void visit_expr(const ASR::expr_t & /*x*/) {}
    void visit_ttype(const ASR::ttype_t & /*x*/) {}
};

} // namespace

Result<ASR::TranslationUnit_t*> body_visitor(Allocator &al,
        AST::TranslationUnit_t &ast,
        diag::Diagnostics &diagnostics,
        ASR::asr_t *unit,
        CompilerOptions &compiler_options,
        std::map<uint64_t, std::map<std::string, ASR::ttype_t*>>& implicit_mapping,
        std::map<uint64_t, std::vector<std::string>>& external_procedures_mapping,
        std::map<uint32_t, std::set<std::string>> &procedure_references,
        std::map<uint64_t, std::vector<std::string>>& explicit_intrinsic_procedures_mapping,
        std::map<uint32_t, std::map<std::string, std::pair<ASR::ttype_t*, ASR::symbol_t*>>> &instantiate_types,
        std::map<uint32_t, std::map<std::string, ASR::symbol_t*>> &instantiate_symbols,
        std::map<std::string, std::map<std::string, std::vector<AST::decl_stmt_t*>>> &entry_functions,
        std::map<std::string, std::vector<int>> &entry_function_arguments_mapping,
        std::map<uint32_t, std::vector<ASR::stmt_t*>> &data_structure,
        std::set<ASR::symbol_t*> &getter_functions,
        LCompilers::LocationManager &lm)
{
    BodyVisitor b(al, unit, diagnostics, compiler_options, implicit_mapping,
        external_procedures_mapping, procedure_references,
        explicit_intrinsic_procedures_mapping,
        instantiate_types, instantiate_symbols, entry_functions,
        entry_function_arguments_mapping, data_structure, getter_functions, lm
    );
    try {
        b.is_body_visitor = true;
        b.visit_TranslationUnit(ast);
        b.is_body_visitor = false;
    } catch (const SemanticAbort &) {
        Error error;
        return error;
    }
    ASR::TranslationUnit_t *tu = ASR::down_cast2<ASR::TranslationUnit_t>(unit);

    {
        BranchesIntoConstructs branches(al, diagnostics,
            b.assigned_goto_branches);
        branches.visit_procedures(tu->m_symtab);
        if (diagnostics.has_error() && !compiler_options.continue_compilation) {
            Error error;
            return error;
        }
        if (!branches.replacements.empty()) {
            ReplaceBranches replace(al, branches.replacements);
            replace.visit_TranslationUnit(*tu);
        }
    }

    // A dummy argument declared as a variable is known to be a procedure only
    // once the body of its procedure is visited. A call to that procedure
    // built before then passes procedure actuals to it without the cast to
    // the dummy's opaque procedure type.
    if (!b.procedures_with_late_procedure_dummies.empty()) {
        class CastLateProcedureActuals :
                public ASR::BaseWalkVisitor<CastLateProcedureActuals> {
        public:
            Allocator &al;
            std::set<ASR::symbol_t*> &procedures;
            CastLateProcedureActuals(Allocator &al,
                std::set<ASR::symbol_t*> &procedures)
                : al{al}, procedures{procedures} {}

            void cast_actuals(ASR::symbol_t* name, ASR::call_arg_t* args,
                    size_t n_args, ASR::expr_t* dt) {
                ASR::symbol_t* callee = ASRUtils::symbol_get_past_external(name);
                if (dt != nullptr || procedures.find(callee) == procedures.end()) {
                    return;
                }
                ASR::Function_t* fn = ASR::down_cast<ASR::Function_t>(callee);
                for (size_t i = 0; i < n_args && i < fn->n_args; i++) {
                    ASR::expr_t* actual = args[i].m_value;
                    if (actual == nullptr) {
                        continue;
                    }
                    ASR::ttype_t* formal = ASRUtils::expr_type(fn->m_args[i]);
                    ASR::ttype_t* actual_type = ASRUtils::type_get_past_allocatable_pointer(
                        ASRUtils::expr_type(actual));
                    if (ASRUtils::is_pointer(formal) ||
                            !ASRUtils::is_opaque_procedure_type(formal) ||
                            !ASR::is_a<ASR::FunctionType_t>(*actual_type) ||
                            ASRUtils::procedure_types_identical(
                                ASR::down_cast<ASR::FunctionType_t>(actual_type),
                                ASR::down_cast<ASR::FunctionType_t>(formal))) {
                        continue;
                    }
                    args[i].m_value = ASRUtils::EXPR(ASR::make_FunctionPointerCast_t(
                        al, actual->base.loc, actual, nullptr,
                        ASRUtils::duplicate_type(al, formal), nullptr));
                }
            }

            void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
                cast_actuals(x.m_name, x.m_args, x.n_args, x.m_dt);
                ASR::BaseWalkVisitor<CastLateProcedureActuals>::visit_SubroutineCall(x);
            }

            void visit_FunctionCall(const ASR::FunctionCall_t &x) {
                cast_actuals(x.m_name, x.m_args, x.n_args, x.m_dt);
                ASR::BaseWalkVisitor<CastLateProcedureActuals>::visit_FunctionCall(x);
            }
        };
        CastLateProcedureActuals cast_late(al, b.procedures_with_late_procedure_dummies);
        cast_late.visit_TranslationUnit(*tu);
    }

    if (compiler_options.implicit_interface) {
        // A procedure with ENTRY points is split into sibling functions that
        // each hold a copy of the same dummy, and an implicit interface is
        // synthesised into whichever of them was being visited. The copies in
        // the other siblings then declare themselves with a symbol they
        // cannot name, so give each of those scopes its own copy.
        class LocaliseImplicitInterfaces :
                public ASR::BaseWalkVisitor<LocaliseImplicitInterfaces> {
        public:
            Allocator &al;
            LocaliseImplicitInterfaces(Allocator &al) : al{al} {}
            void visit_Variable(const ASR::Variable_t &x) {
                ASR::Variable_t &v = const_cast<ASR::Variable_t &>(x);
                if (v.m_type_declaration == nullptr) return;
                if (ASRUtils::is_visible_from(
                        v.m_type_declaration, v.m_parent_symtab)) return;
                std::string name = ASRUtils::symbol_name(v.m_type_declaration);
                if (name.rfind("~implicit_interface_", 0) != 0) return;
                if (!v.m_parent_symtab->get_symbol(name)) {
                    ASRUtils::SymbolDuplicator sd(al);
                    sd.duplicate_symbol(v.m_type_declaration, v.m_parent_symtab);
                }
                ASR::symbol_t *local = v.m_parent_symtab->get_symbol(name);
                if (local) v.m_type_declaration = local;
            }
        };
        LocaliseImplicitInterfaces localise(al);
        localise.visit_TranslationUnit(*tu);
    }

    // A procedure body can introduce types copied from host-associated
    // variables (e.g., via ArrayBroadcast, ArrayPhysicalCast, ArraySection)
    // whose dimensions or string lengths contain FunctionCalls (such as
    // __lcompilers_get_* getters for use-associated bounds). Those calls are
    // not created while visiting the internal procedure, so they are absent
    // from its current_function_dependencies. Collect any missing procedure
    // dependencies while preserving existing dependency order.
    class CollectMissingFunctionDependencies :
            public ASR::BaseWalkVisitor<CollectMissingFunctionDependencies> {
    public:
        Allocator &al;
        SymbolTable *current_scope = nullptr;
        SetChar *current_deps = nullptr;

        CollectMissingFunctionDependencies(Allocator &al_) : al(al_) {}

        void record_call_dependency(ASR::symbol_t *sym) {
            if (!current_deps || !current_scope || !sym) return;
            ADD_ASR_DEPENDENCIES(current_scope, sym, (*current_deps));
        }

        void visit_Function(const ASR::Function_t &x) {
            ASR::Function_t &xx = const_cast<ASR::Function_t &>(x);
            SymbolTable *saved_scope = current_scope;
            SetChar *saved_deps = current_deps;

            SetChar func_deps;
            func_deps.from_pointer_n_copy(al, xx.m_dependencies, xx.n_dependencies);
            current_scope = xx.m_symtab;
            current_deps = &func_deps;

            ASR::BaseWalkVisitor<CollectMissingFunctionDependencies>::visit_Function(x);

            if (func_deps.size() != xx.n_dependencies) {
                xx.m_dependencies = func_deps.p;
                xx.n_dependencies = func_deps.size();
            }

            current_scope = saved_scope;
            current_deps = saved_deps;
        }

        void visit_Block(const ASR::Block_t &x) {
            SymbolTable *saved_scope = current_scope;
            current_scope = x.m_symtab;
            ASR::BaseWalkVisitor<CollectMissingFunctionDependencies>::visit_Block(x);
            current_scope = saved_scope;
        }

        void visit_AssociateBlock(const ASR::AssociateBlock_t &x) {
            SymbolTable *saved_scope = current_scope;
            current_scope = x.m_symtab;
            ASR::BaseWalkVisitor<CollectMissingFunctionDependencies>::visit_AssociateBlock(x);
            current_scope = saved_scope;
        }

        void visit_FunctionCall(const ASR::FunctionCall_t &x) {
            record_call_dependency(x.m_name);
            ASR::BaseWalkVisitor<CollectMissingFunctionDependencies>::visit_FunctionCall(x);
        }

        void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
            record_call_dependency(x.m_name);
            ASR::BaseWalkVisitor<CollectMissingFunctionDependencies>::visit_SubroutineCall(x);
        }

        void visit_StringFormat(const ASR::StringFormat_t &x) {
            for (size_t i = 0; i < x.n_dtio_bindings; i++) {
                record_call_dependency(x.m_dtio_bindings[i].m_procedure);
            }
            ASR::BaseWalkVisitor<CollectMissingFunctionDependencies>::visit_StringFormat(x);
        }
    };
    CollectMissingFunctionDependencies collect_deps(al);
    collect_deps.visit_TranslationUnit(*tu);

    // The compile time value of an expression can hold constants of a derived
    // type that come from a named constant of another module: the value of
    // `[k]`, of `a = k` for an array `a`, of `ka(2:1:-1)`, `ka(1)` or
    // `reshape([k], [1, 1])`. They name the type with a symbol of the module
    // that declares the named constant, and that symbol table is not part of
    // the module file of the unit that holds the expression. Name the type
    // with a symbol the scope of the expression can reach, wherever such a
    // value is stored.
    class TtypeStructConstantAnchorer :
            public ASR::BaseExprReplacer<TtypeStructConstantAnchorer> {
        Allocator &al;
        SymbolTable *scope;
        bool do_anchor;

        static bool has_unanchored_struct_constant(
                ASR::expr_t *expr, SymbolTable *scope) {
            if (expr == nullptr) return false;
            switch (expr->type) {
                case ASR::exprType::StructConstant: {
                    auto *x = ASR::down_cast<ASR::StructConstant_t>(expr);
                    if (!ASRUtils::is_named_from(x->m_dt_sym, scope)) {
                        return true;
                    }
                    for (size_t i = 0; i < x->n_args; i++) {
                        if (has_unanchored_struct_constant(
                                x->m_args[i].m_value, scope)) {
                            return true;
                        }
                    }
                    return false;
                }
                case ASR::exprType::ArrayConstant: {
                    auto *x = ASR::down_cast<ASR::ArrayConstant_t>(expr);
                    if (!ASRUtils::array_constant_stores_expr_ptrs(x->m_type) ||
                            x->m_data == nullptr || x->m_n_data == 0) {
                        return false;
                    }
                    int64_t n = x->m_n_data /
                        static_cast<int64_t>(sizeof(ASR::expr_t*));
                    ASR::expr_t **data = static_cast<ASR::expr_t**>(x->m_data);
                    for (int64_t i = 0; i < n; i++) {
                        if (has_unanchored_struct_constant(data[i], scope)) {
                            return true;
                        }
                    }
                    return false;
                }
                case ASR::exprType::PointerNullConstant: {
                    auto *x = ASR::down_cast<ASR::PointerNullConstant_t>(expr);
                    return x->m_var_expr != nullptr &&
                        !ASRUtils::expr_symbols_visible_from(
                            x->m_var_expr, scope);
                }
                default:
                    return false;
            }
        }

    public:
        bool needed = false;

        TtypeStructConstantAnchorer(Allocator &al_, SymbolTable *scope_,
                bool do_anchor_)
            : al(al_), scope(scope_), do_anchor(do_anchor_) {}

        void replace_StructConstant(ASR::StructConstant_t *x) {
            ASR::expr_t *expr = ASRUtils::EXPR((ASR::asr_t *)x);
            if (do_anchor) {
                *current_expr = ASRUtils::anchor_struct_constants(
                    al, expr, scope);
            } else if (has_unanchored_struct_constant(expr, scope)) {
                needed = true;
            }
        }

        void replace_ArrayConstant(ASR::ArrayConstant_t *x) {
            ASR::expr_t *expr = ASRUtils::EXPR((ASR::asr_t *)x);
            if (do_anchor) {
                *current_expr = ASRUtils::anchor_struct_constants(
                    al, expr, scope);
            } else if (has_unanchored_struct_constant(expr, scope)) {
                needed = true;
            }
        }

        void replace_PointerNullConstant(ASR::PointerNullConstant_t *x) {
            ASR::expr_t *expr = ASRUtils::EXPR((ASR::asr_t *)x);
            if (do_anchor) {
                *current_expr = ASRUtils::anchor_struct_constants(
                    al, expr, scope);
            } else if (has_unanchored_struct_constant(expr, scope)) {
                needed = true;
            }
        }

        // The member types of a derived type belong to its Struct.
        void replace_StructType(ASR::StructType_t * /*x*/) {}
    };

    class TtypeDuplicator :
            public ASR::BaseExprStmtDuplicator<TtypeDuplicator> {
    public:
        TtypeDuplicator(Allocator &al_) : BaseExprStmtDuplicator(al_) {}

        // Keep StructType nodes shared with their Struct definition and avoid
        // recursing into self-referential derived types.
        ASR::asr_t *duplicate_StructType(ASR::StructType_t *x) {
            return (ASR::asr_t *)x;
        }
    };

    class AnchorStructConstants :
            public ASR::CallReplacerOnExpressionsVisitor<AnchorStructConstants> {
    public:
        Allocator &al;

        AnchorStructConstants(Allocator &al_) : al(al_) {}

        static SymbolTable *anchoring_scope(SymbolTable *scope) {
            // A derived type's own scope holds its members. An import of a
            // type used by a member's initializer belongs next to the type.
            while (scope != nullptr && scope->parent != nullptr &&
                    ASR::is_a<ASR::symbol_t>(*scope->asr_owner) &&
                    ASR::is_a<ASR::Struct_t>(
                        *ASR::down_cast<ASR::symbol_t>(scope->asr_owner))) {
                scope = scope->parent;
            }
            return scope;
        }

        ASR::ttype_t *anchor_ttype(ASR::ttype_t *type, SymbolTable *scope) {
            if (type == nullptr || type->intern_id != 0 || scope == nullptr) {
                return type;
            }
            TtypeStructConstantAnchorer checker(al, scope, false);
            checker.replace_ttype(type);
            if (!checker.needed) {
                return type;
            }
            ASR::ttype_t *new_type = TtypeDuplicator(al).duplicate_ttype(type);
            TtypeStructConstantAnchorer(al, scope, true).replace_ttype(new_type);
            return new_type;
        }

        void call_replacer() {
            ASR::expr_t *expr = *current_expr;
            if (expr == nullptr) {
                return;
            }
            if (ASR::is_a<ASR::StructConstant_t>(*expr) ||
                    ASR::is_a<ASR::ArrayConstant_t>(*expr) ||
                    ASR::is_a<ASR::PointerNullConstant_t>(*expr)) {
                *current_expr = ASRUtils::anchor_struct_constants(al, expr, current_scope);
                return;
            }
            SymbolTable *scope = anchoring_scope(current_scope);
            if (ASR::ttype_t **type_field = ASR::expr_type_field(expr)) {
                if (*type_field != nullptr) {
                    *type_field = anchor_ttype(*type_field, scope);
                }
            }
            if (ASR::is_a<ASR::TypeInquiry_t>(*expr)) {
                ASR::TypeInquiry_t *ti = ASR::down_cast<ASR::TypeInquiry_t>(expr);
                ti->m_arg_type = anchor_ttype(ti->m_arg_type, scope);
            }
        }

        void visit_Variable(const ASR::Variable_t &x) {
            ASR::CallReplacerOnExpressionsVisitor<AnchorStructConstants>::visit_Variable(x);
            SymbolTable *scope = anchoring_scope(x.m_parent_symtab);
            const_cast<ASR::Variable_t &>(x).m_type =
                anchor_ttype(x.m_type, scope);
        }

        void visit_Function(const ASR::Function_t &x) {
            ASR::CallReplacerOnExpressionsVisitor<AnchorStructConstants>::visit_Function(x);
            SymbolTable *scope = anchoring_scope(x.m_symtab);
            const_cast<ASR::Function_t &>(x).m_function_signature =
                anchor_ttype(x.m_function_signature, scope);
        }

        void visit_Allocate(const ASR::Allocate_t &x) {
            ASR::CallReplacerOnExpressionsVisitor<AnchorStructConstants>::visit_Allocate(x);
            SymbolTable *scope = anchoring_scope(current_scope);
            for (size_t i = 0; i < x.n_args; i++) {
                if (x.m_args[i].m_type != nullptr) {
                    x.m_args[i].m_type = anchor_ttype(x.m_args[i].m_type, scope);
                }
            }
        }

        void visit_TypeStmtType(const ASR::TypeStmtType_t &x) {
            ASR::CallReplacerOnExpressionsVisitor<AnchorStructConstants>::visit_TypeStmtType(x);
            SymbolTable *scope = anchoring_scope(current_scope);
            const_cast<ASR::TypeStmtType_t &>(x).m_type =
                anchor_ttype(x.m_type, scope);
        }

        // The constants are shared with the module that declares them: they
        // are copied above and never changed in place.
        void visit_StructConstant(const ASR::StructConstant_t & /*x*/) {}
        void visit_ArrayConstant(const ASR::ArrayConstant_t & /*x*/) {}
        void visit_PointerNullConstant(const ASR::PointerNullConstant_t & /*x*/) {}

        // Types can be shared across scopes/modules, so they are handled via
        // check-then-duplicate in `anchor_ttype` instead of in-place traversal.
        void visit_ttype(const ASR::ttype_t & /*x*/) {}

        // A module loaded from its file names only what it can reach.
        void visit_Module(const ASR::Module_t &x) {
            if (x.m_loaded_from_mod) return;
            ASR::CallReplacerOnExpressionsVisitor<AnchorStructConstants>::visit_Module(x);
        }
    };
    AnchorStructConstants anchor_constants(al);
    anchor_constants.visit_TranslationUnit(*tu);

    return tu;
}

} // namespace LCompilers::LFortran
