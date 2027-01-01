#include "libasr/assert.h"
#include <iostream>
#include <map>
#include <string>
#include <cmath>
#include <cstring>
#include <type_traits>
#include <lfortran/ast.h>
#include <lfortran/ast_kind.h>
#include <libasr/asr.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/exception.h>
#include <lfortran/semantics/asr_implicit_cast_rules.h>
#include <lfortran/semantics/ast_common_visitor.h>
#include <lfortran/semantics/ast_to_asr.h>
#include <lfortran/semantics/elemental_checks.h>
#include <lfortran/semantics/pure_checks.h>
#include <lfortran/parser/parser_stype.h>
#include <libasr/string_utils.h>
#include <lfortran/utils.h>
#include <libasr/utils.h>
#include <libasr/pass/gpu_decline.h>
#include <libasr/pass/instantiate_template.h>

namespace LCompilers::LFortran {

class SymbolTableVisitor : public CommonVisitor<SymbolTableVisitor> {
public:
    struct ClassProcInfo {
        std::string name;
        Location loc;
        ASR::accessType access = ASR::accessType::Public;
    };
    // Type bound procedure bindings are collected while the specification part
    // of a program unit is visited and are turned into symbols once that unit
    // is complete. A nested program unit must not consume the bindings of its
    // host, so this guard sets the host's bindings aside for the duration of
    // the nested unit and puts them back afterwards.
    struct ClassProcedureScope {
        SymbolTableVisitor &v;
        std::map<std::string, std::map<std::string,
            std::map<std::string, ClassProcInfo>>> class_procedures;
        std::map<std::string, std::map<std::string,
            std::map<std::string, Location>>> class_deferred_procedures;

        ClassProcedureScope(SymbolTableVisitor &v_) : v(v_) {
            class_procedures.swap(v.class_procedures);
            class_deferred_procedures.swap(v.class_deferred_procedures);
        }

        ~ClassProcedureScope() {
            class_procedures.swap(v.class_procedures);
            class_deferred_procedures.swap(v.class_deferred_procedures);
        }
    };
    // The same for the generic bindings. Those of the derived types of a
    // procedure are set aside until its program unit is complete.
    struct GenericClassProcedureScope {
        SymbolTableVisitor &v;
        std::map<std::string, std::map<std::string,
            std::vector<std::string>>> generic_class_procedures;
        std::map<std::string, std::map<std::string,
            ASR::accessType>> generic_class_procedure_access;

        GenericClassProcedureScope(SymbolTableVisitor &v_) : v(v_) {
            generic_class_procedures.swap(v.generic_class_procedures);
            generic_class_procedure_access.swap(
                v.generic_class_procedure_access);
        }

        ~GenericClassProcedureScope() {
            generic_class_procedures.swap(v.generic_class_procedures);
            generic_class_procedure_access.swap(
                v.generic_class_procedure_access);
        }
    };
    // The procedures given to procedure pointer components of a host that
    // cannot be checked yet are checked once the host is complete. A nested
    // template checks its own once it is complete, so this guard sets the
    // host's aside for the duration of the template. Afterwards it puts them
    // back, together with those of the template that still wait for a
    // procedure or an interface of the host.
    struct DeferredProcedureComponentValueScope {
        SymbolTableVisitor &v;
        std::vector<DeferredProcedureComponentValue> values;

        DeferredProcedureComponentValueScope(SymbolTableVisitor &v_) : v(v_) {
            values.swap(v.deferred_procedure_component_values);
        }

        ~DeferredProcedureComponentValueScope() {
            values.insert(values.end(),
                v.deferred_procedure_component_values.begin(),
                v.deferred_procedure_component_values.end());
            values.swap(v.deferred_procedure_component_values);
        }
    };
    // A statement that declares a deferred argument is only valid in a scoping
    // unit that has a deferred-argument list -- a requirement, a template or a
    // templated procedure -- and may only declare one of those arguments. That
    // covers DEFERRED TYPE (C1613, J3/26-007r1 16.4.1.2) and DEFERRED PROCEDURE
    // (C1622, 16.4.1.4). This guard records the list (and the name of the
    // scoping unit that owns it) while such a unit is visited, and restores the
    // enclosing unit's list afterwards. A nested scoping unit that has no
    // deferred arguments of its own therefore gets an empty list, not its
    // host's.
    struct DeferredArgScope {
        SymbolTableVisitor &v;
        std::vector<std::string> args;
        std::string owner;
        bool has_args;

        DeferredArgScope(SymbolTableVisitor &v_, const std::string &owner_,
                const std::vector<std::string> &args_, bool has_args_) : v(v_) {
            args.swap(v.deferred_args);
            owner.swap(v.deferred_args_owner);
            has_args = v.has_deferred_args;
            v.deferred_args = args_;
            v.deferred_args_owner = owner_;
            v.has_deferred_args = has_args_;
        }

        ~DeferredArgScope() {
            v.deferred_args.swap(args);
            v.deferred_args_owner.swap(owner);
            v.has_deferred_args = has_args;
        }
    };

    // Which kind of scoping unit's specification part is being visited. It
    // cannot be read back from `current_scope->asr_owner`: a Program, a
    // Template, a Function and a Subroutine symbol is only created once its
    // specification part has been visited, so its symbol table still has no
    // owner while that part is being built, and a main program, a nested
    // template and a subprogram are indistinguishable there. Track it
    // explicitly instead, with a guard that restores the enclosing kind even
    // when a diagnostic aborts the visit. C1601 (16.1.1) needs it to place a
    // TEMPLATE construct and C1636 (16.6.1) to place a REQUIREMENT construct.
    enum class ScopingUnitKind {
        Other, Module, Submodule, Program, Template,
    };

    // Restores `is_requirement` on the way out, including when a diagnostic
    // aborts the visit part way through. Without it a requirement rejected
    // under --continue-compilation leaves the flag set, and the next scoping
    // unit is then checked as if it were still inside that requirement.
    struct RequirementScope {
        SymbolTableVisitor &v;
        bool enclosing;

        RequirementScope(SymbolTableVisitor &v_) : v(v_) {
            enclosing = v.is_requirement;
            v.is_requirement = true;
        }

        ~RequirementScope() {
            v.is_requirement = enclosing;
        }
    };

    static bool has_program_lifetime(ScopingUnitKind kind) {
        return kind == ScopingUnitKind::Program
            || kind == ScopingUnitKind::Module
            || kind == ScopingUnitKind::Submodule;
    }

    struct ScopingUnitScope {
        SymbolTableVisitor &v;
        ScopingUnitKind enclosing;

        ScopingUnitScope(SymbolTableVisitor &v_, ScopingUnitKind kind) : v(v_) {
            enclosing = v.scoping_unit_kind;
            v.scoping_unit_kind = kind;
            v.in_program_or_module_specification = has_program_lifetime(kind);
        }

        ~ScopingUnitScope() {
            v.scoping_unit_kind = enclosing;
            v.in_program_or_module_specification = has_program_lifetime(enclosing);
        }
    };
    ScopingUnitKind scoping_unit_kind = ScopingUnitKind::Other;
    // Tracks whether an IMPLICIT NONE statement is in effect in the scoping
    // unit being visited. A scoping unit without IMPLICIT statements keeps
    // the value of its host, except an interface body, which does not
    // inherit the implicit typing rules of its host.
    struct ImplicitNoneScope {
        SymbolTableVisitor &v;
        bool enclosing;
        ImplicitNoneExternalScope external_scope;

        ImplicitNoneScope(SymbolTableVisitor &v_, AST::decl_stmt_t **items,
                size_t n_items)
                : v(v_), external_scope(v_, items, n_items, !v_.is_interface) {
            enclosing = v.implicit_none_in_effect;
            if (AST::count_kind(items, n_items, AST::DeclStmtKind::Implicit) > 0) {
                v.implicit_none_in_effect = false;
                for (size_t i = 0; i < n_items; i++) {
                    if (AST::is_a<AST::ImplicitNone_t>(*items[i])) {
                        v.implicit_none_in_effect = true;
                    }
                }
            } else if (v.is_interface) {
                v.implicit_none_in_effect = false;
            }
        }

        ~ImplicitNoneScope() {
            v.implicit_none_in_effect = enclosing;
        }
    };

    // Declare an undeclared dummy argument: a dummy only referenced in a CALL
    // statement is a dummy subroutine (which needs no type even under
    // IMPLICIT NONE); otherwise apply implicit typing if active, or report
    // that the dummy argument is not defined. Returns false when continuing
    // compilation after an error.
    bool declare_undeclared_dummy_arg(const std::string &arg_s,
            const Location &loc, uint32_t refs_scope_counter,
            bool allow_continue_compilation) {
        auto sub_refs = subroutine_call_references.find(refs_scope_counter);
        bool called_as_subroutine = (sub_refs != subroutine_call_references.end()
            && sub_refs->second.count(arg_s) > 0);
        if (called_as_subroutine && compiler_options.implicit_interface) {
            check_implicit_none_external(arg_s, nullptr, loc);
            SymbolTable *fn_scope = al.make_new<SymbolTable>(current_scope);
            ASR::asr_t *fn_asr = ASRUtils::make_Function_t_util(
                al, loc, fn_scope, s2c(al, arg_s),
                nullptr, 0, nullptr, 0, nullptr, 0, nullptr,
                ASR::abiType::Source, ASR::accessType::Public,
                ASR::deftypeType::ImplicitInterface, nullptr, false, false,
                false, false, false, nullptr, 0, false, false, false);
            if (assgnd_presence.count(arg_s)
                    && assgnd_presence[arg_s] == ASR::presenceType::Optional) {
                make_optional_procedure_dummy(arg_s,
                    ASR::down_cast2<ASR::Function_t>(fn_asr), loc);
            } else {
                current_scope->add_symbol(arg_s,
                    ASR::down_cast<ASR::symbol_t>(fn_asr));
            }
            return true;
        }
        if (compiler_options.implicit_typing) {
            ASR::ttype_t *t = implicit_dictionary[std::string(1, arg_s[0])];
            if (t != nullptr) {
                declare_implicit_variable2(loc, arg_s,
                    ASRUtils::intent_unspecified, t);
                return true;
            }
        }
        if (called_as_subroutine) {
            diag.add(diag::Diagnostic(
                "function interface must be specified explicitly; you can enable implicit interfaces with `--implicit-interface`",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {loc})}));
            if (allow_continue_compilation && compiler_options.continue_compilation) {
                incomplete_procedures.insert(current_scope);
                return false;
            }
            throw SemanticAbort();
        }
        diag.add(diag::Diagnostic(
            "Dummy argument '" + arg_s + "' not defined",
            diag::Level::Error, diag::Stage::Semantic, {
                diag::Label("", {loc})}));
        if (allow_continue_compilation && compiler_options.continue_compilation) {
            incomplete_procedures.insert(current_scope);
            return false;
        }
        throw SemanticAbort();
    }
    // Names of the symbols an INSTANTIATE statement adds to the specification
    // part of the module being visited. They are entities of that module, so
    // their accessibility comes from its PUBLIC/PRIVATE statements, which are
    // only known once the whole specification part has been visited.
    std::vector<std::string> module_instantiated_symbols;
    // Marks a template construct or a templated procedure, so that the
    // restrictions of clause 16.3 also apply to every scoping unit nested in
    // it. The enclosing value is restored on exit, including when a diagnostic
    // aborts the visit, so a template does not leak the state into the program
    // units that follow it.
    struct TemplateDefinitionScope {
        SymbolTableVisitor &v;
        bool enclosing;

        TemplateDefinitionScope(SymbolTableVisitor &v_, bool is_definition) : v(v_) {
            enclosing = v.in_template_definition;
            v.in_template_definition = v.in_template_definition || is_definition;
        }

        ~TemplateDefinitionScope() {
            v.in_template_definition = enclosing;
        }
    };
    // Operator interfaces are collected while the specification part of a
    // scoping unit is visited and become CustomOperator symbols of that unit
    // once it is complete. A requirement, a template or a templated procedure
    // adds the operators it declares to its own scope, so this guard sets the
    // host's pending operators (intrinsic and defined) aside while it is
    // visited and puts them back afterwards.
    struct OperatorProcedureScope {
        SymbolTableVisitor &v;
        bool active;
        std::map<std::string, std::vector<GenericSpecific>> overloaded_op_procs;
        std::map<std::string, std::vector<GenericSpecific>> defined_op_procs;

        OperatorProcedureScope(SymbolTableVisitor &v_, bool active_=true)
                : v(v_), active(active_) {
            if (!active) return;
            overloaded_op_procs.swap(v.overloaded_op_procs);
            defined_op_procs.swap(v.defined_op_procs);
        }

        ~OperatorProcedureScope() {
            if (!active) return;
            overloaded_op_procs.swap(v.overloaded_op_procs);
            defined_op_procs.swap(v.defined_op_procs);
        }
    };
    // Gives a requirement or a template its own state while it is visited: a
    // new symbol table nested in the current scope, and empty lists of
    // pending operator (intrinsic and defined) and assignment interfaces. The
    // enclosing unit's scope, procedure arguments, pending interfaces, default
    // accessibility and `is_template` are restored on the way out, including
    // when a diagnostic aborts the visit. Without it a requirement or a
    // template rejected under --continue-compilation leaves the rest of the
    // enclosing module to be added to its discarded symbol table, or the
    // module loses its operator interfaces.
    struct TemplateLocalStateScope {
        SymbolTableVisitor &v;
        SymbolTable *enclosing;
        std::vector<std::string> enclosing_procedure_args;
        OperatorProcedureScope operator_procedures;
        std::vector<std::pair<std::string, Location>>
            enclosing_assgn_proc_names_locations;
        ASR::accessType enclosing_dflt_access;
        bool enclosing_is_template;

        TemplateLocalStateScope(SymbolTableVisitor &v_) : v(v_),
                enclosing(v_.current_scope),
                enclosing_procedure_args(v_.current_procedure_args),
                operator_procedures(v_),
                enclosing_dflt_access(v_.dflt_access),
                enclosing_is_template(v_.is_template) {
            v.current_scope = v.al.make_new<SymbolTable>(enclosing);
            enclosing_assgn_proc_names_locations.swap(
                v.assgn_proc_names_locations);
        }

        ~TemplateLocalStateScope() {
            v.current_scope = enclosing;
            v.current_procedure_args.swap(enclosing_procedure_args);
            v.assgn_proc_names_locations.swap(
                enclosing_assgn_proc_names_locations);
            v.dflt_access = enclosing_dflt_access;
            v.is_template = enclosing_is_template;
        }
    };
    SymbolTable *global_scope;
    std::map<std::string, std::map<std::string, std::vector<std::string>>> generic_class_procedures;
    // The accessibility of the generic bindings named by a generic-name.
    std::map<std::string, std::map<std::string, ASR::accessType>> generic_class_procedure_access;
    // The specific procedures of the operator interface blocks, by operator,
    // with the scope of each block (see GenericSpecific).
    std::map<std::string, std::vector<GenericSpecific>> overloaded_op_procs;
    std::map<std::string, std::vector<GenericSpecific>> defined_op_procs;
    std::map<std::string, std::map<std::string, std::map<std::string, ClassProcInfo>>> class_procedures;
    // The default accessibility of the bindings of the derived type being
    // visited, changed by a `private` statement in its type-bound part.
    ASR::accessType binding_dflt_access = ASR::accessType::Public;
    std::map<std::string, std::map<std::string, std::map<std::string, Location>>> class_deferred_procedures;
    std::vector<std::pair<std::string, Location>> assgn_proc_names_locations;
    std::vector<std::pair<std::string,Location>> simd_variables;

    struct PendingIgnoreTkr {
        std::string name; // empty means bare `!dir$ ignore_tkr` (all dummies)
        bool type = false;
        bool kind = false;
        bool rank = false;
        bool device = false;
        bool contiguous = false;
        bool unsupported_p = false;
        Location loc;
    };
    bool allow_ignore_tkr_directives = false;
    bool seen_executable_stmt_for_ignore_tkr = false;
    std::vector<PendingIgnoreTkr> pending_ignore_tkr;

    struct IgnoreTkrScope {
        SymbolTableVisitor &v;
        bool prev_allow;
        bool prev_seen_exec;
        std::vector<PendingIgnoreTkr> prev_pending;
        IgnoreTkrScope(SymbolTableVisitor &v_, bool allow)
            : v(v_), prev_allow(v_.allow_ignore_tkr_directives),
              prev_seen_exec(v_.seen_executable_stmt_for_ignore_tkr),
              prev_pending(std::move(v_.pending_ignore_tkr)) {
            v.allow_ignore_tkr_directives = allow;
            v.seen_executable_stmt_for_ignore_tkr = false;
            v.pending_ignore_tkr.clear();
        }
        ~IgnoreTkrScope() {
            v.allow_ignore_tkr_directives = prev_allow;
            v.seen_executable_stmt_for_ignore_tkr = prev_seen_exec;
            v.pending_ignore_tkr = std::move(prev_pending);
        }
    };

    static bool is_valid_fortran_ident(const std::string &s) {
        if (s.empty()) return false;
        if (!std::isalpha(static_cast<unsigned char>(s[0]))) return false;
        for (size_t i = 1; i < s.size(); i++) {
            unsigned char c = static_cast<unsigned char>(s[i]);
            if (!std::isalnum(c) && c != '_') return false;
        }
        return true;
    }

    static std::string trim_ws(const std::string &s) {
        size_t a = 0;
        while (a < s.size() && (s[a] == ' ' || s[a] == '\t' || s[a] == '\v' || s[a] == '\r')) a++;
        size_t b = s.size();
        while (b > a && (s[b - 1] == ' ' || s[b - 1] == '\t' || s[b - 1] == '\v' || s[b - 1] == '\r')) b--;
        return s.substr(a, b - a);
    }

    void parse_gcc_no_arg_check_directive(const std::string &text, const Location &loc) {
        std::string t = trim_ws(text);
        size_t pos = 10;
        while (pos < t.size() && (t[pos] == ' ' || t[pos] == '\t')) pos++;
        size_t dcolon = t.find("::", pos);
        if (dcolon == std::string::npos) {
            diag.add(diag::Diagnostic(
                "expected `::` in `attributes no_arg_check` directive",
                diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {loc})}));
            throw SemanticAbort();
        }
        std::string names_part = trim_ws(t.substr(dcolon + 2));
        if (names_part.empty()) {
            diag.add(diag::Diagnostic(
                "expected dummy argument name(s) after `::` in `attributes no_arg_check` directive",
                diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {loc})}));
            throw SemanticAbort();
        }
        size_t i = 0;
        while (true) {
            size_t comma = names_part.find(',', i);
            std::string tok = trim_ws(comma == std::string::npos
                ? names_part.substr(i)
                : names_part.substr(i, comma - i));
            if (!is_valid_fortran_ident(tok)) {
                diag.add(diag::Diagnostic(
                    "expected dummy argument name in `attributes no_arg_check` directive",
                    diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {loc})}));
                throw SemanticAbort();
            }
            PendingIgnoreTkr item;
            item.name = to_lower(tok);
            item.type = true;
            item.kind = true;
            item.rank = true;
            item.device = false;
            item.contiguous = false;
            item.loc = loc;
            pending_ignore_tkr.push_back(item);
            if (comma == std::string::npos) break;
            i = comma + 1;
        }
    }

    void parse_dir_ignore_tkr_directive(const std::string &text, const Location &loc) {
        std::string t = trim_ws(text);
        size_t pos = 10;
        while (pos < t.size() && (t[pos] == ' ' || t[pos] == '\t')) pos++;
        if (pos >= t.size()) {
            PendingIgnoreTkr item;
            item.name = "";
            item.type = true;
            item.kind = true;
            item.rank = true;
            item.device = true;
            item.contiguous = false;
            item.loc = loc;
            pending_ignore_tkr.push_back(item);
            return;
        }
        if (pos + 1 < t.size() && t[pos] == ':' && t[pos + 1] == ':') {
            diag.add(diag::Diagnostic(
                "unexpected `::` in `ignore_tkr` directive",
                diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {loc})}));
            throw SemanticAbort();
        }
        while (true) {
            while (pos < t.size() && (t[pos] == ' ' || t[pos] == '\t')) pos++;
            if (pos >= t.size()) {
                diag.add(diag::Diagnostic(
                    "expected dummy argument name in `ignore_tkr` directive",
                    diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {loc})}));
                throw SemanticAbort();
            }
            bool t_f = true, k_f = true, r_f = true, d_f = true, c_f = false, p_f = false;
            if (t[pos] == '(') {
                pos++;
                t_f = k_f = r_f = d_f = c_f = p_f = false;
                size_t close = t.find(')', pos);
                if (close == std::string::npos) {
                    diag.add(diag::Diagnostic(
                        "missing `)` in `ignore_tkr` directive",
                        diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {loc})}));
                    throw SemanticAbort();
                }
                int letter_count = 0;
                for (size_t j = pos; j < close; j++) {
                    char ch = t[j];
                    if (ch == ' ' || ch == '\t') continue;
                    letter_count++;
                    char low = static_cast<char>(std::tolower(static_cast<unsigned char>(ch)));
                    if (low == 't') {
                        t_f = true;
                    } else if (low == 'k') {
                        k_f = true;
                    } else if (low == 'r') {
                        r_f = true;
                    } else if (low == 'd') {
                        d_f = true;
                    } else if (low == 'm') {
                        d_f = true;
                    } else if (low == 'c') {
                        c_f = true;
                    } else if (low == 'p') {
                        p_f = true;
                    } else if (low == 'a') {
                        t_f = k_f = r_f = d_f = true;
                    } else {
                        diag.add(diag::Diagnostic(
                            "unknown `ignore_tkr` letter `" + std::string(1, ch) + "`",
                            diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {loc})}));
                        throw SemanticAbort();
                    }
                }
                if (letter_count == 0) {
                    diag.add(diag::Diagnostic(
                        "empty `()` in `ignore_tkr` directive",
                        diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {loc})}));
                    throw SemanticAbort();
                }
                pos = close + 1;
                while (pos < t.size() && (t[pos] == ' ' || t[pos] == '\t')) pos++;
            }
            size_t name_start = pos;
            while (pos < t.size() && (std::isalnum(static_cast<unsigned char>(t[pos])) || t[pos] == '_')) {
                pos++;
            }
            std::string name = t.substr(name_start, pos - name_start);
            if (!is_valid_fortran_ident(name)) {
                diag.add(diag::Diagnostic(
                    "expected dummy argument name in `ignore_tkr` directive",
                    diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {loc})}));
                throw SemanticAbort();
            }
            PendingIgnoreTkr item;
            item.name = to_lower(name);
            item.type = t_f;
            item.kind = k_f;
            item.rank = r_f;
            item.device = d_f;
            item.contiguous = c_f;
            item.unsupported_p = p_f;
            item.loc = loc;
            pending_ignore_tkr.push_back(item);
            while (pos < t.size() && (t[pos] == ' ' || t[pos] == '\t')) pos++;
            if (pos >= t.size()) break;
            if (t[pos] == ',') {
                pos++;
                continue;
            }
            diag.add(diag::Diagnostic(
                "unexpected token in `ignore_tkr` directive",
                diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {loc})}));
            throw SemanticAbort();
        }
    }

    void apply_ignore_tkr_to_dummy(const std::string &name,
            const PendingIgnoreTkr &item, bool from_bare_directive,
            ASR::abiType proc_abi) {
        ASR::symbol_t *sym = current_scope->get_symbol(name);
        if (sym == nullptr) {
            declare_undeclared_dummy_arg(name, item.loc, current_scope->counter, false);
            sym = current_scope->get_symbol(name);
        }
        if (sym == nullptr) {
            diag.add(diag::Diagnostic(
                "`" + name + "` in `ignore_tkr`/`no_arg_check` directive must be a dummy argument",
                diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {item.loc})}));
            throw SemanticAbort();
        }
        sym = ASRUtils::symbol_get_past_external(sym);
        if (!ASR::is_a<ASR::Variable_t>(*sym)) {
            if (from_bare_directive) return;
            diag.add(diag::Diagnostic(
                "procedure dummy argument `" + name + "` cannot have `ignore_tkr`/`no_arg_check`",
                diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {item.loc})}));
            throw SemanticAbort();
        }
        ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(sym);
        if (ASR::is_a<ASR::FunctionType_t>(*ASRUtils::type_get_past_allocatable_pointer(v->m_type))) {
            if (from_bare_directive) return;
            diag.add(diag::Diagnostic(
                "procedure dummy argument `" + name + "` cannot have `ignore_tkr`/`no_arg_check`",
                diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {item.loc})}));
            throw SemanticAbort();
        }
        if (item.unsupported_p) {
            diag.add(diag::Diagnostic(
                "unsupported `ignore_tkr` letter `p` (allocatable/pointer relaxation is not supported)",
                diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {item.loc})}));
            throw SemanticAbort();
        }
        bool u_type = item.type || (v->m_ignore_tkr && v->m_ignore_tkr->m_type);
        bool u_kind = item.kind || (v->m_ignore_tkr && v->m_ignore_tkr->m_kind);
        bool u_rank = item.rank || (v->m_ignore_tkr && v->m_ignore_tkr->m_rank);
        bool u_device = item.device || (v->m_ignore_tkr && v->m_ignore_tkr->m_device);
        bool u_contiguous = item.contiguous || (v->m_ignore_tkr && v->m_ignore_tkr->m_contiguous);
        if (v->m_value_attr) {
            diag.add(diag::Diagnostic(
                "dummy argument `" + name + "` with `ignore_tkr`/`no_arg_check` cannot have the value attribute",
                diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {item.loc})}));
            throw SemanticAbort();
        }
        if ((u_type || u_kind || u_rank) &&
                (ASRUtils::is_allocatable(v->m_type) || ASRUtils::is_pointer(v->m_type) || v->n_codims > 0)) {
            diag.add(diag::Diagnostic(
                "dummy argument `" + name + "` with `ignore_tkr`/`no_arg_check` cannot be allocatable, pointer, or a coarray",
                diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {item.loc})}));
            throw SemanticAbort();
        }
        if (u_rank && ASRUtils::is_descriptor_dummy_for_ignore_tkr(v)) {
            diag.add(diag::Diagnostic(
                "dummy argument `" + name + "` with `ignore_tkr`/`no_arg_check` cannot ignore rank on an assumed-shape or assumed-rank array",
                diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {item.loc})}));
            throw SemanticAbort();
        }
        if ((u_type || u_kind || u_rank) && proc_abi == ASR::abiType::BindC) {
            ASR::ttype_t *vt = ASRUtils::type_get_past_allocatable_pointer(v->m_type);
            bool is_bindc_str_desc = false;
            if (ASR::is_a<ASR::Array_t>(*vt)) {
                ASR::Array_t *arr = ASR::down_cast<ASR::Array_t>(vt);
                is_bindc_str_desc =
                    (arr->m_physical_type == ASR::array_physical_typeType::PointerArray ||
                     arr->m_physical_type == ASR::array_physical_typeType::UnboundedPointerArray) &&
                    ASR::is_a<ASR::String_t>(*arr->m_type) &&
                    ASR::down_cast<ASR::String_t>(arr->m_type)->m_len_kind ==
                        ASR::string_length_kindType::AssumedLength;
            } else if (ASR::is_a<ASR::String_t>(*vt)) {
                is_bindc_str_desc = ASR::down_cast<ASR::String_t>(vt)->m_len_kind ==
                    ASR::string_length_kindType::AssumedLength;
            }
            if (is_bindc_str_desc) {
                diag.add(diag::Diagnostic(
                    "dummy argument `" + name + "` cannot ignore type, kind, or rank on a bind(C) assumed-length character descriptor dummy",
                    diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {item.loc})}));
                throw SemanticAbort();
            }
        }
        v->m_ignore_tkr = ASRUtils::make_ignore_tkr(
            al, item.loc, u_type, u_kind, u_rank, u_device, u_contiguous);
    }

    void process_ignore_tkr_directives(ASR::abiType proc_abi,
            const Vec<ASR::expr_t*> *explicit_proc_args = nullptr) {
        if (pending_ignore_tkr.empty()) return;
        std::vector<std::string> all_dummies;
        auto add_dummy = [&](const std::string &n) {
            if (n.empty() || n == "__lfortran_alt_ret") return;
            if (std::find(all_dummies.begin(), all_dummies.end(), n) == all_dummies.end()) {
                all_dummies.push_back(n);
            }
        };
        if (explicit_proc_args != nullptr) {
            for (size_t i = 0; i < explicit_proc_args->size(); i++) {
                ASR::expr_t *a = explicit_proc_args->p[i];
                if (a && ASR::is_a<ASR::Var_t>(*a)) {
                    add_dummy(to_lower(ASRUtils::symbol_name(ASR::down_cast<ASR::Var_t>(a)->m_v)));
                }
            }
        }
        for (const auto &n : current_procedure_args) add_dummy(n);
        for (const auto &n : current_entry_args) add_dummy(n);

        for (const auto &item : pending_ignore_tkr) {
            try {
                if (item.name.empty()) {
                    for (const auto &d : all_dummies) {
                        apply_ignore_tkr_to_dummy(d, item, true, proc_abi);
                    }
                } else {
                    if (std::find(all_dummies.begin(), all_dummies.end(), item.name) == all_dummies.end()) {
                        diag.add(diag::Diagnostic(
                            "`" + item.name + "` in `ignore_tkr`/`no_arg_check` directive must be a dummy argument",
                            diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {item.loc})}));
                        throw SemanticAbort();
                    }
                    apply_ignore_tkr_to_dummy(item.name, item, false, proc_abi);
                }
            } catch (SemanticAbort &e) {
                if (!compiler_options.continue_compilation) throw e;
            }
        }
        pending_ignore_tkr.clear();
    }

    void clear_non_dummy_ignore_tkr(SymbolTable *scope) {
        if (!scope) return;
        for (auto &item : scope->get_scope()) {
            if (ASR::is_a<ASR::Variable_t>(*item.second)) {
                ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(item.second);
                if (v->m_ignore_tkr != nullptr && !ASRUtils::is_arg_dummy(v->m_intent)) {
                    v->m_ignore_tkr = nullptr;
                }
            }
        }
    }
    std::map<std::string, std::vector<AST::arg_t>> entry_function_args;
    std::set<std::string> loaded_submodules;
    std::string dt_name;
    bool in_submodule = false;
    bool is_interface = false;
    bool in_program = false;
    int program_count = 0; // To track number of program units in a single file
    Location first_program_loc; // Location of the first program unit
    std::string interface_name = "";
    ASR::symbol_t *current_module_sym = nullptr;

    ASR::ttype_t *tmp_type;

    // Sets `current_entry_args` to the dummy arguments of the ENTRY
    // statements among `items`, the items of the program unit being
    // visited, and restores the enclosing unit's on the way out.
    struct EntryArgsScope {
        SymbolTableVisitor &v;
        std::vector<std::string> enclosing;

        EntryArgsScope(SymbolTableVisitor &v_, AST::decl_stmt_t **items,
                size_t n_items) : v(v_) {
            enclosing.swap(v.current_entry_args);
            for (size_t i = 0; i < n_items; i++) {
                if (!AST::is_a<AST::Entry_t>(*items[i])) continue;
                AST::Entry_t *entry = AST::down_cast<AST::Entry_t>(items[i]);
                for (size_t j = 0; j < entry->n_args; j++) {
                    if (entry->m_args[j].m_arg) {
                        v.current_entry_args.push_back(
                            to_lower(entry->m_args[j].m_arg));
                    }
                }
            }
        }

        ~EntryArgsScope() {
            v.current_entry_args.swap(enclosing);
        }
    };

    struct ContainedProcedureScope;
    ContainedProcedureScope *contained_procedure_scope = nullptr;

    // Record lexical procedure declarations without visiting their specification
    // parts before their host's declarations are complete.
    struct ContainedProcedureScope {
        SymbolTableVisitor &v;
        ContainedProcedureScope *enclosing;
        SymbolTable *scope;
        AST::program_unit_t **procedures;
        size_t n_procedures;
        // Whether these are the module procedures of a module or submodule,
        // and then its specification part.
        bool is_module;
        // Whether these are the procedures of a template.
        bool is_template = false;
        AST::decl_stmt_t **module_items;
        size_t n_module_items;

        ContainedProcedureScope(SymbolTableVisitor &v_,
                AST::program_unit_t **procedures_, size_t n_procedures_,
                bool is_module_=false, AST::decl_stmt_t **module_items_=nullptr,
                size_t n_module_items_=0)
            : v(v_), enclosing(v_.contained_procedure_scope),
              scope(v_.current_scope), procedures(procedures_),
              n_procedures(n_procedures_), is_module(is_module_),
              module_items(module_items_), n_module_items(n_module_items_) {
            v.contained_procedure_scope = this;
        }

        ~ContainedProcedureScope() {
            v.contained_procedure_scope = enclosing;
        }

        AST::program_unit_t *find(const std::string &name) {
            for (size_t i = 0; i < n_procedures; i++) {
                AST::program_unit_t *p = procedures[i];
                if (AST::is_a<AST::Function_t>(*p)) {
                    if (to_lower(AST::down_cast<AST::Function_t>(p)->m_name) == name) {
                        return p;
                    }
                } else if (AST::is_a<AST::Subroutine_t>(*p)) {
                    if (to_lower(AST::down_cast<AST::Subroutine_t>(p)->m_name) == name) {
                        return p;
                    }
                }
            }
            return nullptr;
        }

        // Whether these are internal procedures, those that a main program
        // or a procedure contains. The procedures of a module, a submodule
        // or a template are not.
        bool are_internal() const {
            return !is_module && !is_template;
        }

        // Whether an interface body of the module's specification part
        // declares the procedure `name`.
        bool has_interface_body(const std::string &name) {
            return interface_body_declares(module_items, 0, n_module_items, name);
        }

    };

    // Whether an interface body in `items[start:n_items]`, a part of a
    // specification part, declares the procedure `name`.
    static bool interface_body_declares(AST::decl_stmt_t **items, size_t start,
            size_t n_items, const std::string &name) {
        for (size_t i = start; i < n_items; i++) {
            if (!AST::is_a<AST::Interface_t>(*items[i])) continue;
            AST::Interface_t *interface = AST::down_cast<AST::Interface_t>(items[i]);
            for (size_t j = 0; j < interface->n_items; j++) {
                if (!AST::is_a<AST::InterfaceProc_t>(*interface->m_items[j])) {
                    continue;
                }
                AST::program_unit_t *p = AST::down_cast<AST::InterfaceProc_t>(
                    interface->m_items[j])->m_proc;
                if ((AST::is_a<AST::Function_t>(*p)
                        && to_lower(AST::down_cast<AST::Function_t>(p)->m_name) == name)
                        || (AST::is_a<AST::Subroutine_t>(*p)
                        && to_lower(AST::down_cast<AST::Subroutine_t>(p)->m_name) == name)) {
                    return true;
                }
            }
        }
        return false;
    }

    // Whether `items[i]`, a statement of the specification part `items` of
    // a function or subroutine, is a procedure declaration statement whose
    // interface is declared after it: by an interface body later in the
    // specification part or, if `contained` is given, by one of the internal
    // procedures `contained`. Such a statement is visited only once its
    // interface is defined.
    static bool has_interface_declared_later(AST::decl_stmt_t **items,
            size_t i, size_t n_items, ContainedProcedureScope *contained) {
        if (!AST::is_a<AST::Declaration_t>(*items[i])) return false;
        AST::Declaration_t *decl = AST::down_cast<AST::Declaration_t>(items[i]);
        if (!decl->m_vartype || !AST::is_a<AST::AttrType_t>(*decl->m_vartype)) {
            return false;
        }
        AST::AttrType_t *type = AST::down_cast<AST::AttrType_t>(decl->m_vartype);
        if (type->m_type != AST::decl_typeType::TypeProcedure || !type->m_name) {
            return false;
        }
        std::string name = to_lower(type->m_name);
        return interface_body_declares(items, i + 1, n_items, name)
            || (contained && contained->find(name));
    }

    void visit_later_interface_decls(const Vec<AST::decl_stmt_t*> &decls) {
        for (AST::decl_stmt_t *decl : decls) {
            is_Function = true;
            try {
                visit_decl_stmt(*decl);
            } catch (SemanticAbort &e) {
                is_Function = false;
                if ( !compiler_options.continue_compilation ) throw e;
            }
            is_Function = false;
        }
    }

    // Whether the procedure `name` declared in `scope` has the name of a
    // generic interface, of which it can be a specific procedure. An interface
    // body and an internal procedure are declared in the scope of the interface
    // block or of the host, where they hide a generic interface of the
    // enclosing scopes.
    bool shares_generic_name(const std::string &name, SymbolTable *scope) const {
        // The innermost entry can be the scope of the procedure `name` itself
        ContainedProcedureScope *siblings = contained_procedure_scope;
        while (siblings && siblings->scope != scope) {
            siblings = siblings->enclosing;
        }
        bool is_internal = siblings && siblings->are_internal();
        ASR::symbol_t *sym = is_interface || is_internal
            ? scope->get_symbol(name) : scope->resolve_symbol(name);
        return sym && ASR::is_a<ASR::GenericProcedure_t>(
            *ASRUtils::symbol_get_past_external(sym));
    }

    // A module procedure, or a procedure of an interface body in the
    // module's specification part, is not defined until its turn comes, so
    // until then its name must not be taken to be an intrinsic procedure.
    // Neither is an internal procedure that its host defines later, except
    // in an interface body, which does not access its host. Every other
    // name that the scoping units being visited do not declare can be. A
    // name declared only by the placeholder of a procedure interface, see
    // `pending_proc_placeholders`, is not declared yet either.
    bool is_in_interface_body() const {
        return is_interface;
    }

    ProcedureDeclaredLater procedure_declared_later(const std::string &name) {
        for (ContainedProcedureScope *procedures = contained_procedure_scope;
                procedures; procedures = procedures->enclosing) {
            ASR::symbol_t *declared = procedures->scope->get_symbol(name);
            if (declared && !is_pending_proc_placeholder(declared)) continue;
            if (procedures->is_module) {
                if (procedures->find(name) || procedures->has_interface_body(name)) {
                    return ProcedureDeclaredLater::InModule;
                }
            } else if (!is_interface && procedures->find(name)) {
                return ProcedureDeclaredLater::InHost;
            }
        }
        return ProcedureDeclaredLater::No;
    }

    bool host_being_visited(SymbolTable *scope, const std::string &name,
            bool &contains_internal) {
        for (ContainedProcedureScope *procedures = contained_procedure_scope;
                procedures; procedures = procedures->enclosing) {
            if (procedures->scope == scope) {
                contains_internal = procedures->are_internal()
                    && procedures->find(name);
                return true;
            }
        }
        return false;
    }

    struct PendingInstantiationRestriction {
        std::map<std::string, std::pair<ASR::ttype_t*, ASR::symbol_t*>> type_subs;
        ASR::Function_t *restriction;
        ASR::symbol_t *actual;
        Location loc;
        uint32_t instantiation;
    };
    std::map<ASR::symbol_t*, const AST::program_unit_t*> forward_instantiation_procedures;
    std::vector<PendingInstantiationRestriction> pending_instantiation_restrictions;

    ASR::symbol_t *resolve_instantiation_procedure(const std::string &name,
            ASR::Function_t *restriction,
            const std::map<std::string, std::pair<ASR::ttype_t*, ASR::symbol_t*>> &type_subs,
            const std::map<std::string, ASR::symbol_t*> &symbol_subs,
            const Location &loc) {
        for (SymbolTable *scope = current_scope; scope; scope = scope->parent) {
            if (ASR::symbol_t *sym = scope->get_symbol(name)) {
                return designated_procedure(loc, name, sym, current_scope);
            }
            for (ContainedProcedureScope *procedures = contained_procedure_scope;
                    procedures; procedures = procedures->enclosing) {
                if (procedures->scope != scope) continue;
                AST::program_unit_t *declaration = procedures->find(name);
                if (!declaration) continue;
                if ((AST::is_a<AST::Function_t>(*declaration)
                        && AST::down_cast<AST::Function_t>(declaration)->n_temp_args > 0)
                        || (AST::is_a<AST::Subroutine_t>(*declaration)
                        && AST::down_cast<AST::Subroutine_t>(declaration)->n_temp_args > 0)) {
                    diag.add(diag::Diagnostic(
                        "templated procedure '" + name
                            + "' cannot be used as a procedure argument",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {loc})}));
                    throw SemanticAbort();
                }
                // This is a provisional interface, not a declaration of the
                // actual's locals. Keep its identity for substitutions and
                // check the real interface once CONTAINS has defined it.
                auto substitutions = symbol_subs;
                ASR::symbol_t *sym = instantiate_symbol(al, scope, type_subs,
                    substitutions, name, &restriction->base, diag);
                forward_instantiation_procedures[sym] = declaration;
                return sym;
            }
        }
        return nullptr;
    }

    bool is_forward_instantiation_procedure(ASR::symbol_t *sym) {
        return forward_instantiation_procedures.count(sym) != 0;
    }

    ASR::asr_t *complete_instantiation_procedure(ASR::asr_t *definition,
            SymbolTable *scope, const AST::program_unit_t &declaration) {
        for (auto it = forward_instantiation_procedures.begin();
                it != forward_instantiation_procedures.end(); ++it) {
            ASR::symbol_t *sym = it->first;
            if (it->second != &declaration
                    || ASRUtils::symbol_parent_symtab(sym) != scope) continue;
            // A same-name generic can change the definition's symbol-table key,
            // but substitutions must keep the original symbol and type identity.
            scope->erase_symbol(ASRUtils::symbol_name(sym));
            ASR::Function_t *forward = ASR::down_cast<ASR::Function_t>(sym);
            ASR::Function_t *actual = ASR::down_cast2<ASR::Function_t>(definition);
            ASR::FunctionType_t *signature = ASRUtils::get_FunctionType(forward);
            *signature = *ASRUtils::get_FunctionType(actual);
            *forward = *actual;
            forward->m_function_signature = &signature->base;
            forward->m_symtab->asr_owner = &forward->base.base;
            forward_instantiation_procedures.erase(it);
            return &forward->base.base;
        }
        return definition;
    }

    void check_pending_instantiation_restrictions() {
        LCOMPILERS_ASSERT(forward_instantiation_procedures.empty() || diag.has_error());
        std::set<uint32_t> failed_instantiations;
        for (auto &pending : pending_instantiation_restrictions) {
            // An earlier error may already have rejected the instantiation.
            if (instantiate_symbols.count(pending.instantiation) == 0) continue;
            // A failed procedure declaration has already issued its diagnostic.
            if (is_forward_instantiation_procedure(pending.actual)) {
                failed_instantiations.insert(pending.instantiation);
                continue;
            }
            std::map<std::string, ASR::symbol_t*> substitutions;
            try {
                check_restriction(pending.type_subs, substitutions,
                    pending.restriction, pending.actual, pending.loc, diag,
                    []() { throw SemanticAbort(); });
            } catch (SemanticAbort &) {
                if (!compiler_options.continue_compilation) throw;
                failed_instantiations.insert(pending.instantiation);
            }
        }
        for (uint32_t instantiation : failed_instantiations) {
            // Later declarations can already reference the instantiated types
            // and interfaces. Keep those anchors, but never build rejected bodies.
            instantiate_types.erase(instantiation);
            instantiate_symbols.erase(instantiation);
        }
    }

    static bool is_equivalence_declaration(AST::decl_stmt_t* decl) {
        if (AST::is_a<AST::Declaration_t>(*decl)) {
            AST::Declaration_t* d = AST::down_cast<AST::Declaration_t>(decl);
            for (size_t i = 0; i < d->n_attributes; i++) {
                if (AST::is_a<AST::AttrEquivalence_t>(*d->m_attributes[i])) {
                    return true;
                }
            }
        }
        return false;
    }

    static bool is_common_declaration(AST::decl_stmt_t* decl) {
        if (AST::is_a<AST::Declaration_t>(*decl)) {
            AST::Declaration_t* d = AST::down_cast<AST::Declaration_t>(decl);
            for (size_t i = 0; i < d->n_attributes; i++) {
                if (AST::is_a<AST::AttrCommon_t>(*d->m_attributes[i])) {
                    return true;
                }
            }
        }
        return false;
    }

    SymbolTableVisitor(Allocator &al, SymbolTable *symbol_table,
        diag::Diagnostics &diagnostics, CompilerOptions &compiler_options,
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
        std::map<ASR::Variable_t*, EquivalenceAlias> &equivalence_aliases,
        LCompilers::LocationManager &lm)
      : CommonVisitor(
            al, symbol_table, diagnostics, compiler_options, implicit_mapping,
            external_procedures_mapping, procedure_references,
            explicit_intrinsic_procedures_mapping,
            instantiate_types, instantiate_symbols, entry_functions,
            entry_function_arguments_mapping, data_structure, getter_functions,
            equivalence_aliases, lm
        ) {}

    void visit_TranslationUnit(const AST::TranslationUnit_t &x) {
        if (!current_scope) {
            current_scope = al.make_new<SymbolTable>(nullptr);
        }
        LCOMPILERS_ASSERT(current_scope != nullptr);
        global_scope = current_scope;
        // Reset program counter for this translation unit 
        program_count = 0;
        // Create the TU early, so that asr_owner is set, so that
        // ASRUtils::get_tu_symtab() can be used, which has an assert
        // for asr_owner.
        ASR::asr_t *tmp0 = ASR::make_TranslationUnit_t(al, x.base.base.loc,
            current_scope, nullptr, 0, nullptr);
        if (compiler_options.interactive) {
            auto &types = implicit_mapping[get_hash(tmp0)];
            types = implicit_dictionary;
            if (types.empty()) {
                Location loc = x.base.base.loc;
                populate_implicit_dictionary(loc, types);
            }
        }

        tu_block_data_names.clear();
        for (size_t i=0; i<x.n_items; i++) {
            if (x.m_items[i]->type == AST::astType::mod) {
                AST::mod_t *mod = AST::down_cast<AST::mod_t>(x.m_items[i]);
                if (AST::is_a<AST::BlockData_t>(*mod)) {
                    AST::BlockData_t *bd = AST::down_cast<AST::BlockData_t>(mod);
                    if (bd->m_name) {
                        tu_block_data_names.insert(to_lower(bd->m_name));
                    }
                }
            }
        }

        // The declarations of the global scope of interactive evaluation. As
        // in a scoping unit, its EQUIVALENCE statements are visited after
        // its views of common blocks are complete.
        std::vector<AST::decl_stmt_t*> global_declarations;
        std::vector<AST::decl_stmt_t*> global_equivalences;
        for (size_t i=0; i<x.n_items; i++) {
            AST::astType t = x.m_items[i]->type;
            // Executable statements and expressions of the global scope are
            // handled by the body visitor, everything else declares symbols
            if (t == AST::astType::expr) continue;
            if (t == AST::astType::decl_stmt && AST::is_executable_stmt(
                    *AST::down_cast<AST::decl_stmt_t>(x.m_items[i]))) continue;
            if (t == AST::astType::decl_stmt) {
                AST::decl_stmt_t *d = AST::down_cast<AST::decl_stmt_t>(x.m_items[i]);
                global_declarations.push_back(d);
                if (is_equivalence_declaration(d)) {
                    global_equivalences.push_back(d);
                    continue;
                }
            }
            try {
                // A program unit has no host, so it never starts from the
                // implicit typing rules of an earlier one (F2018 8.7 p4),
                // even if an aborted unit left its rules on the stack.
                implicit_stack.clear();
                if (compiler_options.interactive) {
                    implicit_dictionary = implicit_mapping[get_hash(tmp0)];
                }
                visit_ast(*x.m_items[i]);
                if (t == AST::astType::program_unit) {
                    // An external procedure has no host to build its generic
                    // interfaces, or to define the procedures its procedure
                    // placeholders stand for.
                    add_generic_procedures();
                    evaluate_postponed_calls_to_genericProcedure();
                    resolve_proc_pointer_placeholders();
                    report_unresolved_proc_placeholders();
                }
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
                // Drop what the aborted program unit left pending.
                generic_procedures.clear();
                postponed_genericProcedure_calls_vec.clear();
                // An aborted program unit can leave its scope current.
                current_scope = global_scope;
                pending_proc_placeholders.clear();
                deferred_procedure_component_values.clear();
            }
        }
        if (!global_declarations.empty()) {
            complete_common_blocks(global_declarations.data(),
                global_declarations.size());
            for (AST::decl_stmt_t *d : global_equivalences) {
                try {
                    visit_decl_stmt(*d);
                } catch (SemanticAbort &e) {
                    if ( !compiler_options.continue_compilation ) throw e;
                }
            }
            resolve_omp_threadprivate_vars(global_declarations.data(),
                global_declarations.size());
        }
        // The operator interfaces of external procedures that are not
        // followed by a module or a main program.
        add_overloaded_procedures();
        check_pending_instantiation_restrictions();
        report_saved_without_declaration();
        validate_pending_contiguous();
        tu_block_data_names.clear();
        report_untyped_attribute_symbols();
        global_scope = nullptr;
        tmp = tmp0;
        if (pre_declared_array_dims.size() > 0) {
            std::string sym_name = "";
            for (auto &it: pre_declared_array_dims) {
                if (it.second == 2) continue;
                if (sym_name.empty()) {
                     sym_name += it.first;
                } else {
                     sym_name += ", " + it.first;
                }
            }
            if (!sym_name.empty()) {
                diag.add(diag::Diagnostic(
                    sym_name + " is/are used as dimensions but not declared",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {x.base.base.loc})}));
                throw SemanticAbort();
            }
        }
    }

    void visit_ImplicitNone(const AST::ImplicitNone_t &x) {
        for (size_t i = 0; i < x.n_specs; i++) {
            if (AST::is_a<AST::ImplicitNoneExternal_t>(*x.m_specs[i])) {
                diag.semantic_error_label(
                    "implicit none(external) is not supported in interactive cells",
                    {x.base.base.loc}, "unsupported implicit none specifier");
                throw SemanticAbort();
            }
        }
        auto &types = implicit_mapping[get_hash(current_scope->asr_owner)];
        for (char ch = 'a'; ch <= 'z'; ch++) {
            types[std::string(1, ch)] = nullptr;
        }
        implicit_dictionary = types;
        tmp = nullptr;
    }

    // A `private` statement in the type-bound procedure part of a derived
    // type makes its bindings private unless they are declared `public`.
    void visit_Private(const AST::Private_t&) {
        binding_dflt_access = ASR::accessType::Private;
    }

    void visit_FinalName(const AST::FinalName_t& x) {
        final_proc_names.push_back(al, s2c(al, to_lower(x.m_name)));
    }

    void initialize_has_submodules(ASR::Module_t* m) {
        if (m->m_parent_module) {
            return ;
        }

        bool is_parent_module = false;
        for(auto &item : m->m_symtab->get_scope()){
            if (ASR::is_a<ASR::Function_t>(*item.second)) {
                ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(item.second);
                ASR::FunctionType_t* func_type = ASR::down_cast<ASR::FunctionType_t>(func->m_function_signature);
                if (func_type->m_module) {
                    is_parent_module = true;
                    break;
                }
            }
        }

        m->m_has_submodules = is_parent_module;
    }

    void populate_implicit_dictionary(Location &a_loc, std::map<std::string, ASR::ttype_t*> &implicit_dictionary) {
        for (char ch='i'; ch<='n'; ch++) {
            implicit_dictionary[std::string(1, ch)] = ASRUtils::TYPE(ASR::make_Integer_t(al, a_loc, compiler_options.po.default_integer_kind));
        }

        for (char ch='o'; ch<='z'; ch++) {
            implicit_dictionary[std::string(1, ch)] = ASRUtils::TYPE(ASR::make_Real_t(
                al, a_loc, compiler_options.po.default_real_kind));
        }

        for (char ch='a'; ch<='h'; ch++) {
            implicit_dictionary[std::string(1, ch)] = ASRUtils::TYPE(ASR::make_Real_t(
                al, a_loc, compiler_options.po.default_real_kind));
        }
    }

    // A scoping unit has at most one IMPLICIT NONE statement (F2018 8.7),
    // whether or not implicit typing is enabled. Every later one is reported.
    template <typename T>
    void check_single_implicit_none(const T &x) {
        bool seen_implicit_none = false;
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_a<AST::ImplicitNone_t>(*x.m_items[i])) continue;
            if (seen_implicit_none) {
                diag.add(diag::Diagnostic(
                    "duplicate implicit none statement",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {x.m_items[i]->base.loc})}));
                if (!compiler_options.continue_compilation) {
                    throw SemanticAbort();
                }
            }
            seen_implicit_none = true;
        }
    }

    template <typename T>
    void process_implicit_statements(const T &x, std::map<std::string, ASR::ttype_t*> &implicit_dictionary) {
        size_t n_implicit = AST::count_kind(x.m_items, x.n_items,
            AST::DeclStmtKind::Implicit);
        size_t n_implicit_none = 0;
        for (size_t i=0; i<x.n_items; i++) {
            if (AST::is_a<AST::ImplicitNone_t>(*x.m_items[i])) n_implicit_none++;
        }
        if (implicit_stack.size() > 0 && !is_interface) {
            // A procedure contained in a module, submodule, program or
            // procedure starts from its host's mapping; its own IMPLICIT
            // statements, if any, override only the letters they name
            // (F2018 8.7 p4). Interface bodies start from the default rules.
            implicit_dictionary = implicit_stack.back();
            if (n_implicit == 0) return;
        }
        //iterate over all implicit statements
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Implicit)) continue;
            //check if the implicit statement is of type "none"
            if (AST::is_a<AST::ImplicitNone_t>(*x.m_items[i])) {
                // `implicit none (external)` alone keeps the implicit typing
                // rules; only `implicit none` and `implicit none (type)` clear
                // them and exclude other IMPLICIT statements (F2018 C894).
                AST::ImplicitNone_t *none = AST::down_cast<AST::ImplicitNone_t>(x.m_items[i]);
                bool none_type = none->n_specs == 0;
                for (size_t si = 0; si < none->n_specs; si++) {
                    if (AST::is_a<AST::ImplicitNoneType_t>(*none->m_specs[si])) {
                        none_type = true;
                    }
                }
                if (!none_type) continue;
                //if yes, clear the implicit dictionary i.e. set all characters to nullptr
                if (n_implicit != n_implicit_none) {
                    diag.add(diag::Diagnostic(
                        "No other implicit statement is allowed when 'implicit none' is used",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {x.m_items[i]->base.loc})}));
                    throw SemanticAbort();
                }
                for (auto &it: implicit_dictionary) {
                    it.second = nullptr;
                }
            } else {
                //if no, then it is of type "implicit"
                //get the implicit statement
                AST::Implicit_t* implicit = AST::down_cast<AST::Implicit_t>(x.m_items[i]);
                for (size_t si=0;si<implicit->n_specs;++si) {
                    AST::ImplicitSpec_t* spec = AST::down_cast<AST::ImplicitSpec_t>(implicit->m_specs[si]);
                    AST::AttrType_t *attr_type = AST::down_cast<AST::AttrType_t>(spec->m_type);
                    AST::decl_typeType ast_type=attr_type->m_type;
                    ASR::ttype_t *type = nullptr;
                    //convert the ast_type to asr_type
                    int i_kind = compiler_options.po.default_integer_kind;
                    int a_kind = 4;
                    if (ast_type == AST::decl_typeType::TypeLogical) {
                        a_kind = compiler_options.po.default_integer_kind;
                    } else if (ast_type == AST::decl_typeType::TypeReal
                            || ast_type == AST::decl_typeType::TypeComplex) {
                        a_kind = compiler_options.po.default_real_kind;
                    }
                    int a_len = 1;
                    if (attr_type->m_kind != nullptr) {
                       if (attr_type->n_kind == 1) {
                          ASR::expr_t* kind_expr = nullptr;
                          if (attr_type->m_kind->m_type == AST::kind_item_typeType::Value) {
                             visit_expr(*attr_type->m_kind->m_value);
                             kind_expr = ASRUtils::EXPR(tmp);
                          }
                          ASR::expr_t* kind_value = kind_expr
                              ? ASRUtils::expr_value(kind_expr) : nullptr;
                          if (kind_value == nullptr && (kind_expr == nullptr
                                  || attr_type->m_type == AST::decl_typeType::TypeCharacter)) {
                             diag.semantic_error_label("a length that is not constant "
                                 "is not supported in an IMPLICIT statement yet",
                                 {attr_type->m_kind->loc}, "not a constant length");
                             throw SemanticAbort();
                          }
                          if (attr_type->m_type == AST::decl_typeType::TypeCharacter) {
                             // A negative length means zero.
                             a_len = std::max(0, ASRUtils::extract_len<SemanticAbort>(
                                 kind_value, x.base.base.loc, diag));
                          } else {
                             a_kind = ASRUtils::extract_kind<SemanticAbort>(kind_expr, x.base.base.loc, diag);
                             i_kind = a_kind;
                          }
                       } else {
                         diag.add(diag::Diagnostic(
                             "Only one kind item supported for now",
                             diag::Level::Error, diag::Stage::Semantic, {
                                 diag::Label("", {x.base.base.loc})}));
                         throw SemanticAbort();
                       }
                    }
                    switch (ast_type) {
                        case (AST::decl_typeType::TypeInteger) : {
                            type = ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc, i_kind));
                            break;
                        }
                        case (AST::decl_typeType::TypeReal) : {
                            type = ASRUtils::TYPE(ASR::make_Real_t(al, x.base.base.loc, a_kind));
                            break;
                        }
                        case (AST::decl_typeType::TypeDoublePrecision) : {
                            type = ASRUtils::TYPE(ASR::make_Real_t(al, x.base.base.loc,
                                compiler_options.po.default_double_kind));
                            break;
                        }
                        case (AST::decl_typeType::TypeComplex) : {
                            type = ASRUtils::TYPE(ASR::make_Complex_t(al, x.base.base.loc, a_kind));
                            break;
                        }
                        case (AST::decl_typeType::TypeDoubleComplex) : {
                            type = ASRUtils::TYPE(ASR::make_Complex_t(al, x.base.base.loc,
                                compiler_options.po.default_double_kind));
                            break;
                        }
                        case (AST::decl_typeType::TypeLogical) : {
                            type = ASRUtils::TYPE(ASR::make_Logical_t(al, x.base.base.loc, a_kind));
                            break;
                        }
                        case (AST::decl_typeType::TypeCharacter) : {
                            type = ASRUtils::TYPE(ASR::make_String_t(al, x.base.base.loc, 1, 
                                ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                                    al, x.base.base.loc, a_len,
                                    ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc, 4)))),
                                    ASR::string_length_kindType::ExpressionLength,
                                ASR::string_physical_typeType::DescriptorString));
                            break;
                        }
                        default :
                            diag.add(diag::Diagnostic(
                                              "Return type not supported",
                                              diag::Level::Error, diag::Stage::Semantic, {
                                                diag::Label("", {x.base.base.loc})}));
                            throw SemanticAbort();
                    }
                  //iterate over all implicit rules
                  for (size_t j=0;j<spec->n_specs;j++) {
                    //cast x.m_specs[j] to AST::LetterSpec_t
                    AST::LetterSpec_t* letter_spec = AST::down_cast<AST::LetterSpec_t>(spec->m_specs[j]);
                    // Letters are case insensitive, also when the two ends
                    // of a range differ in case, as in `(a-H)`.
                    char end = to_lower(letter_spec->m_end)[0];
                    char start = letter_spec->m_start
                        ? to_lower(letter_spec->m_start)[0] : end;
                    for (char ch = start; ch <= end; ch++) {
                        implicit_dictionary[std::string(1, ch)] = type;
                    }
                  }
                }
            }
        }
    }


    void print_implicit_dictionary(std::map<std::string, ASR::ttype_t*> &implicit_dictionary) {
        std::cout << "Implicit Dictionary: " << std::endl;
        for (auto it: implicit_dictionary) {
            if (it.second) {
                std::cout << it.first << " " << ASRUtils::type_to_str_fortran_expr(it.second, nullptr) << std::endl;
            } else {
                std::cout << it.first << " " << "NULL" << std::endl;
            }
        }
    }

    // The access-spec of a bare `private` or `public` statement (one without
    // an access-id-list), or nullptr if `item` is not such a statement.
    static const AST::SimpleAttribute_t *bare_access_stmt(const AST::decl_stmt_t &item) {
        if (!AST::is_a<AST::Declaration_t>(item)) return nullptr;
        const AST::Declaration_t &d = *AST::down_cast<AST::Declaration_t>(&item);
        if (d.m_vartype != nullptr || d.n_syms != 0 || d.n_attributes != 1
                || !AST::is_a<AST::SimpleAttribute_t>(*d.m_attributes[0])) return nullptr;
        const AST::SimpleAttribute_t *sa =
            AST::down_cast<AST::SimpleAttribute_t>(d.m_attributes[0]);
        if (sa->m_attr != AST::simple_attributeType::AttrPrivate
                && sa->m_attr != AST::simple_attributeType::AttrPublic) return nullptr;
        return sa;
    }

    template <typename T, typename R>
    void visit_ModuleSubmoduleCommon(const T &x, std::string parent_name="",
            std::string qualified_name="") {
        ScopingUnitScope scoping_unit_scope(*this,
            x.class_type == AST::modType::Submodule
                ? ScopingUnitKind::Submodule : ScopingUnitKind::Module);
        PendingAttributeScope pending_attribute_scope(*this, x.m_items, x.n_items);
        ImplicitNoneScope implicit_none_scope(*this, x.m_items, x.n_items);
        assgn_proc_names_locations.clear();
        class_procedures.clear();
        later_module_procedure_bindings.clear();
        later_generic_class_procedures.clear();
        // Access assigned by name in an earlier module of the same file must
        // not carry over to a same-named entity of this module.
        assgnd_access.clear();
        access_spec_locs.clear();
        size_t n_errors_before = count_errors();
        SymbolTable *parent_scope = current_scope;
        current_scope = al.make_new<SymbolTable>(parent_scope);
        access_spec_scope = current_scope;
        struct SubmoduleHostScopeGuard {
            SymbolTable *&scope;
            std::set<std::string> &syms;
            ~SubmoduleHostScopeGuard() {
                scope = nullptr;
                syms.clear();
            }
        } submodule_host_scope_guard{current_submodule_scope, submodule_host_symbols};
        ContainedProcedureScope contained_procedures(*this, x.m_contains, x.n_contains,
            true, x.m_items, x.n_items);
        // Isolate this module's externals from a previous program unit, and
        // restore that unit's list when the module ends so a later sibling
        // does not inherit them.
        std::vector<std::string> saved_external_procedures = external_procedures;
        external_procedures.clear();
        module_instantiated_symbols.clear();
        current_module_dependencies.reserve(al, 4);
        generic_procedures.clear();
        ASR::asr_t *tmp0 = nullptr;
        // With separate compilation the module's own object defines its
        // procedures, and their deferring twins only if gpu_launch_sync runs
        // here (a device is selected). In the default mode the unit with the
        // main program defines them, and their twins if it is compiled with a
        // device, as a unit that calls them with one assumes.
        bool host_only_object = compiler_options.separate_compilation
            && gpu_device_selected(compiler_options.po) == GpuDevice::None;
        std::string sym_name = qualified_name.empty() ? to_lower(x.m_name) : qualified_name;
        if( x.class_type == AST::modType::Submodule ) {
            ASR::symbol_t* submod_parent = (ASR::symbol_t*)(ASRUtils::load_module(al, global_scope,
                                                parent_name, x.base.base.loc, false, loaded_submodules,
                                                compiler_options.po, !diag.has_error(),
                                                [&](const std::string &msg, const Location &loc) {
                                                    diag.add(diag::Diagnostic(
                                                        msg, diag::Level::Error, diag::Stage::Semantic, {
                                                            diag::Label("", {loc})}));
                                                    throw SemanticAbort();}, lm, compiler_options.separate_compilation
                                                ));
            ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(submod_parent);
            tmp0 = ASR::make_Module_t(al, x.base.base.loc,
                                                /* a_symtab */ current_scope,
                                                /* a_name */ s2c(al, sym_name),
                                                m->m_name,
                                                nullptr,
                                                0,
                                                false, false, false,
                                                host_only_object, nullptr);
            std::set<std::string> submodule_proc_names;
            for (size_t i = 0; i < x.n_contains; i++) {
                AST::program_unit_t *pu = x.m_contains[i];
                if (AST::is_a<AST::Procedure_t>(*pu)) {
                    AST::Procedure_t *proc = AST::down_cast<AST::Procedure_t>(pu);
                    submodule_proc_names.insert(to_lower(proc->m_name));
                } else if (AST::is_a<AST::Function_t>(*pu)) {
                    AST::Function_t *fn = AST::down_cast<AST::Function_t>(pu);
                    for (size_t j = 0; j < fn->n_attributes; j++) {
                        if (AST::is_a<AST::SimpleAttribute_t>(*fn->m_attributes[j])) {
                            AST::SimpleAttribute_t *attr = AST::down_cast<AST::SimpleAttribute_t>(fn->m_attributes[j]);
                            if (attr->m_attr == AST::simple_attributeType::AttrModule) {
                                submodule_proc_names.insert(to_lower(fn->m_name));
                                break;
                            }
                        }
                    }
                } else if (AST::is_a<AST::Subroutine_t>(*pu)) {
                    AST::Subroutine_t *sub = AST::down_cast<AST::Subroutine_t>(pu);
                    for (size_t j = 0; j < sub->n_attributes; j++) {
                        if (AST::is_a<AST::SimpleAttribute_t>(*sub->m_attributes[j])) {
                            AST::SimpleAttribute_t *attr = AST::down_cast<AST::SimpleAttribute_t>(sub->m_attributes[j]);
                            if (attr->m_attr == AST::simple_attributeType::AttrModule) {
                                submodule_proc_names.insert(to_lower(sub->m_name));
                                break;
                            }
                        }
                    }
                }
            }
            std::string unsupported_sym_name = import_all(m, true, {},
                submodule_proc_names);
            if( !unsupported_sym_name.empty() ) {
                throw LCompilersException("'" + unsupported_sym_name + "' is not supported yet for declaring with use.");
            }
            use_imports[current_scope].push_back({m, m->m_name, "", "",
                x.base.base.loc, true, submodule_proc_names});
            current_submodule_scope = current_scope;
            submodule_host_symbols.clear();
            for (const auto &item : current_scope->get_scope()) {
                submodule_host_symbols.insert(item.first);
            }
            current_module_dependencies.push_back(al, s2c(al, parent_name));
            for (size_t i = 0; i < m->n_dependencies; i++) {
                current_module_dependencies.push_back(al, m->m_dependencies[i]);
            }
        } else {
            tmp0 = ASR::make_Module_t(al, x.base.base.loc,
                                                /* a_symtab */ current_scope,
                                                /* a_name */ s2c(al, to_lower(x.m_name)),
                                                nullptr,
                                                nullptr,
                                                0,
                                                false, false, false,
                                                host_only_object, nullptr);
        }
        current_module_sym = ASR::down_cast<ASR::symbol_t>(tmp0);
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Use)) continue;
            try {
                visit_decl_stmt(*x.m_items[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
            }
        }
        check_single_implicit_none(x);
        if (compiler_options.implicit_typing) {
            Location a_loc = x.base.base.loc;
            populate_implicit_dictionary(a_loc, implicit_dictionary);
            process_implicit_statements(x, implicit_dictionary);
            implicit_stack.push_back(implicit_dictionary);
            // The body visitor needs the rules of this module for its DATA
            // statements.
            implicit_mapping[get_hash(tmp0)] = implicit_dictionary;
        } else {
            for (size_t i=0; i<x.n_items; i++) {
                if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Implicit)) continue;
                if (!AST::is_a<AST::ImplicitNone_t>(*x.m_items[i])) {
                    diag.add(diag::Diagnostic(
                        "Implicit typing is not allowed, enable it by using --implicit-typing ",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {x.m_items[i]->base.loc})}));
                    throw SemanticAbort();
                }
            }
        }
        // A bare `private` statement sets the default accessibility of the
        // whole specification part, not only of the declarations that follow
        // it (F2018 8.6.1), so apply it before visiting any declaration, the
        // same way `use` and `implicit` statements are processed above.
        // Otherwise a variable, derived type or interface declared ahead of
        // the statement would take the initial (public) default. Only one
        // such statement is permitted in a module (F2018 C869).
        const AST::decl_stmt_t *first_bare_access = nullptr;
        for (size_t i=0; i<x.n_items; i++) {
            const AST::SimpleAttribute_t *sa = bare_access_stmt(*x.m_items[i]);
            if (!sa) continue;
            if (first_bare_access) {
                diag.add(diag::Diagnostic(
                    "Only one PRIVATE or PUBLIC statement without an access-id-list "
                    "is permitted in a module",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {x.m_items[i]->base.loc}),
                        diag::Label("first one here", {first_bare_access->base.loc}, false)}));
                if ( !compiler_options.continue_compilation ) throw SemanticAbort();
                continue;
            }
            first_bare_access = x.m_items[i];
            if (sa->m_attr == AST::simple_attributeType::AttrPrivate) {
                dflt_access = ASR::accessType::Private;
            }
        }
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            // COMMON and EQUIVALENCE statements are visited after the other
            // declarations, as in the other scoping units.
            if (is_common_declaration(x.m_items[i]) ||
                    is_equivalence_declaration(x.m_items[i])) continue;
            try {
                if ( AST::is_a<AST::Interface_t>(*x.m_items[i]) ) {
                    std::map<std::string, ASR::ttype_t*> implicit_dictionary_copy = implicit_dictionary;
                    visit_decl_stmt(*x.m_items[i]);
                    implicit_dictionary = implicit_dictionary_copy;
                } else {
                    visit_decl_stmt(*x.m_items[i]);
                }
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
            }
        }
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            if (!is_common_declaration(x.m_items[i])) continue;
            try {
                visit_decl_stmt(*x.m_items[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
            }
        }
        complete_common_blocks(x.m_items, x.n_items);
        report_untyped_attribute_symbols();
        validate_pending_protected();
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            if (!is_equivalence_declaration(x.m_items[i])) continue;
            try {
                visit_decl_stmt(*x.m_items[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
            }
        }
        resolve_omp_threadprivate_vars(x.m_items, x.n_items);
        // Update access of use-associated ExternalSymbol entries based on the
        // final dflt_access (set by private/public statements processed above).
        // use statements are processed before private/public, so ExternalSymbols
        // may have been created with the wrong default access.
        for (auto &item : current_scope->get_scope()) {
            if (ASR::is_a<ASR::ExternalSymbol_t>(*item.second)) {
                ASR::ExternalSymbol_t *es = ASR::down_cast<ASR::ExternalSymbol_t>(item.second);
                if (assgnd_access.count(item.first)) {
                    es->m_access = assgnd_access[item.first];
                } else if (item.first.size() > 1 && item.first[0] == '~'
                           && assgnd_access.count(item.first.substr(1))) {
                    // When a name like "merge_config" is made public,
                    // also make the associated generic interface
                    // "~merge_config" public so that constructor
                    // overloads remain accessible.
                    es->m_access = assgnd_access[item.first.substr(1)];
                } else if (es->m_access != ASR::accessType::Private) {
                    // A private import is made by the compiler, not by a
                    // USE statement, and is not exported.
                    es->m_access = dflt_access;
                }
            } else if (ASR::is_a<ASR::GenericProcedure_t>(*item.second)) {
                // A generic imported by a USE statement.
                ASR::GenericProcedure_t *gp = ASR::down_cast<ASR::GenericProcedure_t>(item.second);
                if (assgnd_access.count(item.first)) {
                    gp->m_access = assgnd_access[item.first];
                } else if (item.first.size() > 1 && item.first[0] == '~'
                           && assgnd_access.count(item.first.substr(1))) {
                    gp->m_access = assgnd_access[item.first.substr(1)];
                } else {
                    gp->m_access = dflt_access;
                }
            } else if (ASR::is_a<ASR::CustomOperator_t>(*item.second)) {
                ASR::CustomOperator_t *co = ASR::down_cast<ASR::CustomOperator_t>(item.second);
                if (assgnd_access.count(item.first)) {
                    co->m_access = assgnd_access[item.first];
                } else {
                    co->m_access = dflt_access;
                }
            } else if (ASR::is_a<ASR::Struct_t>(*item.second)) {
                // A derived type may precede the `public :: t` or default
                // `private` statement that sets its access.
                ASR::Struct_t *st = ASR::down_cast<ASR::Struct_t>(item.second);
                if (assgnd_access.count(item.first)) {
                    st->m_access = assgnd_access[item.first];
                } else {
                    st->m_access = dflt_access;
                }
            } else if (ASR::is_a<ASR::Variable_t>(*item.second)) {
                // A variable or parameter may precede a `public :: v` or
                // default `private` statement in the specification part.
                ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(item.second);
                if (assgnd_access.count(item.first)) {
                    v->m_access = assgnd_access[item.first];
                } else if (v->m_access != ASR::accessType::Private) {
                    v->m_access = dflt_access;
                }
            } else if (ASR::is_a<ASR::Function_t>(*item.second)) {
                ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(item.second);
                if (assgnd_access.count(item.first)) {
                    f->m_access = assgnd_access[item.first];
                } else if (f->m_access != ASR::accessType::Private) {
                    f->m_access = dflt_access;
                }
            } else if (ASR::is_a<ASR::Enum_t>(*item.second)) {
                ASR::Enum_t *en = ASR::down_cast<ASR::Enum_t>(item.second);
                if (assgnd_access.count(item.first)) {
                    en->m_access = assgnd_access[item.first];
                } else if (en->m_access != ASR::accessType::Private) {
                    en->m_access = dflt_access;
                }
            } else if (ASR::is_a<ASR::Namelist_t>(*item.second)) {
                ASR::Namelist_t *nml = ASR::down_cast<ASR::Namelist_t>(item.second);
                if (assgnd_access.count(item.first)) {
                    nml->m_access = assgnd_access[item.first];
                } else if (nml->m_access != ASR::accessType::Private) {
                    nml->m_access = dflt_access;
                }
            }
        }
        for (auto &name : module_instantiated_symbols) {
            ASR::symbol_t *s = current_scope->get_symbol(name);
            if (s == nullptr) continue;
            ASR::accessType access = assgnd_access.count(name)
                ? assgnd_access[name] : dflt_access;
            if (ASR::is_a<ASR::Function_t>(*s)) {
                ASR::down_cast<ASR::Function_t>(s)->m_access = access;
            } else if (ASR::is_a<ASR::Struct_t>(*s)) {
                ASR::down_cast<ASR::Struct_t>(s)->m_access = access;
            }
        }
        module_instantiated_symbols.clear();
        // Module_t already exists, so persist before CONTAINS. Nested
        // procedures can then find these names via parent-scope mapping
        // lookup even while their own accumulator is isolated.
        external_procedures_mapping[get_hash(tmp0)] = external_procedures;
        validate_pending_contiguous();
        std::map<std::string, ASR::ttype_t*> module_implicit_dictionary;
        if (compiler_options.implicit_typing) {
            module_implicit_dictionary = implicit_dictionary;
        }
        for (size_t i=0; i<x.n_contains; i++) {
            bool current_storage_save = default_storage_save;
            default_storage_save = false;
            SymbolTable *host_scope = current_scope;
            try {
                visit_program_unit(*x.m_contains[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
                // An abort in the declarations of a procedure leaves its scope
                // current.
                current_scope = host_scope;
            }
            default_storage_save = current_storage_save;
        }
        if (compiler_options.implicit_typing) {
            implicit_stack.pop_back();
        }
        external_procedures = saved_external_procedures;
        current_module_sym = nullptr;
        add_generic_procedures();
        add_overloaded_procedures();
        add_class_procedures();
        add_later_module_procedure_bindings();
        add_generic_class_procedures();
        add_procedure_generic_class_procedures();
        resolve_proc_pointer_placeholders();
        resolve_pending_proc_ptr_inits();
        evaluate_postponed_calls_to_genericProcedure();
        try {
            add_assignment_procedures();
        } catch (SemanticAbort &) {
            if (!compiler_options.continue_compilation) throw;
        }
        // An entity of a module with errors may be missing because of them,
        // so the check runs only for a module without errors.
        if (x.class_type == AST::modType::Module &&
                count_errors() == n_errors_before) {
            check_access_stmt_names(x.m_items, x.n_items, to_lower(x.m_name),
                module_implicit_dictionary);
        }

        tmp = tmp0;
        // Add module dependencies
        R *m = ASR::down_cast2<R>(tmp);
        m->m_dependencies = current_module_dependencies.p;
        m->n_dependencies = current_module_dependencies.size();
        if (parent_scope->get_symbol(sym_name) != nullptr) {
            diag.add(diag::Diagnostic(
                "Module already defined",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {tmp->loc})}));
            throw SemanticAbort();
        }
        parent_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(tmp));
        current_scope = parent_scope;
        initialize_has_submodules(m);
        // The accessibility given in this module does not apply to an
        // external procedure of the same name that follows it.
        dflt_access = ASR::Public;
        assgnd_access.clear();
    }

    size_t count_errors() const {
        size_t n = 0;
        for (const auto &d : diag.diagnostics) {
            if (d.level == diag::Level::Error) n++;
        }
        return n;
    }

    // Each name in a PUBLIC or PRIVATE statement of a module shall be the
    // name of a variable, procedure (including one in an INTRINSIC
    // statement), derived type, named constant, namelist group or generic of
    // the module (including entities brought in by USE). Called once the
    // module, including its contained procedures and generics, is complete.
    // A name that implicit typing applies to declares an implicitly typed
    // variable, so it is not reported.
    void check_access_stmt_names(AST::decl_stmt_t **items, size_t n_items,
            const std::string &module_name,
            const std::map<std::string, ASR::ttype_t*> &module_implicit_dictionary) {
        // Procedures with the INTRINSIC attribute have no symbol of their own
        // in the module. An intrinsic procedure is also accessible without
        // that attribute, so the name of one is accepted as well. A procedure
        // of an intrinsic module such as ieee_arithmetic has no symbol here
        // either, but only a USE statement makes it accessible.
        auto is_fortran_intrinsic = [&](const std::string &name) {
            return !is_non_fortran_registry_intrinsic(name) &&
                (is_intrinsic_registry_function(name) ||
                 is_intrinsic_registry_subroutine(name) ||
                 name == "dble" || name == "float" || name == "dfloat" ||
                 name == "loc");
        };
        std::set<std::string> intrinsic_names;
        bool use_without_only = false;
        for (size_t i = 0; i < n_items; i++) {
            if (AST::is_a<AST::Use_t>(*items[i])) {
                AST::Use_t *u = AST::down_cast<AST::Use_t>(items[i]);
                if (!u->m_only_present) {
                    use_without_only = true;
                }
            } else if (AST::is_a<AST::Declaration_t>(*items[i])) {
                AST::Declaration_t *d = AST::down_cast<AST::Declaration_t>(items[i]);
                for (size_t j = 0; j < d->n_attributes; j++) {
                    if (AST::is_a<AST::SimpleAttribute_t>(*d->m_attributes[j]) &&
                            AST::down_cast<AST::SimpleAttribute_t>(
                                d->m_attributes[j])->m_attr ==
                                AST::simple_attributeType::AttrIntrinsic) {
                        for (size_t k = 0; k < d->n_syms; k++) {
                            if (d->m_syms[k].m_name != nullptr) {
                                intrinsic_names.insert(to_lower(d->m_syms[k].m_name));
                            }
                        }
                        break;
                    }
                }
            }
        }
        bool undeclared = false;
        for (size_t i = 0; i < n_items; i++) {
            if (!AST::is_a<AST::Declaration_t>(*items[i])) continue;
            AST::Declaration_t *d = AST::down_cast<AST::Declaration_t>(items[i]);
            if (d->m_vartype != nullptr || d->n_attributes != 1 ||
                    !AST::is_a<AST::SimpleAttribute_t>(*d->m_attributes[0])) {
                continue;
            }
            AST::simple_attributeType attr = AST::down_cast<
                AST::SimpleAttribute_t>(d->m_attributes[0])->m_attr;
            if (attr != AST::simple_attributeType::AttrPublic &&
                    attr != AST::simple_attributeType::AttrPrivate) {
                continue;
            }
            std::string stmt = attr == AST::simple_attributeType::AttrPublic
                ? "public" : "private";
            for (size_t j = 0; j < d->n_syms; j++) {
                if (d->m_syms[j].m_name == nullptr) continue;
                // A defined input/output generic-spec, such as
                // write(formatted), is parsed as a name with a dimension; only
                // names are checked.
                if (d->m_syms[j].n_dim > 0) continue;
                std::string name = to_lower(d->m_syms[j].m_name);
                if (current_scope->get_symbol(name) != nullptr ||
                        intrinsic_names.count(name) > 0 ||
                        is_fortran_intrinsic(name) ||
                        (use_without_only &&
                            intrinsic_procedures.is_intrinsic(name))) {
                    continue;
                }
                auto implicit_type = module_implicit_dictionary.find(
                    std::string(1, name[0]));
                if (implicit_type != module_implicit_dictionary.end() &&
                        implicit_type->second != nullptr) {
                    continue;
                }
                diag.add(diag::Diagnostic(
                    "'" + name + "' in a " + stmt + " statement is not "
                    "declared in module '" + module_name + "'",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("'" + name + "' is undeclared",
                            {d->m_syms[j].loc})}));
                undeclared = true;
            }
        }
        if (undeclared && !compiler_options.continue_compilation) {
            throw SemanticAbort();
        }
    }

    void visit_Module(const AST::Module_t &x) {
        IgnoreTkrScope ignore_tkr_scope(*this, false);
        in_module = true;
        visit_ModuleSubmoduleCommon<AST::Module_t, ASR::Module_t>(x);
        // Every undefined procedure pointer component target is reported
        // before compilation stops.
        bool undefined_forward_target = false;
        for (auto &pending : pending_proc_placeholders) {
            if (proc_placeholder_target(pending) != nullptr) {
                continue;
            }
            const std::string &name = pending.name;
            ASR::symbol_t *placeholder_sym = pending.placeholder;
            if (forward_procedure_targets.count(placeholder_sym) > 0) {
                diag.semantic_error_label("Variable '" + name
                    + "' is not declared", {placeholder_sym->base.loc},
                    "'" + name + "' is undeclared");
                undefined_forward_target = true;
            } else {
                diag.add(diag::Diagnostic(
                    "Interface '" + name + "' is referenced but not defined",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("Referenced here", {placeholder_sym->base.loc})
                    }));
            }
        }
        pending_proc_placeholders.clear();
        forward_procedure_targets.clear();
        deferred_procedure_component_values.clear();
        in_module = false;
        if (undefined_forward_target && !compiler_options.continue_compilation) {
            throw SemanticAbort();
        }
    }

    void visit_Submodule(const AST::Submodule_t &x) {
        IgnoreTkrScope ignore_tkr_scope(*this, false);
        in_submodule = true;
        std::string ancestor_name = to_lower(x.m_id);
        std::string parent_name = x.m_parent_name
            ? ancestor_name + "@" + to_lower(x.m_parent_name)
            : ancestor_name;
        std::string qualified_name = ancestor_name + "@" + to_lower(x.m_name);
        visit_ModuleSubmoduleCommon<AST::Submodule_t, ASR::Module_t>(
            x, parent_name, qualified_name);
        pending_proc_placeholders.clear();
        deferred_procedure_component_values.clear();
        in_submodule = false;
    }

    // C1610 (J3/26-007r1, 16.3): within a template or templated procedure, or a
    // scoping unit nested therein, an entity that is not accessed by host or
    // use association shall not have the SAVE attribute. Each instantiation of
    // a template generates its own procedure, so a saved local has no defined
    // meaning: the standard does not say whether the state is shared between
    // instantiations or private to each one.
    //
    // The attribute arrives by several spellings -- an explicit SAVE attribute,
    // a SAVE statement naming the entity, a bare SAVE statement, and the
    // implicit SAVE of an initialized local -- which all end up as `Save`
    // storage on the variable. The template is therefore checked once it is
    // complete, rather than at each of those spellings, and the nested scoping
    // units are reached by walking into the contained procedures. Only entities
    // declared in the template are visited: one accessed by host association
    // lives in an enclosing scope, and a use-associated one is an external
    // symbol.
    void check_no_save_in_template(const SymbolTable *scope) {
        if (report_save_in_template(scope)) {
            throw SemanticAbort();
        }
    }

    // Reports every offending entity, rather than only the first, so that one
    // template does not have to be compiled repeatedly to find them all.
    // Returns whether anything was reported.
    bool report_save_in_template(const SymbolTable *scope) {
        bool found = false;
        for (auto &item: scope->get_scope()) {
            ASR::symbol_t *sym = item.second;
            if (ASR::is_a<ASR::Variable_t>(*sym)) {
                ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(sym);
                // A dummy argument or a function result cannot have the SAVE
                // attribute anywhere, so only a local is diagnosed here.
                if (var->m_intent != ASR::intentType::Local) continue;
                if (var->m_storage != ASR::storage_typeType::Save) continue;
                diag.add(diag::Diagnostic(
                    "variable '" + std::string(var->m_name) + "' in a template "
                    "or templated procedure cannot have the save attribute",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {var->base.base.loc})}));
                found = true;
            } else if (ASR::is_a<ASR::Function_t>(*sym)) {
                // A procedure of the template, and in turn a procedure
                // contained in one, is a scoping unit nested in the template.
                // A nested template is left to its own visit, which reports it
                // before this walk runs.
                bool found_nested = report_save_in_template(
                    ASR::down_cast<ASR::Function_t>(sym)->m_symtab);
                found = found || found_nested;
            }
        }
        return found;
    }

    // Reports each procedure placeholder that no procedure replaced once
    // the scoping unit that declares it is complete.
    void report_unresolved_proc_placeholders() {
        for (auto &pending : pending_proc_placeholders) {
             if (proc_placeholder_target(pending) == nullptr) {
                 diag.add(diag::Diagnostic(
                    "Interface '" + pending.name + "' is referenced but not defined",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("Referenced here", {pending.placeholder->base.loc})
                    }));
             }
        }
        pending_proc_placeholders.clear();
        deferred_procedure_component_values.clear();
    }

    // Completes the interface blocks and procedure declarations of a
    // specification part once all of its declarations have been visited: a
    // generic interface can name a specific procedure declared after it.
    void finalize_interfaces() {
        // Build : Functions --> GenericProcedure(Interface) -> funcCall expression to GenericProcedure.
        add_generic_procedures();
        add_overloaded_procedures();
        evaluate_postponed_calls_to_genericProcedure();
        resolve_proc_pointer_placeholders();
        resolve_pending_proc_ptr_inits();
        report_unresolved_proc_placeholders();
        try {
            add_class_procedures();
            add_generic_class_procedures();
            add_procedure_generic_class_procedures();
        } catch (SemanticAbort &e) {
            if ( !compiler_options.continue_compilation ) throw e;
        }
    }

    void visit_Program(const AST::Program_t &x) {
        IgnoreTkrScope ignore_tkr_scope(*this, false);
        // Check for multiple program units in the same file 
        program_count++;
        if (program_count == 1) {
            first_program_loc = x.base.base.loc;
        } else if (program_count >= 2) {
            diag.add(diag::Diagnostic(
            "More than one main program found",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("first main program defined here", {first_program_loc}),
                    diag::Label("second main program defined here", {x.base.base.loc})
                }
            ));
            return;
        }
        ScopingUnitScope scoping_unit_scope(*this, ScopingUnitKind::Program);
        PendingAttributeScope pending_attribute_scope(*this, x.m_items, x.n_items);
        ImplicitNoneScope implicit_none_scope(*this, x.m_items, x.n_items);
        SymbolTable *parent_scope = current_scope;
        current_scope = al.make_new<SymbolTable>(parent_scope);
        record_procedure_references(current_scope, x.m_items, x.n_items);
        ContainedProcedureScope contained_procedures(*this, x.m_contains, x.n_contains);
        EntryArgsScope entry_args(*this, x.m_items, x.n_items);
        ClassProcedureScope class_procedure_scope(*this);
        GenericClassProcedureScope generic_class_procedure_scope(*this);
        std::vector<std::string> saved_explicit_intrinsic_procedures = explicit_intrinsic_procedures;
        explicit_intrinsic_procedures.clear();
        // Isolate this program's externals from a previous program unit.
        std::vector<std::string> saved_external_procedures = external_procedures;
        external_procedures.clear();
        generic_procedures.clear();
        assgn_proc_names_locations.clear();
        current_module_dependencies.reserve(al, 4);
        Vec<size_t> procedure_decl_indices; procedure_decl_indices.reserve(al, 0);
        
        simd_variables.clear();
        bool is_global_save_enabled_copy = is_global_save_enabled;
        std::multiset<std::string> explicit_save_symbols_copy = explicit_save_symbols;
        check_if_global_save_is_enabled( x );
        in_program = true;
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Use)) continue;
            try {
                visit_decl_stmt(*x.m_items[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
            }
        }

        check_single_implicit_none(x);
        if (compiler_options.implicit_typing) {
            Location a_loc = x.base.base.loc;
            populate_implicit_dictionary(a_loc, implicit_dictionary);
            process_implicit_statements(x, implicit_dictionary);
        } else {
            for (size_t i=0; i<x.n_items; i++) {
                if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Implicit)) continue;
                if (!AST::is_a<AST::ImplicitNone_t>(*x.m_items[i])) {
                    diag.add(diag::Diagnostic(
                        "Implicit typing is not allowed, enable it by using --implicit-typing ",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {x.m_items[i]->base.loc})}));
                    if ( !compiler_options.continue_compilation ) throw SemanticAbort();
                }
            }
        }
        
        // The COMMON statements below are visited only after the other
        // declarations, so what they place in a common block is collected
        // here, while an array bound or a character length of this
        // specification part may still name one of those objects.
        CommonBlockObjectsScope common_block_objects(*this, x.m_items, x.n_items);
        for (size_t i=0; i<x.n_items; i++) {
            if (AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Statement)) {
                if (!AST::is_a<AST::Format_t>(*x.m_items[i]) &&
                        !AST::is_a<AST::Entry_t>(*x.m_items[i]) &&
                        !AST::is_a<AST::DataStmt_t>(*x.m_items[i])) {
                    seen_executable_stmt_for_ignore_tkr = true;
                }
                continue;
            }
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            if (is_equivalence_declaration(x.m_items[i])) continue;
            if (is_common_declaration(x.m_items[i])) continue;
            if (has_interface_declared_later(x.m_items, i, x.n_items,
                    &contained_procedures)) {
                procedure_decl_indices.push_back(al, i);
                continue;
            }
            try {
                visit_decl_stmt(*x.m_items[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
            }
        }
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            if (!is_common_declaration(x.m_items[i])) continue;
            try {
                visit_decl_stmt(*x.m_items[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
            }
        }
        complete_common_blocks(x.m_items, x.n_items);
        report_untyped_attribute_symbols();
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            if (!is_equivalence_declaration(x.m_items[i])) continue;
            try {
                visit_decl_stmt(*x.m_items[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
            }
        }
        // The assignment(=) blocks of the internal procedures are not the program's.
        std::vector<std::pair<std::string, Location>> program_assgn_proc_names_locations
            = assgn_proc_names_locations;
        // An internal procedure without an IMPLICIT statement has the
        // implicit typing rules of the program (F2018 8.7 p4), as a module
        // procedure has those of its module.
        validate_pending_contiguous();
        if (compiler_options.implicit_typing) {
            implicit_stack.push_back(implicit_dictionary);
        }
        for (size_t i=0; i<x.n_contains; i++) {
            bool current_storage_save = default_storage_save;
            default_storage_save = false;
            // An internal procedure leaves its own implicit typing rules.
            std::map<std::string, ASR::ttype_t*> implicit_dictionary_copy = implicit_dictionary;
            SymbolTable *host_scope = current_scope;
            try {
                visit_program_unit(*x.m_contains[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
                // An abort in the declarations of a procedure leaves its scope
                // current.
                current_scope = host_scope;
            }
            implicit_dictionary = implicit_dictionary_copy;
            default_storage_save = current_storage_save;
        }
        if (compiler_options.implicit_typing) {
            implicit_stack.pop_back();
        }
        assgn_proc_names_locations = program_assgn_proc_names_locations;
        for (size_t i : procedure_decl_indices) {
            try {
                visit_decl_stmt(*x.m_items[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
            }
        }
        process_simd_variables();
        ASR::asr_t *tmp0 = ASR::make_Program_t(
            al, x.base.base.loc,
            /* a_symtab */ current_scope,
            /* a_name */ s2c(al, to_lower(x.m_name)),
            current_module_dependencies.p,
            current_module_dependencies.size(),
            /* a_body */ nullptr,
            /* n_body */ 0,
            /* a_global_init */ nullptr,
            /* m_start_name */ x.m_start_name ? x.m_start_name : nullptr,
            /* m_end_name */ x.m_end_name ? x.m_end_name : nullptr);
        std::string sym_name = to_lower(x.m_name);
        if (parent_scope->get_symbol(sym_name) != nullptr) {
            diag.add(diag::Diagnostic(
                "Program already defined",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {tmp0->loc})}));
            throw SemanticAbort();
        }
        handle_save();
        resolve_omp_threadprivate_vars(x.m_items, x.n_items);
        finalize_interfaces();
        try {
            add_assignment_procedures();
        } catch (SemanticAbort &e) {
            if ( !compiler_options.continue_compilation ) throw e;
        }
        in_program = false;
        tmp = tmp0;
        parent_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(tmp));
        current_scope = parent_scope;

        // print_implicit_dictionary(implicit_dictionary);
        // get hash of the function and add it to the implicit_mapping
        if (compiler_options.implicit_typing) {
            uint64_t hash = get_hash(tmp);

            implicit_mapping[hash] = implicit_dictionary;

            implicit_dictionary.clear();
        }

        // populate the external_procedures_mapping
        uint64_t hash = get_hash(tmp);
        external_procedures_mapping[hash] = external_procedures;
        external_procedures = saved_external_procedures;
        explicit_intrinsic_procedures_mapping[hash] = explicit_intrinsic_procedures;
        explicit_intrinsic_procedures = saved_explicit_intrinsic_procedures;

        is_global_save_enabled = is_global_save_enabled_copy;
        explicit_save_symbols = explicit_save_symbols_copy;
    }

    bool subroutine_contains_entry_function(std::string subroutine_name, AST::decl_stmt_t** body, size_t n_body) {
        bool contains_entry_function = false;
        for (size_t i=0; i<n_body; i++) {
            if (!AST::is_executable_stmt(*body[i])) continue;
            if (AST::is_a<AST::Entry_t>(*body[i])) {
                contains_entry_function = true;
                AST::Entry_t* entry = AST::down_cast<AST::Entry_t>(body[i]);
                std::string entry_name = to_lower(entry->m_name);
                entry_functions[subroutine_name][entry_name] = std::vector<AST::decl_stmt_t*>();
                for(size_t i = 0; i < entry->n_args; i++) {
                    entry_function_args[entry_name].push_back(entry->m_args[i]);
                }
            } else {
                if (contains_entry_function) {
                    for(auto &it: entry_functions[subroutine_name]) {
                        it.second.push_back(body[i]);
                    }
                }
            }
        }
        return contains_entry_function;
    }

    void update_duplicated_nodes(Allocator &al, SymbolTable *current_scope) {
        class UpdateDuplicatedNodes : public PassUtils::PassVisitor<UpdateDuplicatedNodes>
        {
            public:
            SymbolTable* scope = current_scope;
            SymbolTable* correct_scope = nullptr;
            UpdateDuplicatedNodes(Allocator &al) : PassVisitor(al, nullptr) {}

            void visit_FunctionCall(const ASR::FunctionCall_t& x) {
                ASR::FunctionCall_t* func_call = (ASR::FunctionCall_t*)(&x);
                if (scope->counter == correct_scope->counter) {
                    std::string func_call_name = ASRUtils::symbol_name(func_call->m_name);
                    ASR::symbol_t* sym = correct_scope->resolve_symbol(func_call_name);
                    if (sym) {
                        func_call->m_name = correct_scope->resolve_symbol(func_call_name);
                    }
                    std::string func_call_origin_name = ASRUtils::symbol_name(func_call->m_original_name);
                    sym = correct_scope->resolve_symbol(func_call_origin_name);
                    if (sym) {
                        func_call->m_original_name = correct_scope->resolve_symbol(func_call_origin_name);
                    }
                }
                for (size_t i=0; i<x.n_args; i++) {
                    this->visit_call_arg(x.m_args[i]);
                }
                this->visit_ttype(*x.m_type);
                if (x.m_value) {
                    this->visit_expr(*x.m_value);
                }
                if (x.m_dt) {
                    this->visit_expr(*x.m_dt);
                }
            }

            void visit_Var(const ASR::Var_t& x) {
                if (scope && scope->counter == correct_scope->counter) {
                    ASR::Var_t* var = (ASR::Var_t*)(&x);
                    ASR::symbol_t* sym = var->m_v;
                    std::string sym_name = ASRUtils::symbol_name(sym);

                    ASR::symbol_t* sym_in_scope = scope->resolve_symbol(sym_name);
                    var->m_v = sym_in_scope;
                }
            }

            void visit_Function(const ASR::Function_t& x) {
                ASR::Function_t* func = (ASR::Function_t*)(&x);
                SymbolTable* parent_scope = scope;
                scope = func->m_symtab;
                if (func->m_symtab->counter == correct_scope->counter) {
                    for (size_t i = 0; i < func->n_body; i++) {
                        this->visit_stmt(*func->m_body[i]);
                    }
                    if (func->m_return_var) {
                        this->visit_expr(*func->m_return_var);
                    }
                }
                for (auto &item: func->m_symtab->get_scope()) {
                    this->visit_symbol(*item.second);
                }
                scope = parent_scope;
            }
        };

        UpdateDuplicatedNodes v(al);
        v.correct_scope = current_scope;
        SymbolTable *tu_symtab = ASRUtils::get_tu_symtab(current_scope);
        ASR::asr_t* asr_ = tu_symtab->asr_owner;
        ASR::TranslationUnit_t* tu = ASR::down_cast2<ASR::TranslationUnit_t>(asr_);
        v.visit_TranslationUnit(*tu);
    }

    void create_template_entry_function(const Location &loc, std::string function_name, std::vector<AST::arg_t> &vector_args,
                                        bool is_master = false, const std::vector<std::string> &result_names = {},
                                        std::string result_name = "") {
        SetChar current_function_dependencies_copy = current_function_dependencies;
        current_function_dependencies.clear(al);

        ASR::accessType s_access = dflt_access;
        // An ENTRY name may be in a PUBLIC or PRIVATE statement of the module
        if (assgnd_access.count(function_name)) {
            s_access = assgnd_access[function_name];
        }
        ASR::deftypeType deftype = ASR::deftypeType::Implementation;

        SymbolTable *old_scope = current_scope;
        SymbolTable *parent_scope = current_scope->parent;
        current_scope = al.make_new<SymbolTable>(parent_scope);

        ASRUtils::SymbolDuplicator symbol_duplicator(al);
        std::vector<std::string> copy_external_procedure = external_procedures;
        external_procedures.clear();
        for( auto item: old_scope->get_scope() ) {
            symbol_duplicator.duplicate_symbol(item.second, current_scope);
            bool is_external = check_is_external(item.first, old_scope);
            if (is_external) {
                external_procedures.push_back(item.first);
            }
        }
        // The copy of a generic interface names the copies of its procedures.
        symbol_duplicator.fixup_local_declarations(current_scope, old_scope);

        if (is_master) {
            // Create integer variable "entry__lcompilers"
            ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, compiler_options.po.default_integer_kind));
            ASR::symbol_t* entry_lcompilers_sym = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(al,
                                                loc, current_scope, s2c(al, "entry__lcompilers"), nullptr, 0,
                                                ASR::intentType::In, nullptr, nullptr, ASR::storage_typeType::Default,
                                                int_type, nullptr, ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required,
                                                false));
            current_scope->add_symbol("entry__lcompilers", entry_lcompilers_sym);
        }

        std::vector<std::string> current_procedure_args_copy = current_procedure_args;
        current_procedure_args.clear();
        bool has_alternate_returns = false;
        for (auto it: vector_args) {
            char *arg = it.m_arg;
            if (arg) {
                current_procedure_args.push_back(to_lower(arg));
            } else {
                has_alternate_returns = true;
            }
        }
        if (has_alternate_returns) {
            current_procedure_args.push_back("__lfortran_alt_ret");
            if (current_scope->get_symbol("__lfortran_alt_ret") == nullptr) {
                ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, compiler_options.po.default_integer_kind));
                ASR::symbol_t* alt_ret_sym = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(al,
                    loc, current_scope, s2c(al, "__lfortran_alt_ret"), nullptr, 0,
                    ASR::intentType::Out, nullptr, nullptr, ASR::storage_typeType::Default,
                    int_type, nullptr, ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required,
                    false));
                current_scope->add_symbol("__lfortran_alt_ret", alt_ret_sym);
            }
        }

        Vec<ASR::expr_t*> args;
        args.reserve(al, vector_args.size());
        for (auto it: vector_args) {
            char *arg = it.m_arg;
            if (!arg) continue;
            std::string arg_s = to_lower(arg);
            if (current_scope->get_symbol(arg_s) == nullptr) {
                if (arg_s == "__lfortran_alt_ret") {
                    ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, loc, compiler_options.po.default_integer_kind));
                    ASR::symbol_t* alt_ret_sym = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(al,
                        loc, current_scope, s2c(al, "__lfortran_alt_ret"), nullptr, 0,
                        ASR::intentType::Out, nullptr, nullptr, ASR::storage_typeType::Default,
                        int_type, nullptr, ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required,
                        false));
                    current_scope->add_symbol("__lfortran_alt_ret", alt_ret_sym);
                } else {
                    declare_undeclared_dummy_arg(arg_s, it.loc,
                        old_scope->counter, false);
                }
            }
            ASR::symbol_t *var = current_scope->get_symbol(arg_s);
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, it.loc,
                var)));
        }
        if (has_alternate_returns) {
            ASR::symbol_t *alt_var = current_scope->get_symbol("__lfortran_alt_ret");
            if (alt_var == nullptr) {
                // Already added via regular arg handling above
            } else {
                args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, loc, alt_var)));
            }
        }

        current_procedure_abi_type = ASR::abiType::Source;

        SetChar func_deps;
        func_deps.reserve(al, current_function_dependencies.size());
        for( auto& itr: current_function_dependencies ) {
            func_deps.push_back(al, s2c(al, itr));
        }

        // Rebind Var references inside duplicated array dimension expressions
        // from old_scope to current_scope before building FunctionType_t so
        // FunctionParam indices are computed against current_scope's arguments.
        struct RebindEntryDimVars : public ASR::BaseWalkVisitor<RebindEntryDimVars> {
            SymbolTable *old_scope;
            SymbolTable *new_scope;
            RebindEntryDimVars(SymbolTable *old_s, SymbolTable *new_s)
                : old_scope(old_s), new_scope(new_s) {}
            void visit_Var(const ASR::Var_t &x) {
                ASR::Var_t &v = const_cast<ASR::Var_t&>(x);
                if (v.m_v && ASRUtils::symbol_parent_symtab(v.m_v) == old_scope) {
                    std::string name = ASRUtils::symbol_name(v.m_v);
                    if (ASR::symbol_t *s = new_scope->resolve_symbol(name)) {
                        v.m_v = s;
                    }
                }
            }
        };
        RebindEntryDimVars rebind_dims(old_scope, current_scope);
        for (auto &item: current_scope->get_scope()) {
            if (ASR::is_a<ASR::Variable_t>(*item.second)) {
                ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(item.second);
                if (var->m_type) {
                    rebind_dims.visit_ttype(*var->m_type);
                }
                if (var->m_symbolic_value) {
                    rebind_dims.visit_expr(*var->m_symbolic_value);
                }
                if (var->m_value) {
                    rebind_dims.visit_expr(*var->m_value);
                }
                if (std::find(current_procedure_args.begin(), current_procedure_args.end(), item.first) != current_procedure_args.end()) {
                    // The master is also called for the entry points that do not
                    // have this dummy argument. What INTENT(OUT) does on entry
                    // is done by the entry point that has it.
                    if (is_master || !ASRUtils::is_arg_dummy(var->m_intent)) {
                        var->m_intent = ASR::intentType::Unspecified;
                    }
                } else {
                    var->m_ignore_tkr = nullptr;
                }
            }
        }

        if (is_master) {
            // Only the master executes the body of the procedure, so the
            // statements that associate its EQUIVALENCE objects move there.
            auto it = data_structure.find(old_scope->counter);
            if (it != data_structure.end()) {
                std::vector<ASR::stmt_t*> stmts = std::move(it->second);
                data_structure.erase(it);
                for (ASR::stmt_t *stmt: stmts) {
                    rebind_dims.visit_stmt(*stmt);
                }
                data_structure[current_scope->counter] = std::move(stmts);
            }
            // DATA statements in the body initialize the master's variables,
            // so its aliases share the storage in its scope.
            for (auto &item: current_scope->get_scope()) {
                ASR::symbol_t *old_sym = old_scope->get_symbol(item.first);
                if (old_sym == nullptr || !ASR::is_a<ASR::Variable_t>(*old_sym)) continue;
                auto alias = equivalence_aliases.find(ASR::down_cast<ASR::Variable_t>(old_sym));
                if (alias == equivalence_aliases.end()) continue;
                EquivalenceAlias copy = alias->second;
                copy.storage = ASR::down_cast<ASR::Variable_t>(
                    current_scope->get_symbol(copy.storage->m_name));
                equivalence_aliases[ASR::down_cast<ASR::Variable_t>(item.second)] = copy;
            }
            for (ASR::stmt_t *stmt: data_structure[current_scope->counter]) {
                if (!ASR::is_a<ASR::CPtrToPointer_t>(*stmt)) continue;
                // An alias that is not in a planned group: its storage is
                // not known to DATA statements.
                ASR::Variable_t *v = ASRUtils::EXPR2VAR(
                    ASR::down_cast<ASR::CPtrToPointer_t>(stmt)->m_ptr);
                equivalence_aliases.insert({v, {nullptr, 0, v->m_type}});
            }
        }

        // An entry returns its own result variable; the master takes them all as arguments.
        ASR::expr_t* return_var_expr = nullptr;
        for (auto &name: result_names) {
            ASR::symbol_t* result = current_scope->get_symbol(name);
            if (name == result_name) {
                ASR::down_cast<ASR::Variable_t>(result)->m_intent = ASR::intentType::ReturnVar;
                return_var_expr = ASRUtils::EXPR(ASR::make_Var_t(al, loc, result));
            } else if (!is_master) {
                ASR::down_cast<ASR::Variable_t>(result)->m_intent = ASR::intentType::Local;
            }
        }

        ASR::asr_t* tmp_ = ASRUtils::make_Function_t_util(
            al, loc,
            /* a_symtab */ current_scope,
            /* a_name */ s2c(al, to_lower(function_name)),
            func_deps.p, func_deps.size(),
            /* a_args */ args.p,
            /* n_args */ args.size(),
            /* a_body */ nullptr,
            /* n_body */ 0,
            return_var_expr,
            current_procedure_abi_type,
            s_access, deftype, nullptr,
            false, false, false, false, false,
            nullptr, 0,
            is_requirement,
            /* m_deterministic */ (deftype == ASR::deftypeType::Implementation),
            /* m_side_effect_free */ (deftype == ASR::deftypeType::Implementation));
        parent_scope->add_symbol(function_name, ASR::down_cast<ASR::symbol_t>(tmp_));

        for (auto &item: current_scope->get_scope()) {
            if (ASR::is_a<ASR::Function_t>(*item.second)) {
                ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(current_scope->resolve_symbol(item.first));
                update_duplicated_nodes(al, func->m_symtab);
            }
        }

        if (!is_master) {
            remove_unused_assumed_length_locals(current_scope);
        }

        // populate the external_procedures_mapping and implicit_mapping
        uint64_t hash = get_hash(tmp_);
        external_procedures_mapping[hash] = external_procedures;
        if (compiler_options.implicit_typing) {
            implicit_mapping[hash] = implicit_dictionary;
        }

        current_scope = old_scope;
        current_function_dependencies = current_function_dependencies_copy;
        external_procedures = copy_external_procedure;
        current_procedure_args = current_procedure_args_copy;
    }

    static void remove_unused_assumed_length_locals(SymbolTable *scope) {
        std::vector<std::string> to_erase;
        for (auto &item : scope->get_scope()) {
            if (!ASR::is_a<ASR::Variable_t>(*item.second)) continue;
            ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(item.second);
            if (var->m_intent == ASR::intentType::Local &&
                    var->m_storage != ASR::storage_typeType::Parameter &&
                    !ASRUtils::is_pointer(var->m_type) &&
                    ASRUtils::is_character(*var->m_type)) {
                ASR::String_t *str = ASR::down_cast<ASR::String_t>(
                    ASRUtils::extract_type(var->m_type));
                if (str->m_len_kind == ASR::AssumedLength) {
                    to_erase.push_back(item.first);
                }
            }
        }
        for (const auto &name : to_erase) {
            scope->erase_symbol(name);
        }
    }

    template <typename T>
    std::vector<AST::arg_t> perform_argument_mapping(const T& x, std::string sym_name,
            const std::vector<std::string> &result_names = {}) {
        // create master function
        std::vector<std::string> arg_names;
        bool has_alt_returns = false;
        for(size_t i = 0; i < x.n_args; i++) {
            if (x.m_args[i].m_arg) {
                arg_names.push_back(x.m_args[i].m_arg);
            } else {
                has_alt_returns = true;
            }
        }
        for(auto &it: entry_functions[sym_name]) {
            for(auto &arg: entry_function_args[it.first]) {
                if (arg.m_arg) {
                    arg_names.push_back(arg.m_arg);
                } else {
                    has_alt_returns = true;
                }
            }
        }
        arg_names.insert(arg_names.end(), result_names.begin(), result_names.end());
        std::set<std::string> s(arg_names.begin(), arg_names.end());
        std::vector<std::string> arg_names_unique(s.begin(), s.end());
        if (has_alt_returns) {
            arg_names_unique.push_back("__lfortran_alt_ret");
        }
        arg_names_unique.insert(arg_names_unique.begin(), "entry__lcompilers");

        for (size_t i = 0; i < x.n_args; i++){
            AST::arg_t arg = x.m_args[i];
            if (!arg.m_arg) {
                // Map alternate return to __lfortran_alt_ret
                auto it = std::find(arg_names_unique.begin(), arg_names_unique.end(), std::string("__lfortran_alt_ret"));
                if (it != arg_names_unique.end()) {
                    int index = static_cast<int>(std::distance(arg_names_unique.begin(), it));
                    if (entry_function_arguments_mapping.find(sym_name) == entry_function_arguments_mapping.end()) {
                        entry_function_arguments_mapping[sym_name] = std::vector<int>();
                    }
                    entry_function_arguments_mapping[sym_name].push_back(index);
                }
                continue;
            }
            // find index of arg in arg_names_unique
            auto it = std::find(arg_names_unique.begin(), arg_names_unique.end(), std::string(arg.m_arg));
            if (it != arg_names_unique.end()) {
                int index = static_cast<int>(std::distance(arg_names_unique.begin(), it));
                if (entry_function_arguments_mapping.find(sym_name) == entry_function_arguments_mapping.end()) {
                    entry_function_arguments_mapping[sym_name] = std::vector<int>();
                }
                entry_function_arguments_mapping[sym_name].push_back(index);
            }
        }
        for(auto &it: entry_functions[sym_name]) {
            for(auto &arg: entry_function_args[it.first]) {
                if (!arg.m_arg) {
                    // Map alternate return to __lfortran_alt_ret
                    auto it2 = std::find(arg_names_unique.begin(), arg_names_unique.end(), std::string("__lfortran_alt_ret"));
                    if (it2 != arg_names_unique.end()) {
                        int index = static_cast<int>(std::distance(arg_names_unique.begin(), it2));
                        if (entry_function_arguments_mapping.find(it.first) == entry_function_arguments_mapping.end()) {
                            entry_function_arguments_mapping[it.first] = std::vector<int>();
                        }
                        entry_function_arguments_mapping[it.first].push_back(index);
                    }
                    continue;
                }
                // find index of arg in arg_names_unique
                auto it2 = std::find(arg_names_unique.begin(), arg_names_unique.end(), std::string(arg.m_arg));
                if (it2 != arg_names_unique.end()) {
                    int index = static_cast<int>(std::distance(arg_names_unique.begin(), it2));
                    if (entry_function_arguments_mapping.find(it.first) == entry_function_arguments_mapping.end()) {
                        entry_function_arguments_mapping[it.first] = std::vector<int>();
                    }
                    entry_function_arguments_mapping[it.first].push_back(index);
                }
            }
        }
        // Every entry passes all the result variables to the master.
        for (auto &result: result_names) {
            int index = static_cast<int>(std::distance(arg_names_unique.begin(),
                std::find(arg_names_unique.begin(), arg_names_unique.end(), result)));
            entry_function_arguments_mapping[sym_name].push_back(index);
            for (auto &it: entry_functions[sym_name]) {
                entry_function_arguments_mapping[it.first].push_back(index);
            }
        }
        std::vector<AST::arg_t> master_args;
        for (auto &arg: arg_names_unique) {
            AST::arg_t a; a.loc = x.base.base.loc; a.m_arg = s2c(al, arg); master_args.push_back(a);
        }

        return master_args;
    }

    void visit_Procedure(const AST::Procedure_t &x) {
        IgnoreTkrScope ignore_tkr_scope(*this, true);
        ASR::Module_t* interface_module = ASR::down_cast<ASR::Module_t>(current_module_sym);
        SymbolTable* tu_symtab = current_scope->get_tu_scope();
        std::string proc_name = to_lower(std::string(x.m_name));

        ASR::Function_t* proc_interface = nullptr;
        while (proc_interface == nullptr) {
            for (auto &item : interface_module->m_symtab->get_scope()) {
                if (ASR::is_a<ASR::Function_t>(*item.second) &&
                        std::string(ASR::down_cast<ASR::Function_t>(
                            item.second)->m_name) == proc_name) {
                    proc_interface = ASR::down_cast<ASR::Function_t>(item.second);
                    break;
                }
                if (ASR::is_a<ASR::GenericProcedure_t>(*item.second)) {
                    ASR::GenericProcedure_t* gp = ASR::down_cast<ASR::GenericProcedure_t>(item.second);
                    for (size_t i = 0; i < gp->n_procs; i++) {
                        if (ASR::is_a<ASR::Function_t>(*gp->m_procs[i]) &&
                                std::string(ASRUtils::symbol_name(gp->m_procs[i])) == proc_name) {
                            proc_interface = ASR::down_cast<ASR::Function_t>(gp->m_procs[i]);
                            break;
                        }
                    }
                    if (proc_interface) break;
                }
            }
            if (proc_interface || !interface_module->m_parent_module) break;
            interface_module = ASR::down_cast<ASR::Module_t>(
                tu_symtab->get_symbol(std::string(interface_module->m_parent_module)));
        }

        if (proc_interface == nullptr) {
            diag.add(diag::Diagnostic(
                "Procedure '" + to_lower(std::string(x.m_name)) + "' must be declared within a generic module interface",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {x.base.base.loc})}));
            throw SemanticAbort();
        }

        PendingAttributeScope pending_attribute_scope(*this, x.m_items, x.n_items);
        SymbolTable* parent_scope = current_scope;
        current_scope = al.make_new<SymbolTable>(parent_scope);
        record_procedure_references(current_scope, x.m_items, x.n_items);

        ASRUtils::SymbolDuplicator symbol_duplicator(al);
        ASRUtils::ExprStmtWithScopeDuplicator exprstmt_duplicator(al, current_scope);
        symbol_duplicator.duplicate_SymbolTable(proc_interface->m_symtab, current_scope);
        // Fix m_type_declaration references that point to symbols in the
        // parent module. After duplication, these still point to the original
        // symbols which are not serialized into the submodule's .smod file.
        // Redirect them to the corresponding ExternalSymbol in the submodule.
        if (in_submodule) {
            for (auto &item : current_scope->get_scope()) {
                if (ASR::is_a<ASR::Variable_t>(*item.second)) {
                    ASR::Variable_t *var = ASR::down_cast<ASR::Variable_t>(item.second);
                    if (var->m_type_declaration != nullptr) {
                        std::string type_decl_name = ASRUtils::symbol_name(var->m_type_declaration);
                        ASR::symbol_t *local_sym = current_scope->get_symbol(type_decl_name);
                        if (local_sym == nullptr) {
                            // Create ExternalSymbol in the submodule for the type declaration
                            ASR::symbol_t *orig_sym = ASRUtils::symbol_get_past_external(
                                var->m_type_declaration);
                            if (!orig_sym) {
                                ASR::symbol_t *resolved = parent_scope->resolve_symbol(type_decl_name);
                                if (!resolved) {
                                    // Abstract interfaces are skipped by import_all when
                                    // importing into a submodule scope; fall back to
                                    // searching the parent module's symbol table directly.
                                    resolved = interface_module->m_symtab->get_symbol(type_decl_name);
                                }
                                orig_sym = resolved
                                    ? ASRUtils::symbol_get_past_external(resolved) : nullptr;
                            }
                            if (orig_sym) {
                                local_sym = ASRUtils::import_symbol(al, orig_sym,
                                    current_scope, dflt_access, "1_");
                            }
                        }
                        if (local_sym != nullptr && local_sym != var->m_type_declaration) {
                            var->m_type_declaration = local_sym;
                        }
                    }
                }
            }
        }
        Vec<ASR::expr_t*> new_func_args;
        new_func_args.reserve(al, proc_interface->n_args);
        for (size_t i=0;i<proc_interface->n_args;i++) {
            new_func_args.push_back(al, exprstmt_duplicator.duplicate_expr(proc_interface->m_args[i]));
        }
        ASR::expr_t* new_func_return_var = exprstmt_duplicator.duplicate_expr(proc_interface->m_return_var);
        ASR::ttype_t* new_func_signature = exprstmt_duplicator.duplicate_ttype(proc_interface->m_function_signature);

        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Use)) continue;
            try {
                visit_decl_stmt(*x.m_items[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
            }
        }
        check_single_implicit_none(x);
        if (compiler_options.implicit_typing) {
            Location a_loc = x.base.base.loc;
            populate_implicit_dictionary(a_loc, implicit_dictionary);
            process_implicit_statements(x, implicit_dictionary);
        } else {
            for (size_t i=0; i<x.n_items; i++) {
                if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Implicit)) continue;
                if (!AST::is_a<AST::ImplicitNone_t>(*x.m_items[i])) {
                    diag.add(diag::Diagnostic(
                        "Implicit typing is not allowed, enable it by using --implicit-typing ",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {x.m_items[i]->base.loc})}));
                    throw SemanticAbort();
                }
            }
        }
        is_Function = true;
        bool old_in_Subroutine = in_Subroutine;
        in_Subroutine = true;
        for (size_t i=0; i<x.n_items; i++) {
            if (AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Statement)) {
                if (!AST::is_a<AST::Format_t>(*x.m_items[i]) &&
                        !AST::is_a<AST::Entry_t>(*x.m_items[i]) &&
                        !AST::is_a<AST::DataStmt_t>(*x.m_items[i])) {
                    seen_executable_stmt_for_ignore_tkr = true;
                }
                continue;
            }
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            if (!AST::is_a<AST::Require_t>(*x.m_items[i])) {
                try {
                    visit_decl_stmt(*x.m_items[i]);
                } catch (SemanticAbort &e) {
                    if ( !compiler_options.continue_compilation ) throw e;
                }
            }
        }
        in_Subroutine = old_in_Subroutine;
        is_Function = false;
        validate_pending_contiguous();
        process_ignore_tkr_directives(
            ASRUtils::get_FunctionType(proc_interface)->m_abi, &new_func_args);
        report_untyped_attribute_symbols();
        // The internal procedures start from this procedure's implicit
        // typing rules (F2018 8.7 p4).
        if (compiler_options.implicit_typing) {
            implicit_stack.push_back(implicit_dictionary);
        }
        for (size_t i=0; i<x.n_contains; i++) {
            bool current_storage_save = default_storage_save;
            default_storage_save = false;
            std::map<std::string, ASR::ttype_t*> implicit_dictionary_copy = implicit_dictionary;
            SymbolTable *host_scope = current_scope;
            try {
                visit_program_unit(*x.m_contains[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
                // An abort in the declarations of a procedure leaves its scope
                // current.
                current_scope = host_scope;
            }
            implicit_dictionary = implicit_dictionary_copy;
            default_storage_save = current_storage_save;
        }
        if (compiler_options.implicit_typing) {
            implicit_stack.pop_back();
        }

        handle_save();
        tmp = ASR::make_Function_t(al, x.base.base.loc, current_scope,
                                   proc_interface->m_name,
                                   new_func_signature,
                                   nullptr, 0,
                                   new_func_args.p,
                                   new_func_args.size(),
                                   nullptr, 0,
                                   new_func_return_var,
                                   proc_interface->m_access,
                                   proc_interface->m_deterministic,
                                   proc_interface->m_side_effect_free,
                                   nullptr, nullptr, nullptr,
                                   // A `module procedure` body is written by
                                   // the user; its name location comes from
                                   // the interface declaration.
                                   proc_interface->m_start_name,
                                   proc_interface->m_end_name);
        ASR::Function_t* new_func = ASR::down_cast<ASR::Function_t>(ASR::down_cast<ASR::symbol_t>(tmp));
        ASR::FunctionType_t* func_type = ASR::down_cast<ASR::FunctionType_t>(new_func->m_function_signature);
        ASR::FunctionType_t* iface_type = ASRUtils::get_FunctionType(proc_interface);
        if (iface_type != nullptr &&
            (iface_type->m_abi == ASR::abiType::BindC ||
             iface_type->m_abi == ASR::abiType::BindJS ||
             iface_type->m_abi == ASR::abiType::BindPython)) {
            func_type->m_abi = iface_type->m_abi;
        } else {
            func_type->m_abi = ASR::abiType::Source;
        }
        func_type->m_deftype = ASR::deftypeType::Implementation;
        parent_scope->add_or_overwrite_symbol(to_lower(x.m_name), ASR::down_cast<ASR::symbol_t>(tmp));
        current_scope = parent_scope;
        if (compiler_options.implicit_typing) {
            implicit_mapping[get_hash(tmp)] = implicit_dictionary;
            implicit_dictionary.clear();
        }
    }

    // The part of `item`, in the specification part of a templated
    // subprogram whose deferred arguments are `temp_args`, that declares
    // deferred constants or procedures (`deferred == true`), or the part that
    // declares anything else (`deferred == false`); nullptr if that part is empty.
    // Deferred constants and procedures belong to the Template of the subprogram,
    // like a `deferred type` statement, because instantiation only substitutes
    // the deferred arguments it finds there; everything else belongs to the
    // subprogram itself. An ordinary interface block is accepted for a
    // deferred argument too, as it is in a template
    // construct: its interface bodies named by a deferred argument declare
    // deferred procedures, and its other items (e.g. external procedures)
    // stay in the subprogram, so a block that mixes both is split.
    // An interface body named as the interface-name of a
    // `deferred procedure(...)` statement (`deferred_ifaces`) belongs to the
    // Template as well, so that the statement, visited there, sees it.
    static AST::decl_stmt_t *deferred_argument_part(Allocator &al,
            AST::decl_stmt_t *item, char **temp_args, size_t n_temp_args,
            const std::set<std::string> &deferred_ifaces, bool deferred) {
        if (AST::is_a<AST::Declaration_t>(*item)
                && is_deferred_const_decl(
                    *AST::down_cast<AST::Declaration_t>(item))) {
            return deferred ? item : nullptr;
        }
        if (AST::is_a<AST::DeferredProcedure_t>(*item)) {
            return deferred ? item : nullptr;
        }
        if (!AST::is_a<AST::Interface_t>(*item)) {
            return deferred ? nullptr : item;
        }
        AST::Interface_t &iface = *AST::down_cast<AST::Interface_t>(item);
        if (AST::is_a<AST::DeferredInterfaceHeader_t>(*iface.m_header)) {
            return deferred ? item : nullptr;
        }
        bool is_abstract = AST::is_a<AST::AbstractInterfaceHeader_t>(
            *iface.m_header);
        if (!is_abstract && !AST::is_a<AST::InterfaceHeader_t>(*iface.m_header)) {
            return deferred ? nullptr : item;
        }
        Vec<AST::interface_item_t*> selected;
        selected.reserve(al, iface.n_items);
        for (size_t i = 0; i < iface.n_items; i++) {
            bool is_deferred = false;
            if (AST::is_a<AST::InterfaceProc_t>(*iface.m_items[i])) {
                AST::program_unit_t *proc = AST::down_cast<AST::InterfaceProc_t>(
                    iface.m_items[i])->m_proc;
                char *name = nullptr;
                if (AST::is_a<AST::Subroutine_t>(*proc)) {
                    name = AST::down_cast<AST::Subroutine_t>(proc)->m_name;
                } else if (AST::is_a<AST::Function_t>(*proc)) {
                    name = AST::down_cast<AST::Function_t>(proc)->m_name;
                }
                for (size_t j = 0; name && !is_abstract && j < n_temp_args;
                        j++) {
                    if (to_lower(name) == to_lower(temp_args[j])) {
                        is_deferred = true;
                        break;
                    }
                }
                if (name && deferred_ifaces.count(to_lower(name)) > 0) {
                    is_deferred = true;
                }
            }
            if (is_deferred == deferred) selected.push_back(al, iface.m_items[i]);
        }
        if (selected.size() == 0) return nullptr;
        if (selected.size() == iface.n_items) return item;
        return AST::down_cast<AST::decl_stmt_t>(AST::make_Interface_t(al,
            iface.base.base.loc, iface.m_header, iface.m_trivia,
            selected.p, selected.size()));
    }

    // The interface-names of the `deferred procedure(...)` statements in
    // `items`.
    static std::set<std::string> deferred_procedure_interfaces(
            AST::decl_stmt_t **items, size_t n_items) {
        std::set<std::string> names;
        for (size_t i = 0; i < n_items; i++) {
            if (AST::is_a<AST::DeferredProcedure_t>(*items[i])) {
                names.insert(to_lower(AST::down_cast<AST::DeferredProcedure_t>(
                    items[i])->m_interface_name));
            }
        }
        return names;
    }

    static std::string deferred_const_spelling_msg(const std::string &name) {
        return "'" + name + "' is a deferred argument of the template, so a"
            " type declaration of it declares a deferred constant, which is"
            " spelled `deferred <type>, parameter :: " + name + "`";
    }

    // The entity `name` of a type declaration (not a procedure declaration)
    // in `items`, or nullptr if there is none.
    static const AST::var_sym_t *find_type_declaration(
            AST::decl_stmt_t **items, size_t n_items, const std::string &name) {
        for (size_t i = 0; i < n_items; i++) {
            if (!AST::is_a<AST::Declaration_t>(*items[i])) continue;
            const AST::Declaration_t &decl =
                *AST::down_cast<AST::Declaration_t>(items[i]);
            if (decl.m_vartype == nullptr) continue;
            if (AST::is_a<AST::AttrType_t>(*decl.m_vartype)
                    && AST::down_cast<AST::AttrType_t>(decl.m_vartype)->m_type
                        == AST::decl_typeType::TypeProcedure) continue;
            for (size_t j = 0; j < decl.n_syms; j++) {
                if (decl.m_syms[j].m_name
                        && to_lower(decl.m_syms[j].m_name) == name) {
                    return &decl.m_syms[j];
                }
            }
        }
        return nullptr;
    }

    void check_templated_subprogram_args(SymbolTable *scope,
            const std::vector<std::string> &args, AST::decl_stmt_t **items,
            size_t n_items, const std::string &kind, const Location &loc) {
        // Deferred declarations belong to the Template, not to the child
        // procedure or a host scope.
        bool undeclared = false;
        for (const std::string &arg: args) {
            if (scope->get_symbol(arg)) continue;
            undeclared = true;
            // A type declaration such as `integer :: n` or
            // `integer, parameter :: n = 7` declared an ordinary local of the
            // subprogram, which keeps its uses in the body resolved, so this
            // is the only error reported for it.
            if (const AST::var_sym_t *sym = find_type_declaration(items,
                    n_items, arg)) {
                diag.add(diag::Diagnostic(deferred_const_spelling_msg(arg),
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {sym->loc})}));
            } else {
                diag.add(diag::Diagnostic(
                    "template argument '" + arg + "' has not been declared in "
                    "templated " + kind + " specification",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {loc})}));
            }
        }
        if (undeclared) throw SemanticAbort();
    }

    void visit_Subroutine(const AST::Subroutine_t &x) {
        IgnoreTkrScope ignore_tkr_scope(*this, true);
        // Restored on exit: a subroutine nested in a template (e.g. a deferred
        // interface body) must not end the enclosing template's context.
        bool is_template_copy = is_template;
        in_Subroutine = true;
        SetChar current_function_dependencies_copy = current_function_dependencies;
        current_function_dependencies.clear(al);
        simd_variables.clear();
        ASR::accessType s_access = dflt_access;
        ASR::deftypeType deftype = ASR::deftypeType::Implementation;
        std::string sym_name = to_lower(x.m_name);

        SymbolTable *grandparent_scope = current_scope;
        ScopingUnitScope scoping_unit_scope(*this, ScopingUnitKind::Other);
        PendingAttributeScope pending_attribute_scope(*this, x.m_items, x.n_items);
        ImplicitNoneScope implicit_none_scope(*this, x.m_items, x.n_items);
        SymbolTable *parent_scope = current_scope;
        current_scope = al.make_new<SymbolTable>(parent_scope);
        ClassProcedureScope class_procedure_scope(*this);
        GenericClassProcedureScope generic_class_procedure_scope(*this);
        // The braces of a templated subprogram hold its deferred arguments;
        // an ordinary subprogram has none, and must not inherit the list of a
        // host template (C1613).
        std::vector<std::string> subroutine_temp_args;
        for (size_t i=0; i<x.n_temp_args; i++) {
            subroutine_temp_args.push_back(to_lower(x.m_temp_args[i]));
        }
        DeferredArgScope deferred_arg_scope(*this, sym_name, subroutine_temp_args,
            x.n_temp_args > 0);
        TemplateDefinitionScope template_definition_scope(*this, x.n_temp_args > 0);

        // Handle templated subroutines
        std::vector<std::string> saved_explicit_intrinsic_procedures = explicit_intrinsic_procedures;
        explicit_intrinsic_procedures.clear();
        // Save the externals accumulated by the enclosing scope so they are
        // restored (not discarded) once this subroutine has been processed.
        // A contained subroutine must not wipe the host scope's external
        // procedures; otherwise a later reference in the host (e.g. a typed
        // external function call in a program that also has a CONTAINS section)
        // would wrongly be seen as having no interface.
        std::vector<std::string> saved_external_procedures = external_procedures;
        std::set<std::string> deferred_ifaces = deferred_procedure_interfaces(
            x.m_items, x.n_items);
        if (x.n_temp_args > 0) {
            is_template = true;

            SetChar temp_args;
            temp_args.reserve(al, x.n_temp_args);
            for (size_t i=0; i < x.n_temp_args; i++) {
                current_procedure_args.push_back(to_lower(x.m_temp_args[i]));
                temp_args.push_back(al, s2c(al, to_lower(x.m_temp_args[i])));
            }

            Vec<ASR::require_instantiation_t*> reqs;
            reqs.reserve(al, x.n_items);
            for (size_t i=0; i<x.n_items; i++) {
                if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
                if (AST::is_a<AST::Require_t>(*x.m_items[i])) {
                    AST::Require_t *r = AST::down_cast<AST::Require_t>(x.m_items[i]);
                    for (size_t i=0; i<r->n_reqs; i++) {
                        visit_unit_require(*r->m_reqs[i]);
                        reqs.push_back(al, ASR::down_cast<ASR::require_instantiation_t>(tmp));
                        tmp = nullptr;
                    }
                }

                if (AST::is_a<AST::DerivedType_t>(*x.m_items[i])) {
                    AST::DerivedType_t *dt = AST::down_cast<AST::DerivedType_t>(x.m_items[i]);
                    if (std::find(current_procedure_args.begin(),
                                  current_procedure_args.end(),
                                  to_lower(dt->m_name)) != current_procedure_args.end()) {
                        visit_decl_stmt(*x.m_items[i]);
                    }
                }

                // Deferred constants and procedures belong to the Template,
                // exactly like a `deferred type` statement.
                if (AST::decl_stmt_t *deferred_part = deferred_argument_part(
                        al, x.m_items[i], x.m_temp_args, x.n_temp_args,
                        deferred_ifaces, true)) {
                    visit_decl_stmt(*deferred_part);
                }
            }

            ASR::asr_t *temp = ASR::make_Template_t(al, x.base.base.loc,
                current_scope, s2c(al, sym_name), temp_args.p, temp_args.size(), reqs.p, reqs.size());

            parent_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(temp));
            parent_scope = current_scope;
            current_scope = al.make_new<SymbolTable>(parent_scope);
            current_procedure_args.clear();
        }

        record_procedure_references(current_scope, x.m_items, x.n_items);
        ContainedProcedureScope contained_procedures(*this, x.m_contains, x.n_contains);
        EntryArgsScope entry_args(*this, x.m_items, x.n_items);
        DummyNamesScope dummy_names_scope_guard(*this, x);
        bool subroutine_has_alternate_returns = false;
        for (size_t i=0; i<x.n_args; i++) {
            char *arg=x.m_args[i].m_arg;
            if (arg) {
                current_procedure_args.push_back(to_lower(arg));
            } else {
                subroutine_has_alternate_returns = true;
            }
        }
        if (subroutine_has_alternate_returns) {
            current_procedure_args.push_back("__lfortran_alt_ret");
        }
        std::string current_procedure_result_copy = current_procedure_result;
        SymbolTable *current_procedure_result_scope_copy = current_procedure_result_scope;
        current_procedure_result.clear();
        current_procedure_result_scope = nullptr;
        // Restored on exit: the enclosing procedure (the host of an internal
        // procedure or of an interface body) keeps its own ABI.
        ASR::abiType current_procedure_abi_type_copy = current_procedure_abi_type;
        current_procedure_abi_type = ASR::abiType::Source;
        char *bindc_name=nullptr;
        extract_bind(x, current_procedure_abi_type, bindc_name, diag, *this);

        // iterate over declarations and check if global save is present
        bool is_global_save_enabled_copy = is_global_save_enabled;
        std::multiset<std::string> explicit_save_symbols_copy = explicit_save_symbols;
        check_if_global_save_is_enabled( x );
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Use)) continue;
            try {
                visit_decl_stmt(*x.m_items[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
            }
        }
        check_single_implicit_none(x);
        if (compiler_options.implicit_typing) {
            Location a_loc = x.base.base.loc;
            populate_implicit_dictionary(a_loc, implicit_dictionary);
            process_implicit_statements(x, implicit_dictionary);
        } else {
            for (size_t i=0; i<x.n_items; i++) {
                if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Implicit)) continue;
                if (!AST::is_a<AST::ImplicitNone_t>(*x.m_items[i])) {
                    diag.add(diag::Diagnostic(
                        "Implicit typing is not allowed, enable it by using --implicit-typing ",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {x.m_items[i]->base.loc})}));
                    throw SemanticAbort();
                }
            }
        }
        Vec<size_t> procedure_decl_indices; procedure_decl_indices.reserve(al, 0);
        Vec<AST::decl_stmt_t*> later_interface_decls; later_interface_decls.reserve(al, 0);
        // The COMMON statements below are visited only after the other
        // declarations, so what they place in a common block is collected
        // here, while an array bound or a character length of this
        // specification part may still name one of those objects.
        CommonBlockObjectsScope common_block_objects(*this, x.m_items, x.n_items);
        for (size_t i=0; i<x.n_items; i++) {
            if (AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Statement)) {
                if (!AST::is_a<AST::Format_t>(*x.m_items[i]) &&
                        !AST::is_a<AST::Entry_t>(*x.m_items[i]) &&
                        !AST::is_a<AST::DataStmt_t>(*x.m_items[i])) {
                    seen_executable_stmt_for_ignore_tkr = true;
                }
                continue;
            }
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            if (is_equivalence_declaration(x.m_items[i])) continue;
            if (is_common_declaration(x.m_items[i])) continue;
            // The deferred constants and procedures belong to the Template,
            // where they were declared above; declaring them here as well would
            // shadow them with a symbol that instantiation never substitutes.
            AST::decl_stmt_t *item = x.m_items[i];
            if (x.n_temp_args > 0) {
                item = deferred_argument_part(al, item, x.m_temp_args,
                    x.n_temp_args, deferred_ifaces, false);
                if (!item) continue;
            }
            is_Function = true;
            if(x.m_items[i]->type == AST::decl_stmtType::Declaration) {
                AST::Declaration_t decl = (const AST::Declaration_t &)*x.m_items[i];
                if(decl.m_vartype) {
                    AST::AttrType_t* type = nullptr;
                    if (AST::is_a<AST::AttrType_t>(*decl.m_vartype)) {
                        type = AST::down_cast<AST::AttrType_t>(decl.m_vartype);
                    } else if  (AST::is_a<AST::AttrTypeList_t>(*decl.m_vartype)){
                        type = AST::down_cast<AST::AttrType_t>(
                                AST::down_cast<AST::decl_attribute_t>(
                                    AST::make_AttrType_t(
                                    al, decl.m_vartype->base.loc, 
                                    AST::decl_typeType::TypeType,
                                    nullptr, 0, decl.m_vartype, 
                                    nullptr, AST::symbolType::None)));
                        
                    } 

                    LCOMPILERS_ASSERT(type);

                    if(type && type->m_type == AST::decl_typeType::TypeProcedure &&
                           type->m_name && to_lower(type->m_name) == sym_name) {
                        check_self_dependent_interface(decl, sym_name);
                        procedure_decl_indices.push_back(al, i);
                        continue;
                    }
                }
            }
            if (has_interface_declared_later(x.m_items, i, x.n_items,
                    &contained_procedures)) {
                later_interface_decls.push_back(al, item);
                is_Function = false;
                continue;
            }
            if (!AST::is_a<AST::Require_t>(*x.m_items[i])) {
                try {
                    visit_decl_stmt(*item);
                } catch (SemanticAbort &e) {
                    if ( !compiler_options.continue_compilation ) throw e;
                }
            }
            is_Function = false;
        }
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            if (!is_common_declaration(x.m_items[i])) continue;
            is_Function = true;
            try {
                visit_decl_stmt(*x.m_items[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
            }
            is_Function = false;
        }
        complete_common_blocks(x.m_items, x.n_items);
        report_untyped_attribute_symbols();
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            if (!is_equivalence_declaration(x.m_items[i])) continue;
            is_Function = true;
            try {
                visit_decl_stmt(*x.m_items[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
            }
            is_Function = false;
        }
        process_simd_variables();
        // The internal procedures start from this procedure's implicit
        // typing rules (F2018 8.7 p4).
        if (compiler_options.implicit_typing) {
            implicit_stack.push_back(implicit_dictionary);
        }
        for (size_t i=0; i<x.n_contains; i++) {
            bool current_storage_save = default_storage_save;
            default_storage_save = false;
            std::map<std::string, ASR::ttype_t*> implicit_dictionary_copy = implicit_dictionary;
            std::vector<std::string> current_procedure_args_copy = current_procedure_args;
            current_procedure_args.clear();
            SymbolTable *host_scope = current_scope;
            try {
                visit_program_unit(*x.m_contains[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
                // An abort in the declarations of a procedure leaves its scope
                // current.
                current_scope = host_scope;
            }
            implicit_dictionary = implicit_dictionary_copy;
            current_procedure_args = current_procedure_args_copy;
            default_storage_save = current_storage_save;
        }
        if (compiler_options.implicit_typing) {
            implicit_stack.pop_back();
        }
        visit_later_interface_decls(later_interface_decls);
        Vec<ASR::expr_t*> args;
        args.reserve(al, x.n_args);
        bool has_alternate_returns = false;
        for (size_t i=0; i<x.n_args; i++) {
            char *arg=x.m_args[i].m_arg;
            if (!arg) {
                has_alternate_returns = true;
                continue;
            }
            std::string arg_s = to_lower(arg);
            if (current_scope->get_symbol(arg_s) == nullptr) {
                if (!declare_undeclared_dummy_arg(arg_s, x.base.base.loc,
                        current_scope->counter, true)) {
                    continue;
                }
            }
            ASR::symbol_t *var = current_scope->get_symbol(arg_s);
            if (current_procedure_abi_type == ASR::abiType::BindC && ASR::is_a<ASR::Variable_t>(*var)) {
                ASR::Variable_t *var_sym = ASR::down_cast<ASR::Variable_t>(var);
                if (var_sym->m_value_attr && var_sym->m_presence == ASR::presenceType::Optional) {
                    diag.add(diag::Diagnostic(
                        "Variable `" + arg_s + "` cannot have both the OPTIONAL and VALUE attribute"
                        " because procedure `" + std::string(x.m_name) + "` is BIND(C)",
                        diag::Level::Error, diag::Stage::Semantic, {diag::Label("", {x.m_args[i].loc})}));
                    if (!compiler_options.continue_compilation){
                        throw SemanticAbort();
                    }
                }
            }
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc,
                var)));
        }
        validate_pending_contiguous();
        process_ignore_tkr_directives(current_procedure_abi_type);
        if (has_alternate_returns) {
            if (current_scope->get_symbol("__lfortran_alt_ret") == nullptr) {
                ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc, compiler_options.po.default_integer_kind));
                ASR::symbol_t* alt_ret_sym = ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(al,
                    x.base.base.loc, current_scope, s2c(al, "__lfortran_alt_ret"), nullptr, 0,
                    ASR::intentType::Out, nullptr, nullptr, ASR::storage_typeType::Default,
                    int_type, nullptr, ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required,
                    false));
                current_scope->add_symbol("__lfortran_alt_ret", alt_ret_sym);
            }
            ASR::symbol_t *alt_var = current_scope->get_symbol("__lfortran_alt_ret");
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc, alt_var)));
        }
        if (assgnd_access.count(sym_name)) {
            s_access = assgnd_access[sym_name];
        }
        if (is_interface){
            deftype = ASR::deftypeType::Interface;
        }
        bool is_pure = false, is_module = false, is_elemental = false;
        bool is_impure = false;
        for( size_t i = 0; i < x.n_attributes; i++ ) {
            switch( x.m_attributes[i]->type ) {
                case AST::decl_attributeType::SimpleAttribute: {
                    AST::SimpleAttribute_t* simple_attr = AST::down_cast<AST::SimpleAttribute_t>(x.m_attributes[i]);
                    if( simple_attr->m_attr == AST::simple_attributeType::AttrPure ) {
                        is_pure = true;
                    } else if( simple_attr->m_attr == AST::simple_attributeType::AttrImpure ) {
                        is_impure = true;
                    } else if( simple_attr->m_attr == AST::simple_attributeType::AttrModule ) {
                        is_module = true;
                    } else if( simple_attr->m_attr == AST::simple_attributeType::AttrElemental ) {
                        is_elemental = true;
                    }
                    break;
                }
                default: {
                    // Continue with the original behaviour
                    // of not processing unrequired attributes
                    break;
                }
            }
        }
        // F2018 15.8.1: an elemental procedure without the IMPURE prefix is
        // pure.
        if( is_elemental && !is_impure ) {
            is_pure = true;
        }

        if (is_interface) {
            replace_untyped_external_dummy(parent_scope, sym_name,
                saved_external_procedures);
        }
        bool update_gp = false;
        int gp_index_to_be_updated = -1;
        ASR::symbol_t* f1_ = nullptr;
        if (parent_scope->get_symbol(sym_name) != nullptr
                && !is_forward_instantiation_procedure(parent_scope->get_symbol(sym_name))) {
            f1_ = parent_scope->get_symbol(sym_name);
            ASR::symbol_t *f1 = ASRUtils::symbol_get_past_external(f1_);
            if (ASR::is_a<ASR::Function_t>(*f1)) {
                ASR::Function_t* f2 = ASR::down_cast<ASR::Function_t>(f1);
                if (ASRUtils::get_FunctionType(f2)->m_abi == ASR::abiType::ExternalUndefined ||
                    ASRUtils::get_FunctionType(f2)->m_deftype == ASR::deftypeType::Interface) {
                    bool is_placeholder = (f2->n_args == 0 && f2->m_return_var == nullptr);
                    bool was_module_procedure = ASRUtils::get_FunctionType(f2)->m_module;

                    if (!is_placeholder && !was_module_procedure && !in_submodule && deftype != ASR::deftypeType::Interface) {
                        std::vector<Location> locs = {f1->base.loc};
                        std::vector<diag::Label> labels;
                        labels.push_back(diag::Label("", {x.base.base.loc}));
                        labels.push_back(diag::Label("is already defined here", locs, false));
                        diag.add(diag::Diagnostic(
                            "Procedure '" + sym_name + "' is already defined as an interface body",
                            diag::Level::Error, diag::Stage::Semantic, labels));
                        in_Subroutine = false;
                        throw SemanticAbort();
                    }
                    // Previous declaration will be shadowed
                    if (!consume_submodule_host_symbol(parent_scope, sym_name)) {
                        parent_scope->erase_symbol(sym_name);
                    }
                } else if (consume_submodule_host_symbol(parent_scope, sym_name)) {
                    // Per F2018 19.5.1.4, a local procedure in a submodule
                    // shadows a host-associated procedure from its parent.
                } else {
                    diag.add(diag::Diagnostic(
                        "Subroutine already defined " + sym_name,
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {x.base.base.loc})}));
                    throw SemanticAbort();
                }
            } else if( ASR::is_a<ASR::GenericProcedure_t>(*f1) ) {
                ASR::GenericProcedure_t* gp = ASR::down_cast<ASR::GenericProcedure_t>(f1);
                if( sym_name == gp->m_name ) {
                    sym_name = sym_name + "~genericprocedure";
                }

                if( !ASR::is_a<ASR::GenericProcedure_t>(*f1_) ) {
                    update_gp = true;
                    Vec<ASR::symbol_t*> gp_procs;
                    gp_procs.from_pointer_n_copy(al, gp->m_procs, gp->n_procs);
                    f1_ = ASR::down_cast<ASR::symbol_t>(ASR::make_GenericProcedure_t(al, f1->base.loc,
                        parent_scope, gp->m_name, gp_procs.p, gp_procs.size(), gp->m_access));
                    parent_scope->overwrite_symbol(gp->m_name, f1_);
                }

                for( size_t igp = 0; igp < gp->n_procs; igp++ ) {
                    if( std::string(ASRUtils::symbol_name(gp->m_procs[igp])) == sym_name ) {
                        gp_index_to_be_updated = static_cast<int>(igp);
                        break;
                    }
                }

                // Any import from parent module will be shadowed
                if (!in_submodule) {
                    parent_scope->erase_symbol(sym_name);
                }
            } else if (compiler_options.implicit_typing && ASR::is_a<ASR::Variable_t>(*f1)) {
                // function previously added as variable due to implicit typing
                parent_scope->erase_symbol(sym_name);
            } else if (consume_submodule_host_symbol(parent_scope, sym_name)) {
                // Per F2018 19.5.1.4, a local procedure in a submodule
                // shadows a host-associated entity from its parent.
            } else {
                diag.add(diag::Diagnostic(
                    "Subroutine already defined " + sym_name,
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {x.base.base.loc})}));
                throw SemanticAbort();
            }
        }
        if ( interface_name == sym_name || is_pending_generic_procedure(sym_name, parent_scope, false) ||
             shares_generic_name(sym_name, parent_scope) ) {
            sym_name = sym_name + "~genericprocedure";
        }

        // Check for function/subroutine attribute conflict
        ASR::symbol_t* existing_sym = parent_scope->get_symbol(sym_name);
        if (existing_sym != nullptr && !is_forward_instantiation_procedure(existing_sym)) {
            ASR::symbol_t* existing_past_ext = ASRUtils::symbol_get_past_external(existing_sym);
            if (ASR::is_a<ASR::Function_t>(*existing_past_ext)) {
                ASR::Function_t* existing_func = ASR::down_cast<ASR::Function_t>(existing_past_ext);
                if (existing_func->m_return_var != nullptr) {
                    std::string original_name = to_lower(std::string(x.m_name));
                    diag.add(diag::Diagnostic(
                        "`function` attribute of '" + original_name +
                        "' conflicts with `subroutine` attribute",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("declared as subroutine here", {x.base.base.loc}),
                            diag::Label("previously declared as function here",
                                        {existing_past_ext->base.loc}, false)
                        }));
                    if (!compiler_options.continue_compilation) {
                        in_Subroutine = false;
                        throw SemanticAbort();
                    }
                    // In continue mode, keep going after recording the diagnostic.
                    parent_scope->erase_symbol(sym_name);
                }
            }
        }

        SetChar func_deps;
        func_deps.reserve(al, current_function_dependencies.size());
        for( auto& itr: current_function_dependencies ) {
            func_deps.push_back(al, s2c(al, itr));
        }
        bool init_deterministic = (deftype == ASR::deftypeType::Implementation);
        bool init_side_effect_free = (deftype == ASR::deftypeType::Implementation)
                                     || is_pure || is_elemental;
        tmp = ASRUtils::make_Function_t_util(
            al, x.base.base.loc,
            /* a_symtab */ current_scope,
            /* a_name */ s2c(al, to_lower(sym_name)),
            func_deps.p, func_deps.size(),
            /* a_args */ args.p,
            /* n_args */ args.size(),
            /* a_body */ nullptr,
            /* n_body */ 0,
            nullptr,
            current_procedure_abi_type,
            s_access, deftype, bindc_name,
            is_elemental, is_pure, is_module, false, false,
            nullptr, 0,
            is_requirement, init_deterministic, init_side_effect_free,
            /* m_c_header */ nullptr,
            // The name locations are metadata for tooling and diagnostics.
            // Only the modes that keep array-by-data descriptor originals
            // (`--separate-compilation`, and each interactive cell) need
            // them to tell user-written procedures from generated helpers;
            // leaving them unset elsewhere keeps ordinary output unchanged.
            /* m_start_name */ (compiler_options.interactive
                || compiler_options.separate_compilation) && x.m_start_name
                ? x.m_start_name : nullptr,
            /* m_end_name */ (compiler_options.interactive
                || compiler_options.separate_compilation) && x.m_end_name
                ? x.m_end_name : nullptr);
        PureChecks::check_declaration(
            *ASR::down_cast<ASR::Function_t>(ASR::down_cast<ASR::symbol_t>(tmp)),
            to_lower(x.m_name), diag, compiler_options);
        ElementalChecks::check_procedure(
            *ASR::down_cast<ASR::Function_t>(ASR::down_cast<ASR::symbol_t>(tmp)),
            to_lower(x.m_name), diag, compiler_options);
        tmp = complete_instantiation_procedure(tmp, parent_scope, x.base);
        handle_save();
        resolve_omp_threadprivate_vars(x.m_items, x.n_items);
        parent_scope->add_or_overwrite_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(tmp));

        // Self referencing procedure declarations
        for (size_t i : procedure_decl_indices) {
            try {
                visit_decl_stmt(*x.m_items[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
            }
        }
        if( update_gp ) {
            LCOMPILERS_ASSERT(gp_index_to_be_updated >= 0);
            ASR::GenericProcedure_t* f1_gp = ASR::down_cast<ASR::GenericProcedure_t>(f1_);
            f1_gp->m_procs[gp_index_to_be_updated] = ASR::down_cast<ASR::symbol_t>(tmp);
        }
        // populate the external_procedures_mapping
        uint64_t hash = get_hash(tmp);
        external_procedures_mapping[hash] = external_procedures;
        external_procedures = saved_external_procedures;
        explicit_intrinsic_procedures_mapping[hash] = explicit_intrinsic_procedures;
        explicit_intrinsic_procedures = saved_explicit_intrinsic_procedures;
        if (subroutine_contains_entry_function(sym_name, x.m_items, x.n_items)) {
            /*
                This subroutine contains an entry function, create
                template function for each entry and a master function
            */
            for (auto &entry_function: entry_functions[sym_name]) {
                create_template_entry_function(x.base.base.loc, entry_function.first, entry_function_args[entry_function.first]);
            }
            std::vector<AST::arg_t> master_args = perform_argument_mapping(x, sym_name);

            create_template_entry_function(x.base.base.loc, sym_name+"_main__lcompilers", master_args, true);
            remove_unused_assumed_length_locals(current_scope);
            clear_non_dummy_ignore_tkr(current_scope);
        }
        entry_function_args.clear();
        try {
            add_class_procedures();
            set_aside_procedure_generic_class_procedures();
            // An external procedure is a program unit.
            if (grandparent_scope->parent == nullptr) {
                add_procedure_generic_class_procedures();
            }
        } catch (SemanticAbort &e) {
            if ( !compiler_options.continue_compilation ) throw e;
        }
        if (x.n_temp_args > 0) {
            current_scope = grandparent_scope;
        } else {
            current_scope = parent_scope;
        }
        /* FIXME: This can become incorrect/get cleared prematurely, perhaps
           in nested functions, and also in callback.f90 test, but it may not
           matter since we would have already checked the intent */
        current_procedure_args.clear();
        current_procedure_result = current_procedure_result_copy;
        current_procedure_result_scope = current_procedure_result_scope_copy;
        current_procedure_abi_type = current_procedure_abi_type_copy;

        // print_implicit_dictionary(implicit_dictionary);
        // get hash of the function and add it to the implicit_mapping
        if (compiler_options.implicit_typing) {
            uint64_t hash = get_hash(tmp);

            implicit_mapping[hash] = implicit_dictionary;

            implicit_dictionary.clear();
        }

        current_function_dependencies = current_function_dependencies_copy;
        in_Subroutine = false;
        is_template = is_template_copy;
        is_global_save_enabled = is_global_save_enabled_copy;
        explicit_save_symbols = explicit_save_symbols_copy;
        // A templated subroutine is complete; `parent_scope` is the Template
        // built for it. Checked last, once the enclosing context has been
        // restored, so that an abort here leaves the visitor in the same state
        // as a clean return.
        if (x.n_temp_args > 0) {
            check_templated_subprogram_args(parent_scope, subroutine_temp_args,
                x.m_items, x.n_items, "subroutine", x.base.base.loc);
            check_no_save_in_template(parent_scope);
        }
    }

    AST::AttrType_t* find_return_type(AST::decl_attribute_t** attributes,
            size_t n, const Location &loc, std::string &return_var_name, ASR::symbol_t* return_var_sym) {
        AST::AttrType_t* r = nullptr;
        bool found = false;
        bool are_all_attributes_simple = true;
        for (size_t i=0; i < n; i++) {
            if (!ASR::is_a<AST::SimpleAttribute_t>(*attributes[i])) {
                are_all_attributes_simple = false;
                break;
            }
        }
        if ((n == 0 || are_all_attributes_simple) && compiler_options.implicit_typing && !return_var_sym) {
            std::string first_letter = to_lower(std::string(1,return_var_name[0]));
            ASR::ttype_t* t = implicit_dictionary[first_letter];
            AST::decl_typeType ttype;
            if (t == nullptr) {
                diag.add(diag::Diagnostic(
                    "No implicit return type available for `" + return_var_name +"`",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {loc})}));
                throw SemanticAbort();
            }
            switch( t->type ) {
                case ASR::ttypeType::Integer: {
                    ttype = AST::decl_typeType::TypeInteger;
                    break;
                }
                case ASR::ttypeType::Real: {
                    ttype = AST::decl_typeType::TypeReal;
                    break;
                }
                case ASR::ttypeType::Complex: {
                    ttype = AST::decl_typeType::TypeComplex;
                    break;
                }
                case ASR::ttypeType::Logical: {
                    ttype = AST::decl_typeType::TypeLogical;
                    break;
                }
                case ASR::ttypeType::String: {
                    ttype = AST::decl_typeType::TypeCharacter;
                    break;
                }
                default: {
                    diag.add(diag::Diagnostic(
                        "Implicit return type not supported yet",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {loc})}));
                    throw SemanticAbort();
                }
            }
            // The kind of the implicit type, or the length of a character
            int64_t kind_or_len = ASRUtils::extract_kind_from_ttype_t(t);
            if (ASR::is_a<ASR::String_t>(*t)) {
                ASRUtils::extract_value(ASR::down_cast<ASR::String_t>(t)->m_len, kind_or_len);
            }
            AST::kind_item_t* kind = al.allocate<AST::kind_item_t>();
            kind->loc = loc;
            kind->m_id = nullptr;
            kind->m_value = AST::down_cast<AST::expr_t>(
                AST::make_Num_t(al, loc, kind_or_len, nullptr));
            kind->m_type = AST::kind_item_typeType::Value;
            AST::ast_t* r_ast = AST::make_AttrType_t(al, loc, ttype, kind, 1, nullptr, nullptr, AST::symbolType::None);
            AST::decl_attribute_t* r_attr = AST::down_cast<AST::decl_attribute_t>(r_ast);
            r = AST::down_cast<AST::AttrType_t>(r_attr);
        }
        for (size_t i=0; i<n; i++) {
            if (AST::is_a<AST::AttrType_t>(*attributes[i])) {
                if (found) {
                    diag.add(diag::Diagnostic(
                        "Return type declared twice",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {loc})}));
                    throw SemanticAbort();
                } else {
                    r = AST::down_cast<AST::AttrType_t>(attributes[i]);
                    found = true;
                }
            }
        }
        return r;
    }

    void visit_Function(const AST::Function_t &x) {
        IgnoreTkrScope ignore_tkr_scope(*this, true);
        // Restored on exit, as in visit_Subroutine, so that a templated
        // function does not leave the template context set for the program
        // units that follow it.
        bool is_template_copy = is_template;
        in_Subroutine = true;
        SetChar current_function_dependencies_copy = current_function_dependencies;
        current_function_dependencies.clear(al);
        simd_variables.clear();
        // Extract local (including dummy) variables first
        current_symbol = (int64_t) ASR::symbolType::Function;
        ASR::accessType s_access = dflt_access;
        ASR::deftypeType deftype = ASR::deftypeType::Implementation;
        std::string sym_name = to_lower(x.m_name);

        SymbolTable *grandparent_scope = current_scope;
        ScopingUnitScope scoping_unit_scope(*this, ScopingUnitKind::Other);
        PendingAttributeScope pending_attribute_scope(*this, x.m_items, x.n_items);
        ImplicitNoneScope implicit_none_scope(*this, x.m_items, x.n_items);
        SymbolTable *parent_scope = current_scope;
        current_scope = al.make_new<SymbolTable>(parent_scope);
        ClassProcedureScope class_procedure_scope(*this);
        GenericClassProcedureScope generic_class_procedure_scope(*this);
        // The braces of a templated subprogram hold its deferred arguments;
        // an ordinary subprogram has none, and must not inherit the list of a
        // host template (C1613).
        std::vector<std::string> function_temp_args;
        for (size_t i=0; i<x.n_temp_args; i++) {
            function_temp_args.push_back(to_lower(x.m_temp_args[i]));
        }
        DeferredArgScope deferred_arg_scope(*this, sym_name, function_temp_args,
            x.n_temp_args > 0);
        TemplateDefinitionScope template_definition_scope(*this, x.n_temp_args > 0);

        // Handle templated functions
        std::vector<std::string> saved_explicit_intrinsic_procedures = explicit_intrinsic_procedures;
        explicit_intrinsic_procedures.clear();
        // Save the externals accumulated by the enclosing scope so they are
        // restored (not discarded) once this function has been processed.
        // Without this, a bare `external foo` declared inside this function
        // would leak into a sibling program unit processed afterwards and
        // wrongly mark a later same-named declaration there as an external
        // procedure (dropping its explicitly declared type). This mirrors the
        // handling in visit_Subroutine.
        std::vector<std::string> saved_external_procedures = external_procedures;
        OperatorProcedureScope operator_procedure_scope(*this, x.n_temp_args > 0);
        std::set<std::string> deferred_ifaces = deferred_procedure_interfaces(
            x.m_items, x.n_items);

        if (x.n_temp_args > 0) {
            is_template = true;

            SetChar temp_args;
            temp_args.reserve(al, x.n_temp_args);
            for (size_t i=0; i < x.n_temp_args; i++) {
                current_procedure_args.push_back(to_lower(x.m_temp_args[i]));
                temp_args.push_back(al, s2c(al, to_lower(x.m_temp_args[i])));
            }

            Vec<ASR::require_instantiation_t*> reqs;
            reqs.reserve(al, x.n_items);
            for (size_t i=0; i<x.n_items; i++) {
                if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
                if (AST::is_a<AST::Require_t>(*x.m_items[i])) {
                    AST::Require_t *r = AST::down_cast<AST::Require_t>(x.m_items[i]);
                    for (size_t i=0; i<r->n_reqs; i++) {
                        visit_unit_require(*r->m_reqs[i]);
                        reqs.push_back(al, ASR::down_cast<ASR::require_instantiation_t>(tmp));
                        tmp = nullptr;
                    }
                }
                if (AST::is_a<AST::DerivedType_t>(*x.m_items[i])) {
                    AST::DerivedType_t *dt = AST::down_cast<AST::DerivedType_t>(x.m_items[i]);
                    if (std::find(current_procedure_args.begin(),
                                  current_procedure_args.end(),
                                  to_lower(dt->m_name)) != current_procedure_args.end()) {
                        visit_decl_stmt(*x.m_items[i]);
                    }
                }

                // Deferred constants and procedures belong to the Template,
                // exactly like a `deferred type` statement.
                if (AST::decl_stmt_t *deferred_part = deferred_argument_part(
                        al, x.m_items[i], x.m_temp_args, x.n_temp_args,
                        deferred_ifaces, true)) {
                    visit_decl_stmt(*deferred_part);
                }
            }

            ASR::asr_t *temp = ASR::make_Template_t(al, x.base.base.loc,
                current_scope, s2c(al, sym_name), temp_args.p, temp_args.size(), reqs.p, reqs.size());
            parent_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(temp));
            parent_scope = current_scope;
            current_scope = al.make_new<SymbolTable>(parent_scope);
            current_procedure_args.clear();
        }

        record_procedure_references(current_scope, x.m_items, x.n_items);
        ContainedProcedureScope contained_procedures(*this, x.m_contains, x.n_contains);
        EntryArgsScope entry_args(*this, x.m_items, x.n_items);
        DummyNamesScope dummy_names_scope_guard(*this, x);
        for (size_t i=0; i<x.n_args; i++) {
            char *arg=x.m_args[i].m_arg;
            current_procedure_args.push_back(to_lower(arg));
        }
        std::string current_procedure_result_copy = current_procedure_result;
        SymbolTable *current_procedure_result_scope_copy = current_procedure_result_scope;
        current_procedure_result_scope = current_scope;
        if (x.m_return_var == nullptr) {
            current_procedure_result = sym_name;
        } else if (AST::is_a<AST::Name_t>(*x.m_return_var)) {
            current_procedure_result = to_lower(
                AST::down_cast<AST::Name_t>(x.m_return_var)->m_id);
        } else {
            current_procedure_result.clear();
        }

        // Determine the ABI (Source or BindC for now). Restored on exit: the
        // enclosing procedure (the host of an internal procedure or of an
        // interface body) keeps its own ABI.
        ASR::abiType current_procedure_abi_type_copy = current_procedure_abi_type;
        current_procedure_abi_type = ASR::abiType::Source;
        char *bindc_name=nullptr;
        extract_bind(x, current_procedure_abi_type, bindc_name, diag, *this);

        // iterate over declarations and check if global save is present
        bool is_global_save_enabled_copy = is_global_save_enabled;
        std::multiset<std::string> explicit_save_symbols_copy = explicit_save_symbols;
        check_if_global_save_is_enabled( x );
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Use)) continue;
            try {
                visit_decl_stmt(*x.m_items[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
            }
        }
        check_single_implicit_none(x);
        if (compiler_options.implicit_typing) {
            Location a_loc = x.base.base.loc;
            populate_implicit_dictionary(a_loc, implicit_dictionary);
            process_implicit_statements(x, implicit_dictionary);
        } else {
            for (size_t i=0; i<x.n_items; i++) {
                if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Implicit)) continue;
                if (!AST::is_a<AST::ImplicitNone_t>(*x.m_items[i])) {
                    diag.add(diag::Diagnostic(
                        "Implicit typing is not allowed, enable it by using --implicit-typing ",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {x.m_items[i]->base.loc})}));
                    throw SemanticAbort();
                }
            }
        }
        Vec<size_t> procedure_decl_indices; procedure_decl_indices.reserve(al, 0);
        Vec<AST::decl_stmt_t*> later_interface_decls; later_interface_decls.reserve(al, 0);
        // The COMMON statements below are visited only after the other
        // declarations, so what they place in a common block is collected
        // here, while an array bound or a character length of this
        // specification part may still name one of those objects.
        CommonBlockObjectsScope common_block_objects(*this, x.m_items, x.n_items);
        for (size_t i=0; i<x.n_items; i++) {
            if (AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Statement)) {
                if (!AST::is_a<AST::Format_t>(*x.m_items[i]) &&
                        !AST::is_a<AST::Entry_t>(*x.m_items[i]) &&
                        !AST::is_a<AST::DataStmt_t>(*x.m_items[i])) {
                    seen_executable_stmt_for_ignore_tkr = true;
                }
                continue;
            }
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            if (is_equivalence_declaration(x.m_items[i])) continue;
            if (is_common_declaration(x.m_items[i])) continue;
            // The deferred constants and procedures belong to the Template,
            // where they were declared above; declaring them here as well would
            // shadow them with a symbol that instantiation never substitutes.
            AST::decl_stmt_t *item = x.m_items[i];
            if (x.n_temp_args > 0) {
                item = deferred_argument_part(al, item, x.m_temp_args,
                    x.n_temp_args, deferred_ifaces, false);
                if (!item) continue;
            }
            is_Function = true;
            if(x.m_items[i]->type == AST::decl_stmtType::Declaration) {
                AST::Declaration_t decl = (const AST::Declaration_t &)*x.m_items[i];
                if(decl.m_vartype) {
                    AST::AttrType_t* type = nullptr;
                    if (AST::is_a<AST::AttrType_t>(*decl.m_vartype)) {
                        type = AST::down_cast<AST::AttrType_t>(decl.m_vartype);
                    } else if  (AST::is_a<AST::AttrTypeList_t>(*decl.m_vartype)){
                        type = AST::down_cast<AST::AttrType_t>(
                                AST::down_cast<AST::decl_attribute_t>(
                                    AST::make_AttrType_t(
                                    al, decl.m_vartype->base.loc, 
                                    AST::decl_typeType::TypeType,
                                    nullptr, 0, decl.m_vartype, 
                                    nullptr, AST::symbolType::None)));
                        
                    } 

                    LCOMPILERS_ASSERT(type);
                    if(type && type->m_type == AST::decl_typeType::TypeProcedure &&
                           type->m_name && to_lower(type->m_name) == sym_name) {
                        check_self_dependent_interface(decl, sym_name);
                        procedure_decl_indices.push_back(al, i);
                        continue;
                    }
                }
            }
            // The internal procedures are visited only after the dummy
            // arguments are complete, so here only a later interface body
            // can be waited for.
            if (has_interface_declared_later(x.m_items, i, x.n_items, nullptr)) {
                later_interface_decls.push_back(al, item);
                is_Function = false;
                continue;
            }
            if (!AST::is_a<AST::Require_t>(*x.m_items[i])) {
                try {
                    visit_decl_stmt(*item);
                } catch (SemanticAbort &e) {
                    if ( !compiler_options.continue_compilation ) throw e;
                }
            }
            is_Function = false;
        }
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            if (!is_common_declaration(x.m_items[i])) continue;
            is_Function = true;
            try {
                visit_decl_stmt(*x.m_items[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
            }
            is_Function = false;
        }
        complete_common_blocks(x.m_items, x.n_items);
        {
            // A DIMENSION statement may name the function result, whose type
            // comes from the function prefix and is applied to it below.
            std::string result_name = to_lower(x.m_name);
            if (x.m_return_var && AST::is_a<AST::Name_t>(*x.m_return_var)) {
                result_name = to_lower(
                    AST::down_cast<AST::Name_t>(x.m_return_var)->m_id);
            }
            bool prefix_typed = false;
            for (size_t i = 0; i < x.n_attributes; i++) {
                if (AST::is_a<AST::AttrType_t>(*x.m_attributes[i])) {
                    prefix_typed = true;
                }
            }
            ASR::symbol_t *pending_result = nullptr;
            auto it = symbols_having_only_attributes_without_type.find(result_name);
            if (prefix_typed && it != symbols_having_only_attributes_without_type.end()) {
                pending_result = it->second;
                symbols_having_only_attributes_without_type.erase(it);
            }
            report_untyped_attribute_symbols();
            if (pending_result) {
                symbols_having_only_attributes_without_type[result_name] = pending_result;
            }
        }
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            if (!is_equivalence_declaration(x.m_items[i])) continue;
            is_Function = true;
            try {
                visit_decl_stmt(*x.m_items[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
            }
            is_Function = false;
        }
        visit_later_interface_decls(later_interface_decls);
        process_simd_variables();

        // Convert and check arguments
        Vec<ASR::expr_t*> args;
        args.reserve(al, x.n_args);
        for (size_t i=0; i<x.n_args; i++) {
            char *arg=x.m_args[i].m_arg;
            std::string arg_s = to_lower(arg);
            if (current_scope->get_symbol(arg_s) == nullptr) {
                declare_undeclared_dummy_arg(arg_s, x.base.base.loc,
                    current_scope->counter, false);
            }
            ASR::symbol_t *var = current_scope->get_symbol(arg_s);
            args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, x.base.base.loc,
                var)));
        }
        process_ignore_tkr_directives(current_procedure_abi_type);

        // Handle the return variable and type
        // First determine the name of the variable: either the function name
        // or result(...)
        std::string return_var_name;
        if (x.m_return_var) {
            if (x.m_return_var->type == AST::exprType::Name) {
                return_var_name = to_lower(((AST::Name_t*)(x.m_return_var))->m_id);
            } else {
                diag.add(diag::Diagnostic(
                    "Return variable must be an identifier",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {x.m_return_var->base.loc})}));
                throw SemanticAbort();
            }
        } else {
            return_var_name = to_lower(x.m_name);
        }

        // Determine the type of the variable, the type is either specified as
        //     integer function f()
        // or in local variables as
        //     integer :: f
        ASR::asr_t *return_var;
        ASR::symbol_t* return_var_sym = current_scope->get_symbol(return_var_name);
        AST::AttrType_t *return_type = find_return_type(x.m_attributes,
            x.n_attributes, x.base.base.loc, return_var_name, return_var_sym);
        if (current_scope->get_symbol(return_var_name) == nullptr) {
            // The variable is not defined among local variables, extract the
            // type from "integer function f()" and add the variable.
            if (!return_type) {
                diag.add(diag::Diagnostic(
                    "Return type not specified",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {x.base.base.loc})}));
                throw SemanticAbort();
            }
            ASR::ttype_t *type = nullptr;
            int i_kind = compiler_options.po.default_integer_kind;
            int a_kind = 4;
            if (return_type->m_type == AST::decl_typeType::TypeLogical) {
                a_kind = compiler_options.po.default_integer_kind;
            } else if (return_type->m_type == AST::decl_typeType::TypeReal
                    || return_type->m_type == AST::decl_typeType::TypeComplex) {
                a_kind = compiler_options.po.default_real_kind;
            }
            int a_len = 1;
            int char_kind = 1;
            ASR::expr_t* len_expr = nullptr;

            if (return_type->m_kind != nullptr) {
                // `character(kind=4)` has one item too, but no length
                bool only_character_kind = return_type->n_kind == 1
                    && return_type->m_type == AST::decl_typeType::TypeCharacter
                    && return_type->m_kind->m_id != nullptr
                    && to_lower(return_type->m_kind->m_id) == "kind";
                if (return_type->n_kind == 1 && !only_character_kind) {
                    if (return_type->m_kind->m_type == AST::kind_item_typeType::Star) {
                        // character(len=*) — assumed-length
                        if (return_type->m_type != AST::decl_typeType::TypeCharacter) {
                            diag.add(diag::Diagnostic(
                                "Expected initialization expression for kind",
                                diag::Level::Error, diag::Stage::Semantic, {
                                    diag::Label("", {return_type->m_kind->loc})}));
                            throw SemanticAbort();
                        }
                        len_expr = nullptr;
                        a_len = -3; // sentinel for AssumedLength
                    } else if (return_type->m_kind->m_type == AST::kind_item_typeType::Colon) {
                        // character(len=:) — deferred-length
                        if (return_type->m_type != AST::decl_typeType::TypeCharacter) {
                            diag.add(diag::Diagnostic(
                                "Expected initialization expression for kind",
                                diag::Level::Error, diag::Stage::Semantic, {
                                    diag::Label("", {return_type->m_kind->loc})}));
                            throw SemanticAbort();
                        }
                        len_expr = nullptr;
                        a_len = -1; // sentinel for DeferredLength
                    } else {
                        visit_expr(*return_type->m_kind->m_value);
                        len_expr = ASRUtils::EXPR(tmp);
                        if (return_type->m_type == AST::decl_typeType::TypeCharacter) {
                            a_len = ASRUtils::extract_len<SemanticAbort>(len_expr, x.base.base.loc, diag);
                            a_kind = ASRUtils::extract_kind_from_ttype_t(ASRUtils::expr_type(len_expr));
                        } else {
                            a_kind = ASRUtils::extract_kind<SemanticAbort>(len_expr, x.base.base.loc, diag);
                            i_kind = a_kind;
                        }
                    }
                } else if (return_type->m_type == AST::decl_typeType::TypeCharacter) {
                    for (size_t ki = 0; ki < return_type->n_kind; ki++) {
                        const AST::kind_item_t &item = return_type->m_kind[ki];
                        // Without keywords, the length is first
                        std::string arg_name = item.m_id
                            ? to_lower(item.m_id) : (ki == 0 ? "len" : "kind");
                        if (item.m_type != AST::kind_item_typeType::Value
                                && arg_name != "len") {
                            diag.add(diag::Diagnostic(
                                "Expected initialization expression for kind",
                                diag::Level::Error, diag::Stage::Semantic, {
                                    diag::Label("", {item.loc})}));
                            throw SemanticAbort();
                        }
                        if (item.m_type == AST::kind_item_typeType::Star) {
                            a_len = -3; // sentinel for AssumedLength
                        } else if (item.m_type == AST::kind_item_typeType::Colon) {
                            a_len = -1; // sentinel for DeferredLength
                        } else if (arg_name == "len") {
                            visit_expr(*item.m_value);
                            len_expr = ASRUtils::EXPR(tmp);
                            a_len = ASRUtils::extract_len<SemanticAbort>(
                                len_expr, x.base.base.loc, diag);
                        } else if (arg_name == "kind") {
                            visit_expr(*item.m_value);
                            ASR::expr_t* kind_expr = ASRUtils::EXPR(tmp);
                            char_kind = ASRUtils::extract_kind<SemanticAbort>(
                                kind_expr, x.base.base.loc, diag);
                            if (!ASRUtils::is_supported_character_kind(char_kind)) {
                                diag.add(diag::Diagnostic(
                                    "kind " + std::to_string(char_kind) +
                                    " is not supported for character, only 1 and 4 are",
                                    diag::Level::Error, diag::Stage::Semantic, {
                                        diag::Label("", {return_type->m_kind[ki].loc})}));
                                throw SemanticAbort();
                            }
                        }
                    }
                } else {
                    diag.add(diag::Diagnostic(
                        "Only one kind item supported for now",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {x.base.base.loc})}));
                    throw SemanticAbort();
                }
            } else if (return_type->m_type == AST::decl_typeType::TypeCharacter
                    && return_type->m_sym == AST::symbolType::DoubleAsterisk) {
                // character*(*)
                a_len = -3; // sentinel for AssumedLength
            }
            if (a_len != -3 && a_len != -1) {
                // Not AssumedLength or DeferredLength: create a constant len expression
                if (len_expr == nullptr) {
                    len_expr = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, x.base.base.loc, a_len,
                            ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc, a_kind))));
                }
            }

            ASR::symbol_t* type_decl = nullptr;
            switch (return_type->m_type) {
                case (AST::decl_typeType::TypeInteger) : {
                    type = ASRUtils::TYPE(ASR::make_Integer_t(al, x.base.base.loc, i_kind));
                    break;
                }
                case (AST::decl_typeType::TypeReal) : {
                    type = ASRUtils::TYPE(ASR::make_Real_t(al, x.base.base.loc, a_kind));
                    break;
                }
                case (AST::decl_typeType::TypeDoublePrecision) : {
                    type = ASRUtils::TYPE(ASR::make_Real_t(al, x.base.base.loc,
                        compiler_options.po.default_double_kind));
                    break;
                }
                case (AST::decl_typeType::TypeComplex) : {
                    type = ASRUtils::TYPE(ASR::make_Complex_t(al, x.base.base.loc, a_kind));
                    break;
                }
                case (AST::decl_typeType::TypeDoubleComplex) : {
                    type = ASRUtils::TYPE(ASR::make_Complex_t(al, x.base.base.loc,
                        compiler_options.po.default_double_kind));
                    break;
                }
                case (AST::decl_typeType::TypeLogical) : {
                    type = ASRUtils::TYPE(ASR::make_Logical_t(al, x.base.base.loc, a_kind));
                    break;
                }
                case (AST::decl_typeType::TypeCharacter) : {
                    // Detect c_char kind for bind(C) return types
                    bool is_c_char_kind = false;
                    if (return_type->m_kind != nullptr) {
                        for (size_t ki = 0; ki < return_type->n_kind; ki++) {
                            std::string arg_name = return_type->m_kind[ki].m_id
                                ? to_lower(return_type->m_kind[ki].m_id) : "";
                            if ((arg_name == "kind" || arg_name == "") &&
                                return_type->m_kind[ki].m_value &&
                                AST::is_a<AST::Name_t>(*return_type->m_kind[ki].m_value) &&
                                to_lower(AST::down_cast<AST::Name_t>(
                                    return_type->m_kind[ki].m_value)->m_id) == "c_char") {
                                is_c_char_kind = true;
                            }
                        }
                    }
                    ASR::string_physical_typeType phys_type =
                        (is_c_char_kind && current_procedure_abi_type == ASR::abiType::BindC)
                        ? ASR::string_physical_typeType::CChar
                        : ASR::string_physical_typeType::DescriptorString;
                    ASR::string_length_kindType len_kind = ASR::string_length_kindType::ExpressionLength;
                    if (a_len == -3) {
                        len_kind = ASR::string_length_kindType::AssumedLength;
                    } else if (a_len == -1 && len_expr == nullptr) {
                        len_kind = ASR::string_length_kindType::DeferredLength;
                    }
                    type = ASRUtils::TYPE(ASR::make_String_t( al, x.base.base.loc, char_kind,
                        len_expr,
                        len_kind,
                        phys_type));
                    break;
                }
                case (AST::decl_typeType::TypeType) : {
                    if (return_type->m_attr && return_type->m_attr && return_type->m_attr->type == AST::decl_attributeType::AttrType) {
                        AST::AttrType_t *return_attr_type = AST::down_cast<AST::AttrType_t>(return_type->m_attr);

                        if (return_attr_type->m_type == AST::decl_typeType::TypeList) {
                            ASR::symbol_t *type_declaration;
                            Vec<ASR::dimension_t> dims;
                            dims.reserve(al, 0);
                            std::string sym = "";
                            ASR::ttype_t *contained_type = determine_type(x.base.base.loc, sym, 
                                                                return_attr_type->m_attr, false, 
                                                                false, dims, nullptr /*TODO : pass var_sym of return*/,
                                                                type_declaration, current_procedure_abi_type);

                            type = ASRUtils::TYPE(ASR::make_List_t(al, x.base.base.loc, contained_type));
                            break;
                        }
                    }

                    LCOMPILERS_ASSERT(return_type->m_name);
                    std::string derived_type_name = to_lower(return_type->m_name);
                    ASR::symbol_t *v = current_scope->resolve_symbol(derived_type_name);
                    if (!v) {
                        diag.add(diag::Diagnostic(
                            "Derived type '"
                            + derived_type_name + "' not declared",
                            diag::Level::Error, diag::Stage::Semantic, {
                                diag::Label("", {x.base.base.loc})}));
                        throw SemanticAbort();

                    }
                    if (ASRUtils::is_iso_c_ptr_type_symbol(current_scope, v)) {
                        type_decl = v;
                        type = ASRUtils::make_cptr_type(
                            al, x.base.base.loc, current_scope, v);
                    } else if (ASRUtils::is_iso_c_funptr_type_symbol(
                            current_scope, v)) {
                        type_decl = v;
                        type = ASRUtils::make_cptr_type(
                            al, x.base.base.loc, current_scope, v);
                    } else {
                        type = ASRUtils::make_StructType_t_util(al, x.base.base.loc, v, true);
                        type_decl = v;
                    }
                    break;
                }
                case (AST::decl_typeType::TypeClass) : {
                    bool is_alloc = assgnd_allocatable.count(return_var_name) > 0;
                    bool is_ptr = assgnd_pointer.count(return_var_name) > 0;
                    for (size_t i = 0; i < x.n_attributes; i++) {
                        if (AST::is_a<AST::SimpleAttribute_t>(*x.m_attributes[i])) {
                            auto *sa = AST::down_cast<AST::SimpleAttribute_t>(x.m_attributes[i]);
                            if (sa->m_attr == AST::simple_attributeType::AttrAllocatable) {
                                is_alloc = true;
                            } else if (sa->m_attr == AST::simple_attributeType::AttrPointer) {
                                is_ptr = true;
                            }
                        }
                    }
                    if (!is_alloc && !is_ptr) {
                        diag.add(diag::Diagnostic(
                            "CLASS variable '" + return_var_name + "' must be dummy, allocatable or pointer",
                            diag::Level::Error, diag::Stage::Semantic, {
                                diag::Label("", {return_type->base.base.loc})}));
                        throw SemanticAbort();
                    }
                    Vec<ASR::dimension_t> dims;
                    dims.reserve(al, 0);
                    type = determine_type(x.base.base.loc, return_var_name,
                        (AST::decl_attribute_t*)return_type, is_ptr, is_alloc, dims, nullptr,
                        type_decl, current_procedure_abi_type);
                    break;
                }
                default :
                    diag.add(diag::Diagnostic(
                        "Return type not supported",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {x.base.base.loc})}));
                    throw SemanticAbort();
            }

            // Loop through function attributes to catch inline allocatable/pointer declarations
            for (size_t i = 0; i < x.n_attributes; i++) {
                if (AST::is_a<AST::SimpleAttribute_t>(*x.m_attributes[i])) {
                    AST::SimpleAttribute_t *sa = AST::down_cast<AST::SimpleAttribute_t>(x.m_attributes[i]);
                    if (sa->m_attr == AST::simple_attributeType::AttrAllocatable) {
                        if (!ASRUtils::is_allocatable(type)) {
                            type = ASRUtils::TYPE(ASR::make_Allocatable_t(al, x.base.base.loc, type));
                        }
                    } else if (sa->m_attr == AST::simple_attributeType::AttrPointer) {
                        if (!ASRUtils::is_pointer(type)) {
                            type = ASRUtils::TYPE(ASR::make_Pointer_t(al, x.base.base.loc, type));
                        }
                    }
                }
            }

            // Catch standalone declarations (e.g., `allocatable :: value`) parsed earlier in this pass
            bool is_alloc_standalone = assgnd_allocatable.count(return_var_name);
            bool is_ptr_standalone = assgnd_pointer.count(return_var_name);

            if (is_alloc_standalone && !ASRUtils::is_allocatable(type)) {
                type = ASRUtils::TYPE(ASR::make_Allocatable_t(al, x.base.base.loc, type));
            }
            if (is_ptr_standalone && !ASRUtils::is_pointer(type)) {
                type = ASRUtils::TYPE(ASR::make_Pointer_t(al, x.base.base.loc, type));
            }

            // Apply standalone DIMENSION (or other pending attribute-only) declarations
            // parsed earlier in this function's specification part.
            auto pending_it = symbols_having_only_attributes_without_type.find(return_var_name);
            if (pending_it != symbols_having_only_attributes_without_type.end()) {
                ASR::Variable_t *pending_var = ASR::down_cast<ASR::Variable_t>(pending_it->second);
                if (pending_var->m_type && ASRUtils::is_array_t(pending_var->m_type)) {
                    type = make_array_of_declared_element_type(
                        x.base.base.loc, pending_var->m_type,
                        type, current_procedure_abi_type, false);
                }
                symbols_having_only_attributes_without_type.erase(pending_it);
            }

            SetChar variable_dependencies_vec;
            variable_dependencies_vec.reserve(al, 1);
            ASRUtils::collect_variable_dependencies(al, variable_dependencies_vec, type);
            // Add it as a local variable:
            return_var = ASRUtils::make_Variable_t_util(al, x.base.base.loc,
                current_scope, s2c(al, return_var_name), variable_dependencies_vec.p,
                variable_dependencies_vec.size(), ASRUtils::intent_return_var,
                nullptr, nullptr, ASR::storage_typeType::Default, type, type_decl,
                current_procedure_abi_type, ASR::Public, ASR::presenceType::Required,
                false);
            if (take_pending_contiguous(return_var_name)) {
                ASR::down_cast2<ASR::Variable_t>(return_var)->m_contiguous_attr = true;
            }
            current_scope->add_symbol(return_var_name, ASR::down_cast<ASR::symbol_t>(return_var));
        } else {
            bool is_alloc_standalone = assgnd_allocatable.count(return_var_name);
            bool is_ptr_standalone = assgnd_pointer.count(return_var_name);
            ASR::symbol_t* existing_return_sym = current_scope->get_symbol(return_var_name);
            bool is_explicitly_typed = explicitly_typed_variables.count(existing_return_sym) > 0;

            if (return_type && !(x.n_attributes == 0 && compiler_options.implicit_typing && compiler_options.implicit_interface)) {
                // Bypass the duplicate return-type error if the symbol in
                // current_scope was only implicitly created by a standalone
                // attribute statement (e.g., DIMENSION, ALLOCATABLE, POINTER).
                if (is_explicitly_typed) {
                    diag.add(diag::Diagnostic(
                        "Cannot specify the return type twice",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {x.base.base.loc})}));
                    throw SemanticAbort();
                }
            }
            // Extract the variable from the local scope
            return_var = (ASR::asr_t*) existing_return_sym;
            ASR::Variable_t* return_variable = ASR::down_cast2<ASR::Variable_t>(return_var);
            return_variable->m_intent = ASRUtils::intent_return_var;
            if (return_variable->m_common_block) {
                reject_common_block_function_result(*return_variable);
            }

            if (return_type && !is_explicitly_typed) {
                Vec<ASR::dimension_t> dummy_dims;
                dummy_dims.reserve(al, 0);
                ASR::symbol_t* return_type_decl = nullptr;
                ASR::ttype_t* declared_type = determine_type(
                    x.base.base.loc, return_var_name,
                    (AST::decl_attribute_t*)return_type, false, false,
                    dummy_dims, nullptr, return_type_decl, current_procedure_abi_type);
                bool was_allocatable = ASRUtils::is_allocatable(return_variable->m_type) || is_alloc_standalone;
                bool was_pointer = ASRUtils::is_pointer(return_variable->m_type) || is_ptr_standalone;
                for (size_t i = 0; i < x.n_attributes; i++) {
                    if (AST::is_a<AST::SimpleAttribute_t>(*x.m_attributes[i])) {
                        AST::SimpleAttribute_t *sa = AST::down_cast<AST::SimpleAttribute_t>(x.m_attributes[i]);
                        if (sa->m_attr == AST::simple_attributeType::AttrAllocatable) {
                            was_allocatable = true;
                        } else if (sa->m_attr == AST::simple_attributeType::AttrPointer) {
                            was_pointer = true;
                        }
                    }
                }
                if (return_type->m_type == AST::decl_typeType::TypeClass &&
                        !was_allocatable && !was_pointer) {
                    diag.add(diag::Diagnostic(
                        "CLASS variable '" + return_var_name + "' must be dummy, allocatable or pointer",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {return_type->base.base.loc})}));
                    throw SemanticAbort();
                }
                if (return_variable->m_type && ASRUtils::is_array_t(return_variable->m_type)) {
                    return_variable->m_type = make_array_of_declared_element_type(
                        x.base.base.loc, return_variable->m_type,
                        declared_type, current_procedure_abi_type, false);
                } else {
                    return_variable->m_type = declared_type;
                }
                if (was_allocatable && !ASRUtils::is_allocatable(return_variable->m_type)) {
                    return_variable->m_type = ASRUtils::TYPE(ASR::make_Allocatable_t(al, x.base.base.loc, return_variable->m_type));
                }
                if (was_pointer && !ASRUtils::is_pointer(return_variable->m_type)) {
                    return_variable->m_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, x.base.base.loc, return_variable->m_type));
                }
                if (return_type_decl != nullptr) {
                    return_variable->m_type_declaration = return_type_decl;
                }
            }

            if (is_alloc_standalone && !ASRUtils::is_allocatable(return_variable->m_type)) {
                return_variable->m_type = ASRUtils::TYPE(ASR::make_Allocatable_t(al, x.base.base.loc, return_variable->m_type));
            }
            if (is_ptr_standalone && !ASRUtils::is_pointer(return_variable->m_type)) {
                return_variable->m_type = ASRUtils::TYPE(ASR::make_Pointer_t(al, x.base.base.loc, return_variable->m_type));
            }
            if (take_pending_contiguous(return_var_name)) {
                return_variable->m_contiguous_attr = true;
            }

            SetChar variable_dependencies_vec;
            variable_dependencies_vec.reserve(al, 1);
            ASRUtils::collect_variable_dependencies(al, variable_dependencies_vec, return_variable->m_type,
                                                    return_variable->m_symbolic_value, return_variable->m_value);
            return_variable->m_dependencies = variable_dependencies_vec.p;
            return_variable->n_dependencies = variable_dependencies_vec.size();
        }
        ASR::asr_t *return_var_ref = ASR::make_Var_t(al, x.base.base.loc,
            ASR::down_cast<ASR::symbol_t>(return_var));
        validate_pending_contiguous();

        // The internal procedures start from this function's implicit
        // typing rules (F2018 8.7 p4).
        if (compiler_options.implicit_typing) {
            implicit_stack.push_back(implicit_dictionary);
        }
        for (size_t i=0; i<x.n_contains; i++) {
            bool current_storage_save = default_storage_save;
            default_storage_save = false;
            std::map<std::string, ASR::ttype_t*> implicit_dictionary_copy = implicit_dictionary;
            std::vector<std::string> current_procedure_args_copy = current_procedure_args;
            current_procedure_args.clear();
            SymbolTable *host_scope = current_scope;
            try {
                visit_program_unit(*x.m_contains[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
                // An abort in the declarations of a procedure leaves its scope
                // current.
                current_scope = host_scope;
            }
            implicit_dictionary = implicit_dictionary_copy;
            current_procedure_args = current_procedure_args_copy;
            default_storage_save = current_storage_save;
        }
        if (compiler_options.implicit_typing) {
            implicit_stack.pop_back();
        }

        // Create and register the function
        if (assgnd_access.count(sym_name)) {
            s_access = assgnd_access[sym_name];
        }

        if (is_interface) {
            deftype = ASR::deftypeType::Interface;
        }

        if (is_pending_generic_procedure(sym_name, parent_scope, false)
            || interface_name == to_lower(sym_name)
            || shares_generic_name(sym_name, parent_scope)) {
            // This specific procedure shares its generic interface's name, so
            // it is stored under "<name>~genericprocedure" to avoid clashing
            // with the GenericProcedure symbol in the symbol table. The real
            // external (link) symbol is still "<name>"; the backend recovers it
            // with ASRUtils::strip_genericprocedure_suffix().
            sym_name = sym_name + ASRUtils::genericprocedure_suffix;
        }

        bool is_pure = false, is_module = false, is_elemental = false;
        bool is_impure = false;
        for(size_t i = 0; i < x.n_attributes; i++) {
            switch( x.m_attributes[i]->type ) {
                case AST::decl_attributeType::SimpleAttribute: {
                    AST::SimpleAttribute_t* simple_attr = AST::down_cast<AST::SimpleAttribute_t>(
                        x.m_attributes[i]);
                    if( simple_attr->m_attr == AST::simple_attributeType::AttrPure ) {
                        is_pure = true;
                    } else if( simple_attr->m_attr == AST::simple_attributeType::AttrImpure ) {
                        is_impure = true;
                    } else if( simple_attr->m_attr == AST::simple_attributeType::AttrModule ) {
                        is_module = true;
                    } else if( simple_attr->m_attr == AST::simple_attributeType::AttrElemental ) {
                        is_elemental = true;
                    }
                    break;
                }
                default: {
                    // pass
                    break;
                }
            }
        }
        // F2018 15.8.1: an elemental procedure without the IMPURE prefix is
        // pure.
        if( is_elemental && !is_impure ) {
            is_pure = true;
        }

        SetChar func_deps;
        func_deps.reserve(al, current_function_dependencies.size());
        for( auto& itr: current_function_dependencies ) {
            func_deps.push_back(al, s2c(al, itr));
        }

        bool init_deterministic = (deftype == ASR::deftypeType::Implementation);
        bool init_side_effect_free = (deftype == ASR::deftypeType::Implementation)
                                     || is_pure || is_elemental;
        tmp = ASRUtils::make_Function_t_util(
            /* al */ al, /* loc */ x.base.base.loc,
            /* m_symtab */ current_scope, /* m_name */ s2c(al, to_lower(sym_name)),
            /* m_dependencies  */ func_deps.p, /* n_dependencies */ func_deps.size(),
            /* a_args */ args.p, /* n_args */ args.size(),
            /* m_body */ nullptr, /* n_body */ 0,
            /* m_return_var */ ASRUtils::EXPR(return_var_ref),
            /* m_abi */ current_procedure_abi_type,
            /* m_access */ s_access, /* m_deftype */ deftype,
            /* m_bindc_name */ bindc_name, /* m_elemental */ is_elemental,
            /* m_pure */ is_pure, /* m_module */ is_module,
            /* m_inline */ false, /* m_static */ false,
            /* m_restrictions */ nullptr, /* n_restrictions */ 0,
            /* m_is_restriction */ is_requirement,
            /* m_deterministic */ init_deterministic,
            /* m_side_effect_free */ init_side_effect_free, /* m_c_header */ nullptr,
            /* m_start_name */ x.m_start_name ? x.m_start_name : nullptr,
            /* m_end_name */ x.m_end_name ? x.m_end_name : nullptr
        );

        ASR::symbol_t* func_sym = ASR::down_cast<ASR::symbol_t>(tmp);
        ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(func_sym);
        PureChecks::check_declaration(*func, to_lower(x.m_name), diag,
            compiler_options);
        ElementalChecks::check_procedure(*func, to_lower(x.m_name), diag,
            compiler_options);

        if (is_interface) {
            replace_untyped_external_dummy(parent_scope, sym_name,
                saved_external_procedures);
        }
        if (parent_scope->get_symbol(sym_name) != nullptr
                && !is_forward_instantiation_procedure(parent_scope->get_symbol(sym_name))) {
            ASR::symbol_t *f1 = parent_scope->get_symbol(sym_name);
            if (ASR::is_a<ASR::ExternalSymbol_t>(*f1)) {
                if (consume_submodule_host_symbol(parent_scope, sym_name)) {
                    // Per F2018 19.5.1.4, a local function in a submodule
                    // shadows a host-associated entity from its parent.
                } else {
                    diag.add(diag::Diagnostic(
                        "Function already defined",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {tmp->loc})}));
                    throw SemanticAbort();
                }
            } else if (ASR::is_a<ASR::Function_t>(*f1)) {
                ASR::Function_t* f2 = ASR::down_cast<ASR::Function_t>(f1);
                if (ASRUtils::get_FunctionType(f2)->m_abi == ASR::abiType::ExternalUndefined ||
                  // TODO: Throw error when interface definition and implementation signatures are different
                    ASRUtils::get_FunctionType(f2)->m_deftype == ASR::deftypeType::Interface) {
                    bool is_placeholder = (f2->n_args == 0 && f2->m_return_var == nullptr);
                    bool was_module_procedure = ASRUtils::get_FunctionType(f2)->m_module;
                    if (!is_placeholder) {
                       if (!ASRUtils::types_equal(f2->m_function_signature, func->m_function_signature, 
                                ASRUtils::get_expr_from_sym(al, f1), ASRUtils::get_expr_from_sym(al, func_sym))) {
                            diag.add(diag::Diagnostic(
                                "Argument(s) or return type mismatch in interface and implementation",
                                diag::Level::Error, diag::Stage::Semantic, {
                                    diag::Label("", {tmp->loc})}));
                            throw SemanticAbort();
                        }
                    }
                    if (is_placeholder) {
                        // Update the placeholder's FunctionType in-place so that
                        // struct member variables still referencing it get the
                        // correct function signature (e.g., return type).
                        ASR::FunctionType_t* placeholder_sig = ASR::down_cast<ASR::FunctionType_t>(
                            f2->m_function_signature);
                        ASR::FunctionType_t* real_sig = ASR::down_cast<ASR::FunctionType_t>(
                            func->m_function_signature);
                        placeholder_sig->m_arg_types = real_sig->m_arg_types;
                        placeholder_sig->n_arg_types = real_sig->n_arg_types;
                        placeholder_sig->m_return_var_type = real_sig->m_return_var_type;
                        placeholder_sig->m_elemental = real_sig->m_elemental;
                        placeholder_sig->m_pure = real_sig->m_pure;
                        placeholder_sig->m_module = real_sig->m_module;
                    }
                    if (!is_placeholder && !was_module_procedure && !in_submodule && deftype != ASR::deftypeType::Interface) {
                        std::vector<Location> locs = {f1->base.loc};
                        std::vector<diag::Label> labels;
                        labels.push_back(diag::Label("", {x.base.base.loc}));
                        labels.push_back(diag::Label("is already defined here", locs, false));
                        diag.add(diag::Diagnostic(
                            "Procedure '" + sym_name + "' is already defined as an interface body",
                            diag::Level::Error, diag::Stage::Semantic, labels));
                        in_Subroutine = false;
                        throw SemanticAbort();
                    }
                    parent_scope->erase_symbol(sym_name);
                } else {
                    diag.add(diag::Diagnostic(
                        "Function already defined",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {tmp->loc})}));
                    throw SemanticAbort();
                }
            } else if (compiler_options.implicit_typing && ASR::is_a<ASR::Variable_t>(*f1)) {
                // function previously added as variable due to implicit typing
                parent_scope->erase_symbol(sym_name);
            } else {
                diag.add(diag::Diagnostic(
                    "Function already defined",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {tmp->loc})}));
                throw SemanticAbort();
            }
        }
        tmp = complete_instantiation_procedure(tmp, parent_scope, x.base);
        handle_save();
        resolve_omp_threadprivate_vars(x.m_items, x.n_items);
        parent_scope->add_symbol(sym_name, ASR::down_cast<ASR::symbol_t>(tmp));

        // Self referencing procedure declarations
        for (size_t i : procedure_decl_indices) {
            try {
                visit_decl_stmt(*x.m_items[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
            }
        }
        // populate the external_procedures_mapping
        uint64_t hash = get_hash(tmp);
        external_procedures_mapping[hash] = external_procedures;
        external_procedures = saved_external_procedures;
        explicit_intrinsic_procedures_mapping[hash] = explicit_intrinsic_procedures;
        explicit_intrinsic_procedures = saved_explicit_intrinsic_procedures;
        if (subroutine_contains_entry_function(sym_name, x.m_items, x.n_items)) {
            /*
                This subroutine contains an entry function, create
                template function for each entry and a master function
            */
            ASR::Variable_t* result = ASRUtils::EXPR2VAR(func->m_return_var);
            std::vector<std::string> result_names = {result->m_name};
            std::map<std::string, std::string> entry_result;
            for (size_t i = 0; i < x.n_items; i++) {
                if (!AST::is_a<AST::Entry_t>(*x.m_items[i])) continue;
                AST::Entry_t* entry = AST::down_cast<AST::Entry_t>(x.m_items[i]);
                std::string name = to_lower(entry->m_name);
                if (entry->m_return_var) {
                    name = to_lower(AST::down_cast<AST::Name_t>(entry->m_return_var)->m_id);
                }
                entry_result[to_lower(entry->m_name)] = name;
                if (std::find(result_names.begin(), result_names.end(), name) == result_names.end()) {
                    result_names.push_back(name);
                }
                ASR::ttype_t* implicit_type = nullptr;
                if (compiler_options.implicit_typing) {
                    auto it = implicit_dictionary.find(std::string(1, name[0]));
                    if (it != implicit_dictionary.end()) implicit_type = it->second;
                }
                if (current_scope->get_symbol(name) == nullptr && implicit_type != nullptr) {
                    declare_implicit_variable2(entry->base.base.loc, name,
                        ASRUtils::intent_local, implicit_type);
                } else if (current_scope->get_symbol(name) == nullptr) {
                    // an undeclared entry result takes the type of the function result
                    current_scope->add_symbol(name, ASR::down_cast<ASR::symbol_t>(ASRUtils::make_Variable_t_util(al,
                        entry->base.base.loc, current_scope, s2c(al, name), nullptr, 0,
                        ASR::intentType::Local, nullptr, nullptr, ASR::storage_typeType::Default,
                        ASRUtils::duplicate_type(al, result->m_type), result->m_type_declaration,
                        ASR::abiType::Source, ASR::accessType::Public, ASR::presenceType::Required, false)));
                }
                // An entry result is a function result, which a SAVE statement
                // without a list does not save.
                ASR::down_cast<ASR::Variable_t>(current_scope->get_symbol(name))->m_storage
                    = ASR::storage_typeType::Default;
            }
            for (auto &entry_function: entry_functions[sym_name]) {
                create_template_entry_function(x.base.base.loc, entry_function.first, entry_function_args[entry_function.first],
                    false, result_names, entry_result[entry_function.first]);
            }
            std::vector<AST::arg_t> master_args = perform_argument_mapping(x, sym_name, result_names);

            create_template_entry_function(x.base.base.loc, sym_name+"_main__lcompilers", master_args, true, result_names);
            remove_unused_assumed_length_locals(current_scope);
            clear_non_dummy_ignore_tkr(current_scope);
        }
        try {
            add_class_procedures();
            set_aside_procedure_generic_class_procedures();
            // An external procedure is a program unit.
            if (grandparent_scope->parent == nullptr) {
                add_procedure_generic_class_procedures();
            }
        } catch (SemanticAbort &e) {
            if ( !compiler_options.continue_compilation ) throw e;
        }
        if (x.n_temp_args > 0) {
            add_overloaded_procedures();
            current_scope = grandparent_scope;
        } else {
            current_scope = parent_scope;
        }
        current_procedure_args.clear();
        current_procedure_result = current_procedure_result_copy;
        current_procedure_result_scope = current_procedure_result_scope_copy;
        current_procedure_abi_type = current_procedure_abi_type_copy;
        current_symbol = -1;
        // print_implicit_dictionary(implicit_dictionary);
        // get hash of the function and add it to the implicit_mapping
        if (compiler_options.implicit_typing) {
            uint64_t hash = get_hash(tmp);

            implicit_mapping[hash] = implicit_dictionary;

            implicit_dictionary.clear();
        }
        current_function_dependencies = current_function_dependencies_copy;
        in_Subroutine = false;
        is_template = is_template_copy;
        is_global_save_enabled = is_global_save_enabled_copy;
        explicit_save_symbols = explicit_save_symbols_copy;
        // A templated function is complete; `parent_scope` is the Template
        // built for it. Checked last, once the enclosing context has been
        // restored, so that an abort here leaves the visitor in the same state
        // as a clean return.
        if (x.n_temp_args > 0) {
            check_templated_subprogram_args(parent_scope, function_temp_args,
                x.m_items, x.n_items, "function", x.base.base.loc);
            check_no_save_in_template(parent_scope);
        }
    }

    void visit_Declaration(const AST::Declaration_t& x) {
        visit_DeclarationUtil(x);
    }

    void visit_DeclarationPragma(const AST::DeclarationPragma_t &x) {
        if (compiler_options.ignore_pragma) {
            return;
        }
        if (x.m_type == AST::LFortranPragma) {
            std::string t = x.m_text;
            if (startswith(t, "attributes ")) {
                t = t.substr(11);
                if (startswith(t, "simd :: ")) {
                    t = t.substr(8);
                    // !LF$ attributes simd :: X, Y, Z
                    for (auto &var : string_split(t, ", ")) {
                        simd_variables.push_back(std::pair<std::string, Location>(var, x.base.base.loc));
                    }
                } else {
                    diag.add(diag::Diagnostic(
                        "Only `simd` attribute supported",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {x.base.base.loc})}));
                    throw SemanticAbort();
                }
            } else {
                diag.add(diag::Diagnostic(
                    "Unsupported LFortran pragma type",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {x.base.base.loc})}));
                throw SemanticAbort();
            }

        } else if (x.m_type == AST::OMPPragma) {
            if (!compiler_options.openmp) {
                // Sentinel outside --openmp is silenced at tokenizer level;
                // if one reaches here without the flag, treat as a no-op.
                return;
            }
            std::string text = x.m_text;
            // Only the threadprivate declarative directive is meaningful in a
            // specification part. Other OMP directives in this position are
            // either data-environment directives we do not support yet or a
            // user error; keep them rejected.
            if (is_omp_threadprivate_directive(text)) {
                mark_omp_threadprivate_vars(text, x.base.base.loc);
                return;
            }
            diag.add(diag::Diagnostic(
                "openmp directive `" + text + "` is not supported in a "
                "specification part",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {x.base.base.loc})}));
            throw SemanticAbort();
        } else if (x.m_type == AST::GCCPragma || x.m_type == AST::DirPragma) {
            if (!allow_ignore_tkr_directives || seen_executable_stmt_for_ignore_tkr) {
                diag.add(diag::Diagnostic(
                    "`ignore_tkr`/`no_arg_check` directive may only appear in a procedure specification part",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {x.base.base.loc})}));
                throw SemanticAbort();
            }
            if (x.m_type == AST::GCCPragma) {
                parse_gcc_no_arg_check_directive(x.m_text, x.base.base.loc);
            } else {
                parse_dir_ignore_tkr_directive(x.m_text, x.base.base.loc);
            }
        } else {
            diag.add(diag::Diagnostic(
                "The pragma type not supported yet",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {x.base.base.loc})}));
            throw SemanticAbort();
        }
    }

    void process_simd_variables() {
        for (auto &var : simd_variables) {
            ASR::symbol_t *s = current_scope->get_symbol(var.first);
            Location var_loc = s->base.loc;
            if (s) {
                ASR::ttype_t *t = ASRUtils::symbol_type(s);
                // allocatable
                if (ASR::is_a<ASR::Allocatable_t>(*t)) {
                    diag.add(diag::Diagnostic(
                        "SIMD arrays cannot be allocatable: `" + var.first + "`",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {var_loc})}));
                    if ( !compiler_options.continue_compilation ) throw SemanticAbort();
                    continue;
                }
                // pointers
                if (ASR::is_a<ASR::Pointer_t>(*t)) {
                    diag.add(diag::Diagnostic(
                        "SIMD arrays cannot be pointers: `" + var.first + "`",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {var_loc})}));
                    if ( !compiler_options.continue_compilation ) throw SemanticAbort();
                    continue;
                }
                // array
                if (!ASR::is_a<ASR::Array_t>(*t)) {
                    diag.add(diag::Diagnostic(
                        "The SIMD variable `" + var.first + "` must be an array",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {var_loc})}));
                    if ( !compiler_options.continue_compilation ) throw SemanticAbort();
                    continue;
                }
                ASR::Array_t *a = ASR::down_cast<ASR::Array_t>(t);
                // 1D
                if (a->n_dims != 1) {
                    diag.add(diag::Diagnostic(
                        "SIMD arrays must be 1 dimensional, but `" + var.first +
                        "` has " + std::to_string(a->n_dims) + " dimensions",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {var_loc})}));
                    if ( !compiler_options.continue_compilation ) throw SemanticAbort();
                    continue;
                }
                // compile time constant size
                ASR::dimension_t &dim = a->m_dims[0];
                if (!dim.m_length) {
                    diag.add(diag::Diagnostic(
                        "SIMD array `" + var.first + "` must have an explicit size",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {var_loc})}));
                    if ( !compiler_options.continue_compilation ) throw SemanticAbort();
                    continue;
                }
                bool is_constant = ASR::is_a<ASR::IntegerConstant_t>(*dim.m_length);
                if (!is_constant) {
                    diag.add(diag::Diagnostic(
                        "SIMD array `" + var.first +
                        "` must have a compile-time constant size "
                        "(integer literal or parameter)",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {var_loc})}));
                    if ( !compiler_options.continue_compilation ) throw SemanticAbort();
                    continue;
                }
                // Real or Integer
                ASR::ttype_t *elem_type = a->m_type;
                if (!ASR::is_a<ASR::Real_t>(*elem_type) &&
                    !ASR::is_a<ASR::Integer_t>(*elem_type)) {
                    diag.add(diag::Diagnostic(
                        "SIMD arrays must have Real or Integer element type, but `" +
                        var.first + "` has an incompatible type",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {var_loc})}));
                    if ( !compiler_options.continue_compilation ) throw SemanticAbort();
                    continue;
                }
                // Mark as SIMD array
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Variable_t>(*s));
                ASR::Variable_t* simd_var = ASR::down_cast<ASR::Variable_t>(s);
                simd_var->m_type = ASRUtils::with_changed<ASR::Array_t>(al,
                    simd_var->m_type, [](ASR::Array_t &simd) {
                        simd.m_physical_type = ASR::array_physical_typeType::SIMDArray;
                    });

            } else {
                diag.add(diag::Diagnostic(
                    "The SIMD variable `" + var.first + "` is not declared",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {var_loc})}));
                if ( !compiler_options.continue_compilation ) throw SemanticAbort();
            }

        }
        simd_variables.clear();
    }

    void visit_DerivedType(const AST::DerivedType_t &x) {
        IgnoreTkrScope ignore_tkr_scope(*this, false);
        const std::string name = to_lower(x.m_name);
        dt_name = name;
        binding_dflt_access = ASR::accessType::Public;
        std::string deferred_name = name;
        if (current_module_sym) {
            auto *module = ASR::down_cast<ASR::Module_t>(
                ASRUtils::symbol_get_past_external(current_module_sym));
            deferred_name = std::string(module->m_name) + "_" + name;
        }
        // These queues belong to the declaration, although their bindings are
        // resolved only when its enclosing unit is complete. A rejected type
        // must not leave work targeting its abandoned nominal identity.
        auto saved_entry = [](const auto &bindings, const std::string &key) {
            auto it = bindings.find(key);
            using Map = std::decay_t<decltype(bindings)>;
            return it == bindings.end() ? typename Map::mapped_type{} : it->second;
        };
        auto procedures = saved_entry(class_procedures, name);
        auto attributes = saved_entry(class_deferred_procedures, deferred_name);
        auto generics = saved_entry(generic_class_procedures, name);
        auto generic_access = saved_entry(generic_class_procedure_access, name);
        auto constructors = saved_entry(generic_procedures, name);
        try {
            visit_DerivedTypeUtil(x);
        } catch (const SemanticAbort &) {
            auto restore_entry = [](auto &bindings, const std::string &key,
                    auto &saved) {
                if (saved.empty()) {
                    bindings.erase(key);
                } else {
                    bindings[key] = std::move(saved);
                }
            };
            restore_entry(class_procedures, name, procedures);
            restore_entry(class_deferred_procedures, deferred_name, attributes);
            restore_entry(generic_class_procedures, name, generics);
            restore_entry(generic_class_procedure_access, name, generic_access);
            restore_entry(generic_procedures, name, constructors);
            binding_dflt_access = ASR::accessType::Public;
            throw;
        }
        binding_dflt_access = ASR::accessType::Public;
    }

    void visit_Union(const AST::Union_t&x) {
        IgnoreTkrScope ignore_tkr_scope(*this, false);
        dt_name = to_lower(x.m_name);
        SymbolTable *parent_scope = current_scope;
        current_scope = al.make_new<SymbolTable>(parent_scope);
        data_member_names.reserve(al, 0);
        is_derived_type = true;
        // The components of a union are public, whatever the default
        // accessibility of the enclosing module (see visit_DerivedTypeUtil).
        ASR::accessType union_access = dflt_access;
        DefaultAccessScope component_dflt_access(dflt_access);
        PendingAttributeScope pending_attribute_scope(*this);
        for (size_t i=0; i<x.n_items; i++) {
            try {
                this->visit_decl_stmt(*x.m_items[i]);
            } catch (const SemanticAbort&) {
                current_scope = parent_scope;
                is_derived_type = false;
                throw;
            }
        }

        std::string sym_name = to_lower(x.m_name);
        if (current_scope->get_symbol(sym_name) != nullptr) {
            diag.add(diag::Diagnostic(
                "UnionType already defined",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {x.base.base.loc})}));
            throw SemanticAbort();
        }
        ASR::symbol_t* parent_sym = nullptr;
        SetChar union_dependencies;
        union_dependencies.reserve(al, 1);
        for( auto& item: current_scope->get_scope() ) {
            // ExternalSymbol means that current module/program
            // already depends on the module of ExternalSymbol
            // present inside Struct's scope. So the order
            // is already established and hence no need to store
            // this ExternalSymbol as a dependency.
            if( ASR::is_a<ASR::ExternalSymbol_t>(*item.second) ) {
                continue;
            }
            char* aggregate_type_name = nullptr;
            if (!ASRUtils::is_unlimited_polymorphic_type(item.second)) {
                LCOMPILERS_ASSERT(ASR::is_a<ASR::Variable_t>(*item.second));
                ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(item.second);
                ASR::ttype_t* var_type = ASRUtils::type_get_past_pointer(ASRUtils::symbol_type(item.second));
                if( ASR::is_a<ASR::StructType_t>(*var_type) ) {
                    ASR::symbol_t* sym = var->m_type_declaration;
                    aggregate_type_name = ASRUtils::symbol_name(sym);
                } else if ( ASR::is_a<ASR::UnionType_t>(*var_type) ) {
                    ASR::symbol_t* sym = var->m_type_declaration;
                    aggregate_type_name = ASRUtils::symbol_name(sym);
                } else if ( ASR::is_a<ASR::List_t>(*var_type)
                            || ASR::is_a<ASR::Dict_t>(*var_type) 
                            || ASR::is_a<ASR::Set_t>(*var_type)
                            || ASR::is_a<ASR::Tuple_t>(*var_type)) {

                    diag.add(diag::Diagnostic(
                        "Type `" + ASRUtils::type_to_str_fortran_symbol(var_type, item.second) + "` is not allowed inside Union",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {})}));
                    throw SemanticAbort();
                }
            }
            if( aggregate_type_name ) {
                union_dependencies.push_back(al, aggregate_type_name);
            }
        }

        tmp = ASR::make_Union_t(al, x.base.base.loc, current_scope, 
                                s2c(al, to_lower(x.m_name)), union_dependencies.p, union_dependencies.n,
                                data_member_names.p, data_member_names.n, ASR::abiType::Source,
                                union_access,  nullptr, 0, parent_sym);

        ASR::symbol_t* union_type_sym = ASR::down_cast<ASR::symbol_t>(tmp);
        if (compiler_options.implicit_typing) {
            parent_scope->add_or_overwrite_symbol(sym_name, union_type_sym);
        } else {
            parent_scope->add_symbol(sym_name, union_type_sym);
        }

        current_scope = parent_scope;
        is_derived_type = false;
    }

    // An interface body may declare a dummy procedure that an EXTERNAL
    // statement of the same scope already names: the body then replaces what the
    // statement declared. `externals` are the external procedures of `scope`.
    void replace_untyped_external_dummy(SymbolTable* scope,
            const std::string &name, std::vector<std::string> &externals) {
        ASR::symbol_t* sym = scope->get_symbol(name);
        if (sym == nullptr || untyped_external_dummies.erase(sym) == 0) {
            return;
        }
        if (ASR::is_a<ASR::Variable_t>(*sym)) {
            // An optional dummy: remove its implicit interface as well
            ASR::symbol_t* iface = ASR::down_cast<ASR::Variable_t>(sym)->m_type_declaration;
            LCOMPILERS_ASSERT(iface != nullptr);
            ASRUtils::symbol_parent_symtab(iface)->erase_symbol(
                ASRUtils::symbol_name(iface));
        }
        scope->erase_symbol(name);
        externals.erase(std::remove(externals.begin(), externals.end(), name),
            externals.end());
    }

    void visit_InterfaceProc(const AST::InterfaceProc_t &x) {
        bool old_is_interface = is_interface;
        bool old_in_Subroutine = in_Subroutine;
        std::vector<std::string> old_procedure_args = current_procedure_args;
        // The interface body builds and then clears its own implicit typing
        // rules; the scope containing the interface block keeps its rules.
        std::map<std::string, ASR::ttype_t*> implicit_dictionary_copy = implicit_dictionary;
        is_interface = true;
        visit_program_unit(*x.m_proc);
        is_interface = old_is_interface;
        in_Subroutine = old_in_Subroutine;
        current_procedure_args = old_procedure_args;
        implicit_dictionary = implicit_dictionary_copy;
        // An `optional :: q` statement that precedes the interface body of
        // the dummy procedure `q` is recorded in assgnd_presence; apply it
        // now that `q` has been declared.
        std::string proc_name;
        if (AST::is_a<AST::Subroutine_t>(*x.m_proc)) {
            proc_name = to_lower(AST::down_cast<AST::Subroutine_t>(x.m_proc)->m_name);
        } else if (AST::is_a<AST::Function_t>(*x.m_proc)) {
            proc_name = to_lower(AST::down_cast<AST::Function_t>(x.m_proc)->m_name);
        }
        if (!proc_name.empty() && assgnd_presence.count(proc_name) &&
                assgnd_presence[proc_name] == ASR::presenceType::Optional &&
                std::find(current_procedure_args.begin(),
                    current_procedure_args.end(), proc_name)
                    != current_procedure_args.end()) {
            ASR::symbol_t* proc_sym = current_scope->get_symbol(proc_name);
            if (proc_sym && ASR::is_a<ASR::Function_t>(*proc_sym)) {
                make_optional_procedure_dummy(proc_name,
                    ASR::down_cast<ASR::Function_t>(proc_sym),
                    x.m_proc->base.loc);
                assgnd_presence.erase(proc_name);
            }
        }
        return;
    }

    void visit_DerivedTypeProc(const AST::DerivedTypeProc_t &x) {
        for (size_t i = 0; i < x.n_symbols; i++) {
            AST::UseSymbol_t *use_sym = AST::down_cast<AST::UseSymbol_t>(
                x.m_symbols[i]);
            ClassProcInfo remote_sym_str;
            remote_sym_str.loc = x.base.base.loc;
            if( x.m_name ) {
                remote_sym_str.name = to_lower(x.m_name);
            } else {
                remote_sym_str.name = to_lower(use_sym->m_remote_sym);
            }
            std::string use_sym_name = "";
            if (use_sym->m_local_rename) {
                use_sym_name = to_lower(use_sym->m_local_rename);
            } else {
                use_sym_name = to_lower(use_sym->m_remote_sym);
            }
            class_procedures[dt_name][use_sym_name]["procedure"] = remote_sym_str;
            ASR::accessType access = binding_dflt_access;
            for( size_t i = 0; i < x.n_attr; i++ ) {
                switch( x.m_attr[i]->type ) {
                    case AST::decl_attributeType::AttrPass: {
                        AST::AttrPass_t* attr_pass = AST::down_cast<AST::AttrPass_t>(x.m_attr[i]);
                        LCOMPILERS_ASSERT(class_procedures[dt_name][use_sym_name].find("pass") == class_procedures[dt_name][use_sym_name].end());
                        class_procedures[dt_name][use_sym_name]["pass"].name = (attr_pass->m_name) ?
                            to_lower(std::string(attr_pass->m_name)) : "";
                        class_procedures[dt_name][use_sym_name]["pass"].loc =  attr_pass->base.base.loc;
                        break ;
                    }
                    case AST::decl_attributeType::SimpleAttribute: {
                        auto &cdf = class_deferred_procedures;
                        std::string new_dt_name = dt_name;
                        // Use module-qualified name
                        if (current_module_sym) {
                            ASR::Module_t* mod = ASR::down_cast<ASR::Module_t>(ASRUtils::symbol_get_past_external(current_module_sym));
                            new_dt_name = std::string(mod->m_name) + "_" + dt_name;
                        }
                        AST::SimpleAttribute_t* attr = AST::down_cast<AST::SimpleAttribute_t>(x.m_attr[i]);
                        if( attr->m_attr == AST::simple_attributeType::AttrDeferred ) {
                            LCOMPILERS_ASSERT(cdf[new_dt_name][use_sym_name].find("deferred") == cdf[new_dt_name][use_sym_name].end());
                            cdf[new_dt_name][use_sym_name]["deferred"] = attr->base.base.loc;
                        } else if (attr->m_attr == AST::simple_attributeType::AttrNoPass) {
                            LCOMPILERS_ASSERT(cdf[new_dt_name][use_sym_name].find("nopass") == cdf[new_dt_name][use_sym_name].end());
                            cdf[new_dt_name][use_sym_name]["nopass"] = attr->base.base.loc;
                        } else if (attr->m_attr == AST::simple_attributeType::AttrPrivate) {
                            access = ASR::accessType::Private;
                        } else if (attr->m_attr == AST::simple_attributeType::AttrPublic) {
                            access = ASR::accessType::Public;
                        }
                        break;
                    }
                    default: {
                        break ;
                    }
                }
            }
            class_procedures[dt_name][use_sym_name]["procedure"].access = access;
        }
    }

    void fill_interface_proc_names(const AST::Interface_t& x,
                                    std::vector<std::string>& proc_names) {
        for (size_t i = 0; i < x.n_items; i++) {
            AST::interface_item_t *item = x.m_items[i];
            if (AST::is_a<AST::InterfaceModuleProcedure_t>(*item)) {
                AST::InterfaceModuleProcedure_t *proc
                    = AST::down_cast<AST::InterfaceModuleProcedure_t>(item);
                std::set<std::string> items_set;
                for (size_t i = 0; i < proc->n_names; i++) {
                    /* Check signatures of procedures
                    * to ensure there are no two procedures
                    * with same signatures.
                    */
                    char *proc_name = proc->m_names[i];
                    std::string item_proc_name = std::string(proc_name);
                    if (items_set.find(item_proc_name) == items_set.end()) {
                        proc_names.push_back(item_proc_name);
                        items_set.insert(item_proc_name);
                    } else {
                        diag.semantic_error_label("Entity " + item_proc_name
                                                      + " is already present in the interface",
                                                  { item->base.loc },
                                                  " ");
                        throw SemanticAbort();
                    }
                }
            } else if(AST::is_a<AST::InterfaceProc_t>(*item)) {
                visit_interface_item(*item);
                AST::InterfaceProc_t *proc
                    = AST::down_cast<AST::InterfaceProc_t>(item);
                switch(proc->m_proc->type) {
                    case AST::program_unitType::Subroutine: {
                        AST::Subroutine_t* subrout = AST::down_cast<AST::Subroutine_t>(proc->m_proc);
                        char* proc_name = subrout->m_name;
                        proc_names.push_back(std::string(proc_name));
                        break;
                    }
                    case AST::program_unitType::Function: {
                        AST::Function_t* subrout = AST::down_cast<AST::Function_t>(proc->m_proc);
                        char* proc_name = subrout->m_name;
                        proc_names.push_back(std::string(proc_name));
                        break;
                    }
                    default: {
                        LCOMPILERS_ASSERT(false);
                        break;
                    }
                }
            } else {
                diag.add(diag::Diagnostic(
                    "Interface procedure type not imlemented yet",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {item->base.loc})}));
                throw SemanticAbort();
            }
        }
    }

    // The specific procedures named in the interface block `x`, with the
    // current scope, which is the scope of the block.
    std::vector<GenericSpecific> interface_specifics(const AST::Interface_t &x) {
        std::vector<std::pair<std::string, Location>> proc_names;
        fill_interface_proc_names_with_loc(x, proc_names);
        std::vector<GenericSpecific> specifics;
        for (auto &proc_name : proc_names) {
            specifics.push_back({proc_name.first, proc_name.second, current_scope});
        }
        return specifics;
    }

    void fill_interface_proc_names_with_loc(const AST::Interface_t& x,
                                    std::vector<std::pair<std::string, Location>>& proc_names) {
        for (size_t i = 0; i < x.n_items; i++) {
            AST::interface_item_t *item = x.m_items[i];
            if (AST::is_a<AST::InterfaceModuleProcedure_t>(*item)) {
                AST::InterfaceModuleProcedure_t *proc
                    = AST::down_cast<AST::InterfaceModuleProcedure_t>(item);
                std::set<std::string> items_set;
                for (size_t j = 0; j < proc->n_names; j++) {
                    char *proc_name = proc->m_names[j];
                    std::string item_proc_name = std::string(proc_name);
                    if (items_set.find(item_proc_name) == items_set.end()) {
                        proc_names.push_back({item_proc_name, item->base.loc});
                        items_set.insert(item_proc_name);
                    } else {
                        diag.semantic_error_label("Entity " + item_proc_name
                                                      + " is already present in the interface",
                                                  { item->base.loc },
                                                  " ");
                        throw SemanticAbort();
                    }
                }
            } else if(AST::is_a<AST::InterfaceProc_t>(*item)) {
                visit_interface_item(*item);
                AST::InterfaceProc_t *proc
                    = AST::down_cast<AST::InterfaceProc_t>(item);
                switch(proc->m_proc->type) {
                    case AST::program_unitType::Subroutine: {
                        AST::Subroutine_t* subrout = AST::down_cast<AST::Subroutine_t>(proc->m_proc);
                        proc_names.push_back({std::string(subrout->m_name), item->base.loc});
                        break;
                    }
                    case AST::program_unitType::Function: {
                        AST::Function_t* fn = AST::down_cast<AST::Function_t>(proc->m_proc);
                        proc_names.push_back({std::string(fn->m_name), item->base.loc});
                        break;
                    }
                    default: {
                        LCOMPILERS_ASSERT(false);
                        break;
                    }
                }
            } else {
                diag.add(diag::Diagnostic(
                    "Interface procedure type not imlemented yet",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {item->base.loc})}));
                throw SemanticAbort();
            }
        }
    }

    // Record in ASR that the interface body `item` of an abstract interface
    // block declares no procedure: its name has no link name.
    void mark_abstract_interface_body(const AST::interface_item_t &item) {
        if (!AST::is_a<AST::InterfaceProc_t>(item)) {
            return;
        }
        AST::program_unit_t *proc = AST::down_cast<AST::InterfaceProc_t>(
            &item)->m_proc;
        char *name = nullptr;
        if (AST::is_a<AST::Subroutine_t>(*proc)) {
            name = AST::down_cast<AST::Subroutine_t>(proc)->m_name;
        } else if (AST::is_a<AST::Function_t>(*proc)) {
            name = AST::down_cast<AST::Function_t>(proc)->m_name;
        }
        if (name == nullptr) {
            return;
        }
        ASR::symbol_t *sym = current_scope->get_symbol(to_lower(name));
        if (sym == nullptr || !ASR::is_a<ASR::Function_t>(*sym)) {
            return;
        }
        ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(sym);
        if (ASRUtils::get_FunctionType(f)->m_deftype
                != ASR::deftypeType::Interface) {
            return;
        }
        ASR::interface_body_t *body = al.make_new<ASR::interface_body_t>();
        body->loc = proc->base.loc;
        body->m_abstract = true;
        f->m_interface_body = body;
    }

    void visit_Interface(const AST::Interface_t &x) {
        // C1637 (J3/26-007r1): the interface-stmt of an interface-block that
        // is a requirement-specification shall specify ABSTRACT or DEFERRED.
        // Any other interface block declares procedures that already exist
        // (an external procedure with an explicit interface, or a generic
        // set built from procedures declared elsewhere), which is not what a
        // requirement states: a requirement only declares deferred arguments.
        if (is_requirement
                && !AST::is_a<AST::AbstractInterfaceHeader_t>(*x.m_header)
                && !AST::is_a<AST::DeferredInterfaceHeader_t>(*x.m_header)) {
            diag.add(diag::Diagnostic(
                "an interface block in a requirement must be a deferred or "
                "an abstract interface",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {x.m_header->base.loc})}));
            throw SemanticAbort();
        }
        if (AST::is_a<AST::InterfaceHeaderName_t>(*x.m_header)) {
            std::string generic_name = to_lower(AST::down_cast<AST::InterfaceHeaderName_t>(x.m_header)->m_name);
            interface_name = generic_name;
            std::vector<std::pair<std::string, Location>> proc_names;
            fill_interface_proc_names_with_loc(x, proc_names);
            std::vector<GenericSpecific> &specifics = generic_procedures[generic_name];
            for (auto &proc_name : proc_names) {
                specifics.push_back({proc_name.first, proc_name.second, current_scope});
            }
            interface_name.clear();
        } else if (AST::is_a<AST::InterfaceHeader_t>(*x.m_header) ||
                   AST::is_a<AST::AbstractInterfaceHeader_t>(*x.m_header)) {
            std::vector<std::string> proc_names;
            bool is_abstract = AST::is_a<AST::AbstractInterfaceHeader_t>(
                *x.m_header);
            for (size_t i = 0; i < x.n_items; i++) {
                visit_interface_item(*x.m_items[i]);
                if (is_abstract) {
                    mark_abstract_interface_body(*x.m_items[i]);
                } else if (AST::is_a<AST::InterfaceProc_t>(*x.m_items[i])) {
                    AST::program_unit_t *proc = AST::down_cast<
                        AST::InterfaceProc_t>(x.m_items[i])->m_proc;
                    if (AST::is_a<AST::Subroutine_t>(*proc)) {
                        bind_interface_body_to_cell_procedure(to_lower(
                            AST::down_cast<AST::Subroutine_t>(proc)->m_name));
                    } else if (AST::is_a<AST::Function_t>(*proc)) {
                        bind_interface_body_to_cell_procedure(to_lower(
                            AST::down_cast<AST::Function_t>(proc)->m_name));
                    }
                }
            }
        } else if (AST::is_a<AST::DeferredInterfaceHeader_t>(*x.m_header)) {
            // DEFERRED INTERFACE (R1503, J3/26-007r1): each interface body of
            // the block declares a deferred procedure (16.4.1.4), which is a
            // deferred argument, so the block only has a meaning in a scoping
            // unit that has deferred arguments: a requirement, a template or a
            // templated procedure.
            if (!has_deferred_args) {
                diag.add(diag::Diagnostic(
                    "a deferred interface can only appear in a requirement, "
                    "a template or a templated procedure",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {x.m_header->base.loc})}));
                throw SemanticAbort();
            }
            for (size_t i = 0; i < x.n_items; i++) {
                if (!AST::is_a<AST::InterfaceProc_t>(*x.m_items[i])) {
                    // A procedure statement names procedures that are already
                    // declared; it cannot declare a deferred one. The
                    // offending item is skipped rather than aborting the
                    // enclosing requirement or template, so that the rest of
                    // it is still checked.
                    diag.add(diag::Diagnostic(
                        "a deferred interface block can only contain "
                        "interface bodies",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {x.m_items[i]->base.loc})}));
                    continue;
                }
                AST::InterfaceProc_t *proc
                    = AST::down_cast<AST::InterfaceProc_t>(x.m_items[i]);
                // The deferred procedure that an interface body declares is a
                // deferred argument, so its name must be one of the deferred
                // arguments of the scoping unit (C1622 for the equivalent
                // DEFERRED PROCEDURE statement). With continued compilation the
                // body is skipped, so that the rest of the enclosing unit is
                // still checked.
                std::string proc_name;
                if (AST::is_a<AST::Subroutine_t>(*proc->m_proc)) {
                    proc_name = to_lower(AST::down_cast<AST::Subroutine_t>(
                        proc->m_proc)->m_name);
                } else if (AST::is_a<AST::Function_t>(*proc->m_proc)) {
                    proc_name = to_lower(AST::down_cast<AST::Function_t>(
                        proc->m_proc)->m_name);
                }
                if (std::find(deferred_args.begin(), deferred_args.end(),
                        proc_name) == deferred_args.end()) {
                    diag.add(diag::Diagnostic(
                        "'" + proc_name + "' is not a deferred argument of '"
                        + deferred_args_owner + "'",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {proc->m_proc->base.loc})}));
                    if (!compiler_options.continue_compilation) {
                        throw SemanticAbort();
                    }
                    continue;
                }
                // Unlike an ordinary interface body, this declares a deferred
                // procedure, so it is visited the same way as the subprogram
                // that a requirement currently uses to declare one: with
                // is_interface left unset, so that the resulting Function is
                // identical to the one that spelling produces.
                bool old_in_Subroutine = in_Subroutine;
                std::vector<std::string> old_procedure_args
                    = current_procedure_args;
                visit_program_unit(*proc->m_proc);
                in_Subroutine = old_in_Subroutine;
                current_procedure_args = old_procedure_args;
            }
        } else if (AST::is_a<AST::InterfaceHeaderOperator_t>(*x.m_header)) {
            std::string op = intrinsic2str[AST::down_cast<AST::InterfaceHeaderOperator_t>(x.m_header)->m_op];
            std::vector<GenericSpecific> specifics = interface_specifics(x);
            std::vector<GenericSpecific> &procs = overloaded_op_procs[op];
            procs.insert(procs.end(), specifics.begin(), specifics.end());
        } else if (AST::is_a<AST::InterfaceHeaderDefinedOperator_t>(*x.m_header)) {
            std::string op = to_lower(AST::down_cast<AST::InterfaceHeaderDefinedOperator_t>(x.m_header)->m_operator_name);
            std::vector<GenericSpecific> specifics = interface_specifics(x);
            std::vector<GenericSpecific> &procs = defined_op_procs[op];
            procs.insert(procs.end(), specifics.begin(), specifics.end());
        }  else if (AST::is_a<AST::InterfaceHeaderAssignment_t>(*x.m_header)) {
            fill_interface_proc_names_with_loc(x, assgn_proc_names_locations);
        }  else if (AST::is_a<AST::InterfaceHeaderWrite_t>(*x.m_header)) {
            std::string op_name = to_lower(AST::down_cast<AST::InterfaceHeaderWrite_t>(x.m_header)->m_id);
            if (op_name != "formatted" && op_name != "unformatted") {
                diag.add(diag::Diagnostic(
                    "Can only be `formatted` or `unformatted`",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {x.m_header->base.loc})}));
                throw SemanticAbort();
            }
            op_name = "~write_" + op_name;
            defined_op_procs[op_name] = interface_specifics(x);
        }  else if (AST::is_a<AST::InterfaceHeaderRead_t>(*x.m_header)) {
            std::string op_name = to_lower(AST::down_cast<AST::InterfaceHeaderRead_t>(x.m_header)->m_id);
            if (op_name != "formatted" && op_name != "unformatted") {
                diag.add(diag::Diagnostic(
                    "Can only be `formatted` or `unformatted`",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {x.m_header->base.loc})}));
                throw SemanticAbort();
            }
            op_name = "~read_" + op_name;
            defined_op_procs[op_name] = interface_specifics(x);
        }  else {
            diag.add(diag::Diagnostic(
                "Interface type not imlemented yet",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {x.base.base.loc})}));
            throw SemanticAbort();
        }
    }

    // A BLOCK DATA program unit gives initial values to common blocks. Its
    // declarations, and the values its DATA statements give them, belong to
    // its own scope; its views of the common blocks carry them to the
    // storage that every view of a block shares.
    void visit_BlockData(const AST::BlockData_t& x) {
        IgnoreTkrScope ignore_tkr_scope(*this, false);
        ScopingUnitScope scoping_unit_scope(*this, ScopingUnitKind::Other);
        PendingAttributeScope pending_attribute_scope(*this, x.m_items, x.n_items);
        ImplicitNoneScope implicit_none_scope(*this, x.m_items, x.n_items);
        SymbolTable *parent_scope = current_scope;
        std::string name;
        if (x.m_name) {
            name = to_lower(x.m_name);
            ASR::symbol_t* gs = parent_scope->get_symbol(name);
            if (gs) {
                diag.add(Diagnostic(
                    "Global name is already being used",
                    Level::Error, Stage::Semantic, {
                        Label("'" + std::string(x.m_name) + "' defined here", {gs->base.loc}),
                        Label("'" + std::string(x.m_name) + "' defined here again", {x.base.base.loc}),
                    }));
                throw SemanticAbort();
            }
        } else {
            // A Fortran name cannot contain `~`, so this names no other
            // global entity.
            name = parent_scope->get_unique_name("block_data~", false);
        }
        current_scope = al.make_new<SymbolTable>(parent_scope);
        // The unit owns its scope while its declarations are visited, as
        // what they look up, such as its implicit typing rules, is found
        // through the owner.
        ASR::BlockData_t *block_data = ASR::down_cast<ASR::BlockData_t>(
            ASR::down_cast<ASR::symbol_t>(ASR::make_BlockData_t(al,
                x.base.base.loc, current_scope, s2c(al, name),
                x.m_name ? s2c(al, name) : nullptr, nullptr, 0)));
        parent_scope->add_symbol(name, &block_data->base);
        SetChar saved_module_dependencies = current_module_dependencies;
        current_module_dependencies.clear(al);
        bool is_global_save_enabled_copy = is_global_save_enabled;
        std::multiset<std::string> explicit_save_symbols_copy = explicit_save_symbols;
        check_if_global_save_is_enabled(x);
        // As in the other scoping units, a rejected statement does not stop
        // the visit of the others when compilation continues after errors,
        // so that this unit's scope is left only at its end.
        auto visit_item = [&](AST::decl_stmt_t &item) {
            try {
                this->visit_decl_stmt(item);
            } catch (SemanticAbort &e) {
                if (!compiler_options.continue_compilation) throw e;
            }
        };
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Use)) continue;
            visit_item(*x.m_items[i]);
        }
        check_single_implicit_none(x);
        if (compiler_options.implicit_typing) {
            Location a_loc = x.base.base.loc;
            populate_implicit_dictionary(a_loc, implicit_dictionary);
            try {
                process_implicit_statements(x, implicit_dictionary);
            } catch (SemanticAbort &e) {
                if (!compiler_options.continue_compilation) throw e;
            }
            implicit_mapping[get_hash((ASR::asr_t*)block_data)] = implicit_dictionary;
        } else {
            for (size_t i=0; i<x.n_items; i++) {
                if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Implicit)) continue;
                if (!AST::is_a<AST::ImplicitNone_t>(*x.m_items[i])) {
                    diag.add(diag::Diagnostic(
                        "Implicit typing is not allowed, enable it by using --implicit-typing ",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {x.m_items[i]->base.loc})}));
                    if (!compiler_options.continue_compilation) {
                        throw SemanticAbort();
                    }
                }
            }
        }

        // The COMMON statements below are visited only after the other
        // declarations, so what they place in a common block is collected
        // here, while an array bound or a character length of this
        // specification part may still name one of those objects.
        CommonBlockObjectsScope common_block_objects(*this, x.m_items, x.n_items);
        for (size_t i=0; i<x.n_items; i++) {
            if (AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Statement)) {
                if (!AST::is_a<AST::Format_t>(*x.m_items[i]) &&
                        !AST::is_a<AST::Entry_t>(*x.m_items[i]) &&
                        !AST::is_a<AST::DataStmt_t>(*x.m_items[i])) {
                    seen_executable_stmt_for_ignore_tkr = true;
                }
                continue;
            }
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            if (is_equivalence_declaration(x.m_items[i])) continue;
            if (is_common_declaration(x.m_items[i])) continue;
            visit_item(*x.m_items[i]);
        }
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            if (!is_common_declaration(x.m_items[i])) continue;
            visit_item(*x.m_items[i]);
        }
        // Only the EQUIVALENCE sets connected to a common block affect what
        // a BLOCK DATA program unit provides, and those are placed in the
        // views of the blocks. Its EQUIVALENCE statements are not visited
        // otherwise, so their objects are checked here.
        complete_common_blocks(x.m_items, x.n_items);
        report_untyped_attribute_symbols();
        resolve_omp_threadprivate_vars(x.m_items, x.n_items);
        for (size_t i=0; i<x.n_items; i++) {
            if (!is_equivalence_declaration(x.m_items[i])) continue;
            AST::Declaration_t *d = AST::down_cast<AST::Declaration_t>(x.m_items[i]);
            try {
                for (size_t j = 0; j < d->n_attributes; j++) {
                    if (AST::is_a<AST::AttrEquivalence_t>(*d->m_attributes[j])) {
                        check_equivalence_objects(*AST::down_cast<
                            AST::AttrEquivalence_t>(d->m_attributes[j]));
                    }
                }
            } catch (SemanticAbort &e) {
                if (!compiler_options.continue_compilation) throw e;
            }
        }

        // The DATA statements give the initial values of the variables of
        // this scope. A BLOCK DATA has no body to run, so the assignments
        // the visitor also builds for them are dropped.
        validate_pending_contiguous();
        Vec<ASR::stmt_t*> block_data_body;
        block_data_body.reserve(al, x.n_items);
        CurrentBodyScope body_scope(*this, &block_data_body, current_scope);
        in_block_data = true;
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Statement)) continue;
            visit_item(*x.m_items[i]);
        }
        in_block_data = false;

        block_data->m_dependencies = current_module_dependencies.p;
        block_data->n_dependencies = current_module_dependencies.size();
        current_scope = parent_scope;
        current_module_dependencies = saved_module_dependencies;
        is_global_save_enabled = is_global_save_enabled_copy;
        explicit_save_symbols = explicit_save_symbols_copy;
        if (compiler_options.implicit_typing) {
            implicit_dictionary.clear();
        }
    }

    // The procedure `name` of a generic, operator or assignment interface of
    // the current scope, or nullptr if `name` is not accessible. The name may also
    // be that of a generic interface, which is not the procedure meant here.
    ASR::symbol_t *resolve_specific_procedure(const std::string &name,
            const Location &loc) {
        ASR::symbol_t *sym = current_scope->resolve_symbol(to_lower(name));
        if (sym == nullptr) return nullptr;
        return designated_procedure(loc, to_lower(name), sym, current_scope);
    }

    // Whether `specific`, named `name` in a generic, operator or assignment
    // interface, is not a generic interface itself.
    bool check_specific_not_generic(ASR::symbol_t *specific,
            const std::string &name, const Location &loc) {
        if (!ASR::is_a<ASR::GenericProcedure_t>(
                *ASRUtils::symbol_get_past_external(specific))) {
            return true;
        }
        diag.add(Diagnostic(
            "'" + name + "' is a generic interface without a specific "
            "procedure of that name",
            Level::Error, Stage::Semantic, {
                Label("a procedure is needed here", {loc})
            }));
        if (!compiler_options.continue_compilation) throw SemanticAbort();
        return false;
    }

    void add_custom_operator(
            std::pair<const std::string, std::vector<std::pair<std::string, Location>>> &proc,
            ASR::accessType access) {
        Str s;

        // Append "~~" to the begining of any custom defined operator
        std::string new_operator_name = update_custom_op_name(proc.first);

        s.from_str_view(new_operator_name);
        char *generic_name = s.c_str(al);
        Vec<ASR::symbol_t*> symbols;
        symbols.reserve(al, proc.second.size());
        // Location for the CustomOperator symbol itself: use the first
        // procedure's location (a fallback default is used only if the
        // interface had no procedures at all, which should not normally
        // happen).
        Location op_loc = proc.second.empty() ? Location() : proc.second[0].second;
        for (auto &pname_loc : proc.second) {
            const std::string &pname = pname_loc.first;
            const Location &loc = pname_loc.second;
            ASR::symbol_t *x = resolve_specific_procedure(pname, loc);
            if (!x) {
                diag.add(Diagnostic(
                    "Symbol '" + pname + "' not declared",
                    Level::Error, Stage::Semantic, {
                        Label("", {loc})
                    }));
                if (!compiler_options.continue_compilation) throw SemanticAbort();
                continue;
            }
            if (!check_specific_not_generic(x, pname, loc)) continue;
            if (!check_specific_explicit_interface(x, pname, loc)) continue;
            symbols.push_back(al, x);
        }
        LCOMPILERS_ASSERT(strlen(generic_name) > 0);
        ASR::symbol_t *existing = current_scope->get_symbol(generic_name);
        append_accessible_custom_operator_procs(existing, symbols);
        if (existing == nullptr && current_scope->parent != nullptr
                && current_scope->asr_owner != nullptr
                && ASR::is_a<ASR::symbol_t>(*current_scope->asr_owner)
                && ASR::is_a<ASR::Function_t>(
                    *ASR::down_cast<ASR::symbol_t>(current_scope->asr_owner))) {
            // An operator interface block in a procedure extends the operator
            // of its host.
            ASR::symbol_t *host = current_scope->parent->resolve_symbol(
                generic_name);
            if (host != nullptr && ASR::is_a<ASR::CustomOperator_t>(
                    *ASRUtils::symbol_get_past_external(host))) {
                ASR::CustomOperator_t *cop = ASR::down_cast<ASR::CustomOperator_t>(
                    ASRUtils::symbol_get_past_external(host));
                for (size_t i = 0; i < cop->n_procs; i++) {
                    ASR::symbol_t *s = accessible_generic_specific(
                        cop->m_procs[i], new_operator_name, op_loc);
                    if (s != nullptr) {
                        symbols.push_back(al, s);
                    }
                }
            }
        }
        ASR::asr_t *v = ASR::make_CustomOperator_t(al, op_loc, current_scope,
                            generic_name, symbols.p, symbols.size(), access);
        current_scope->add_or_overwrite_symbol(new_operator_name, ASR::down_cast<ASR::symbol_t>(v));
    }

    // If the operator `existing` is already accessible in the scope, include its procedures
    // into the `CustomOperator` symbol that we overwrite it with.
    void append_accessible_custom_operator_procs(ASR::symbol_t *existing,
            Vec<ASR::symbol_t*> &symbols) {
        if (existing == nullptr || !ASR::is_a<ASR::CustomOperator_t>(*existing)) {
            return;
        }
        ASR::CustomOperator_t* cop = ASR::down_cast<ASR::CustomOperator_t>(existing);
        for (size_t i = 0; i < cop->n_procs; i++) {
            symbols.push_back(al, cop->m_procs[i]);
        }
    }

    // The specific procedures of one operator, grouped by the scope of the
    // interface block that names them, in the order the scopes were seen.
    std::vector<std::pair<SymbolTable*, std::vector<std::pair<std::string, Location>>>>
            group_specifics_by_scope(const std::vector<GenericSpecific> &specifics) {
        std::vector<std::pair<SymbolTable*,
            std::vector<std::pair<std::string, Location>>>> groups;
        for (auto &specific : specifics) {
            auto it = std::find_if(groups.begin(), groups.end(),
                [&](const auto &group) { return group.first == specific.scope; });
            if (it == groups.end()) {
                groups.push_back({specific.scope, {}});
                it = groups.end() - 1;
            }
            it->second.push_back({specific.name, specific.loc});
        }
        return groups;
    }

    // Builds the pending operators, both intrinsic (`operator(+)`) and
    // defined (`operator(.op.)`). They are pending until the end of the
    // enclosing module, program or template, so this includes the interface
    // blocks of its procedures. Blocks for the same operator in different scopes declare
    // different operators, so each operator is built in the scope of its
    // blocks, where their specific procedures are resolved (such as a
    // procedure's dummy procedures).
    void add_overloaded_procedures() {
        SymbolTable *current_scope_copy = current_scope;
        for (auto *op_procs : {&overloaded_op_procs, &defined_op_procs}) {
            for (auto &[op, specifics] : *op_procs) {
                for (auto &[scope, procs] : group_specifics_by_scope(specifics)) {
                    current_scope = scope;
                    std::pair<const std::string,
                        std::vector<std::pair<std::string, Location>>> scope_procs = {op, procs};
                    add_custom_operator(scope_procs, ASR::accessType::Public);
                }
            }
            op_procs->clear();
        }
        current_scope = current_scope_copy;
    }

    void add_assignment_procedures() {
        if( assgn_proc_names_locations.empty() ) {
            return ;
        }
        bool any_error = false;
        std::vector<std::pair<std::string, Location>> assgn_proc_names;
        assgn_proc_names.reserve(assgn_proc_names_locations.size());
        for (const auto &name_loc : assgn_proc_names_locations) {
            ASR::symbol_t *sym = resolve_specific_procedure(name_loc.first, name_loc.second);
            if (!sym) {
                diag.add(Diagnostic(
                    "Assignment procedure `" + name_loc.first + "` not found",
                    Level::Error, Stage::Semantic,
                    {Label("", {name_loc.second})}
                ));
                any_error = true;
                if (!compiler_options.continue_compilation) throw SemanticAbort();
                continue;
            }
            if (!check_specific_not_generic(sym, name_loc.first,
                    name_loc.second)) {
                any_error = true;
                continue;
            }
            assgn_proc_names.push_back(name_loc);
            sym = ASRUtils::symbol_get_past_external(sym);
            // Must be a subroutine
            if (!ASR::is_a<ASR::Function_t>(*sym)) {
                diag.add(Diagnostic(
                    "Defined assignment procedure must be a subroutine",
                    Level::Error, Stage::Semantic,
                    {Label("", {sym->base.loc})}
                ));
                any_error = true;
                if (!compiler_options.continue_compilation) throw SemanticAbort();
                continue;
            }
            ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(sym);

            if (f->m_return_var != nullptr) {
                diag.add(Diagnostic(
                    "Defined assignment procedure must not return a value",
                    Level::Error, Stage::Semantic,
                    {Label("", {sym->base.loc})}
                ));
                any_error = true;
                if (!compiler_options.continue_compilation) throw SemanticAbort();
                continue;
            }
            if (f->n_args != 2) {
                diag.add(Diagnostic(
                    "Defined assignment procedure must have exactly two arguments",
                    Level::Error, Stage::Semantic,
                    {Label("", {sym->base.loc})}
                ));
                any_error = true;
                if (!compiler_options.continue_compilation) throw SemanticAbort();
                continue;
            }
            ASR::Var_t *lhs_var = ASR::down_cast<ASR::Var_t>(f->m_args[0]);
            ASR::Var_t *rhs_var = ASR::down_cast<ASR::Var_t>(f->m_args[1]);

            ASR::Variable_t *lhs =
                ASR::down_cast<ASR::Variable_t>(
                    ASRUtils::symbol_get_past_external(lhs_var->m_v));
            ASR::Variable_t *rhs =
                ASR::down_cast<ASR::Variable_t>(
                    ASRUtils::symbol_get_past_external(rhs_var->m_v));
            // Intent of LHS must be Out/InOut and RHS must be In
            if (!(lhs->m_intent == ASR::intentType::Out ||
                lhs->m_intent == ASR::intentType::InOut)) {
                diag.add(Diagnostic(
                    "First argument of defined assignment must have INTENT(OUT) or INTENT(INOUT)",
                    Level::Error, Stage::Semantic,
                    {Label("", {sym->base.loc})}
                ));
                any_error = true;
                if (!compiler_options.continue_compilation) throw SemanticAbort();
                continue;
            }
            if (rhs->m_intent != ASR::intentType::In) {
                diag.add(Diagnostic(
                    "Second argument of defined assignment must have INTENT(IN)",
                    Level::Error, Stage::Semantic,
                    {Label("", {sym->base.loc})}
                ));
                any_error = true;
                if (!compiler_options.continue_compilation) throw SemanticAbort();
                continue;
            }
        }
        if(!any_error) {
            std::pair<const std::string, std::vector<std::pair<std::string, Location>>>
                proc = {"~assign", assgn_proc_names};

            ASR::accessType access = assgn.count(current_scope)
                ? assgn[current_scope] : dflt_access;
            add_custom_operator(proc, access);
        }
        assgn_proc_names_locations.clear();
    }

    // Whether `outer` is `scope` or one of its enclosing scopes.
    static bool is_enclosing_scope(SymbolTable *outer, SymbolTable *scope) {
        for (SymbolTable *t = scope; t != nullptr; t = t->parent) {
            if (t == outer) return true;
        }
        return false;
    }

    // An external procedure has no explicit interface outside its own subprogram.
    bool check_specific_explicit_interface(ASR::symbol_t *specific,
            const std::string &name, const Location &loc) {
        if (!ASR::is_a<ASR::Function_t>(*specific)) return true;
        ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(specific);
        if (!ASRUtils::is_tu_scope(ASRUtils::symbol_parent_symtab(specific))
                || is_enclosing_scope(f->m_symtab, current_scope)) {
            return true;
        }
        diag.add(Diagnostic(
            "external procedure '" + name + "' needs an explicit interface "
            "to be named in an interface block",
            Level::Error, Stage::Semantic, {
                Label("add an interface body for '" + name
                    + "', or define it in a module", {loc})
            }));
        if (!compiler_options.continue_compilation) throw SemanticAbort();
        return false;
    }

    // The specific procedure `specific` of the generic interface
    // `generic_name` declared in another scope, as accessible from the current
    // scope, or nullptr if it is not accessible.
    ASR::symbol_t *accessible_generic_specific(ASR::symbol_t *specific,
            const std::string &generic_name, const Location &loc) {
        ASR::symbol_t *target = ASRUtils::symbol_get_past_external(specific);
        std::string specific_name = ASRUtils::symbol_name(specific);
        // The extended generic keeps exactly the specifics of
        // the host generic: a name visible from this scope is
        // used only if it is the same procedure, since a
        // local entity may shadow the host specific.
        ASR::symbol_t *s = current_scope->resolve_symbol(specific_name);
        if (s != nullptr && ASRUtils::symbol_get_past_external(s) == target) {
            return s;
        }
        // A specific declared in an enclosing scope (the host
        // of a procedure-local generic) whose name is shadowed
        // here is referenced directly.
        if (is_enclosing_scope(ASRUtils::symbol_parent_symtab(specific),
                current_scope)) {
            return specific;
        }
        // Otherwise import it from its module, under a
        // unique name if its own name is visible here, so
        // that the import does not hide another entity.
        ASR::Module_t *m = ASRUtils::get_sym_module(target);
        if (m == nullptr) {
            diag.add(Diagnostic(
                "specific procedure '" + specific_name
                + "' of generic interface '"
                + generic_name + "' is not accessible",
                Level::Error, Stage::Semantic, {
                    Label("", {loc})
                }));
            if (!compiler_options.continue_compilation) {
                throw SemanticAbort();
            }
            return nullptr;
        }
        std::string target_name = ASRUtils::symbol_name(target);
        std::string local_name = target_name;
        if (current_scope->resolve_symbol(local_name) != nullptr) {
            local_name = current_scope->get_unique_name(
                "1_" + std::string(m->m_name) + "_"
                + target_name, false);
        }
        Str local_str;
        local_str.from_str_view(local_name);
        ASR::symbol_t *ep_s = ASR::down_cast<ASR::symbol_t>(
            ASR::make_ExternalSymbol_t(
                al, target->base.loc, current_scope,
                local_str.c_str(al), target, m->m_name,
                nullptr, 0, s2c(al, target_name),
                dflt_access));
        current_scope->add_symbol(local_name, ep_s);
        return ep_s;
    }

    // The procedures left without some dummy arguments by an error.
    std::set<SymbolTable*> incomplete_procedures;

    // A specific procedure of a generic and its passed-object dummy (or -1).
    struct GenericCandidate {
        std::string name;
        Location loc;
        ASR::Function_t *f;
        int64_t pass;
    };

    // The dummy arguments of `f` without the passed-object one, if each is
    // a data object that the C1514 check can decide about: of intrinsic type
    // or of a nonsequence derived type without type parameters, neither
    // assumed-rank nor unlimited polymorphic, nor a scalar without INTENT
    // that `f` references as a procedure (it may still become a dummy
    // procedure in the body visitor).
    bool generic_dummies(const GenericCandidate &c,
            std::vector<ASR::Variable_t*> &dummies) {
        if (incomplete_procedures.count(c.f->m_symtab)) return false;
        auto refs = procedure_references.find(c.f->m_symtab->counter);
        for (size_t i = 0; i < c.f->n_args; i++) {
            ASR::symbol_t *s = c.f->m_args[i] && ASR::is_a<ASR::Var_t>(*c.f->m_args[i])
                ? ASRUtils::symbol_get_past_external(
                    ASR::down_cast<ASR::Var_t>(c.f->m_args[i])->m_v) : nullptr;
            if (!s || !ASR::is_a<ASR::Variable_t>(*s)) return false;
            ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(s);
            ASR::ttype_t *t = ASRUtils::extract_type(v->m_type);
            ASR::symbol_t *d = v->m_type_declaration
                ? ASRUtils::symbol_get_past_external(v->m_type_declaration) : nullptr;
            bool known = ASR::is_a<ASR::StructType_t>(*t)
                ? d && ASR::is_a<ASR::Struct_t>(*d)
                    && !ASRUtils::is_unlimited_polymorphic_type(t)
                : ASR::is_a<ASR::Integer_t>(*t) || ASR::is_a<ASR::Real_t>(*t)
                    || ASR::is_a<ASR::Complex_t>(*t) || ASR::is_a<ASR::Logical_t>(*t)
                    || ASR::is_a<ASR::String_t>(*t);
            // Type parameters can also come from a parent type.
            for (ASR::Struct_t *st = known && ASR::is_a<ASR::StructType_t>(*t)
                    ? ASR::down_cast<ASR::Struct_t>(d) : nullptr; st && known;
                    st = st->m_parent ? ASR::down_cast<ASR::Struct_t>(
                        ASRUtils::symbol_get_past_external(st->m_parent)) : nullptr) {
                known = st->n_kind_params == 0 && !st->m_is_sequence
                    && st->m_abi != ASR::abiType::BindC;
            }
            if (!known || std::string(v->m_name) == "__lfortran_alt_ret"
                    || ASRUtils::is_assumed_rank_array(v->m_type)
                    || (v->m_intent == ASRUtils::intent_unspecified
                        && !ASRUtils::is_array(v->m_type)
                        && refs != procedure_references.end()
                        && refs->second.count(v->m_name))) {
                return false;
            }
            if ((int64_t)i != c.pass) dummies.push_back(v);
        }
        return true;
    }

    // Whether the dummy data object `a` is TKR compatible with `b` (F2018
    // 15.5.2.4), both accepted by generic_dummies().
    static bool generic_tkr_compatible(ASR::Variable_t *a, ASR::Variable_t *b) {
        bool ign_type = ASRUtils::ignore_tkr_type(a) || ASRUtils::ignore_tkr_type(b);
        bool ign_kind = ASRUtils::ignore_tkr_kind(a) || ASRUtils::ignore_tkr_kind(b);
        bool ign_rank = ASRUtils::ignore_tkr_rank(a) || ASRUtils::ignore_tkr_rank(b);
        ASR::ttype_t *ta = ASRUtils::extract_type(a->m_type);
        ASR::ttype_t *tb = ASRUtils::extract_type(b->m_type);
        if (!ign_rank && ASRUtils::extract_n_dims_from_ttype(
                a->m_type) != ASRUtils::extract_n_dims_from_ttype(b->m_type)) {
            return false;
        }
        if (ign_type) {
            if (!ign_kind && ta->type == tb->type && !ASR::is_a<ASR::StructType_t>(*ta)) {
                return ASRUtils::extract_kind_from_ttype_t(ta)
                    == ASRUtils::extract_kind_from_ttype_t(tb);
            }
            return true;
        }
        if (ta->type != tb->type) {
            return false;
        }
        if (!ASR::is_a<ASR::StructType_t>(*ta)) {
            return ign_kind || ASRUtils::extract_kind_from_ttype_t(ta)
                == ASRUtils::extract_kind_from_ttype_t(tb);
        }
        ASR::Struct_t *da = ASR::down_cast<ASR::Struct_t>(
            ASRUtils::symbol_get_past_external(a->m_type_declaration));
        ASR::Struct_t *db = ASR::down_cast<ASR::Struct_t>(
            ASRUtils::symbol_get_past_external(b->m_type_declaration));
        return da == db || (ASRUtils::is_class_type(ta)
            && ASRUtils::is_parent(da, db));
    }

    // F2018 15.4.3.4.5: an allocatable dummy and a pointer dummy are
    // distinguishable only when the pointer does not have INTENT(IN). An
    // INTENT(IN) pointer may be associated with an allocatable target, so
    // that pair does not make two specific procedures distinguishable.
    static bool generic_distinguishable(ASR::Variable_t *a, ASR::Variable_t *b) {
        auto alloc_and_pointer_not_intent_in = [](ASR::Variable_t *alloc,
                ASR::Variable_t *ptr) {
            return ASRUtils::is_allocatable(alloc->m_type)
                && ASRUtils::is_pointer(ptr->m_type)
                && ptr->m_intent != ASR::intentType::In;
        };
        return alloc_and_pointer_not_intent_in(a, b)
            || alloc_and_pointer_not_intent_in(b, a)
            || (!generic_tkr_compatible(a, b) && !generic_tkr_compatible(b, a));
    }

    // Whether the counting rule or the position rule of F2018 C1514 holds
    // for `one` against `other` (their dummy arguments without the
    // passed-object ones). For the counting rule, the dummy data object X is
    // taken from either, which makes more procedures distinguishable.
    static bool generic_counting_or_position_rule(const std::vector<ASR::Variable_t*> &one,
            const std::vector<ASR::Variable_t*> &other) {
        auto optional = [](ASR::Variable_t *v) {
            return v->m_presence == ASR::presenceType::Optional;
        };
        for (const std::vector<ASR::Variable_t*> *xs : {&one, &other}) {
            for (ASR::Variable_t *x : *xs) {
                auto n_compatible = std::count_if(one.begin(), one.end(),
                    [&](ASR::Variable_t *y) {
                        return !optional(y) && generic_tkr_compatible(x, y); });
                auto n_not_distinguishable = std::count_if(other.begin(),
                    other.end(), [&](ASR::Variable_t *z) {
                        return !generic_distinguishable(x, z); });
                if (n_compatible > n_not_distinguishable) return true;
            }
        }
        // The position rule, without its name part: a nonoptional dummy argument that
        // `other` has none or a distinguishable one at the position of. Not
        // checking the name too only makes more procedures distinguishable.
        for (size_t i = 0; i < one.size(); i++) {
            if (!optional(one[i]) && (i >= other.size()
                    || generic_distinguishable(one[i], other[i]))) {
                return true;
            }
        }
        return false;
    }

    // Reports each pair of the specific procedures of the generic `generic`
    // that violates F2018 C1514. A pair is taken to be distinguishable
    // whenever generic_dummies() cannot decide.
    void check_generic_distinguishable(const std::string &generic,
            const std::vector<GenericCandidate> &specifics) {
        for (size_t j = 1; j < specifics.size(); j++) {
            for (size_t i = 0; i < j; i++) {
                const GenericCandidate &a = specifics[i], &b = specifics[j];
                std::vector<ASR::Variable_t*> da, db;
                if (a.f == b.f || (a.f->m_return_var == nullptr)
                            != (b.f->m_return_var == nullptr)
                        || !generic_dummies(a, da) || !generic_dummies(b, db)
                        || (a.pass >= 0 && b.pass >= 0 && generic_distinguishable(
                            ASRUtils::EXPR2VAR(a.f->m_args[a.pass]),
                            ASRUtils::EXPR2VAR(b.f->m_args[b.pass])))
                        || generic_counting_or_position_rule(da, db)
                        || generic_counting_or_position_rule(db, da)) {
                    continue;
                }
                std::vector<Label> labels = {Label("'" + b.name + "' is not "
                    "distinguishable from '" + a.name + "' by its arguments",
                    {b.loc})};
                if (a.loc.first != b.loc.first) {
                    labels.push_back(Label("'" + a.name + "' is specified here",
                        {a.loc}, false));
                }
                diag.add(Diagnostic("ambiguous interfaces in generic '" + generic
                    + "' for '" + a.name + "' and '" + b.name + "'",
                    Level::Error, Stage::Semantic, labels));
                if (!compiler_options.continue_compilation) {
                    throw SemanticAbort();
                }
            }
        }
    }

    // The specific bindings `bindings` of a generic binding that are bound to
    // a procedure (not deferred), and pass the object as the first dummy
    // argument or not at all (PASS(arg) is not checked).
    std::vector<GenericCandidate> generic_binding_specifics(
            const Vec<ASR::symbol_t*> &bindings) {
        std::vector<GenericCandidate> specifics;
        for (ASR::symbol_t *binding : bindings) {
            if (!ASR::is_a<ASR::StructMethodDeclaration_t>(*binding)) continue;
            ASR::StructMethodDeclaration_t *d
                = ASR::down_cast<ASR::StructMethodDeclaration_t>(binding);
            ASR::symbol_t *p = d->m_proc && !d->m_is_deferred
                ? ASRUtils::symbol_get_past_external(d->m_proc) : nullptr;
            if (p && ASR::is_a<ASR::Function_t>(*p) && !is_pending_proc_placeholder(p)
                    && (d->m_is_nopass || (!d->m_self_argument
                        && ASR::down_cast<ASR::Function_t>(p)->n_args > 0))) {
                specifics.push_back({d->m_name, binding->base.loc,
                    ASR::down_cast<ASR::Function_t>(p), d->m_is_nopass ? -1 : 0});
            }
        }
        return specifics;
    }

    // The generic interface `name` with the specific procedures `specifics` is
    // about to replace the symbol `name` of this scope. If that is a use
    // associated procedure, one of `specifics`, rename it, as if it was
    // declared here: other symbols may refer to it already.
    void keep_replaced_specific(const std::string &name,
            const Vec<ASR::symbol_t*> &specifics) {
        ASR::symbol_t *sym = current_scope->get_symbol(name);
        if (sym == nullptr || !ASR::is_a<ASR::ExternalSymbol_t>(*sym)
                || std::find(specifics.p, specifics.p + specifics.size(), sym)
                    == specifics.p + specifics.size()) {
            return;
        }
        std::string new_name = name + ASRUtils::genericprocedure_suffix;
        ASR::ExternalSymbol_t *procedure = ASR::down_cast<ASR::ExternalSymbol_t>(sym);
        procedure->m_name = s2c(al, new_name);
        // A module that uses this one imports it with the generic interface
        procedure->m_access = ASR::accessType::Private;
        current_scope->erase_symbol(name);
        current_scope->add_symbol(new_name, sym);
    }

    // The access of the generic interface `name` declared in this scope. Only
    // a module has PUBLIC and PRIVATE statements.
    ASR::accessType generic_interface_access(const std::string &name) const {
        ASR::asr_t *owner = current_scope->asr_owner;
        if (owner == nullptr || !ASR::is_a<ASR::symbol_t>(*owner)
                || !ASR::is_a<ASR::Module_t>(*ASR::down_cast<ASR::symbol_t>(owner))) {
            return ASR::accessType::Public;
        }
        auto access = assgnd_access.find(name);
        return access != assgnd_access.end() ? access->second : dflt_access;
    }

    void add_generic_procedures() {
        // Interface blocks of the same name in different scopes declare
        // different generic interfaces: build one in each of those scopes.
        std::vector<std::pair<std::string, std::vector<GenericSpecific>>> generics;
        for (auto &proc : generic_procedures) {
            for (auto &specific : proc.second) {
                auto it = std::find_if(generics.begin(), generics.end(),
                    [&](const std::pair<std::string, std::vector<GenericSpecific>> &g) {
                        return g.first == proc.first
                            && g.second[0].scope == specific.scope;
                    });
                if (it == generics.end()) {
                    generics.push_back({proc.first, {specific}});
                } else {
                    it->second.push_back(specific);
                }
            }
        }
        SymbolTable *current_scope_copy = current_scope;
        for (auto &proc : generics) {
            current_scope = proc.second[0].scope;
            Location loc;
            loc.first = 1;
            loc.last = 1;
            Vec<ASR::symbol_t*> symbols;
            symbols.reserve(al, proc.second.size());
            bool any_error = false;
            for (auto &pname : proc.second) {
                std::string name = to_lower(pname.name);
                // A specific procedure declared in this scope under the name
                // of a generic interface is stored with the genericprocedure
                // suffix, see the comment where the suffix is added. That
                // generic interface is not necessarily the one being built
                // here, so always look for the suffixed name first.
                ASR::symbol_t *x = current_scope->resolve_symbol(
                    name + ASRUtils::genericprocedure_suffix);
                if (!x) {
                    // Otherwise it keeps its plain name, e.g. it comes from
                    // another scope (it is use associated). The generic
                    // interface being built is not a candidate for itself.
                    x = resolve_specific_procedure(name, pname.loc);
                    if (name == proc.first && x &&
                            ASR::is_a<ASR::GenericProcedure_t>(
                                *ASRUtils::symbol_get_past_external(x))) {
                        x = nullptr;
                    }
                }
                if (!x) {
                    diag.add(Diagnostic(
                        "Symbol '" + pname.name + "' not declared",
                        Level::Error, Stage::Semantic, {
                            Label("", {pname.loc})
                        }));
                    if (!compiler_options.continue_compilation) throw SemanticAbort();
                    any_error = true;
                    continue;
                }
                if (!check_specific_not_generic(x, pname.name, pname.loc) ||
                        !check_specific_explicit_interface(x, pname.name, pname.loc)) {
                    any_error = true;
                    continue;
                }
                symbols.push_back(al, x);
            }
            if (any_error) continue;
            std::vector<GenericCandidate> specifics;
            for (size_t i = 0; i < symbols.size(); i++) {
                ASR::symbol_t *f = ASRUtils::symbol_get_past_external(symbols[i]);
                if (ASR::is_a<ASR::Function_t>(*f)) {
                    specifics.push_back({proc.second[i].name, proc.second[i].loc,
                        ASR::down_cast<ASR::Function_t>(f), -1});
                }
            }
            check_generic_distinguishable(proc.first, specifics);
            std::string sym_name_str = proc.first;
            if( current_scope->get_symbol(proc.first) != nullptr ) {
                ASR::symbol_t* der_type_name = current_scope->get_symbol(proc.first);
                // A use-associated derived type keeps its name as well: the
                // generic interface extends its structure constructor. The
                // placeholder of a procedure interface does not: it stands
                // for the specific procedure of that name.
                if( der_type_name->type == ASR::symbolType::Struct ||
                    (der_type_name->type == ASR::symbolType::Function &&
                        !is_pending_proc_placeholder(der_type_name)) ||
                    ASR::is_a<ASR::Struct_t>(
                        *ASRUtils::symbol_get_past_external(der_type_name)) ) {
                    sym_name_str = "~" + proc.first;
                }
            }
            Str s;
            s.from_str_view(sym_name_str);
            char *generic_name = s.c_str(al);
            if (current_scope->resolve_symbol(generic_name)) {
                // Check for ExternalSymbol (GenericProcedure)
                ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(
                    current_scope->resolve_symbol(generic_name));
                if(ASR::is_a<ASR::GenericProcedure_t>(*sym)) {
                    ASR::GenericProcedure_t *gp
                        = ASR::down_cast<ASR::GenericProcedure_t>(sym);
                    for (size_t i=0; i < gp->n_procs; i++) {
                        ASR::symbol_t *s = accessible_generic_specific(
                            gp->m_procs[i], proc.first, sym->base.loc);
                        if (s != nullptr) {
                            symbols.push_back(al, s);
                        }
                    }
                }
            }
            ASR::asr_t *v = ASR::make_GenericProcedure_t(al, loc,
                current_scope, generic_name,
                symbols.p, symbols.size(), generic_interface_access(proc.first));
            keep_replaced_specific(sym_name_str, symbols);
            current_scope->add_or_overwrite_symbol(sym_name_str, ASR::down_cast<ASR::symbol_t>(v));
        }
        current_scope = current_scope_copy;
        generic_procedures.clear();
        name_final_procedures();
    }

    // A type names its final subroutines as they were declared, before the
    // procedures were defined. One with the name of a generic interface is
    // stored with the genericprocedure suffix, so the types of this scope take
    // that name.
    void name_final_procedures() {
        for (auto &item : current_scope->get_scope()) {
            if (!ASR::is_a<ASR::Struct_t>(*item.second)) continue;
            ASR::Struct_t *type = ASR::down_cast<ASR::Struct_t>(item.second);
            for (size_t i = 0; i < type->n_member_functions; i++) {
                std::string name = std::string(type->m_member_functions[i])
                    + ASRUtils::genericprocedure_suffix;
                if (current_scope->get_symbol(name) != nullptr) {
                    type->m_member_functions[i] = s2c(al, name);
                }
            }
        }
    }

    /* 
        Evaluate call expressions to genericProcedures that's used in variable declaration.
        e.g : `integer :: arr(generic_proc(),10)` OR Character(len=len_generic()) :: char
    */
    void evaluate_postponed_calls_to_genericProcedure(){
        if(!generic_procedures.empty()){
            throw LCompilersException("generic_procedures should be resolved"
                "before evaluating calls to genericProcedure");
        }
        for(auto &[expr_holder, symtable, funcCall, var_name, CheckFunc] :postponed_genericProcedure_calls_vec){
            // Set current scope
            SymbolTable* current_scope_copy = current_scope;
            current_scope = symtable;

            // Resolve AST node + set it in the holder.
            bool in_subroutine_or_function_copy{in_Subroutine}; in_Subroutine = true;
            SetChar current_function_dependencies_copy = current_function_dependencies;
            current_function_dependencies.clear(al);
            ASR::expr_t* call = nullptr;
            try {
                visit_expr(*funcCall);
                call = ASRUtils::EXPR(tmp); tmp=nullptr;
                *expr_holder = call;
                // Invoke the call to the CheckFunc
                if( CheckFunc ) CheckFunc(call);
            } catch (SemanticAbort &) {
                current_scope = current_scope_copy;
                in_Subroutine = in_subroutine_or_function_copy;
                current_function_dependencies = current_function_dependencies_copy;
                throw;
            }
            in_Subroutine = in_subroutine_or_function_copy;

            LCOMPILERS_ASSERT(
                ASR::is_a<ASR::symbol_t>(*current_scope->asr_owner) &&
                ASR::is_a<ASR::Function_t>(*(ASR::symbol_t*)current_scope->asr_owner))

            // Correct the Type in FunctionType + replace with FunctionParam
            ASR::Function_t* func =ASR::down_cast2<ASR::Function_t>(current_scope->asr_owner);
            ASR::FunctionType_t* func_type = ASR::down_cast<ASR::FunctionType_t>(func->m_function_signature);
            ASR::symbol_t* sym_to_variable = current_scope->get_symbol(to_lower(std::string(var_name)));
            LCOMPILERS_ASSERT(ASR::is_a<ASR::Variable_t>(*sym_to_variable))
            ASR::Variable_t* variable = ASR::down_cast<ASR::Variable_t>(sym_to_variable);
            set_postponed_explicit_shape_physical_type(variable);
            if(variable->m_intent == ASRUtils::intent_return_var) {
                ASRUtils::ReplaceWithFunctionParamVisitor replacer(al, func->m_args, func->n_args);
                func_type->m_return_var_type = replacer.replace_args_with_FunctionParam(
                            variable->m_type, current_scope);
            } else {
                for(size_t i = 0; i < func->n_args; i++){ 
                    // Compare symbols: a dummy procedure argument is a Var
                    // referring to a Function, not a Variable.
                    if(ASR::is_a<ASR::Var_t>(*func->m_args[i]) &&
                       ASR::down_cast<ASR::Var_t>(func->m_args[i])->m_v == sym_to_variable){
                        ASRUtils::ReplaceWithFunctionParamVisitor replacer(al, func->m_args, func->n_args);
                        func_type->m_arg_types[i] = replacer.replace_args_with_FunctionParam(
                                    variable->m_type, current_scope);
                        break;
                    }
                }
            }

            // Add called function as dependency to Variable node.
            SetChar var_dep;var_dep.reserve(al,0);
            ASRUtils::collect_variable_dependencies(al, var_dep, variable->m_type, nullptr, variable->m_value);
            variable->m_dependencies = var_dep.p;
            variable->n_dependencies = var_dep.n;

            // expr_holder may resolve to non-FunctionCall nodes (e.g.
            // StructInstanceMember for type-bound member access in dimension
            // expressions), so we guard instead of asserting FunctionCall_t.
            if (ASR::is_a<ASR::FunctionCall_t>(*call)) {
                ASR::FunctionCall_t* func_call = ASR::down_cast<ASR::FunctionCall_t>(call);
                if(((ASR::symbol_t*)current_scope->asr_owner) == func_call->m_name){
                    diag.add(diag::Diagnostic(
                        "Variable declaration is calling its function scope recursively",
                        diag::Level::Warning, diag::Stage::Semantic, {
                            diag::Label("", {func_call->base.base.loc})}));
                }

                if (!ASR::is_a<ASR::ExternalSymbol_t>(*func_call->m_name)) {
                    SetChar func_dep;
                    func_dep.from_pointer_n_copy(al, func->m_dependencies, func->n_dependencies);
                    func_dep.push_back(al, ASRUtils::symbol_name(func_call->m_name));
                    func->m_dependencies = func_dep.p;
                    func->n_dependencies = func_dep.n;
                }
            }
            if (current_function_dependencies.size() > 0) {
                SetChar func_dep;
                func_dep.from_pointer_n_copy(al, func->m_dependencies, func->n_dependencies);
                for (size_t i = 0; i < current_function_dependencies.size(); i++) {
                    if (std::string(current_function_dependencies[i]) != std::string(func->m_name)) {
                        func_dep.push_back(al, current_function_dependencies[i]);
                    }
                }
                func->m_dependencies = func_dep.p;
                func->n_dependencies = func_dep.n;
            }
            current_function_dependencies = current_function_dependencies_copy;

            // Revert current scope
            current_scope = current_scope_copy;
        }
        // Clear the delayed generic procedure calls
        postponed_genericProcedure_calls_vec.clear();
    }

    ASR::symbol_t* resolve_type_bound_proc_in_parent_chain(
            ASR::Struct_t *clss, const std::string &proc_name) {
        ASR::Struct_t *curr = clss;
        while (curr != nullptr) {
            ASR::symbol_t *proc_sym = curr->m_symtab->get_symbol(proc_name);
            if (proc_sym != nullptr) {
                return proc_sym;
            }
            if (curr->m_parent == nullptr) {
                break;
            }
            ASR::symbol_t *parent_sym
                = ASRUtils::symbol_get_past_external(curr->m_parent);
            LCOMPILERS_ASSERT(ASR::is_a<ASR::Struct_t>(*parent_sym));
            curr = ASR::down_cast<ASR::Struct_t>(parent_sym);
        }
        return nullptr;
    }

    // The binding `proc_name` of `clss`; an inherited one is copied into `clss` for codegen.
    ASR::symbol_t* resolve_and_copy_type_bound_proc(
            ASR::Struct_t *clss, const std::string &proc_name) {
        ASR::symbol_t *proc_sym = resolve_type_bound_proc_in_parent_chain(clss, proc_name);
        if (proc_sym == nullptr || ASRUtils::symbol_parent_symtab(proc_sym) == clss->m_symtab) {
            return proc_sym;
        }
        LCOMPILERS_ASSERT(ASR::is_a<ASR::StructMethodDeclaration_t>(*proc_sym));
        ASR::StructMethodDeclaration_t *parent_decl
            = ASR::down_cast<ASR::StructMethodDeclaration_t>(proc_sym);
        std::string local_name = ASRUtils::symbol_name(proc_sym);
        ASR::symbol_t *local_sym = clss->m_symtab->get_symbol(local_name);
        if (local_sym == nullptr) {
            ASR::symbol_t *proc = ASRUtils::import_symbol(al, parent_decl->m_proc,
                clss->m_symtab->parent, ASR::accessType::Private, "1_");
            ASRUtils::insert_module_dependency(proc, al, current_module_dependencies);
            local_sym = ASR::down_cast<ASR::symbol_t>(ASR::make_StructMethodDeclaration_t(
                al, proc_sym->base.loc, clss->m_symtab,
                parent_decl->m_name, parent_decl->m_self_argument,
                parent_decl->m_proc_name, proc,
                parent_decl->m_abi, parent_decl->m_is_deferred,
                parent_decl->m_is_nopass, parent_decl->m_access));
            clss->m_symtab->add_symbol(local_name, local_sym);
        }
        return local_sym;
    }

    void sync_pdt_specialization_symbols(ASR::Struct_t* template_struct,
        SymbolTable* enclosing_scope) {
        if (template_struct->n_kind_params == 0) {
            return;
        }

        ASRUtils::SymbolDuplicator duplicator(al);
        std::string specialization_prefix = std::string(template_struct->m_name) + "_";
        for (auto& item : enclosing_scope->get_scope()) {
            ASR::symbol_t* candidate_sym = ASRUtils::symbol_get_past_external(item.second);
            if (!candidate_sym || !ASR::is_a<ASR::Struct_t>(*candidate_sym)) {
                continue;
            }

            ASR::Struct_t* specialization = ASR::down_cast<ASR::Struct_t>(candidate_sym);
            if (specialization == template_struct ||
                !startswith(std::string(specialization->m_name), specialization_prefix)) {
                continue;
            }

            for (auto& member : template_struct->m_symtab->get_scope()) {
                if (specialization->m_symtab->get_symbol(member.first) != nullptr ||
                    ASR::is_a<ASR::Variable_t>(*member.second)) {
                    continue;
                }
                duplicator.duplicate_symbol(member.second, specialization->m_symtab);
            }
        }
    }

    void add_generic_class_procedures() {
        for (auto &proc : generic_class_procedures) {
            Location loc;
            loc.first = 1;
            loc.last = 1;
            ASR::symbol_t* proc_sym = current_scope->get_symbol(proc.first);
            
            // if it's an ExternalSymbol, we don't need do anything in the
            // current translation unit, as it needs to be handled in
            // from where it's imported from
            if (ASR::is_a<ASR::ExternalSymbol_t>(*proc_sym)) continue;

            ASR::Struct_t *clss = ASR::down_cast<ASR::Struct_t>(proc_sym);
            for (auto &pname : proc.second) {
                Vec<ASR::symbol_t*> cand_procs;
                cand_procs.reserve(al, pname.second.size());
                for( std::string &cand_proc: pname.second ) {
                    ASR::symbol_t *cand_proc_sym = resolve_and_copy_type_bound_proc(clss, cand_proc);
                    if (cand_proc_sym != nullptr) {
                        cand_procs.push_back(al, cand_proc_sym);
                    } else {
                        diag.add(diag::Diagnostic(
                            cand_proc + " doesn't exist inside " + proc.first + " type",
                            diag::Level::Error, diag::Stage::Semantic, {
                                diag::Label("", {loc})}));
                        throw SemanticAbort();
                    }
                }
                if (!startswith(pname.first, "~")) {
                    check_generic_distinguishable(pname.first,
                        generic_binding_specifics(cand_procs));
                }
                Str s;
                s.from_str_view(pname.first);
                char *generic_name = s.c_str(al);
                ASR::asr_t *v = nullptr;

                // Check for GenericOperator
                bool operator_found = false;
                for (auto &[key, value]: intrinsic2str) {
                    if (value == pname.first && pname.first.size() > 0) {
                        operator_found  = true;
                    }
                }
                if ( operator_found || startswith(pname.first, "~def_op~") ) {
                    // GenericOperator and GenericDefinedOperator
                    LCOMPILERS_ASSERT(strlen(generic_name) > 0);
                    v = ASR::make_CustomOperator_t(al, loc, clss->m_symtab,
                        generic_name, cand_procs.p, cand_procs.size(),
                        ASR::accessType::Public);
                } else if( pname.first == "~assign" ) {
                    LCOMPILERS_ASSERT(strlen(generic_name) > 0);
                    v = ASR::make_CustomOperator_t(al, loc, clss->m_symtab,
                        generic_name, cand_procs.p, cand_procs.size(),
                        ASR::accessType::Public);
                } else {
                    LCOMPILERS_ASSERT(strlen(generic_name) > 0);
                    ASR::accessType access = ASR::accessType::Public;
                    auto dt_access = generic_class_procedure_access.find(proc.first);
                    if (dt_access != generic_class_procedure_access.end()
                            && dt_access->second.count(pname.first)) {
                        access = dt_access->second[pname.first];
                    }
                    v = ASR::make_GenericProcedure_t(al, loc,
                        clss->m_symtab, generic_name,
                        cand_procs.p, cand_procs.size(), access);
                }
                ASR::symbol_t *cls_proc_sym = ASR::down_cast<ASR::symbol_t>(v);
                clss->m_symtab->add_symbol(pname.first, cls_proc_sym);
                sync_pdt_specialization_symbols(clss, current_scope);
            }
        }
        generic_class_procedures.clear();
        generic_class_procedure_access.clear();
        std::set<ASR::Struct_t*> done;
        for (auto &item : current_scope->get_scope()) {
            if (ASR::is_a<ASR::Struct_t>(*item.second)) {
                inherit_generic_class_procedures(
                    ASR::down_cast<ASR::Struct_t>(item.second), done);
            }
        }
    }

    // Merges the parent's generic bindings into `clss`, with each specific binding taken from `clss`.
    void inherit_generic_class_procedures(ASR::Struct_t *clss,
            std::set<ASR::Struct_t*> &done) {
        if (clss->m_parent == nullptr || !done.insert(clss).second) {
            return;
        }
        ASR::Struct_t *parent = ASR::down_cast<ASR::Struct_t>(
            ASRUtils::symbol_get_past_external(clss->m_parent));
        if (parent->m_symtab->parent == current_scope) {
            inherit_generic_class_procedures(parent, done);
        }
        auto generic_procs = [](ASR::symbol_t *generic) {
            if (ASR::is_a<ASR::CustomOperator_t>(*generic)) {
                ASR::CustomOperator_t *op = ASR::down_cast<ASR::CustomOperator_t>(generic);
                return std::make_pair(op->m_procs, op->n_procs);
            }
            ASR::GenericProcedure_t *gp = ASR::down_cast<ASR::GenericProcedure_t>(generic);
            return std::make_pair(gp->m_procs, gp->n_procs);
        };
        for (auto &item : parent->m_symtab->get_scope()) {
            ASR::symbol_t *parent_generic = item.second;
            if (!ASR::is_a<ASR::CustomOperator_t>(*parent_generic) &&
                    !ASR::is_a<ASR::GenericProcedure_t>(*parent_generic)) {
                continue;
            }
            ASR::symbol_t *own_generic = clss->m_symtab->get_symbol(item.first);
            if (own_generic != nullptr && own_generic->type != parent_generic->type) {
                continue;
            }
            Vec<ASR::symbol_t*> procs;
            procs.reserve(al, generic_procs(parent_generic).second);
            // Specifics are merged by the binding they denote, not by name: an
            // inherited private specific that `clss` cannot override and a new
            // binding of `clss` with its name are different bindings.
            std::set<ASR::symbol_t*> bindings;
            for (ASR::symbol_t *generic : {parent_generic, own_generic}) {
                if (generic == nullptr) {
                    continue;
                }
                auto [m_procs, n_procs] = generic_procs(generic);
                for (size_t i = 0; i < n_procs; i++) {
                    ASR::symbol_t *specific = ASRUtils::symbol_get_past_external(m_procs[i]);
                    std::string proc_name = ASRUtils::symbol_name(specific);
                    ASR::symbol_t *proc = resolve_type_bound_proc_in_parent_chain(
                        clss, proc_name);
                    // An inherited private binding that cannot be overridden
                    // in the module of `clss` is not copied into `clss`: the
                    // copy would count as declared in that module, so an
                    // extension declared there could override it.
                    bool inaccessible = proc &&
                        ASR::is_a<ASR::StructMethodDeclaration_t>(*proc) &&
                        ASRUtils::symbol_parent_symtab(proc) != clss->m_symtab &&
                        !ASRUtils::is_binding_overridable_in_extension(
                            *ASR::down_cast<ASR::StructMethodDeclaration_t>(proc),
                            &clss->base);
                    if (!inaccessible) {
                        proc = resolve_and_copy_type_bound_proc(clss, proc_name);
                    }
                    // A binding of `clss` named like the specific but not
                    // overriding it (the specific is private and not
                    // accessible here), or no binding of `clss` at all, leaves
                    // the generic with the specific, a binding of another
                    // module, imported into the module of `clss`.
                    if (proc && ASR::is_a<ASR::StructMethodDeclaration_t>(*proc) &&
                            ASR::is_a<ASR::StructMethodDeclaration_t>(*specific) &&
                            (inaccessible || !ASRUtils::binding_overrides(
                                ASR::down_cast<ASR::StructMethodDeclaration_t>(proc),
                                ASR::down_cast<ASR::StructMethodDeclaration_t>(specific)))) {
                        proc = ASRUtils::import_class_procedure(al, specific->base.loc,
                            specific, clss->m_symtab->parent);
                        if (ASR::is_a<ASR::ExternalSymbol_t>(*proc)) {
                            ASR::down_cast<ASR::ExternalSymbol_t>(proc)->m_access
                                = ASR::accessType::Private;
                            ASRUtils::insert_module_dependency(proc, al,
                                current_module_dependencies);
                        }
                    } else if (proc == nullptr
                            || !ASR::is_a<ASR::StructMethodDeclaration_t>(*proc)) {
                        proc = m_procs[i];
                    }
                    if (!bindings.insert(ASRUtils::symbol_get_past_external(proc)).second) {
                        continue;
                    }
                    procs.push_back(al, proc);
                }
            }
            if (own_generic == nullptr) {
                ASR::asr_t *v;
                if (ASR::is_a<ASR::CustomOperator_t>(*parent_generic)) {
                    v = ASR::make_CustomOperator_t(al, parent_generic->base.loc,
                        clss->m_symtab, s2c(al, item.first), procs.p, procs.size(),
                        ASR::down_cast<ASR::CustomOperator_t>(parent_generic)->m_access);
                } else {
                    v = ASR::make_GenericProcedure_t(al, parent_generic->base.loc,
                        clss->m_symtab, s2c(al, item.first), procs.p, procs.size(),
                        ASR::down_cast<ASR::GenericProcedure_t>(parent_generic)->m_access);
                }
                clss->m_symtab->add_symbol(item.first, ASR::down_cast<ASR::symbol_t>(v));
            } else if (ASR::is_a<ASR::CustomOperator_t>(*own_generic)) {
                ASR::CustomOperator_t *op = ASR::down_cast<ASR::CustomOperator_t>(own_generic);
                op->m_procs = procs.p;
                op->n_procs = procs.size();
            } else {
                ASR::GenericProcedure_t *gp = ASR::down_cast<ASR::GenericProcedure_t>(own_generic);
                gp->m_procs = procs.p;
                gp->n_procs = procs.size();
            }
        }
        sync_pdt_specialization_symbols(clss, current_scope);
    }

    bool arg_type_equal_to_class(ASR::expr_t* var_expr, ASR::symbol_t* clss_sym) {
        ASR::ttype_t* var_type = ASRUtils::expr_type(var_expr);
        // Get past pointer type if present
        var_type = ASRUtils::type_get_past_pointer(var_type);
        if (ASRUtils::is_class_type(var_type)) {
            ASR::symbol_t* var_type_clss_sym = ASRUtils::symbol_get_past_external(ASRUtils::get_struct_sym_from_struct_expr(var_expr));
            while (var_type_clss_sym) {
                if (var_type_clss_sym == clss_sym ||
                    is_pdt_instantiation_of(var_type_clss_sym, clss_sym)) {
                    return true;
                }
                var_type_clss_sym = ASR::down_cast<ASR::Struct_t>(var_type_clss_sym)->m_parent;
            }
        }
        return false;
    }

    void ensure_matching_types_for_pass_obj_dum_arg(ASR::Function_t* func, char* pass_arg_name, ASR::symbol_t* clss_sym, Location &loc) {
        if (pass_arg_name == nullptr) {
            ASR::FunctionType_t* func_type = ASRUtils::get_FunctionType(*func);
            if (func_type->n_arg_types == 0 ||
                !arg_type_equal_to_class(func->m_args[0], clss_sym)) {
                diag.add(diag::Diagnostic(
                    "Passed object dummy argument does not match function argument",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {loc})}));
                throw SemanticAbort();
            }
            // Check for INTENT(IN) POINTER - issue warning but allow compilation
            ASR::Variable_t* first_arg = ASRUtils::EXPR2VAR(func->m_args[0]);
            if (ASRUtils::is_pointer(first_arg->m_type) &&
                first_arg->m_intent == ASR::intentType::In) {
                diag.add(diag::Diagnostic(
                    "Passed-object dummy argument '" + std::string(first_arg->m_name) +
                    "' of type-bound procedure '" + std::string(func->m_name) +
                    "' has the POINTER attribute, which is a non-standard extension.",
                    diag::Level::Warning, diag::Stage::Semantic, {
                        diag::Label("", {loc})}));
            }
        } else {
            bool is_pass_arg_name_found = false;
            for (size_t i = 0; i < func->n_args && !is_pass_arg_name_found; i++) {
                ASR::symbol_t* arg = ASR::down_cast<ASR::Var_t>(func->m_args[i])->m_v;
                if (strcmp(ASRUtils::symbol_name(arg), pass_arg_name) == 0) {
                    // A dummy procedure can be a Function
                    if (!ASR::is_a<ASR::Variable_t>(*arg)
                            || !arg_type_equal_to_class(func->m_args[i], clss_sym)) {
                        diag.add(diag::Diagnostic(
                            "Passed object dummy argument " + std::string(pass_arg_name)
                            + " type does not match function argument",
                            diag::Level::Error, diag::Stage::Semantic, {
                                diag::Label("", {loc})}));
                        throw SemanticAbort();
                    }
                    ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(arg);
                    // Check for INTENT(IN) POINTER - issue warning but allow compilation
                    if (ASRUtils::is_pointer(v->m_type) &&
                        v->m_intent == ASR::intentType::In) {
                        diag.add(diag::Diagnostic(
                            "Passed-object dummy argument '" + std::string(v->m_name) +
                            "' of type-bound procedure '" + std::string(func->m_name) +
                            "' has the POINTER attribute, which is a non-standard extension.",
                            diag::Level::Warning, diag::Stage::Semantic, {
                                diag::Label("", {loc})}));
                    }
                    is_pass_arg_name_found = true;
                }
            }
            if (!is_pass_arg_name_found) {
                diag.add(diag::Diagnostic(
                    "Passed object dummy argument " + std::string(pass_arg_name)
                    + " not found in function arguments",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {loc})}));
                throw SemanticAbort();
            }
        }
    }

    // The key of the derived type `dt_name` in class_deferred_procedures.
    // visit_DerivedTypeProc qualifies it with the module being visited, which
    // is also the module of a type declared in one of its procedures.
    static std::string class_deferred_procedures_key(const std::string &dt_name,
            ASR::Struct_t *clss) {
        ASR::Module_t *mod = ASRUtils::get_sym_module0(&clss->base);
        if (mod) {
            return std::string(mod->m_name) + "_" + dt_name;
        }
        return dt_name;
    }

    bool check_is_deferred(const std::string& pname, ASR::Struct_t* clss) {
        auto& cdf = class_deferred_procedures;
        std::string proc = class_deferred_procedures_key(clss->m_name, clss);
        if(cdf.count(proc) && cdf[proc].count(pname) && cdf[proc][pname].count("deferred")) {
            return true;
        }
        return false;
    }

    class PlaceholderVarReplacer : public ASR::BaseExprReplacer<PlaceholderVarReplacer> {
    public:
        const std::map<ASR::symbol_t*, ASR::symbol_t*> &placeholder_to_real;

        PlaceholderVarReplacer(
                const std::map<ASR::symbol_t*, ASR::symbol_t*> &placeholder_to_real_)
            : placeholder_to_real(placeholder_to_real_) {}

        void replace_Var(ASR::Var_t *x) {
            auto it = placeholder_to_real.find(x->m_v);
            if (it != placeholder_to_real.end()) {
                x->m_v = it->second;
            }
        }

        // An array constant of derived type holds its elements as
        // expressions, such as structure constants that give a procedure
        // pointer component a placeholder.
        void replace_ArrayConstant(ASR::ArrayConstant_t *x) {
            ASR::ttype_t* element_type = ASRUtils::type_get_past_array(
                ASRUtils::type_get_past_allocatable(x->m_type));
            if (!ASR::is_a<ASR::StructType_t>(*element_type)) {
                return;
            }
            ASR::expr_t** elements = static_cast<ASR::expr_t**>(x->m_data);
            size_t n = (size_t) ASRUtils::get_fixed_size_of_array(x->m_type);
            ASR::expr_t** current_expr_copy = current_expr;
            for (size_t i = 0; i < n; i++) {
                current_expr = &elements[i];
                replace_expr(elements[i]);
            }
            current_expr = current_expr_copy;
        }
    };

    // The procedure pointers, dummy procedures and procedures of the scopes
    // in which placeholders are replaced, see
    // `complete_procedure_interfaces()`.
    struct ProcedureInterfaceCompletion {
        const std::map<ASR::symbol_t*, ASR::symbol_t*> &placeholder_to_real;
        // In the order of the walk of the scopes.
        std::vector<ASR::Variable_t*> declarations;
        std::vector<ASR::Function_t*> procedures;
        // The declarations whose interface, and the procedures whose
        // signature, includes the interface of a replaced placeholder,
        // directly or through the interface of a dummy procedure or result.
        std::set<ASR::Variable_t*> stale_declarations;
        std::set<ASR::Function_t*> stale_procedures;
        std::set<ASR::Variable_t*> completed_declarations;
        std::set<ASR::Function_t*> completed_procedures;
        // The procedures whose signature is being completed, and the
        // declarations whose interface is, innermost last.
        std::set<ASR::Function_t*> procedures_in_progress;
        std::vector<ASR::Variable_t*> declarations_in_progress;
        // Whether a declaration has an interface that depends on its own
        // characteristics, which is reported.
        bool cyclic_interface = false;

        ProcedureInterfaceCompletion(
                const std::map<ASR::symbol_t*, ASR::symbol_t*> &placeholder_to_real_)
            : placeholder_to_real(placeholder_to_real_) {}

        // The procedure whose interface `var` is declared with, if it is a
        // procedure pointer or dummy procedure.
        ASR::Function_t *interface_of(ASR::Variable_t *var) const {
            ASR::symbol_t *iface = var->m_type_declaration;
            if (iface == nullptr || !ASR::is_a<ASR::FunctionType_t>(
                    *ASRUtils::type_get_past_pointer(var->m_type))) {
                return nullptr;
            }
            auto it = placeholder_to_real.find(iface);
            if (it != placeholder_to_real.end()) iface = it->second;
            iface = ASRUtils::symbol_get_past_external(iface);
            return iface && ASR::is_a<ASR::Function_t>(*iface)
                ? ASR::down_cast<ASR::Function_t>(iface) : nullptr;
        }

        // The dummy arguments and result of `func` that its signature has
        // the types of, with their positions; the result has position
        // `func->n_args`.
        static std::vector<std::pair<size_t, ASR::Variable_t*>>
                signature_variables(ASR::Function_t *func) {
            std::vector<std::pair<size_t, ASR::Variable_t*>> vars;
            for (size_t i = 0; i < func->n_args; i++) {
                if (ASR::Variable_t *arg = ASRUtils::expr_to_variable_or_null(
                        func->m_args[i])) {
                    vars.push_back({i, arg});
                }
            }
            if (func->m_return_var) {
                if (ASR::Variable_t *result = ASRUtils::expr_to_variable_or_null(
                        func->m_return_var)) {
                    vars.push_back({func->n_args, result});
                }
            }
            return vars;
        }

        void find_stale() {
            for (ASR::Variable_t *var : declarations) {
                if (placeholder_to_real.count(var->m_type_declaration) > 0) {
                    stale_declarations.insert(var);
                }
            }
            bool changed = true;
            while (changed) {
                changed = false;
                for (ASR::Function_t *func : procedures) {
                    if (stale_procedures.count(func) > 0) continue;
                    for (auto &item : signature_variables(func)) {
                        if (stale_declarations.count(item.second) > 0) {
                            stale_procedures.insert(func);
                            changed = true;
                            break;
                        }
                    }
                }
                for (ASR::Variable_t *var : declarations) {
                    if (stale_declarations.count(var) == 0
                            && stale_procedures.count(interface_of(var)) > 0) {
                        stale_declarations.insert(var);
                        changed = true;
                    }
                }
            }
        }
    };

    // Describes `name`, a dummy procedure or the procedure pointer result
    // of a procedure, in a diagnostic.
    static std::string signature_entity(const std::string &name,
            bool is_result) {
        return (is_result ? "procedure pointer result '"
            : "dummy procedure '") + name + "'";
    }

    // Describes `var`, a dummy procedure or procedure pointer result.
    static std::string signature_entity(ASR::Variable_t *var) {
        ASR::Function_t *owner = ASR::down_cast<ASR::Function_t>(
            ASR::down_cast<ASR::symbol_t>(var->m_parent_symtab->asr_owner));
        return signature_entity(var->m_name, owner->m_return_var != nullptr
            && ASRUtils::expr_to_variable_or_null(owner->m_return_var) == var);
    }

    // Reports the dummy procedures and procedure pointer result of the
    // procedure `proc_name` that `decl`, a procedure declaration statement
    // naming the procedure as their interface, declares: the interface
    // depends on their own characteristics (Fortran 2023 15.4.3.6).
    void check_self_dependent_interface(const AST::Declaration_t &decl,
            const std::string &proc_name) {
        bool reported = false;
        for (size_t i = 0; i < decl.n_syms; i++) {
            if (decl.m_syms[i].m_name == nullptr) continue;
            std::string name = to_lower(decl.m_syms[i].m_name);
            bool is_result = name == current_procedure_result;
            if (!is_result && std::find(current_procedure_args.begin(),
                    current_procedure_args.end(), name)
                    == current_procedure_args.end()) {
                continue;
            }
            std::string entity = signature_entity(name, is_result);
            report_self_dependent_interface(proc_name, entity, name,
                "'" + proc_name + "' has " + entity, decl.m_syms[i].loc);
            reported = true;
        }
        if (reported) {
            throw SemanticAbort();
        }
    }

    // Reports that the interface `iface` of `entity`, a dummy procedure or
    // procedure pointer result named `name`, depends on the characteristics
    // of `name` (Fortran 2023 15.4.3.6), as `cycle` tells.
    void report_self_dependent_interface(const std::string &iface,
            const std::string &entity, const std::string &name,
            const std::string &cycle, const Location &loc) {
        diag.add(diag::Diagnostic("interface '" + iface + "' of " + entity
            + " depends on the characteristics of '" + name + "'",
            diag::Level::Error, diag::Stage::Semantic,
            {diag::Label(cycle, {loc})}));
    }

    // Reports `var`, a dummy procedure or procedure pointer result whose
    // interface `iface` is reached again while the signature of `iface` is
    // being completed: through the declarations in progress since then,
    // which `var` ends, the interface depends on the characteristics of
    // `var`.
    void report_cyclic_interface(ASR::Variable_t *var, ASR::Function_t *iface,
            ProcedureInterfaceCompletion &c) {
        std::string cycle;
        for (ASR::Variable_t *decl : c.declarations_in_progress) {
            if (cycle.empty()
                    && decl->m_parent_symtab->asr_owner != &iface->base.base) {
                continue;
            }
            cycle += (cycle.empty() ? "'" + std::string(iface->m_name)
                + "' has " : ", which has ") + signature_entity(decl)
                + " with interface '" + std::string(
                    c.interface_of(decl)->m_name) + "'";
        }
        cycle += (cycle.empty() ? "'" + std::string(iface->m_name)
            + "' has " : ", which has ") + signature_entity(var);
        report_self_dependent_interface(iface->m_name, signature_entity(var),
            var->m_name, cycle, var->base.base.loc);
        c.cyclic_interface = true;
    }

    // Returns whether `type` refers to other entities, such as dummies of
    // the procedure declaring an entity of that type.
    bool type_has_dependencies(ASR::ttype_t *type) {
        SetChar dependencies;
        dependencies.reserve(al, 1);
        ASRUtils::collect_variable_dependencies(al, dependencies, type);
        return dependencies.size() > 0;
    }

    // Declares in `scope` the result of `iface`, a procedure whose interface
    // depends on its own characteristics, and returns it, or returns null
    // if `iface` is a subroutine or its result cannot be declared without
    // `iface`. A procedure pointer result, whose interface can lead back to
    // `iface`, points to an interface without dummy arguments or result. A
    // result whose array bounds or character length depend on other
    // entities, such as dummies of `iface`, is declared allocatable, with
    // deferred bounds and length, and a result whose other type parameters
    // do is not declared.
    ASR::expr_t *declare_result_of_cyclic_interface(ASR::Function_t *iface,
            SymbolTable *scope) {
        ASR::Variable_t *result = ASRUtils::expr_to_variable_or_null(
            iface->m_return_var);
        if (result == nullptr) {
            return nullptr;
        }
        const Location &loc = result->base.base.loc;
        ASR::ttype_t *type;
        ASR::symbol_t *type_declaration;
        if (ASR::is_a<ASR::FunctionType_t>(
                *ASRUtils::extract_type(result->m_type))) {
            if (!ASR::is_a<ASR::Pointer_t>(*result->m_type)) {
                return nullptr;
            }
            type_declaration = declare_unknown_interface(iface, scope, false);
            type = ASRUtils::TYPE(ASR::make_Pointer_t(al, loc,
                ASR::down_cast<ASR::Function_t>(
                    type_declaration)->m_function_signature));
        } else {
            type = ASRUtils::ExprStmtDuplicator(al).duplicate_ttype(
                result->m_type);
            if (type_has_dependencies(type)) {
                ASR::ttype_t *element = ASRUtils::type_get_past_array(type);
                if (ASR::is_a<ASR::String_t>(*element)
                        && type_has_dependencies(element)) {
                    ASR::String_t *str = ASR::down_cast<ASR::String_t>(
                        element);
                    element = ASRUtils::TYPE(ASR::make_String_t(al, loc,
                        str->m_kind, nullptr,
                        ASR::string_length_kindType::DeferredLength,
                        str->m_physical_type));
                    if (ASR::is_a<ASR::Array_t>(*type)) {
                        ASR::down_cast<ASR::Array_t>(type)->m_type = element;
                    } else {
                        type = element;
                    }
                }
                if (type_has_dependencies(ASRUtils::type_get_past_array(
                        type))) {
                    return nullptr;
                }
                type = ASRUtils::TYPE(ASRUtils::make_Allocatable_t_util(al,
                    loc, type));
            }
            type_declaration = ASRUtils::import_type_declaration(al,
                result->m_type_declaration, scope);
            if (type_declaration != nullptr
                    && !ASRUtils::is_named_from(type_declaration, scope)) {
                return nullptr;
            }
        }
        ASR::symbol_t *declared = ASR::down_cast<ASR::symbol_t>(
            ASRUtils::make_Variable_t_util(al, loc, scope, result->m_name,
                nullptr, 0, ASR::intentType::ReturnVar, nullptr, nullptr,
                result->m_storage, type, type_declaration, result->m_abi,
                result->m_access, result->m_presence, result->m_value_attr));
        scope->add_symbol(result->m_name, declared);
        return ASRUtils::EXPR(ASR::make_Var_t(al, loc, declared));
    }

    // Declares in `scope` an interface without dummy arguments standing for
    // `iface`, a procedure whose interface depends on its own
    // characteristics, and returns it. With `keep_result`, it keeps the
    // result of `iface` where possible, see
    // `declare_result_of_cyclic_interface()`.
    ASR::symbol_t *declare_unknown_interface(ASR::Function_t *iface,
            SymbolTable *scope, bool keep_result) {
        SymbolTable *iface_scope = al.make_new<SymbolTable>(scope);
        std::string name = scope->get_unique_name(
            generated_symbol_name(iface->m_name, "unknown_interface"), false);
        ASR::symbol_t *decl = ASR::down_cast<ASR::symbol_t>(
            ASRUtils::make_Function_t_util(al, iface->base.base.loc,
                iface_scope, s2c(al, name), nullptr, 0, nullptr, 0, nullptr, 0,
                keep_result
                    ? declare_result_of_cyclic_interface(iface, iface_scope)
                    : nullptr,
                ASR::abiType::Source, ASR::accessType::Private,
                ASR::deftypeType::Interface, nullptr, false, false, false,
                false, false, nullptr, 0, false, false, false));
        scope->add_symbol(name, decl);
        return decl;
    }

    // Makes `var`, a dummy procedure or procedure pointer result reported
    // for an interface `iface` that depends on its own characteristics,
    // declare its type with an interface without dummy arguments, as a
    // procedure declared with an undefined interface does, and returns its
    // type. Its type then names no procedure leading back to `var`, so it
    // agrees with the procedure naming it wherever they are compared. The
    // interface keeps the result of `iface` where possible, so that `var`
    // is still referenced as a function.
    ASR::ttype_t *declare_unknown_interface(ASR::Variable_t *var,
            ASR::Function_t *iface) {
        var->m_type_declaration = declare_unknown_interface(iface,
            var->m_parent_symtab, true);
        return ASR::down_cast<ASR::Function_t>(
            var->m_type_declaration)->m_function_signature;
    }

    // Makes `var`, a procedure pointer or dummy procedure whose interface
    // includes that of a replaced placeholder, take the completed
    // interface of the procedure it is declared with, imported into the
    // scope of `var` as a declaration naming the procedure imports it. That
    // interface is completed first, so that a copy made by the import does
    // not keep the placeholder interface of one of its dummy procedures.
    void complete_procedure_declaration(ASR::Variable_t *var,
            ProcedureInterfaceCompletion &c) {
        if (c.stale_declarations.count(var) == 0
                || !c.completed_declarations.insert(var).second) {
            return;
        }
        ASR::Function_t *iface = c.interface_of(var);
        auto it = c.placeholder_to_real.find(var->m_type_declaration);
        if (it != c.placeholder_to_real.end()) {
            var->m_type_declaration = ASRUtils::import_type_declaration(al,
                it->second, var->m_parent_symtab);
        }
        ASR::ttype_t *real_func_type;
        if (c.procedures_in_progress.count(iface) > 0) {
            report_cyclic_interface(var, iface, c);
            real_func_type = declare_unknown_interface(var, iface);
        } else {
            c.declarations_in_progress.push_back(var);
            complete_procedure_signature(iface, c);
            c.declarations_in_progress.pop_back();
            real_func_type = ASRUtils::import_procedure_type(al,
                iface->m_function_signature, var->m_parent_symtab);
        }
        if (ASR::is_a<ASR::Pointer_t>(*var->m_type)) {
            var->m_type = ASRUtils::TYPE(
                ASR::make_Pointer_t(al, var->base.base.loc, real_func_type));
        } else {
            var->m_type = real_func_type;
        }
        // A `null()` initializer has the type of the pointer it initializes.
        for (ASR::expr_t *init : {var->m_symbolic_value, var->m_value}) {
            if (init && ASR::is_a<ASR::PointerNullConstant_t>(*init)) {
                ASR::down_cast<ASR::PointerNullConstant_t>(init)->m_type
                    = var->m_type;
            }
        }
    }

    // Makes the signature of `func` take the completed types of its dummy
    // procedures and result whose interface includes that of a replaced
    // placeholder. A declaration whose interface is reached again through
    // a cycle of interfaces is reported, see
    // `complete_procedure_declaration()`.
    void complete_procedure_signature(ASR::Function_t *func,
            ProcedureInterfaceCompletion &c) {
        if (c.stale_procedures.count(func) == 0
                || !c.completed_procedures.insert(func).second) {
            return;
        }
        c.procedures_in_progress.insert(func);
        ASR::FunctionType_t *func_ft = ASR::down_cast<ASR::FunctionType_t>(
            func->m_function_signature);
        for (auto &[i, var] : c.signature_variables(func)) {
            if (c.stale_declarations.count(var) == 0) continue;
            complete_procedure_declaration(var, c);
            if (i < func->n_args) {
                if (i < func_ft->n_arg_types) {
                    func_ft->m_arg_types[i] = var->m_type;
                }
            } else {
                func_ft->m_return_var_type = var->m_type;
            }
        }
        c.procedures_in_progress.erase(func);
    }

    // Makes everything in `scope` and in every scope nested in it, such as
    // a derived type, procedure, BLOCK or template, refer to the procedures
    // that replace the placeholders of `replacer` instead. A procedure
    // pointer `null()` in an initializer, such as a constructor argument or
    // a component default filled into a constructor, refers to the
    // interface of its component, and so to the procedure instead. Collects
    // the procedure pointers, dummy procedures and procedures of the scopes
    // in `c`, whose interfaces are completed once all scopes are walked.
    void replace_placeholder_references(SymbolTable *scope,
            PlaceholderVarReplacer &replacer, ProcedureInterfaceCompletion &c) {
        if (scope->asr_owner != nullptr
                && ASR::is_a<ASR::symbol_t>(*scope->asr_owner)
                && ASR::is_a<ASR::Function_t>(
                    *ASR::down_cast<ASR::symbol_t>(scope->asr_owner))) {
            c.procedures.push_back(ASR::down_cast<ASR::Function_t>(
                ASR::down_cast<ASR::symbol_t>(scope->asr_owner)));
        }
        for (auto &[sym_name, sym] : scope->get_scope()) {
            if (replacer.placeholder_to_real.count(sym) > 0) continue;
            if (ASR::is_a<ASR::Variable_t>(*sym)) {
                ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
                replacer.current_expr = &var->m_symbolic_value;
                replacer.replace_expr(var->m_symbolic_value);
                replacer.current_expr = &var->m_value;
                replacer.replace_expr(var->m_value);
                if (c.interface_of(var) != nullptr) {
                    c.declarations.push_back(var);
                }
            } else if (SymbolTable *nested = ASRUtils::symbol_symtab(sym)) {
                replace_placeholder_references(nested, replacer, c);
            }
        }
    }

    // Completes the interfaces of the procedure pointers, dummy procedures
    // and procedures collected in `c`: a procedure pointer or dummy
    // procedure declared with the interface of a placeholder takes that of
    // the procedure replacing it, as does the signature of a procedure with
    // such a dummy or result. So does each declaration, and each signature,
    // that includes such an interface through that of another procedure.
    // Each procedure's signature is completed before it is imported, so the
    // result does not depend on the order of the scopes.
    void complete_procedure_interfaces(ProcedureInterfaceCompletion &c) {
        c.find_stale();
        for (ASR::Function_t *func : c.procedures) {
            complete_procedure_signature(func, c);
        }
        for (ASR::Variable_t *var : c.declarations) {
            complete_procedure_declaration(var, c);
        }
    }

    // The scope that holds the procedure placeholder `placeholder`, and so
    // every declaration that has referenced it: the scope that looks the
    // procedure up, or its host.
    static SymbolTable *proc_placeholder_scope(ASR::symbol_t *placeholder) {
        return ASR::down_cast<ASR::Function_t>(placeholder)->m_symtab->parent;
    }

    // The procedure that the placeholder `pending` stands for, if it is
    // defined yet: its name as seen from the scope looking it up, where
    // placeholders hide it until they are replaced.
    ASR::symbol_t *proc_placeholder_target(const ProcPlaceholder &pending) {
        for (SymbolTable *s = pending.scope; s; s = s->parent) {
            // A procedure named like a generic interface of its scope
            ASR::symbol_t *sym = s->get_symbol(
                pending.name + ASRUtils::genericprocedure_suffix);
            if (sym) {
                return sym;
            }
            sym = s->get_symbol(pending.name);
            if (sym && !is_pending_proc_placeholder(sym)) {
                if ((is_fortran_intrinsic_function(pending.name)
                        || is_intrinsic_registry_subroutine(pending.name))
                        && is_undeclared_same_file_external(sym, pending.name,
                            pending.scope)) {
                    continue;
                }
                return sym;
            }
        }
        return nullptr;
    }

    void resolve_proc_pointer_placeholders() {
        // After all interfaces/functions have been processed, update
        // m_type_declaration and m_type for procedure pointer variables
        // inside structs and function parameters that still reference
        // a placeholder Function_t. A placeholder is replaced by the
        // procedure that the scope looking it up has once it, or a host of
        // it, defines the procedure; until then it stays pending.
        std::map<ASR::symbol_t*, ASR::symbol_t*> placeholder_to_real;
        std::vector<ProcPlaceholder> unresolved_placeholders;
        // The scopes holding the references to the replaced placeholders,
        // in the order of `pending_proc_placeholders`.
        std::vector<SymbolTable*> scopes;
        for (auto &pending : pending_proc_placeholders) {
            ASR::symbol_t *real_sym = proc_placeholder_target(pending);
            // A procedure declaration statement whose interface is declared
            // later is visited after the declarations that follow it. When
            // one of them names the procedure it declares, the placeholder
            // stands for the interface that the procedure was declared with.
            if (real_sym != nullptr && ASR::is_a<ASR::Variable_t>(
                    *ASRUtils::symbol_get_past_external(real_sym))) {
                ASR::symbol_t *iface = ASR::down_cast<ASR::Variable_t>(
                    ASRUtils::symbol_get_past_external(real_sym))
                        ->m_type_declaration;
                real_sym = iface && !is_pending_proc_placeholder(iface)
                    ? iface : nullptr;
            }
            if (real_sym == nullptr || !ASR::is_a<ASR::Function_t>(
                    *ASRUtils::symbol_get_past_external(real_sym))) {
                unresolved_placeholders.push_back(pending);
                continue;
            }
            placeholder_to_real[pending.placeholder] = real_sym;
            // The global scope holds only program units, so only the
            // scope looking the procedure up refers to a placeholder there.
            SymbolTable *scope = proc_placeholder_scope(pending.placeholder);
            scope = scope->parent ? scope : pending.scope;
            if (std::find(scopes.begin(), scopes.end(), scope) == scopes.end()) {
                scopes.push_back(scope);
            }
        }
        // A replaced placeholder no longer hides the procedure, also from
        // the declarations importing the procedure's interface below.
        for (auto &pending : pending_proc_placeholders) {
            if (placeholder_to_real.count(pending.placeholder) == 0) continue;
            SymbolTable *scope = proc_placeholder_scope(pending.placeholder);
            std::string key = ASRUtils::symbol_name(pending.placeholder);
            if (scope->get_symbol(key) == pending.placeholder) {
                scope->erase_symbol(key);
            }
        }
        if (!placeholder_to_real.empty()) {
            PlaceholderVarReplacer replacer(placeholder_to_real);
            ProcedureInterfaceCompletion completion(placeholder_to_real);
            for (SymbolTable *scope : scopes) {
                bool nested = false;
                for (SymbolTable *s = scope->parent; s && !nested; s = s->parent) {
                    nested = std::find(scopes.begin(), scopes.end(), s)
                        != scopes.end();
                }
                if (!nested) {
                    replace_placeholder_references(scope, replacer, completion);
                }
            }
            complete_procedure_interfaces(completion);
            if (completion.cyclic_interface
                    && !compiler_options.continue_compilation) {
                throw SemanticAbort();
            }
        }
        pending_proc_placeholders = std::move(unresolved_placeholders);
        // A procedure given to a procedure pointer component before the
        // procedure or the component's interface is defined is checked
        // against the component as the structure constructor checks one
        // whose interface and procedure are both known. One that still waits
        // for either is checked once its host is complete, see
        // `DeferredProcedureComponentValueScope`; a placeholder that no
        // procedure replaces is reported then. Every mismatch is reported
        // before compilation stops.
        bool deferred_value_mismatch = false;
        std::vector<DeferredProcedureComponentValue> unresolved_values;
        for (auto &value : deferred_procedure_component_values) {
            auto it = placeholder_to_real.find(value.procedure);
            if (it != placeholder_to_real.end()) {
                value.procedure = it->second;
            }
            ASR::symbol_t* iface = value.member->m_type_declaration;
            if (is_pending_proc_placeholder(value.procedure)
                    || (iface != nullptr && is_pending_proc_placeholder(iface))) {
                unresolved_values.push_back(value);
                continue;
            }
            ASR::expr_t* target = ASRUtils::EXPR(
                ASR::make_Var_t(al, value.loc, value.procedure));
            if (!procedure_component_value_matches(value.member, target)) {
                deferred_value_mismatch = true;
            }
        }
        deferred_procedure_component_values = std::move(unresolved_values);
        if (deferred_value_mismatch && !compiler_options.continue_compilation) {
            throw SemanticAbort();
        }
    }

    void resolve_pending_proc_ptr_inits() {
        // The target and the interface of each pointer are known now, unless
        // one is still a placeholder that no procedure defines, which is
        // reported afterwards instead. A target that is not a procedure or a
        // variable, or a known target that does not match a known interface,
        // is reported, every mismatch before compilation stops.
        bool init_mismatch = false;
        for (auto &item : pending_proc_ptr_inits) {
            ASR::symbol_t *proc_sym = item.resolve_scope->resolve_symbol(item.proc_name);
            if (!proc_sym) {
                diag.semantic_error_label("Variable '" + item.proc_name
                    + "' is not declared", {item.loc},
                    "'" + item.proc_name + "' is undeclared");
                throw SemanticAbort();
            }
            proc_sym = designated_procedure(item.loc, item.proc_name, proc_sym,
                item.resolve_scope);
            ASR::symbol_t *proc_past = ASRUtils::symbol_get_past_external(proc_sym);
            if (!ASR::is_a<ASR::Function_t>(*proc_past)
                    && !ASR::is_a<ASR::Variable_t>(*proc_past)) {
                report_not_variable_or_procedure(item.proc_name, item.loc,
                    proc_past);
                init_mismatch = true;
                continue;
            }
            ASR::expr_t *init_expr = ASRUtils::EXPR(
                ASR::make_Var_t(al, item.loc, proc_sym));
            ASR::symbol_t *iface = item.var->m_type_declaration;
            if (!is_pending_proc_placeholder(proc_sym)
                    && !(iface && is_pending_proc_placeholder(iface))) {
                SymbolTable *saved_scope = current_scope;
                current_scope = item.var->m_parent_symtab;
                bool ok = check_and_cast_proc_ptr_initializer(item.var->m_type,
                    iface, init_expr, ASRUtils::expr_type(init_expr));
                current_scope = saved_scope;
                if (!ok) {
                    init_mismatch = true;
                    continue;
                }
            }
            item.var->m_symbolic_value = init_expr;
            item.var->m_value = nullptr;
            SetChar variable_dependencies_vec;
            variable_dependencies_vec.reserve(al, 1);
            ASRUtils::collect_variable_dependencies(al, variable_dependencies_vec,
                item.var->m_type, item.var->m_symbolic_value, item.var->m_value,
                item.var->m_name);
            item.var->m_dependencies = variable_dependencies_vec.p;
            item.var->n_dependencies = variable_dependencies_vec.n;
        }
        pending_proc_ptr_inits.clear();
        if (init_mismatch && !compiler_options.continue_compilation) {
            throw SemanticAbort();
        }
    }

    // A type declared in a module procedure can bind a module procedure
    // defined after that procedure. Such a binding is added once the
    // module's procedures are defined.
    struct LaterModuleProcedureBinding {
        SymbolTable *scope;
        std::string dt_name;
        std::string binding;
        std::map<std::string, ClassProcInfo> info;
        std::map<std::string, Location> attributes;
    };
    std::vector<LaterModuleProcedureBinding> later_module_procedure_bindings;
    // The generic bindings of the derived types declared in a procedure.
    // They are added once the program unit that contains the procedure is
    // complete, after all specific bindings, including those added once the
    // module's procedures are defined. A templated procedure is not a
    // program unit, so this also holds for it. An instantiation in a body
    // copies its body and local types after this visitor, so the copies are
    // complete. Two kinds of instantiation are made during this visitor and
    // copy the local types before the host has completed them: an
    // `instantiate` statement in a procedure of the same host, and an
    // instantiation in a specification expression (empty body, #13731).
    // Their copies can lack an inherited specific or a later module
    // procedure named by a generic. A template nested in a host is also an
    // exception; see add_procedure_generic_class_procedures().
    struct LaterGenericClassProcedures {
        SymbolTable *scope;
        // The number of scopes that enclose `scope`.
        size_t depth;
        std::map<std::string, std::map<std::string,
            std::vector<std::string>>> generic_class_procedures;
        std::map<std::string, std::map<std::string,
            ASR::accessType>> generic_class_procedure_access;
    };
    std::vector<LaterGenericClassProcedures> later_generic_class_procedures;

    // Sets aside the generic bindings of the derived types declared in the
    // procedure being completed.
    void set_aside_procedure_generic_class_procedures() {
        LaterGenericClassProcedures generics;
        generics.scope = current_scope;
        generics.depth = 0;
        for (SymbolTable *s = current_scope->parent; s; s = s->parent) {
            generics.depth++;
        }
        generics.generic_class_procedures.swap(generic_class_procedures);
        generics.generic_class_procedure_access.swap(
            generic_class_procedure_access);
        later_generic_class_procedures.push_back(std::move(generics));
    }

    // Adds the generic bindings set aside by the procedures nested in the
    // program unit being completed, the scope of the outer procedures before
    // the scope of the inner ones. A derived type can only extend a type of
    // its own scope, of an enclosing scope or of another module, so its
    // parent then has all its bindings when its generic bindings are added
    // and the parent's generic bindings are merged. The exception is a
    // template nested in a module or main program: it completes before its
    // host adds the specific bindings of the host's types and the bindings
    // that name later module procedures, so a generic of a type in the
    // template or in its procedures cannot name those yet.
    void add_procedure_generic_class_procedures() {
        SymbolTable *unit_scope = current_scope;
        std::vector<LaterGenericClassProcedures> generics, others;
        for (auto &later : later_generic_class_procedures) {
            SymbolTable *s = later.scope;
            while (s != nullptr && s != unit_scope) s = s->parent;
            if (s == unit_scope) {
                generics.push_back(std::move(later));
            } else {
                others.push_back(std::move(later));
            }
        }
        later_generic_class_procedures.swap(others);
        std::stable_sort(generics.begin(), generics.end(),
            [](const LaterGenericClassProcedures &a,
                    const LaterGenericClassProcedures &b) {
                return a.depth < b.depth;
            });
        GenericClassProcedureScope unit_generics(*this);
        for (auto &later : generics) {
            current_scope = later.scope;
            generic_class_procedures.swap(later.generic_class_procedures);
            generic_class_procedure_access.swap(
                later.generic_class_procedure_access);
            try {
                add_generic_class_procedures();
            } catch (SemanticAbort &) {
                generic_class_procedures.clear();
                generic_class_procedure_access.clear();
                if (!compiler_options.continue_compilation) {
                    current_scope = unit_scope;
                    throw;
                }
            }
        }
        current_scope = unit_scope;
    }

    void add_later_module_procedure_bindings() {
        std::vector<LaterModuleProcedureBinding> bindings;
        bindings.swap(later_module_procedure_bindings);
        SymbolTable *scope = current_scope;
        for (auto &later : bindings) {
            current_scope = later.scope;
            ASR::Struct_t *clss = ASR::down_cast<ASR::Struct_t>(
                ASRUtils::symbol_get_past_external(
                    current_scope->resolve_symbol(later.dt_name)));
            class_procedures[later.dt_name][later.binding] = later.info;
            if (!later.attributes.empty()) {
                class_deferred_procedures[class_deferred_procedures_key(
                    later.dt_name, clss)][later.binding] = later.attributes;
            }
            try {
                add_class_procedures();
                check_overrides_of_later_binding(clss, later.binding);
            } catch (SemanticAbort &) {
                class_procedures.clear();
                class_deferred_procedures.clear();
                if (!compiler_options.continue_compilation) {
                    current_scope = scope;
                    throw;
                }
            }
        }
        current_scope = scope;
    }

    // The bindings of an extension of `clss` were checked against the
    // bindings they override when they were added. A binding `name` of
    // `clss` added later did not exist then, so the bindings that override
    // it are checked now. An extension of a type declared in a procedure is
    // declared in the same procedure or in a scope nested in it.
    void check_overrides_of_later_binding(ASR::Struct_t *clss,
            const std::string &name) {
        ASR::symbol_t *late = clss->m_symtab->get_symbol(name);
        if (late == nullptr
                || !ASR::is_a<ASR::StructMethodDeclaration_t>(*late)) {
            return;
        }
        std::function<void(SymbolTable*)> check_scope = [&](SymbolTable *scope) {
            for (auto &item : scope->get_scope()) {
                ASR::symbol_t *sym = item.second;
                if (ASR::is_a<ASR::Struct_t>(*sym)) {
                    ASR::Struct_t *ext = ASR::down_cast<ASR::Struct_t>(sym);
                    ASR::symbol_t *b = ext->m_symtab->get_symbol(name);
                    if (ext != clss && b != nullptr
                            && ASR::is_a<ASR::StructMethodDeclaration_t>(*b)) {
                        ASR::StructMethodDeclaration_t *binding =
                            ASR::down_cast<ASR::StructMethodDeclaration_t>(b);
                        if (ASRUtils::overridden_binding(*binding)
                                == ASR::down_cast<ASR::StructMethodDeclaration_t>(late)) {
                            check_class_procedure_override(ext, binding,
                                binding->base.base.loc);
                        }
                    }
                } else if (ASR::is_a<ASR::Function_t>(*sym)) {
                    check_scope(ASR::down_cast<ASR::Function_t>(sym)->m_symtab);
                } else if (ASR::is_a<ASR::Block_t>(*sym)) {
                    check_scope(ASR::down_cast<ASR::Block_t>(sym)->m_symtab);
                }
            }
        };
        check_scope(clss->m_symtab->parent);
    }

    void add_class_procedures() {
        for (auto &proc : class_procedures) {
            ASR::symbol_t* clss_sym = ASRUtils::symbol_get_past_external(
                current_scope->resolve_symbol(proc.first));
            ASR::Struct_t *clss = ASR::down_cast<ASR::Struct_t>(clss_sym);
            SymbolTable* proc_scope = ASRUtils::symbol_parent_symtab(clss_sym);
            for (auto &pname : proc.second) {
                auto &loc = pname.second["procedure"].loc;
                auto& cdf = class_deferred_procedures;
                bool is_pass = pname.second.count("pass");
                bool is_deferred = check_is_deferred(pname.first, clss);
                std::string new_dt_name = class_deferred_procedures_key(
                    proc.first, clss);
                bool is_nopass = (cdf.count(new_dt_name) && cdf[new_dt_name].count(pname.first) && cdf[new_dt_name][pname.first].count("nopass"));
                if (is_pass && is_nopass) {
                    diag.add(diag::Diagnostic("Pass and NoPass attributes cannot be provided together",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("pass specified here", { pname.second["pass"].loc} ),
                            diag::Label("nopass specified here", { cdf[new_dt_name][pname.first]["nopass"] })
                        }));
                    throw SemanticAbort();
                }

                ASR::symbol_t *proc_sym = proc_scope->resolve_symbol(pname.second["procedure"].name);
                if (proc_sym == nullptr && !is_deferred
                        && procedure_declared_later(pname.second["procedure"].name)
                            == ProcedureDeclaredLater::InModule) {
                    LaterModuleProcedureBinding later;
                    later.scope = current_scope;
                    later.dt_name = proc.first;
                    later.binding = pname.first;
                    later.info = pname.second;
                    if (cdf.count(new_dt_name) && cdf[new_dt_name].count(pname.first)) {
                        later.attributes = cdf[new_dt_name][pname.first];
                    }
                    later_module_procedure_bindings.push_back(later);
                    continue;
                }
                if (proc_sym != nullptr) {
                    proc_sym = designated_procedure(loc,
                        pname.second["procedure"].name, proc_sym, proc_scope);
                }
                // A binding names a module procedure or an external procedure
                // with an explicit interface, never an internal procedure.
                if (proc_sym == nullptr || (!is_deferred
                        && is_internal_procedure_target(proc_sym,
                            pname.second["procedure"].name))) {
                    if (is_deferred) {
                        diag.add(diag::Diagnostic(
                            "Interface must be specified for DEFERRED binding",
                            diag::Level::Error, diag::Stage::Semantic, {
                                diag::Label("", {cdf[new_dt_name][pname.first]["deferred"]})}));
                        throw SemanticAbort();
                    } else {
                        diag.add(diag::Diagnostic(
                            "'" + pname.second["procedure"].name + "' must be a module procedure"
                            " or an external procedure with an explicit interface",
                            diag::Level::Error, diag::Stage::Semantic, {
                                diag::Label("", {loc})}));
                        throw SemanticAbort();
                    }
                }
                ASR::symbol_t *resolved_proc_sym =
                    ASRUtils::symbol_get_past_external(proc_sym);
                if (resolved_proc_sym == nullptr
                        || !ASR::is_a<ASR::Function_t>(*resolved_proc_sym)) {
                    diag.add(diag::Diagnostic(
                        "a type-bound binding must name a procedure",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {loc})}));
                    if (compiler_options.continue_compilation) {
                        continue;
                    }
                    throw SemanticAbort();
                }
                ASR::Function_t* func = ASR::down_cast<ASR::Function_t>(
                    resolved_proc_sym);
                // FIXME: pname.second["procedure"].name is set to the UseSymbol remote_sym if there is no interface.
                //        If the UseSymbol remote_sym is declared in an interface and defined in another submodule, this throws on valid code
                // if (!is_deferred &&
                //     ASRUtils::get_FunctionType(*func)->m_deftype == ASR::deftypeType::Interface) {
                //     diag.add(diag::Diagnostic(
                //         "PROCEDURE(interface) should be declared DEFERRED",
                //         diag::Level::Error, diag::Stage::Semantic, {
                //             diag::Label("", {loc})}));
                //     throw SemanticAbort();
                // }
                Str s;
                s.from_str_view(pname.first);
                char *name = s.c_str(al);
                s.from_str_view(pname.second["procedure"].name);
                char *proc_name = s.c_str(al);
                char* pass_arg_name = nullptr;
                if( is_pass && pname.second["pass"].name.length() > 0) {
                    pass_arg_name = s2c(al, pname.second["pass"].name);
                }
                if (!is_nopass) {
                    ensure_matching_types_for_pass_obj_dum_arg(func, pass_arg_name, clss_sym, loc);
                }
                ASR::accessType access = pname.second["procedure"].access;
                ASR::asr_t *v = ASR::make_StructMethodDeclaration_t(al, loc,
                    clss->m_symtab, name, pass_arg_name,
                    proc_name, proc_sym, ASR::abiType::Source,
                    is_deferred, is_nopass, access);
                ASR::symbol_t *cls_proc_sym = ASR::down_cast<ASR::symbol_t>(v);
                clss->m_symtab->add_symbol(pname.first, cls_proc_sym);
                sync_pdt_specialization_symbols(clss, proc_scope);
            }
        }
        check_class_procedure_overrides();
        class_procedures.clear();
        class_deferred_procedures.clear();
    }

    // The name of the derived type that declares the binding `x` overrides.
    std::string overridden_binding_owner(
            const ASR::StructMethodDeclaration_t &x) {
        ASR::StructMethodDeclaration_t *base = ASRUtils::overridden_binding(x);
        if (base == nullptr || base->m_parent_symtab == nullptr) return "";
        ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(
            base->m_parent_symtab->asr_owner);
        return std::string(ASRUtils::symbol_name(owner));
    }

    // Points a rejected override back at the binding it failed to override,
    // which is what the type would have had if the override were absent.
    void adopt_overridden_binding(ASR::StructMethodDeclaration_t *x) {
        ASR::StructMethodDeclaration_t *base = ASRUtils::overridden_binding(*x);
        if (base == nullptr) return;
        x->m_proc = base->m_proc;
        x->m_proc_name = base->m_proc_name;
        x->m_self_argument = base->m_self_argument;
        x->m_is_nopass = base->m_is_nopass;
    }

    // Fortran 2018 7.5.7.3: an overriding type-bound procedure must have the
    // same interface as the one it overrides, apart from the passed-object
    // dummy argument. A dispatch through the parent type is compiled against
    // the parent's interface, so a mismatch calls the overriding procedure
    // with arguments it was not declared to take. This runs once every binding
    // has been added, because a parent declared in the same scoping unit is
    // not necessarily processed before the type extending it.
    void check_class_procedure_overrides() {
        for (auto &proc : class_procedures) {
            ASR::symbol_t* clss_sym = ASRUtils::symbol_get_past_external(
                current_scope->resolve_symbol(proc.first));
            if (clss_sym == nullptr || !ASR::is_a<ASR::Struct_t>(*clss_sym)) {
                continue;
            }
            ASR::Struct_t *clss = ASR::down_cast<ASR::Struct_t>(clss_sym);
            for (auto &pname : proc.second) {
                ASR::symbol_t *sym = clss->m_symtab->get_symbol(pname.first);
                if (sym == nullptr ||
                        !ASR::is_a<ASR::StructMethodDeclaration_t>(*sym)) {
                    continue;
                }
                check_class_procedure_override(clss,
                    ASR::down_cast<ASR::StructMethodDeclaration_t>(sym),
                    pname.second["procedure"].loc);
            }
        }
    }

    void check_class_procedure_override(ASR::Struct_t *clss,
            ASR::StructMethodDeclaration_t *binding, const Location &loc) {
        ASR::symbol_t *proc_sym = ASRUtils::symbol_get_past_external(
            binding->m_proc);
        if (proc_sym == nullptr || !ASR::is_a<ASR::Function_t>(*proc_sym)) {
            return;
        }
        std::string what = "Type bound procedure '" +
            std::string(binding->m_name) + "' of '" +
            std::string(clss->m_name) + "' overriding the binding of "
            "the same name in '" + overridden_binding_owner(*binding) +
            "'";
        ASRUtils::InterfaceMismatch m =
            ASRUtils::binding_override_mismatch(*binding,
                ASR::down_cast<ASR::Function_t>(proc_sym), what, true);
        if (m.mismatch) {
            diag.add(diag::Diagnostic(m.message,
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {loc})}));
            if (!compiler_options.continue_compilation) {
                throw SemanticAbort();
            }
            // Continuing means the rest of the file still has to be
            // walked, and every later stage assumes a binding it can
            // dispatch through. Leaving this one in place hands them a
            // procedure the parent's interface does not describe, so
            // the type keeps the binding it inherited instead.
            adopt_overridden_binding(binding);
        }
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

        bool load_submodules = (!compiler_options.separate_compilation && in_program);
        if (!t) {
            t = (ASR::symbol_t*)(ASRUtils::load_module(al, tu_symtab,
                msym, x.base.base.loc, used.intrinsic, loaded_submodules, compiler_options.po, !diag.has_error(),
                [&](const std::string &msg, const Location &loc) {
                    diag.add(diag::Diagnostic(
                        msg, diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {loc})}));
                    throw SemanticAbort();
            }, lm, compiler_options.separate_compilation, load_submodules));
        } else {
            if (!ASR::is_a<ASR::Module_t>(*t)) {
                diag.add(diag::Diagnostic(
                    "The symbol '" + msym + "' must be a module",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {x.base.base.loc})}));
                throw SemanticAbort();
            }
            ASR::Module_t* mod = ASR::down_cast<ASR::Module_t>(t);
            if (load_submodules) {
                ASRUtils::load_dependent_submodules(al, tu_symtab, mod, x.base.base.loc,
                                                    loaded_submodules, compiler_options.po, !diag.has_error(),
                                                    [&](const std::string &msg, const Location &loc) {
                                                        diag.add(diag::Diagnostic(
                                                            msg, diag::Level::Error, diag::Stage::Semantic, {
                                                                diag::Label("", {loc})}));
                                                        throw SemanticAbort();
                                                    }, lm);

                // Create a temporary TranslationUnit just for fixing the symbols
                ASR::asr_t *orig_asr_owner = tu_symtab->asr_owner;
                ASR::TranslationUnit_t *tu
                    = ASR::down_cast2<ASR::TranslationUnit_t>(ASR::make_TranslationUnit_t(al, x.base.base.loc,
                        tu_symtab, nullptr, 0, nullptr));

                // Fix all external symbols and update dependencies
                ASRUtils::fix_translation_unit(al, tu, tu_symtab, !diag.has_error());
                tu_symtab->asr_owner = orig_asr_owner;
            }
        }
        ASR::Module_t *m = ASR::down_cast<ASR::Module_t>(t);
        this->import_use_symbols(m, x);
    }

    void visit_GenericName(const AST::GenericName_t& x) {
        std::string generic_name = to_lower(std::string(x.m_name));
        ASR::accessType access = binding_dflt_access;
        for (size_t i = 0; i < x.n_attr; i++) {
            if (AST::is_a<AST::SimpleAttribute_t>(*x.m_attr[i])) {
                AST::simple_attributeType attr = AST::down_cast<
                    AST::SimpleAttribute_t>(x.m_attr[i])->m_attr;
                if (attr == AST::simple_attributeType::AttrPrivate) {
                    access = ASR::accessType::Private;
                } else if (attr == AST::simple_attributeType::AttrPublic) {
                    access = ASR::accessType::Public;
                }
            }
        }
        generic_class_procedure_access[dt_name][generic_name] = access;
        for( size_t i = 0; i < x.n_names; i++ ) {
            std::string x_m_name = std::string(x.m_names[i]);
            generic_class_procedures[dt_name][generic_name].push_back(to_lower(x_m_name));
        }
    }

    void visit_GenericAssignment(const AST::GenericAssignment_t& x) {
        std::string generic_name = "~assign";
        for( size_t i = 0; i < x.n_names; i++ ) {
            std::string x_m_name = std::string(x.m_names[i]);
            generic_class_procedures[dt_name][generic_name].push_back(to_lower(x_m_name));
        }
    }

    void visit_GenericOperator(const AST::GenericOperator_t &x) {
        std::string generic_name = intrinsic2str[x.m_op];
        for( size_t i = 0; i < x.n_names; i++ ) {
            std::string x_m_name = std::string(x.m_names[i]);
            generic_class_procedures[dt_name][generic_name].push_back(
                to_lower(x_m_name));
        }
    }

    void visit_GenericWrite(const AST::GenericWrite_t &x) {
        // this can only either be "~write_formatted" or "~write_unformatted"
        std::string generic_name = "~write_" + to_lower(std::string(x.m_id));
        for (size_t i = 0; i < x.n_names; i++) {
            std::string x_m_name = std::string(x.m_names[i]);
            generic_class_procedures[dt_name][generic_name].push_back(
                to_lower(x_m_name)
            );
        }
    }

    void visit_GenericRead(const AST::GenericRead_t &x) {
        std::string generic_name = "~read_" + to_lower(std::string(x.m_id));
        for (size_t i = 0; i < x.n_names; i++) {
            std::string x_m_name = std::string(x.m_names[i]);
            generic_class_procedures[dt_name][generic_name].push_back(
                to_lower(x_m_name)
            );
        }
    }

    void visit_GenericDefinedOperator(const AST::GenericDefinedOperator_t &x) {
        std::string generic_name = "~def_op~" + std::string(x.m_optype);
        for( size_t i = 0; i < x.n_names; i++ ) {
            std::string x_m_name = std::string(x.m_names[i]);
            generic_class_procedures[dt_name][generic_name].push_back(
                to_lower(x_m_name));
        }
    }

    // Declares one deferred procedure named `name`, whose interface is the
    // already declared procedure `iface_fn`. R1622 borrows an interface instead
    // of defining one, so the interface is duplicated into this scope under the
    // declared name and then given the flags that the spellings which define
    // the interface in place (a bare subprogram of a requirement, or an
    // interface body) give a deferred procedure: an Implementation, because the
    // deferred procedure is not itself an interface to some other procedure,
    // and deterministic and side effect free, because every instantiation
    // argument it can be bound to is.
    void declare_deferred_procedure(const std::string &name,
            ASR::Function_t *iface_fn, const Location &loc) {
        ASRUtils::SymbolDuplicator duplicator(al);
        ASR::symbol_t *proc = duplicator.duplicate_Function(iface_fn,
            current_scope);
        if (!proc) {
            diag.add(diag::Diagnostic(
                "the interface of the deferred procedure '" + name
                + "' is too complex to be copied",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {loc})}));
            throw SemanticAbort();
        }
        ASR::Function_t *proc_fn = ASR::down_cast<ASR::Function_t>(proc);
        proc_fn->base.base.loc = loc;
        proc_fn->m_name = s2c(al, name);
        proc_fn->m_access = dflt_access;
        proc_fn->m_deterministic = true;
        proc_fn->m_side_effect_free = true;
        ASR::FunctionType_t *proc_type = ASRUtils::get_FunctionType(proc_fn);
        proc_type->m_deftype = ASR::deftypeType::Implementation;
        proc_type->m_is_restriction = is_requirement;
        current_scope->add_symbol(name, proc);
    }

    // F2028 R1622 (J3/26-007r1, 16.4.1.4):
    //     deferred-proc-decl-stmt is DEFERRED PROCEDURE ( interface-name )
    //                                [ :: ] deferred-proc-name-list
    // Every name of the list is declared as a deferred procedure with the
    // interface that interface-name names, instead of one spelled out in place.
    void visit_DeferredProcedure(const AST::DeferredProcedure_t &x) {
        // A deferred procedure is a deferred argument, so the statement only
        // has a meaning in a scoping unit that has deferred arguments: a
        // requirement, a template or a templated procedure.
        if (!has_deferred_args) {
            diag.add(diag::Diagnostic(
                "a deferred procedure can only be declared in a requirement, "
                "a template or a templated procedure",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {x.base.base.loc})}));
            throw SemanticAbort();
        }
        std::string iface_name = to_lower(x.m_interface_name);
        ASR::symbol_t *iface_sym = current_scope->resolve_symbol(iface_name);
        if (!iface_sym) {
            diag.add(diag::Diagnostic(
                "the interface '" + iface_name + "' is not declared",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {x.base.base.loc})}));
            throw SemanticAbort();
        }
        iface_sym = designated_procedure(x.base.base.loc, iface_name, iface_sym,
            current_scope);
        ASR::symbol_t *iface = ASRUtils::symbol_get_past_external(iface_sym);
        if (!iface || !ASR::is_a<ASR::Function_t>(*iface)) {
            // A name that is not a procedure with an explicit interface, or
            // that is a generic name, cannot serve as an interface-name.
            diag.add(diag::Diagnostic(
                "'" + iface_name + "' is not an interface",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {x.base.base.loc}),
                    diag::Label("declared here", {iface_sym->base.loc}, false)
                }));
            throw SemanticAbort();
        }
        ASR::Function_t *iface_fn = ASR::down_cast<ASR::Function_t>(iface);
        for (size_t i=0; i<x.n_names; i++) {
            std::string name = to_lower(x.m_names[i].m_arg);
            // C1622: a deferred-proc-name shall be the name of a deferred
            // procedure, that is a deferred argument of the scoping unit.
            if (std::find(deferred_args.begin(), deferred_args.end(), name)
                    == deferred_args.end()) {
                diag.add(diag::Diagnostic(
                    "'" + name + "' is not a deferred argument of '"
                    + deferred_args_owner + "'",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {x.m_names[i].loc})}));
                throw SemanticAbort();
            }
            ASR::symbol_t *orig_decl = current_scope->get_symbol(name);
            if (orig_decl != nullptr) {
                // add_symbol asserts the name is free, so report the duplicate
                // here rather than letting invalid input reach the assertion.
                diag.add(diag::Diagnostic(
                    "Symbol is already declared in the same scope",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("redeclaration", {x.m_names[i].loc}),
                        diag::Label("original declaration",
                            {orig_decl->base.loc}, false)
                    }));
                throw SemanticAbort();
            }
            declare_deferred_procedure(name, iface_fn, x.m_names[i].loc);
        }
    }

    // R1634 (J3/26-007r1, 16.6.1): a requirement-specification is only a
    // deferred-arg-decl-stmt or an interface-block. A deferred type and a
    // deferred interface are other kinds of AST node, and a deferred constant
    // (R1618) is a Declaration node that carries the `deferred` attribute, so
    // any other type declaration, such as `integer :: c` or `type(t) :: c`,
    // declares something that is not a deferred argument and is rejected
    // here, where it is written. A statement without a type (an access
    // statement or another attribute statement) is not checked here.
    void check_requirement_specification(AST::decl_stmt_t &item,
            const std::string &requirement_name,
            const std::vector<std::string> &requirement_args) {
        if (!AST::is_a<AST::Declaration_t>(item)) return;
        AST::Declaration_t &decl = *AST::down_cast<AST::Declaration_t>(&item);
        if (decl.m_vartype == nullptr || is_deferred_const_decl(decl)) return;
        for (size_t i = 0; i < decl.n_syms; i++) {
            std::string name = to_lower(decl.m_syms[i].m_name);
            std::string msg;
            if (std::find(requirement_args.begin(), requirement_args.end(),
                    name) != requirement_args.end()) {
                msg = "'" + name + "' is a deferred argument of requirement '"
                      + requirement_name + "', so it must be declared as a"
                      " deferred type, a deferred constant or a deferred"
                      " procedure";
            } else {
                msg = "'" + name + "' is not a deferred argument of '"
                      + requirement_name + "'";
            }
            diag.add(diag::Diagnostic(msg, diag::Level::Error,
                diag::Stage::Semantic, {
                    diag::Label("", {decl.m_syms[i].loc})}));
            throw SemanticAbort();
        }
    }

    void visit_Requirement(const AST::Requirement_t &x) {
        IgnoreTkrScope ignore_tkr_scope(*this, false);
        // The Fortran 2028 working draft (J3/26-007r1) contradicts itself
        // here, so this is a deliberate choice, not a settled rule. R1605
        // lists `requirement-construct` as one of the things a template
        // construct may contain, while C1636 (16.6.1) says a requirement
        // construct shall only appear in the specification part of a main
        // program or module. The two cannot both hold. C1636 is followed
        // because rejecting is reversible, whereas accepting code the
        // standard may forbid creates a compatibility burden if J3 resolves
        // it the other way. A submodule and a subprogram are not in C1636's
        // list either, so a requirement is rejected there as well. If J3
        // resolves in favour of R1605, allow ScopingUnitKind::Template here.
        if (scoping_unit_kind != ScopingUnitKind::Module
                && scoping_unit_kind != ScopingUnitKind::Program) {
            diag.add(diag::Diagnostic(
                "a requirement can only be declared in the specification part "
                "of a main program or a module",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {x.base.base.loc})}));
            throw SemanticAbort();
        }
        RequirementScope requirement_scope(*this);
        ScopingUnitScope scoping_unit_scope(*this, ScopingUnitKind::Other);
        PendingAttributeScope pending_attribute_scope(*this);

        std::vector<std::string> requirement_args;
        for (size_t i=0; i<x.n_namelist; i++) {
            requirement_args.push_back(to_lower(x.m_namelist[i].m_arg));
        }
        DeferredArgScope deferred_arg_scope(*this, to_lower(x.m_name),
            requirement_args, true);

        SymbolTable *parent_scope = current_scope;
        TemplateLocalStateScope requirement_state(*this);

        SetChar args;
        args.reserve(al, x.n_namelist);
        {
            std::map<std::string, Location> seen_args;
            for (size_t i=0; i<x.n_namelist; i++) {
                std::string arg = to_lower(x.m_namelist[i].m_arg);
                auto it = seen_args.find(arg);
                if (it != seen_args.end()) {
                    diag.add(Diagnostic(
                        "Parameter '" + arg + "' is declared more than once in "
                        "requirement '" + to_lower(x.m_name) + "'",
                        Level::Error, Stage::Semantic, {
                            Label("first declared here", {it->second}),
                            Label("redeclared here", {x.m_namelist[i].loc})
                        }
                    ));
                    throw SemanticAbort();
                }
                seen_args[arg] = x.m_namelist[i].loc;
            }
        }
        for (size_t i=0; i<x.n_namelist; i++) {
            std::string arg = to_lower(x.m_namelist[i].m_arg);
            args.push_back(al, s2c(al, arg));
            current_procedure_args.push_back(arg);
        }

        Vec<ASR::require_instantiation_t*> reqs;
        reqs.reserve(al, x.n_items);
        // A REQUIRE statement whose actual argument is not one of this
        // requirement's parameters (an intrinsic or derived type, or a
        // constant expression) binds that actual into the requirement's
        // scope under its own name. Such a symbol is part of the requirement
        // reference, not a declaration of the requirement, so remember it
        // for the parameter check below.
        std::set<std::string> require_actuals;
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            if (AST::is_a<AST::Require_t>(*x.m_items[i])) {
                AST::Require_t *r = AST::down_cast<AST::Require_t>(x.m_items[i]);
                for (size_t i=0; i<r->n_reqs; i++) {
                    std::set<std::string> before;
                    for (auto &item: current_scope->get_scope()) {
                        before.insert(item.first);
                    }
                    visit_unit_require(*r->m_reqs[i]);
                    for (auto &item: current_scope->get_scope()) {
                        if (before.find(item.first) == before.end()) {
                            require_actuals.insert(item.first);
                        }
                    }
                    reqs.push_back(al, ASR::down_cast<ASR::require_instantiation_t>(tmp));
                    tmp = nullptr;
                }
            } else {
                check_requirement_specification(*x.m_items[i],
                    to_lower(x.m_name), requirement_args);
                this->visit_decl_stmt(*x.m_items[i]);
            }
        }
        for (size_t i=0; i<x.n_funcs; i++) {
            this->visit_program_unit(*x.m_funcs[i]);
        }
        validate_pending_contiguous();

        bool undeclared_arg = false;
        for (size_t i=0; i<x.n_namelist; i++) {
            std::string arg = to_lower(x.m_namelist[i].m_arg);
            if (!current_scope->get_symbol(arg)) {
                diag.add(Diagnostic(
                    "requirement argument '" + arg + "' has not been "
                    "declared in requirement '" + to_lower(x.m_name) + "'",
                    Level::Error, Stage::Semantic, {
                        Label("", {x.m_namelist[i].loc})
                    }
                ));
                undeclared_arg = true;
            }
            current_procedure_args.push_back(arg);
        }
        if (undeclared_arg) {
            throw SemanticAbort();
        }

        for (auto &item: current_scope->get_scope()) {
            // An abstract interface (NOTE 2 of 16.6.1, J3/26-007r1) is a
            // local entity of the requirement, not a deferred argument, so
            // its name does not have to be one of the requirement's
            // parameters.
            if (ASR::is_a<ASR::Function_t>(*item.second)
                    && ASRUtils::get_FunctionType(
                        ASR::down_cast<ASR::Function_t>(item.second))->m_deftype
                        == ASR::deftypeType::Interface) {
                continue;
            }
            std::string sym = item.first;
            bool defined = require_actuals.find(sym) != require_actuals.end();
            for (size_t i=0; i<x.n_namelist; i++) {
                std::string arg = to_lower(x.m_namelist[i].m_arg);
                if (sym.compare(arg) == 0) {
                    defined = true;
                }
            }
            if (!defined) {
                diag.add(diag::Diagnostic(
                    "Symbol " + sym + " is not declared in "
                    + to_lower(x.m_name) + "'s parameters",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {x.base.base.loc})}));
                throw SemanticAbort();
            }
        }

        add_overloaded_procedures();

        ASR::asr_t *req = ASR::make_Requirement_t(al, x.base.base.loc,
            current_scope, s2c(al, to_lower(x.m_name)), args.p, args.size(),
            reqs.p, reqs.size());

        parent_scope->add_symbol(to_lower(x.m_name), ASR::down_cast<ASR::symbol_t>(req));
    }

    void visit_Require(const AST::Require_t &x) {
        for (size_t i=0; i<x.n_reqs; i++) {
            visit_unit_require(*x.m_reqs[i]);
        }
    }

    void visit_UnitRequire(const AST::UnitRequire_t &x) {
        std::string require_name = to_lower(x.m_name);
        ASR::symbol_t *req0 = ASRUtils::symbol_get_past_external(
            current_scope->resolve_symbol(require_name));

        if (!req0 || !ASR::is_a<ASR::Requirement_t>(*req0)) {
            diag.add(diag::Diagnostic(
                "No requirement '" + require_name+ "' is defined",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {x.base.base.loc})}));
            throw SemanticAbort();
        }

        ASR::Requirement_t *req = ASR::down_cast<ASR::Requirement_t>(req0);

        // R1630: the arguments may be given by keyword, so match them against
        // the requirement's deferred-argument list before using them
        Vec<AST::decl_attribute_t*> ordered_args = match_instantiation_args(
            x.m_namelist, x.n_namelist, req->m_args, req->n_args,
            "The number of parameters passed to '" + require_name
                + "' is not correct", x.base.base.loc);

        std::map<std::string, std::pair<ASR::ttype_t*, ASR::symbol_t*>> type_subs;

        SetChar args;
        args.reserve(al, ordered_args.size());

        // The arguments are renamed in two passes. A deferred type of the
        // requirement may be referenced by any of its deferred procedures,
        // no matter where that type sits in the argument list, so every type
        // argument has to be bound into `type_subs` before the first
        // procedure argument is renamed. Doing both in a single pass leaves
        // `type_subs` incomplete for a procedure that precedes a type it
        // uses.
        //
        // Both passes walk `ordered_args`, not the namelist as written: a
        // keyword argument list is already permuted into deferred-argument
        // order by match_instantiation_args above, so index `i` corresponds
        // to `req->m_args[i]` either way.
        std::vector<std::string> req_args(ordered_args.size());
        std::vector<ASR::symbol_t*> param_syms(ordered_args.size());
        std::vector<bool> is_type_arg(ordered_args.size(), false);

        for (size_t i=0; i<ordered_args.size(); i++) {
            AST::decl_attribute_t *attr = ordered_args[i];

            std::string req_param = req->m_args[i];
            std::string req_arg = "";

            if (AST::is_a<AST::AttrName_t>(*attr)) {
                AST::AttrName_t *attr_name = AST::down_cast<AST::AttrName_t>(attr);
                req_arg = to_lower(attr_name->m_name);
                if (std::find(current_procedure_args.begin(),
                        current_procedure_args.end(),
                        req_arg) == current_procedure_args.end()
                        && !current_scope->get_symbol(req_arg)) {
                    diag.add(diag::Diagnostic(
                        "Parameter '" + req_arg + "' was not declared",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {x.base.base.loc})}));
                    throw SemanticAbort();
                }
            } else if (AST::is_a<AST::AttrType_t>(*attr)) {
                Vec<ASR::dimension_t> dims;
                dims.reserve(al, 0);
                ASR::symbol_t *type_declaration;
                ASR::ttype_t *ttype = determine_type(attr->base.loc, req_param,
                    attr, false, false, dims, nullptr, type_declaration, current_procedure_abi_type);

                req_arg = ASRUtils::type_to_str_fortran_symbol(ttype, type_declaration);
                // A REQUIRE statement passes instantiation arguments too
                // (16.5.5.1), so C1628 applies to them as well.
                ASR::symbol_t *req_param_sym = (req->m_symtab)->get_symbol(req_param);
                ASR::ttype_t *req_param_type = req_param_sym
                    ? ASRUtils::symbol_type(req_param_sym) : nullptr;
                if (req_param_type) {
                    ASR::symbol_t *arg_decl = nullptr;
                    if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(ttype))) {
                        arg_decl = type_declaration;
                    }
                    check_instantiation_arg_type(req_param_type, req_param, ttype,
                        arg_decl, attr->base.loc);
                }
                type_subs[req_param].first = ttype;
            } else if (AST::is_a<AST::AttrExpr_t>(*attr)) {
                // A REQUIRE statement passes instantiation arguments too
                // (R1630), so a constant expression corresponds to a
                // deferred constant of the requirement
                ASR::symbol_t *const_arg = make_instantiation_const_arg(
                    *AST::down_cast<AST::AttrExpr_t>(attr), req_param,
                    (req->m_symtab)->get_symbol(req_param), current_scope);
                req_arg = ASRUtils::symbol_name(const_arg);
            } else {
                diag.add(diag::Diagnostic(
                    "unsupported argument in require statement",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {attr->base.loc})}));
                throw SemanticAbort();
            }

            ASR::symbol_t *param_sym = (req->m_symtab)->get_symbol(req_param);
            req_args[i] = req_arg;
            param_syms[i] = param_sym;
            is_type_arg[i] = param_sym && ASR::is_a<ASR::Variable_t>(*param_sym);
            context_map[req_param] = req_arg;
            args.push_back(al, s2c(al, req_arg));
        }

        // Pass 1: the deferred types, completing `type_subs`.
        for (size_t i=0; i<ordered_args.size(); i++) {
            if (is_type_arg[i]) {
                rename_symbol(al, type_subs, current_scope, req_args[i], param_syms[i]);
            }
        }

        // Pass 2: the deferred procedures, whose signatures may mention any
        // of the types bound above.
        for (size_t i=0; i<ordered_args.size(); i++) {
            if (!is_type_arg[i]) {
                rename_symbol(al, type_subs, current_scope, req_args[i], param_syms[i]);
            }
        }

        // adding custom operators
        for (auto &item: req->m_symtab->get_scope()) {
            if (ASR::is_a<ASR::CustomOperator_t>(*item.second)) {
                ASR::CustomOperator_t *c_op = ASR::down_cast<ASR::CustomOperator_t>(item.second);

                // may not need to add new custom operators if another requires already got an interface
                Vec<ASR::symbol_t*> symbols;
                symbols.reserve(al, c_op->n_procs);
                for (size_t i=0; i<c_op->n_procs; i++) {
                    ASR::symbol_t *proc = c_op->m_procs[i];
                    std::string new_proc_name = context_map[ASRUtils::symbol_name(proc)];
                    proc = current_scope->resolve_symbol(new_proc_name);
                    symbols.push_back(al, proc);
                }

                ASR::symbol_t *new_c_op = ASR::down_cast<ASR::symbol_t>(ASR::make_CustomOperator_t(
                    al, c_op->base.base.loc, current_scope,
                    s2c(al, c_op->m_name), symbols.p, symbols.size(), c_op->m_access));
                current_scope->add_symbol(c_op->m_name, new_c_op);
            }
        }

        tmp = ASR::make_Require_t(al, x.base.base.loc, s2c(al, require_name),
            args.p, args.size());

        context_map.clear();
    }

    // C1603 and C1604 (J3/26-007r1, 16.1.1): if a template-specification is a
    // type declaration statement it shall specify the PARAMETER attribute, and
    // if it is a procedure declaration statement it shall not specify the
    // POINTER attribute. A template specification part can therefore not
    // declare a variable or a procedure pointer.
    //
    // Only the items between the `template` statement and `contains` are
    // template-specifications (R1606); the contained procedures are ordinary
    // subprogram bodies and may declare locals, so this is called from the loop
    // over the specification part only.
    //
    // A deferred argument declaration (R1615) is not a template-specification
    // either: `deferred type :: t` is a DerivedType node and `require ::` is a
    // Require node, so neither reaches here, and a deferred constant (R1618)
    // specifies PARAMETER, which C1618 requires and which returns below. A
    // plain declaration of a deferred argument used to be LFortran's spelling
    // of a deferred constant; it is rejected here, with the message that names
    // the standard spelling.
    void check_template_specification(AST::decl_stmt_t *item,
            const std::vector<std::string> &deferred_args) {
        if (!AST::is_a<AST::Declaration_t>(*item)) return;
        AST::Declaration_t &decl = *AST::down_cast<AST::Declaration_t>(item);
        // An access statement such as `private` or `public :: s` carries no
        // type, and is allowed by R1606.
        if (decl.m_vartype == nullptr) return;
        AST::AttrType_t *type = AST::is_a<AST::AttrType_t>(*decl.m_vartype)
            ? AST::down_cast<AST::AttrType_t>(decl.m_vartype) : nullptr;
        bool is_procedure_decl = type
            && type->m_type == AST::decl_typeType::TypeProcedure;
        bool has_parameter = false;
        bool has_pointer = false;
        for (size_t i = 0; i < decl.n_attributes; i++) {
            if (!AST::is_a<AST::SimpleAttribute_t>(*decl.m_attributes[i])) continue;
            AST::SimpleAttribute_t *sa = AST::down_cast<AST::SimpleAttribute_t>(
                decl.m_attributes[i]);
            if (sa->m_attr == AST::simple_attributeType::AttrParameter) {
                has_parameter = true;
            } else if (sa->m_attr == AST::simple_attributeType::AttrPointer) {
                has_pointer = true;
            }
        }
        if (is_procedure_decl ? !has_pointer : has_parameter) return;
        for (size_t i = 0; i < decl.n_syms; i++) {
            std::string name = to_lower(decl.m_syms[i].m_name);
            bool is_deferred_arg = std::find(deferred_args.begin(),
                deferred_args.end(), name) != deferred_args.end();
            std::string msg;
            if (is_deferred_arg && !is_procedure_decl) {
                msg = deferred_const_spelling_msg(name);
            } else if (is_procedure_decl) {
                msg = "a template specification part cannot declare a"
                      " procedure pointer, so '" + name + "' must not have the"
                      " pointer attribute";
            } else {
                msg = "a template specification part cannot declare a"
                      " variable, so '" + name + "' must have the parameter"
                      " attribute";
            }
            diag.add(diag::Diagnostic(msg, diag::Level::Error,
                diag::Stage::Semantic, {
                    diag::Label("", {decl.m_syms[i].loc})}));
            throw SemanticAbort();
        }
    }

    void visit_Template(const AST::Template_t &x){
        IgnoreTkrScope ignore_tkr_scope(*this, false);
        // C1601 (J3/26-007r1, 16.1.1): a template construct shall only appear
        // in the specification part of a main program, a module or a template
        // construct. A submodule is deliberately not in that list.
        if (scoping_unit_kind != ScopingUnitKind::Module
                && scoping_unit_kind != ScopingUnitKind::Program
                && scoping_unit_kind != ScopingUnitKind::Template) {
            diag.add(diag::Diagnostic(
                "a template can only be declared in the specification part of "
                "a main program, a module or another template",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {x.base.base.loc})}));
            throw SemanticAbort();
        }
        ScopingUnitScope scoping_unit_scope(*this, ScopingUnitKind::Template);
        PendingAttributeScope pending_attribute_scope(*this);
        TemplateDefinitionScope template_definition_scope(*this, true);
        std::string template_name = to_lower(std::string(x.m_name));
        std::vector<std::string> template_args;
        for (size_t i=0; i<x.n_namelist; i++) {
            template_args.push_back(to_lower(x.m_namelist[i]));
        }
        DeferredArgScope deferred_arg_scope(*this, template_name, template_args, true);
        SymbolTable *parent_scope = current_scope;
        TemplateLocalStateScope template_state(*this);
        is_template = true;
        ContainedProcedureScope contained_procedures(*this, x.m_contains, x.n_contains);
        contained_procedures.is_template = true;
        // The type-bound procedures and generic bindings of the derived types
        // declared in the template are added in the template's scope; those
        // of the host's types are added once the host is complete.
        ClassProcedureScope class_procedure_scope(*this);
        GenericClassProcedureScope generic_class_procedure_scope(*this);
        DeferredProcedureComponentValueScope deferred_component_value_scope(*this);

        std::vector<std::string> deferred_args;
        for (size_t i=0; i<x.n_namelist; i++) {
            deferred_args.push_back(to_lower(x.m_namelist[i]));
            current_procedure_args.push_back(deferred_args.back());
        }

        Vec<ASR::require_instantiation_t*> reqs;
        reqs.reserve(al, x.n_items);
        // For interface and type parameters (derived type)
        //
        // Recover per item, as the module visitor does. The Template symbol is
        // only added at the end of this function, so letting a SemanticAbort
        // escape would leave the module without it while --continue-compilation
        // carries on -- and the body visitor would then have no template to
        // visit the body of.
        for (size_t i=0; i<x.n_items; i++) {
            if (!AST::is_kind(*x.m_items[i], AST::DeclStmtKind::Declaration)) continue;
            try {
                check_template_specification(x.m_items[i], deferred_args);
                if (AST::is_a<AST::Require_t>(*x.m_items[i])) {
                    AST::Require_t *r = AST::down_cast<AST::Require_t>(x.m_items[i]);
                    for (size_t i=0; i<r->n_reqs; i++) {
                        visit_unit_require(*r->m_reqs[i]);
                        reqs.push_back(al, ASR::down_cast<ASR::require_instantiation_t>(tmp));
                        tmp = nullptr;
                    }
                } else {
                    this->visit_decl_stmt(*x.m_items[i]);
                }
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
            }
        }

        // The deferred arguments are not dummy arguments of the template's
        // procedures, whose entities of the same name are local.
        validate_pending_contiguous();
        current_procedure_args.clear();
        for (size_t i=0; i<x.n_contains; i++) {
            SymbolTable *template_scope = current_scope;
            try {
                visit_program_unit(*x.m_contains[i]);
            } catch (SemanticAbort &e) {
                if ( !compiler_options.continue_compilation ) throw e;
                // An abort in the declarations of a procedure leaves its scope
                // current.
                current_scope = template_scope;
            }
        }
        // A procedure dummy of a template procedure can take its interface
        // from a procedure of the template defined after it.
        resolve_proc_pointer_placeholders();

        SetChar args;
        args.reserve(al, x.n_namelist);
        for (size_t i=0; i<x.n_namelist; i++) {
            std::string arg = to_lower(x.m_namelist[i]);
            args.push_back(al, s2c(al, arg));
            ASR::symbol_t *s = current_scope->get_symbol(arg);
            if (!s) {
                diag.add(diag::Diagnostic(
                    "Template argument " + arg  + " has not been"
                    " declared in template specification.",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {x.base.base.loc})}));
                throw SemanticAbort();
            }
        }

        add_overloaded_procedures();
        add_class_procedures();
        add_generic_class_procedures();
        add_procedure_generic_class_procedures();
        try {
            add_assignment_procedures();
        } catch (SemanticAbort &) {
            if (!compiler_options.continue_compilation) throw;
        }

        ASR::asr_t *temp = ASR::make_Template_t(al, x.base.base.loc,
            current_scope, s2c(al, template_name), args.p, args.size(), reqs.p, reqs.size());

        parent_scope->add_symbol(template_name, ASR::down_cast<ASR::symbol_t>(temp));
        SymbolTable *template_scope = current_scope;
        current_scope = parent_scope;

        // The specification part of the template itself, checked once the
        // template is complete; `template_state` restores the enclosing
        // context on either exit.
        check_no_save_in_template(template_scope);
    }

    // C1628 of the Fortran 2028 working draft (J3/26-007r1, 16.5.5.2): "A
    // type-spec that is a instantiation-arg shall specify an extensible type if
    // its corresponding deferred type has the EXTENSIBLE attribute. It shall not
    // specify an abstract type unless its corresponding deferred type has the
    // ABSTRACT attribute." `deferred_attr` is the effective attribute of the
    // deferred type, in which Abstract already implies Extensible (16.4.1.2
    // paragraph 2). `arg_decl` is the derived type the instantiation argument
    // names, or nullptr when the argument is not of derived type.
    void check_instantiation_arg_type(ASR::ttype_t *param_type,
            const std::string &param, ASR::ttype_t *arg_type,
            ASR::symbol_t *arg_decl, const Location &loc) {
        if (!param_type || !ASRUtils::is_type_parameter(*param_type)) return;
        ASR::deferred_type_attrType deferred_attr = ASR::down_cast<ASR::TypeParameter_t>(
            ASRUtils::get_type_parameter(
                ASRUtils::type_get_past_pointer(param_type)))->m_deferred_attr;
        ASR::Struct_t *st = nullptr;
        if (arg_decl) {
            ASR::symbol_t *arg_sym = ASRUtils::symbol_get_past_external(arg_decl);
            if (ASR::is_a<ASR::Struct_t>(*arg_sym)) {
                st = ASR::down_cast<ASR::Struct_t>(arg_sym);
            }
        }
        // 7.5.7 paragraph 1: a derived type that has neither the BIND attribute
        // nor the SEQUENCE attribute is an extensible type. Nothing else is, so
        // an intrinsic type never satisfies the EXTENSIBLE requirement.
        bool arg_is_extensible = st != nullptr && !st->m_is_sequence
            && st->m_abi != ASR::abiType::BindC;
        std::string arg_str = ASRUtils::type_to_str_fortran_symbol(arg_type, arg_decl);
        if (deferred_attr != ASR::deferred_type_attrType::NonExtensible
                && !arg_is_extensible) {
            diag.add(diag::Diagnostic(
                "deferred type '" + param + "' is extensible, so its instantiation "
                "argument must be an extensible derived type, not " + arg_str,
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {loc})}));
            throw SemanticAbort();
        }
        if (deferred_attr != ASR::deferred_type_attrType::Abstract
                && st != nullptr && st->m_is_abstract) {
            diag.add(diag::Diagnostic(
                "deferred type '" + param + "' is not abstract, so its "
                "instantiation argument must not be the abstract type " + arg_str,
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {loc})}));
            throw SemanticAbort();
        }
    }

    // The specific procedures of a generic spec or a named generic interface.
    static void get_generic_procs(ASR::symbol_t *generic,
            ASR::symbol_t **&procs, size_t &n_procs) {
        if (ASR::is_a<ASR::CustomOperator_t>(*generic)) {
            ASR::CustomOperator_t *op = ASR::down_cast<ASR::CustomOperator_t>(generic);
            procs = op->m_procs;
            n_procs = op->n_procs;
        } else {
            ASR::GenericProcedure_t *gp = ASR::down_cast<ASR::GenericProcedure_t>(generic);
            procs = gp->m_procs;
            n_procs = gp->n_procs;
        }
    }

    // A generic spec or a named generic interface of a template can be
    // instantiated when it is an interface block of the template's own
    // procedures. A named generic interface may also extend the generic
    // interface of the same name of the template's host, whose specific
    // procedures it then includes.
    bool is_instantiable_generic_spec(ASR::symbol_t *generic,
            ASR::Template_t *temp) {
        if (!ASR::is_a<ASR::CustomOperator_t>(*generic)
                && !ASR::is_a<ASR::GenericProcedure_t>(*generic)) {
            return false;
        }
        ASR::symbol_t **procs;
        size_t n_procs;
        get_generic_procs(generic, procs, n_procs);
        for (size_t j = 0; j < n_procs; j++) {
            if (ASR::is_a<ASR::GenericProcedure_t>(*generic)
                    && is_template_host_specific(procs[j], temp)) {
                continue;
            }
            if (!ASR::is_a<ASR::Function_t>(*procs[j])
                    || ASRUtils::symbol_parent_symtab(procs[j])
                        != temp->m_symtab) {
                return false;
            }
        }
        return true;
    }

    // A specific procedure declared outside of the template, in a scope that
    // encloses it.
    static bool is_template_host_specific(ASR::symbol_t *proc,
            ASR::Template_t *temp) {
        SymbolTable *parent = ASRUtils::symbol_parent_symtab(proc);
        return parent != temp->m_symtab
            && is_enclosing_scope(parent, temp->m_symtab);
    }

    // The only-list of an INSTANTIATE statement may name a generic spec
    // (operator, assignment or defined input/output) as well as a name. The
    // template must define a generic spec that is named, as an interface
    // block of its own procedures.
    void check_instantiation_generic_specs(const AST::Instantiate_t &x,
            ASR::Template_t *temp) {
        std::string template_name = to_lower(x.m_name);
        for (size_t i = 0; i < x.n_symbols; i++) {
            AST::use_symbol_t *item = x.m_symbols[i];
            std::string remote_sym, local_sym, spec;
            if (!instantiation_generic_spec(item, remote_sym, local_sym, spec)) {
                continue;
            }
            if (AST::is_a<AST::UseWrite_t>(*item)
                    || AST::is_a<AST::UseRead_t>(*item)) {
                if (remote_sym != "~write_formatted"
                        && remote_sym != "~write_unformatted"
                        && remote_sym != "~read_formatted"
                        && remote_sym != "~read_unformatted") {
                    diag.add(diag::Diagnostic(
                        "Can only be `formatted` or `unformatted`",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {item->base.loc})}));
                    throw SemanticAbort();
                }
            }
            ASR::symbol_t *generic = temp->m_symtab->get_symbol(remote_sym);
            if (generic == nullptr) {
                diag.add(diag::Diagnostic(
                    spec + " is not defined in template '" + template_name + "'",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("'" + template_name + "' has no "
                            + spec + " to instantiate", {item->base.loc})}));
                throw SemanticAbort();
            }
            if (!is_instantiable_generic_spec(generic, temp)) {
                diag.add(diag::Diagnostic(
                    "importing " + spec + " from an instantiation of template '"
                    + template_name + "' is not supported yet",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {item->base.loc})}));
                throw SemanticAbort();
            }
        }
    }

    // Instantiate a generic spec of an INSTANTIATE statement, named in its
    // only-list or, without one, any of the template. Its specific procedures
    // are instantiated, reusing the instances already made, and the generic
    // is added to the instantiating scope, extending a generic of the same
    // name already accessible there, including by host association.
    void instantiate_generic_spec(ASR::Template_t *temp,
            const std::string &remote_sym, const std::string &local_sym,
            std::map<std::string, std::pair<ASR::ttype_t*, ASR::symbol_t*>> &type_subs,
            std::map<std::string, ASR::symbol_t*> &symbol_subs,
            const Location &loc) {
        ASR::symbol_t *generic = temp->m_symtab->get_symbol(remote_sym);
        ASR::symbol_t **generic_procs;
        size_t n_generic_procs;
        get_generic_procs(generic, generic_procs, n_generic_procs);
        Vec<ASR::symbol_t*> procs;
        procs.reserve(al, n_generic_procs);
        for (size_t i = 0; i < n_generic_procs; i++) {
            ASR::symbol_t *proc = generic_procs[i];
            std::string proc_name = ASRUtils::symbol_name(proc);
            ASR::symbol_t *new_proc;
            if (is_template_host_specific(proc, temp)) {
                // Not instantiated, the same procedure in every instance.
                new_proc = accessible_generic_specific(proc, local_sym, loc);
                if (new_proc == nullptr) {
                    continue;
                }
            } else if (symbol_subs.find(proc_name) != symbol_subs.end()) {
                // A deferred procedure, replaced by its actual argument, or
                // a procedure the only-list also names, already instantiated.
                new_proc = symbol_subs[proc_name];
            } else {
                // Not hiding a host entity, which the generic may extend.
                std::string base_name = "__asr_" + proc_name;
                std::string new_name = base_name;
                for (int k = 1; current_scope->resolve_symbol(new_name); k++) {
                    new_name = base_name + std::to_string(k);
                }
                new_proc = instantiate_symbol(al, current_scope, type_subs,
                    symbol_subs, new_name, proc, diag);
                symbol_subs[proc_name] = new_proc;
            }
            procs.push_back(al, new_proc);
        }
        ASR::asr_t *v;
        if (ASR::is_a<ASR::GenericProcedure_t>(*generic)) {
            ASR::GenericProcedure_t *gp = ASR::down_cast<ASR::GenericProcedure_t>(generic);
            ASR::symbol_t *existing = current_scope->resolve_symbol(local_sym);
            if (existing != nullptr && ASR::is_a<ASR::GenericProcedure_t>(
                    *ASRUtils::symbol_get_past_external(existing))) {
                // Extend the accessible generic interface of the same name
                // with the specific procedures it does not have yet.
                ASR::GenericProcedure_t *existing_gp
                    = ASR::down_cast<ASR::GenericProcedure_t>(
                        ASRUtils::symbol_get_past_external(existing));
                for (size_t i = 0; i < existing_gp->n_procs; i++) {
                    ASR::symbol_t *target = ASRUtils::symbol_get_past_external(
                        existing_gp->m_procs[i]);
                    bool present = false;
                    for (size_t j = 0; j < procs.size() && !present; j++) {
                        present = ASRUtils::symbol_get_past_external(
                            procs[j]) == target;
                    }
                    if (present) {
                        continue;
                    }
                    ASR::symbol_t *s = accessible_generic_specific(
                        existing_gp->m_procs[i], local_sym, loc);
                    if (s != nullptr) {
                        procs.push_back(al, s);
                    }
                }
            }
            v = ASR::make_GenericProcedure_t(al, loc, current_scope,
                s2c(al, local_sym), procs.p, procs.size(), gp->m_access);
        } else {
            append_accessible_custom_operator_procs(
                current_scope->resolve_symbol(local_sym), procs);
            v = ASR::make_CustomOperator_t(al, loc, current_scope,
                s2c(al, local_sym), procs.p, procs.size(),
                ASR::down_cast<ASR::CustomOperator_t>(generic)->m_access);
        }
        current_scope->add_or_overwrite_symbol(local_sym,
            ASR::down_cast<ASR::symbol_t>(v));
    }

    // An instantiated procedure is a new entity, so its local name must differ
    // from the name of the template it instantiates, which is already a local
    // identifier of this scope (F2028 20.3.1 p3). For a templated subprogram
    // this rejects `only: g => g`, `only: g` and an instantiation without an
    // only-list, which all name the instance after the templated subprogram.
    void check_instantiation_local_names(const AST::Instantiate_t &x,
            ASR::Template_t *temp) {
        std::string template_name = to_lower(x.m_name);
        bool is_templated_subprogram = false;
        bool is_subroutine = false;
        ASR::symbol_t *self = temp->m_symtab->get_symbol(temp->m_name);
        if (self && ASR::is_a<ASR::Function_t>(*self)) {
            is_templated_subprogram = true;
            is_subroutine = ASR::down_cast<ASR::Function_t>(self)
                ->m_return_var == nullptr;
        }
        std::string local_name;
        std::string remote_name;
        Location loc = x.base.base.loc;
        if (x.n_symbols == 0) {
            for (auto const &sym_pair: temp->m_symtab->get_scope()) {
                ASR::symbol_t *s = sym_pair.second;
                std::string s_name = ASRUtils::symbol_name(s);
                if (ASR::is_a<ASR::Function_t>(*s)
                        && !ASRUtils::is_template_arg(&temp->base, s_name)
                        && to_lower(s_name) == template_name) {
                    local_name = s_name;
                    remote_name = s_name;
                    break;
                }
            }
        } else {
            for (size_t i = 0; i < x.n_symbols; i++) {
                if (!AST::is_a<AST::UseSymbol_t>(*x.m_symbols[i])) {
                    continue;
                }
                AST::UseSymbol_t *use_symbol =
                    AST::down_cast<AST::UseSymbol_t>(x.m_symbols[i]);
                std::string name = to_lower(use_symbol->m_local_rename
                    ? use_symbol->m_local_rename : use_symbol->m_remote_sym);
                if (name == template_name) {
                    local_name = name;
                    remote_name = to_lower(use_symbol->m_remote_sym);
                    loc = use_symbol->base.base.loc;
                    break;
                }
            }
        }
        if (local_name.empty()) {
            return;
        }
        std::string what = is_templated_subprogram
            ? "the templated procedure" : "the template";
        std::string help = "help: give the instance a different local name,"
            " e.g. `only: " + local_name + "_instance => " + remote_name + "`";
        if (is_templated_subprogram) {
            help += ", or call it inline as `"
                + std::string(is_subroutine ? "call " : "")
                + template_name + "{...}(...)`";
        }
        diag.add(diag::Diagnostic(
            "instantiated procedure '" + local_name + "' has the same name as "
            + what + " '" + template_name + "' it instantiates",
            diag::Level::Error, diag::Stage::Semantic, {
                diag::Label("'" + local_name + "' already names " + what,
                    {loc}),
                diag::Label(help, {loc}, false)}));
        throw SemanticAbort();
    }

    // An instantiation without an only-list adds every procedure, derived
    // type and named generic interface of the template to this scope under
    // its own name, so none of these names may already be a local identifier
    // of the scope, except that a generic interface extends a generic
    // interface of the same name.
    void check_instantiation_name_clashes(const AST::Instantiate_t &x,
            ASR::Template_t *temp) {
        if (x.n_symbols != 0) {
            return;
        }
        std::string template_name = to_lower(x.m_name);
        for (auto const &sym_pair: temp->m_symtab->get_scope()) {
            ASR::symbol_t *s = sym_pair.second;
            std::string s_name = ASRUtils::symbol_name(s);
            bool is_generic = ASR::is_a<ASR::GenericProcedure_t>(*s)
                && is_instantiable_generic_spec(s, temp);
            if (!(ASR::is_a<ASR::Function_t>(*s) || ASR::is_a<ASR::Struct_t>(*s)
                        || is_generic
                        || is_template_named_constant(s, &temp->base))
                    || ASRUtils::is_template_arg(&temp->base, s_name)) {
                continue;
            }
            ASR::symbol_t *existing = current_scope->get_symbol(s_name);
            if (existing == nullptr || (is_generic
                    && ASR::is_a<ASR::GenericProcedure_t>(
                        *ASRUtils::symbol_get_past_external(existing)))) {
                continue;
            }
            diag.add(diag::Diagnostic(
                "the instantiation of template '" + template_name
                + "' defines '" + s_name + "', which is already declared in"
                " this scope",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("'" + s_name + "' is already declared",
                        {x.base.base.loc}),
                    diag::Label("'" + s_name + "' is declared here",
                        {existing->base.loc}, false),
                    diag::Label("help: name the entities to instantiate in an"
                        " only-list and rename this one, e.g. `only: "
                        + s_name + "_instance => " + s_name + "`",
                        {x.base.base.loc}, false)}));
            throw SemanticAbort();
        }
    }

    // Instantiating a derived type of an only-list also instantiates, under a
    // generated name, each type of the template its components use. When the
    // only-list names such a type after the type that uses it, e.g.
    // `only: o => outer, i => inner`, that instance must become the listed
    // local entity `i`, so that `type(i)` and the component of `o` are the
    // same type. The same holds for an abstract interface of the template
    // that a `procedure(iface) ::` entity uses.
    void rename_dependency_instance(const std::string &generic_name,
            const std::string &new_sym_name,
            std::map<std::string, ASR::symbol_t*> &symbol_subs,
            const std::set<ASR::symbol_t*> &listed_instances) {
        auto dep = symbol_subs.find(generic_name);
        if (dep == symbol_subs.end()
                || listed_instances.find(dep->second) != listed_instances.end()
                || current_scope->get_symbol(new_sym_name) != nullptr) {
            return;
        }
        char **dep_name_ptr = nullptr;
        if (ASR::is_a<ASR::Struct_t>(*dep->second)) {
            dep_name_ptr = &ASR::down_cast<ASR::Struct_t>(dep->second)->m_name;
        } else if (ASR::is_a<ASR::Function_t>(*dep->second)
                && ASRUtils::get_FunctionType(dep->second)->m_deftype
                    == ASR::deftypeType::Interface) {
            dep_name_ptr = &ASR::down_cast<ASR::Function_t>(dep->second)->m_name;
        } else {
            return;
        }
        std::string dep_name = *dep_name_ptr;
        if (current_scope->get_symbol(dep_name) != dep->second) {
            return;
        }
        current_scope->erase_symbol(dep_name);
        *dep_name_ptr = s2c(al, new_sym_name);
        current_scope->add_symbol(new_sym_name, dep->second);
    }

    void visit_Instantiate(const AST::Instantiate_t &x) {
        std::string template_name = to_lower(x.m_name);

        // check if the template exists
        ASR::symbol_t *sym0 = ASRUtils::symbol_get_past_external(
            current_scope->resolve_symbol(template_name));
        if (!sym0) {
            diag.add(diag::Diagnostic(
                "Use of an unspecified template '" + template_name + "'",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {x.base.base.loc})}));
            throw SemanticAbort();
        }

        // check if the symbol is a template
        ASR::symbol_t *sym = ASRUtils::symbol_get_past_external(sym0);
        if (!ASR::is_a<ASR::Template_t>(*sym)) {
            diag.add(diag::Diagnostic(
                "Cannot instantiate a non-template '" + template_name + "'",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {x.base.base.loc})}));
            throw SemanticAbort();
        }

        ASR::Template_t* temp = ASR::down_cast<ASR::Template_t>(sym);
        check_instantiation_generic_specs(x, temp);
        check_instantiation_local_names(x, temp);
        check_instantiation_name_clashes(x, temp);

        // R1630: the arguments may be given by keyword, so match them against
        // the template's deferred-argument list before using them
        Vec<AST::decl_attribute_t*> ordered_args = match_instantiation_args(
            x.m_args, x.n_args, temp->m_args, temp->n_args,
            "Number of template arguments don't match", x.base.base.loc);

        std::map<std::string, std::pair<ASR::ttype_t*, ASR::symbol_t*>> type_subs;
        std::map<std::string, ASR::symbol_t*> symbol_subs;

        // Bind every deferred type before checking any deferred procedure,
        // whose interface may use a type listed after it (#13325).
        for (size_t i : instantiation_arg_order(temp)) {
            std::string param = temp->m_args[i];
            AST::decl_attribute_t *arg_attr = ordered_args[i];
            ASR::symbol_t *param_sym = temp->m_symtab->get_symbol(param);
            if (AST::is_a<AST::AttrType_t>(*arg_attr)) {
                // Handling types as instantiate's arguments
                Vec<ASR::dimension_t> dims;
                dims.reserve(al, 0);
                ASR::symbol_t *type_declaration;
                ASR::ttype_t *arg_type = determine_type(arg_attr->base.loc, param,
                    arg_attr, false, false, dims, nullptr, type_declaration, current_procedure_abi_type);
                ASR::ttype_t *param_type = ASRUtils::symbol_type(param_sym);
                if (!ASRUtils::is_type_parameter(*param_type)) {
                    diag.add(diag::Diagnostic(
                        "The type " + ASRUtils::type_to_str_fortran_symbol(arg_type, type_declaration) +
                        " cannot be applied to non-type parameter " + param,
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {arg_attr->base.loc})}));
                    throw SemanticAbort();
                }
                ASR::symbol_t *arg_decl = nullptr;
                if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(arg_type))) {
                    arg_decl = type_declaration;
                }
                check_instantiation_arg_type(param_type, param, arg_type,
                    arg_decl, x.m_args[i]->base.loc);
                type_subs[param].first = arg_type;
                if (arg_decl) {
                    type_subs[param].second = arg_decl;
                }
            } else if (AST::is_a<AST::AttrName_t>(*arg_attr)) {
                AST::AttrName_t *attr_name = AST::down_cast<AST::AttrName_t>(arg_attr);
                std::string arg = to_lower(attr_name->m_name);
                if (ASR::is_a<ASR::Function_t>(*param_sym)) {
                    // Handling functions passed as instantiate's arguments
                    ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(param_sym);
                    ASR::symbol_t *f_arg0 = resolve_instantiation_procedure(
                        arg, f, type_subs, symbol_subs, arg_attr->base.loc);
                    if (!f_arg0
                            && ASRUtils::IntrinsicElementalFunctionRegistry::is_intrinsic_function(arg)) {
                        // Handling intrinsic function (e.g. min, max) as
                        // instantiate's argument: build a wrapper function that
                        // calls the intrinsic with the restriction's signature.
                        symbol_subs[f->m_name] = make_intrinsic_procedure_wrapper(
                            arg, f, type_subs, current_scope, arg_attr->base.loc);
                    } else {
                        if (!f_arg0) {
                            diag.add(diag::Diagnostic(
                                "The function argument " + arg + " is not found",
                                diag::Level::Error, diag::Stage::Semantic, {
                                    diag::Label("", {arg_attr->base.loc})}));
                            throw SemanticAbort();
                        }
                        ASR::symbol_t *f_arg = ASRUtils::symbol_get_past_external(f_arg0);
                        if (!ASR::is_a<ASR::Function_t>(*f_arg)) {
                            diag.add(diag::Diagnostic(
                                "The argument for " + param + " must be a function",
                                diag::Level::Error, diag::Stage::Semantic, {
                                    diag::Label("", {arg_attr->base.loc})}));
                            throw SemanticAbort();
                        }
                        if (is_forward_instantiation_procedure(f_arg)) {
                            pending_instantiation_restrictions.push_back(
                                {type_subs, f, f_arg0, arg_attr->base.loc,
                                    x.base.base.loc.first});
                            symbol_subs[f->m_name] = f_arg0;
                        } else {
                            check_restriction(type_subs,
                                symbol_subs, f, f_arg0, arg_attr->base.loc, diag,
                                []() { throw SemanticAbort(); });
                        }
                    }
                } else {
                    ASR::ttype_t *param_type = ASRUtils::symbol_type(param_sym);
                    ASR::symbol_t *arg_sym0 = current_scope->resolve_symbol(arg);
                    if (!arg_sym0) {
                        diag.add(diag::Diagnostic(
                            "the instantiation argument '" + arg + "' for '"
                            + param + "' is not declared",
                            diag::Level::Error, diag::Stage::Semantic, {
                                diag::Label("'" + arg + "' is undeclared",
                                    {x.m_args[i]->base.loc})}));
                        throw SemanticAbort();
                    }
                    if (ASRUtils::is_type_parameter(*param_type)) {
                        // Handling types passed as instantiate's arguments
                        ASR::symbol_t *arg_sym = ASRUtils::symbol_get_past_external(arg_sym0);
                        ASR::ttype_t *arg_type = nullptr;
                        if (ASR::is_a<ASR::Struct_t>(*arg_sym)) {
                            arg_type = ASRUtils::make_StructType_t_util(al, arg_attr->base.loc, arg_sym0, true);
                            type_subs[param].second = arg_sym0;
                        } else if (ASR::is_a<ASR::Variable_t>(*arg_sym)
                                && ASRUtils::is_type_parameter(*ASRUtils::symbol_type(arg_sym))) {
                            // A deferred type of an enclosing template, passed on
                            arg_type = ASRUtils::symbol_type(arg_sym);
                        } else {
                            diag.add(diag::Diagnostic(
                                "the instantiation argument '" + arg + "' for the deferred type '"
                                + param + "' is not a type",
                                diag::Level::Error, diag::Stage::Semantic, {
                                    diag::Label("", {x.m_args[i]->base.loc})}));
                            throw SemanticAbort();
                        }
                        check_instantiation_arg_type(param_type, param, arg_type,
                            type_subs[param].second, x.m_args[i]->base.loc);
                        type_subs[param].first = ASRUtils::duplicate_type(al, arg_type);
                    } else {
                        // Handling local variables passed as instantiate's arguments
                        ASR::ttype_t *arg_type = ASRUtils::symbol_type(arg_sym0);
                        if (!ASRUtils::check_equal_type(arg_type, param_type, ASRUtils::get_expr_from_sym(
                            al, arg_sym0), ASRUtils::get_expr_from_sym(al, param_sym))) {
                            diag.add(diag::Diagnostic(
                                "The type of " + arg + " does not match the type of " + param,
                                diag::Level::Error, diag::Stage::Semantic, {
                                    diag::Label("", {arg_attr->base.loc})}));
                            throw SemanticAbort();
                        }
                        symbol_subs[param] = arg_sym0;
                    }
                }
            } else if (AST::is_a<AST::AttrIntrinsicOperator_t>(*arg_attr)) {
                bind_intrinsic_op_arg(
                    AST::down_cast<AST::AttrIntrinsicOperator_t>(arg_attr)->m_op,
                    param, param_sym, type_subs, symbol_subs, current_scope,
                    x.base.base.loc, arg_attr->base.loc);
            } else if (AST::is_a<AST::AttrDefinedOperator_t>(*arg_attr)) {
                bind_defined_operator_arg(
                    *AST::down_cast<AST::AttrDefinedOperator_t>(arg_attr),
                    param, param_sym, type_subs, symbol_subs, current_scope);
            } else if (AST::is_a<AST::AttrExpr_t>(*arg_attr)) {
                // Handling a constant expression passed for a deferred constant
                symbol_subs[param] = make_instantiation_const_arg(
                    *AST::down_cast<AST::AttrExpr_t>(arg_attr), param,
                    param_sym, current_scope);
            } else {
                diag.add(diag::Diagnostic(
                    "Unsupported template argument",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {arg_attr->base.loc})}));
                throw SemanticAbort();
            }
        }

        // The instantiation reports the errors in the constant expressions it
        // evaluates, such as a division by zero.
        size_t n_diagnostics = diag.diagnostics.size();
        std::map<std::string, ASR::symbol_t*> scope_before = current_scope->get_scope();
        if (x.n_symbols == 0) {
            // Named constants first, so that the other entities that use
            // them refer to these instances.
            for (auto const &sym_pair: temp->m_symtab->get_scope()) {
                ASR::symbol_t *s = sym_pair.second;
                if (is_template_named_constant(s, sym)) {
                    std::string s_name = ASRUtils::symbol_name(s);
                    symbol_subs[s_name] = instantiate_symbol(al, current_scope,
                        type_subs, symbol_subs, s_name, s, diag);
                }
            }
            // An abstract interface that a procedure instantiated before it
            // uses is already instantiated, under a generated name; that
            // instance becomes the named one, as for derived types below.
            std::set<ASR::symbol_t*> named_procedures;
            for (auto const &sym_pair: temp->m_symtab->get_scope()) {
                ASR::symbol_t *s = sym_pair.second;
                std::string s_name = ASRUtils::symbol_name(s);
                if (ASR::is_a<ASR::Function_t>(*s) && !ASRUtils::is_template_arg(sym, s_name)) {
                    rename_dependency_instance(s_name, s_name, symbol_subs,
                        named_procedures);
                    named_procedures.insert(instantiate_symbol(al, current_scope,
                        type_subs, symbol_subs, s_name, s, diag));
                }
            }
            // Every derived type of the template is an entity of the
            // instantiation under its own name. A procedure instantiated above
            // may already have instantiated a type it uses under a generated
            // name; that instance becomes the named one, so that the
            // procedure and the users of the type share the same type.
            std::set<ASR::symbol_t*> named_instances;
            for (auto const &sym_pair: temp->m_symtab->get_scope()) {
                ASR::symbol_t *s = sym_pair.second;
                std::string s_name = ASRUtils::symbol_name(s);
                if (ASR::is_a<ASR::Struct_t>(*s) && !ASRUtils::is_template_arg(sym, s_name)) {
                    rename_dependency_instance(s_name, s_name, symbol_subs,
                        named_instances);
                    named_instances.insert(instantiate_symbol(al, current_scope,
                        type_subs, symbol_subs, s_name, s, diag));
                }
            }
            // Generic specs last, so that they reuse the instances of their
            // specific procedures.
            for (auto const &sym_pair: temp->m_symtab->get_scope()) {
                if (is_instantiable_generic_spec(sym_pair.second, temp)) {
                    instantiate_generic_spec(temp, sym_pair.first,
                        sym_pair.first, type_subs, symbol_subs,
                        x.base.base.loc);
                }
            }
        } else {
            std::set<ASR::symbol_t*> listed_instances;
            for (size_t i = 0; i < x.n_symbols; i++){
                if (!AST::is_a<AST::UseSymbol_t>(*x.m_symbols[i])) {
                    continue;
                }
                AST::UseSymbol_t* use_symbol = AST::down_cast<AST::UseSymbol_t>(x.m_symbols[i]);
                std::string generic_name = to_lower(use_symbol->m_remote_sym);
                ASR::symbol_t *s = temp->m_symtab->get_symbol(generic_name);
                if (s == nullptr) {
                    diag.add(diag::Diagnostic(
                        "Symbol " + generic_name + " was not found",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {x.base.base.loc})}));
                    throw SemanticAbort();
                }
                std::string new_sym_name = generic_name;
                if (use_symbol->m_local_rename) {
                    new_sym_name = to_lower(use_symbol->m_local_rename);
                }
                rename_dependency_instance(generic_name, new_sym_name,
                    symbol_subs, listed_instances);
                ASR::symbol_t* new_sym = instantiate_symbol(al, current_scope, type_subs, symbol_subs, new_sym_name, s,
                    diag);
                symbol_subs[generic_name] = new_sym;
                listed_instances.insert(new_sym);
            }
            // Generic specs last, so that they reuse the instances of their
            // specific procedures that the only-list names.
            for (size_t i = 0; i < x.n_symbols; i++) {
                std::string remote_sym, local_sym, spec;
                if (instantiation_generic_spec(x.m_symbols[i], remote_sym,
                        local_sym, spec)) {
                    instantiate_generic_spec(temp, remote_sym, local_sym,
                        type_subs, symbol_subs, x.m_symbols[i]->base.loc);
                }
            }
        }

        if (diag.diagnostics.size() > n_diagnostics) {
            erase_failed_instantiation(current_scope, scope_before);
            throw SemanticAbort();
        }

        if (scoping_unit_kind == ScopingUnitKind::Module
                || scoping_unit_kind == ScopingUnitKind::Submodule) {
            for (auto const &item : current_scope->get_scope()) {
                if (scope_before.find(item.first) == scope_before.end()) {
                    module_instantiated_symbols.push_back(item.first);
                }
            }
        }

        instantiate_types[x.base.base.loc.first] = type_subs;
        instantiate_symbols[x.base.base.loc.first] = symbol_subs;
    }

    // TODO: give proper location to each symbol
    ASR::symbol_t* replace_symbol(ASR::symbol_t* s, std::string name) {
        switch (s->type) {
            case ASR::symbolType::Variable: {
                ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(s);
                ASR::ttype_t* t = ASRUtils::duplicate_type(al, v->m_type);
                ASR::dimension_t* tp_m_dims = nullptr;
                size_t tp_n_dims = ASRUtils::extract_dimensions_from_ttype(t, tp_m_dims);
                t = ASRUtils::type_get_past_array(t);
                if (ASR::is_a<ASR::TypeParameter_t>(*t)) {
                    ASR::TypeParameter_t* tp = ASR::down_cast<ASR::TypeParameter_t>(t);
                    context_map[tp->m_param] = name;
                    if (name.compare("integer") == 0) {
                        t = ASRUtils::TYPE(ASR::make_Integer_t(al,
                            tp->base.base.loc, compiler_options.po.default_integer_kind));
                    } else {
                        t = ASRUtils::TYPE(ASR::make_TypeParameter_t(al,
                            tp->base.base.loc, s2c(al, name),
                            tp->m_deferred_attr, tp->m_is_class));
                    }
                    t = ASRUtils::make_Array_t_util(al, tp->base.base.loc,
                        t, tp_m_dims, tp_n_dims);
                }
                ASR::asr_t* new_v = ASRUtils::make_Variable_t_util(al, v->base.base.loc,
                    current_scope, s2c(al, name), v->m_dependencies,
                    v->n_dependencies, v->m_intent,
                    v->m_symbolic_value, v->m_value, v->m_storage, t,
                    v->m_type_declaration, v->m_abi, v->m_access,
                    v->m_presence, v->m_value_attr);
                return ASR::down_cast<ASR::symbol_t>(new_v);
            }
            case ASR::symbolType::Function: {
                ASR::Function_t* f = ASR::down_cast<ASR::Function_t>(s);
                ASR::FunctionType_t* ftype = ASR::down_cast<ASR::FunctionType_t>(
                    f->m_function_signature);
                SymbolTable* new_scope = al.make_new<SymbolTable>(current_scope);

                Vec<ASR::expr_t*> args;
                args.reserve(al, f->n_args);
                for (size_t i=0; i<f->n_args; i++) {
                    ASR::Variable_t* param_var = ASR::down_cast<ASR::Variable_t>(
                        (ASR::down_cast<ASR::Var_t>(f->m_args[i]))->m_v);
                    ASR::ttype_t* param_type = ASRUtils::expr_type(f->m_args[i]);
                    ASR::dimension_t* tp_m_dims = nullptr;
                    size_t tp_n_dims = ASRUtils::extract_dimensions_from_ttype(param_type, tp_m_dims);
                    param_type = ASRUtils::type_get_past_array(param_type);
                    if (ASR::is_a<ASR::TypeParameter_t>(*param_type)) {
                        ASR::TypeParameter_t* tp = ASR::down_cast<ASR::TypeParameter_t>(param_type);
                        if (context_map.find(tp->m_param) != context_map.end()) {
                            std::string pt = context_map[tp->m_param];
                            if (pt.compare("integer") == 0) {
                                param_type = ASRUtils::TYPE(ASR::make_Integer_t(al,
                                    tp->base.base.loc, compiler_options.po.default_integer_kind));
                            } else {
                                param_type = ASRUtils::TYPE(ASR::make_TypeParameter_t(
                                    al, tp->base.base.loc, s2c(al, context_map[tp->m_param]),
                                    tp->m_deferred_attr, tp->m_is_class));
                            }
                            if( tp_n_dims > 0 ) {
                                param_type = ASRUtils::make_Array_t_util(al, tp->base.base.loc,
                                    param_type, tp_m_dims, tp_n_dims);
                            }
                        }
                    }

                    Location loc = param_var->base.base.loc;
                    std::string var_name = param_var->m_name;
                    ASR::intentType s_intent = param_var->m_intent;
                    ASR::expr_t *init_expr = nullptr;
                    ASR::expr_t *value = nullptr;
                    ASR::storage_typeType storage_type = param_var->m_storage;
                    ASR::abiType abi_type = param_var->m_abi;
                    ASR::symbol_t *type_decl = nullptr;
                    ASR::accessType s_access = param_var->m_access;
                    ASR::presenceType s_presence = param_var->m_presence;
                    bool value_attr = param_var->m_value_attr;

                    SetChar variable_dependencies_vec;
                    variable_dependencies_vec.reserve(al, 1);
                    ASRUtils::collect_variable_dependencies(al, variable_dependencies_vec, param_type);
                    ASR::asr_t *v = ASRUtils::make_Variable_t_util(al, loc, new_scope,
                        s2c(al, var_name), variable_dependencies_vec.p,
                        variable_dependencies_vec.size(),
                        s_intent, init_expr, value, storage_type, param_type,
                        type_decl, abi_type, s_access, s_presence, value_attr);

                    new_scope->add_symbol(var_name, ASR::down_cast<ASR::symbol_t>(v));
                    ASR::symbol_t* var = new_scope->get_symbol(var_name);
                    args.push_back(al, ASRUtils::EXPR(ASR::make_Var_t(al, f->base.base.loc, var)));
                }

                ASR::expr_t *new_return_var_ref = nullptr;
                if (f->m_return_var != nullptr) {
                    ASR::Variable_t *return_var = ASR::down_cast<ASR::Variable_t>(
                        (ASR::down_cast<ASR::Var_t>(f->m_return_var))->m_v);
                    std::string return_var_name = return_var->m_name;
                    ASR::ttype_t *return_type = ASRUtils::expr_type(f->m_return_var);
                    ASR::dimension_t* tp_m_dims = nullptr;
                    size_t tp_n_dims = ASRUtils::extract_dimensions_from_ttype(return_type, tp_m_dims);
                    return_type = ASRUtils::type_get_past_array(return_type);
                    if (ASR::is_a<ASR::TypeParameter_t>(*return_type)) {
                        ASR::TypeParameter_t* tp = ASR::down_cast<ASR::TypeParameter_t>(return_type);
                        if (context_map.find(tp->m_param) != context_map.end()) {
                            std::string pt = context_map[tp->m_param];
                            if (pt.compare("integer") == 0) {
                                return_type = ASRUtils::TYPE(ASR::make_Integer_t(al,
                                    tp->base.base.loc, compiler_options.po.default_integer_kind));
                            } else {
                                return_type = ASRUtils::TYPE(ASR::make_TypeParameter_t(
                                    al, tp->base.base.loc, s2c(al, context_map[tp->m_param]),
                                    tp->m_deferred_attr, tp->m_is_class));
                            }
                            if( tp_n_dims > 0 ) {
                                return_type = ASRUtils::make_Array_t_util(al, tp->base.base.loc,
                                    return_type, tp_m_dims, tp_n_dims);
                            }
                        }
                    }
                    SetChar variable_dependencies_vec;
                    variable_dependencies_vec.reserve(al, 1);
                    ASRUtils::collect_variable_dependencies(al, variable_dependencies_vec, return_type);
                    ASR::asr_t *new_return_var = ASRUtils::make_Variable_t_util(al, return_var->base.base.loc,
                        new_scope, s2c(al, return_var_name),
                        variable_dependencies_vec.p,
                        variable_dependencies_vec.size(),
                        return_var->m_intent, nullptr, nullptr,
                        return_var->m_storage, return_type,
                        return_var->m_type_declaration, return_var->m_abi,
                        return_var->m_access, return_var->m_presence,
                        return_var->m_value_attr);
                    new_scope->add_symbol(return_var_name, ASR::down_cast<ASR::symbol_t>(new_return_var));
                    new_return_var_ref = ASRUtils::EXPR(ASR::make_Var_t(al, f->base.base.loc,
                        new_scope->get_symbol(return_var_name)));
                }

                ASR::asr_t* new_f = ASRUtils::make_Function_t_util(al, f->base.base.loc,
                    new_scope, s2c(al, name), f->m_dependencies, f->n_dependencies, args.p,
                    args.size(), nullptr, 0, new_return_var_ref, ftype->m_abi, f->m_access,
                    ftype->m_deftype, ftype->m_bindc_name, ftype->m_elemental, ftype->m_pure,
                    ftype->m_module, ftype->m_inline, ftype->m_static,
                    ftype->m_restrictions, ftype->n_restrictions,
                    ftype->m_is_restriction, f->m_deterministic, f->m_side_effect_free);
                return ASR::down_cast<ASR::symbol_t>(new_f);
            }
            default : {
                std::string sym_name = ASRUtils::symbol_name(s);
                diag.add(diag::Diagnostic(
                    "Symbol not found " + sym_name,
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {s->base.loc})}));
                throw SemanticAbort();
            }
        }
    }

    void visit_Enum(const AST::Enum_t &x) {
        IgnoreTkrScope ignore_tkr_scope(*this, false);
        visit_EnumUtil(x);
    }

};

Result<ASR::asr_t*> symbol_table_visitor(Allocator &al, AST::TranslationUnit_t &ast,
        diag::Diagnostics &diagnostics,
        SymbolTable *symbol_table, CompilerOptions &compiler_options,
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
        std::map<ASR::Variable_t*, EquivalenceAlias> &equivalence_aliases,
        LCompilers::LocationManager &lm,
        const std::map<std::string, ASR::ttype_t*> *interactive_implicit_types)
{
    SymbolTableVisitor v(al, symbol_table, diagnostics, compiler_options,
                         implicit_mapping, external_procedures_mapping, procedure_references,
                         explicit_intrinsic_procedures_mapping,
                         instantiate_types, instantiate_symbols, entry_functions,
                         entry_function_arguments_mapping, data_structure, getter_functions,
            equivalence_aliases, lm);
    if (interactive_implicit_types) {
        v.implicit_dictionary = *interactive_implicit_types;
    }
    try {
        v.visit_TranslationUnit(ast);
    } catch (const SemanticAbort &) {
        Error error;
        return error;
    }
    ASR::asr_t *unit = v.tmp;
    return unit;
}

BlockInterfaceVisitor::BlockInterfaceVisitor(Allocator &al, SymbolTable *block_scope,
        diag::Diagnostics &diagnostics, CompilerOptions &compiler_options,
        std::map<uint64_t, std::map<std::string, ASR::ttype_t*>> &implicit_mapping,
        std::map<uint64_t, std::vector<std::string>> &external_procedures_mapping,
        std::map<uint32_t, std::set<std::string>> &procedure_references,
        std::map<uint64_t, std::vector<std::string>> &explicit_intrinsic_procedures_mapping,
        std::map<uint32_t, std::map<std::string, std::pair<ASR::ttype_t*, ASR::symbol_t*>>> &instantiate_types,
        std::map<uint32_t, std::map<std::string, ASR::symbol_t*>> &instantiate_symbols,
        std::map<std::string, std::map<std::string, std::vector<AST::decl_stmt_t*>>> &entry_functions,
        std::map<std::string, std::vector<int>> &entry_function_arguments_mapping,
        std::map<uint32_t, std::vector<ASR::stmt_t*>> &data_structure,
        std::set<ASR::symbol_t*> &getter_functions,
        std::map<ASR::Variable_t*, EquivalenceAlias> &equivalence_aliases,
        LCompilers::LocationManager &lm)
    : v(std::make_unique<SymbolTableVisitor>(al, block_scope, diagnostics,
        compiler_options, implicit_mapping, external_procedures_mapping, procedure_references,
        explicit_intrinsic_procedures_mapping, instantiate_types,
        instantiate_symbols, entry_functions, entry_function_arguments_mapping,
        data_structure, getter_functions,
            equivalence_aliases, lm))
{
    v->global_scope = block_scope;
    while (v->global_scope->parent != nullptr) {
        v->global_scope = v->global_scope->parent;
    }
}

BlockInterfaceVisitor::~BlockInterfaceVisitor() = default;

void BlockInterfaceVisitor::visit_Interface(const AST::Interface_t &x)
{
    v->visit_Interface(x);
}

void BlockInterfaceVisitor::finalize(Allocator &al, SetChar &module_dependencies,
        std::vector<std::pair<ASR::symbol_t*, ASR::symbol_t*>> &construct_variable_pointers)
{
    v->finalize_interfaces();
    v->report_saved_without_declaration();
    for (size_t i = 0; i < v->current_module_dependencies.size(); i++) {
        module_dependencies.push_back(al, v->current_module_dependencies[i]);
    }
    construct_variable_pointers.insert(construct_variable_pointers.end(),
        v->construct_variable_pointers.begin(), v->construct_variable_pointers.end());
}

} // namespace LCompilers::LFortran
