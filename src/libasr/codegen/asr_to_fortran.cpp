#include <libasr/asr.h>
#include <libasr/asr_walk_visitor.h>
#include <libasr/pass/intrinsic_function_registry.h>
#include <libasr/pass/intrinsic_array_function_registry.h>
#include <libasr/pass/intrinsic_subroutine_registry.h>
#include <libasr/codegen/asr_to_c_cpp.h>
#include <libasr/codegen/asr_to_fortran.h>

#include <map>
#include <set>
#include <vector>

using LCompilers::ASR::is_a;
using LCompilers::ASR::down_cast;

Allocator al(8);

namespace LCompilers {

// A call through an implicit interface names a pointer temporary (and, for a
// procedure-pointer component, the call-site interface). Neither is a Fortran
// name. The interface is that temporary's type declaration, or the `m_to` of
// the cast in `m_dt`. Symbols used only as the type of a dummy of such an
// interface are the same kind of thing.
class CollectUnprintedSymbols : public ASR::BaseWalkVisitor<CollectUnprintedSymbols> {
public:
    struct Call {
        ASR::symbol_t *name;
        ASR::symbol_t *original;
        ASR::expr_t *dt;
    };
    std::vector<Call> calls;
    std::map<ASR::symbol_t*, std::vector<ASR::symbol_t*>> type_decl_vars;

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        calls.push_back({x.m_name, x.m_original_name, x.m_dt});
        ASR::BaseWalkVisitor<CollectUnprintedSymbols>::visit_FunctionCall(x);
    }

    void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
        calls.push_back({x.m_name, x.m_original_name, x.m_dt});
        ASR::BaseWalkVisitor<CollectUnprintedSymbols>::visit_SubroutineCall(x);
    }

    void visit_Variable(const ASR::Variable_t &x) {
        if (x.m_type_declaration) {
            ASR::symbol_t *decl = ASRUtils::symbol_get_past_external(x.m_type_declaration);
            if (ASR::is_a<ASR::Function_t>(*decl)) {
                type_decl_vars[decl].push_back(const_cast<ASR::symbol_t*>(&x.base));
            }
        }
        ASR::BaseWalkVisitor<CollectUnprintedSymbols>::visit_Variable(x);
    }
};

static bool is_procedure_symbol(ASR::symbol_t *sym) {
    sym = ASRUtils::symbol_get_past_external(sym);
    return ASR::is_a<ASR::Function_t>(*sym) || ASR::is_a<ASR::Variable_t>(*sym)
        || ASR::is_a<ASR::StructMethodDeclaration_t>(*sym);
}

static std::set<ASR::symbol_t*> unprinted_call_symbols(const ASR::TranslationUnit_t &tu) {
    CollectUnprintedSymbols collector;
    collector.visit_TranslationUnit(tu);
    std::set<ASR::symbol_t*> hidden;
    for (auto &call : collector.calls) {
        if (call.name == nullptr) continue;
        ASR::symbol_t *callee = ASRUtils::symbol_get_past_external(call.name);
        if (call.dt && ASR::is_a<ASR::FunctionPointerCast_t>(*call.dt)) {
            ASR::FunctionPointerCast_t *cast = ASR::down_cast<ASR::FunctionPointerCast_t>(call.dt);
            if (cast->m_to) {
                ASR::symbol_t *to = ASRUtils::symbol_get_past_external(cast->m_to);
                if (ASR::is_a<ASR::Function_t>(*to)) hidden.insert(to);
            }
            if (ASR::is_a<ASR::Function_t>(*callee)) hidden.insert(callee);
        }
        // The descriptor original is kept as an abstract interface so the
        // call can name the procedure the user wrote. The printed call
        // names the specialised callee, not that interface.
        if (call.original != nullptr && ASR::is_a<ASR::Function_t>(*callee)) {
            ASR::symbol_t *user = ASRUtils::symbol_get_past_external(call.original);
            if (ASR::is_a<ASR::Function_t>(*user)) {
                ASR::Function_t *user_fn = ASR::down_cast<ASR::Function_t>(user);
                ASR::Function_t *callee_fn = ASR::down_cast<ASR::Function_t>(callee);
                if (user_fn != callee_fn && callee_fn->n_args > user_fn->n_args
                        && ASRUtils::is_abstract_interface(*user_fn)) {
                    hidden.insert(user);
                }
            }
        }
        if (call.original && ASRUtils::symbol_get_past_external(call.original) != callee
                && ASR::is_a<ASR::Variable_t>(*callee) && is_procedure_symbol(call.original)) {
            hidden.insert(callee);
            ASR::Variable_t *temp = ASR::down_cast<ASR::Variable_t>(callee);
            if (temp->m_type_declaration) {
                ASR::symbol_t *decl = ASRUtils::symbol_get_past_external(temp->m_type_declaration);
                if (ASR::is_a<ASR::Function_t>(*decl)) hidden.insert(decl);
            }
        }
    }
    bool grew = true;
    while (grew) {
        grew = false;
        for (auto &item : collector.type_decl_vars) {
            if (hidden.find(item.first) != hidden.end()) continue;
            bool used_outside = false;
            bool used_inside = false;
            for (ASR::symbol_t *var : item.second) {
                if (hidden.find(var) != hidden.end()) {
                    used_inside = true;
                    continue;
                }
                SymbolTable *scope = ASRUtils::symbol_parent_symtab(var);
                ASR::symbol_t *owner = nullptr;
                if (scope && scope->asr_owner && ASR::is_a<ASR::symbol_t>(*scope->asr_owner)) {
                    owner = ASRUtils::symbol_get_past_external(
                        ASR::down_cast<ASR::symbol_t>(scope->asr_owner));
                }
                if (owner && hidden.find(owner) != hidden.end()) {
                    used_inside = true;
                } else {
                    used_outside = true;
                }
            }
            if (used_inside && !used_outside) {
                hidden.insert(item.first);
                grew = true;
            }
        }
    }
    return hidden;
}

enum Precedence {
    Eqv = 2,
    NEqv = 2,
    Or = 3,
    And = 4,
    Not = 5,
    CmpOp = 6,
    Add = 8,
    Sub = 8,
    UnaryMinus = 9,
    Mul = 10,
    Div = 10,
    Pow = 11,
    Ext = 13,
};

class ASRToFortranVisitor : public ASR::BaseVisitor<ASRToFortranVisitor>
{
public:
    // `src` acts as a buffer that accumulates the generated Fortran source code
    // as the visitor traverses all the ASR nodes of a program. Each visitor method
    // uses `src` to return the result, and the caller visitor uses `src` as the
    // value of the callee visitors it calls. The Fortran complete source code
    // is then recursively constructed using `src`.
    std::string src;
    bool use_colors;
    int indent_level;
    std::string indent;
    int indent_spaces;
    // The precedence of the last expression, using the table 10.1
    // in the Fortran 2018 standard
    int last_expr_precedence;
    std::string format_string;
    std::string tu_functions;

    // Used for importing struct type inside interface
    bool is_interface = false;
    std::vector<std::string> import_struct_type;

    // Names of pass-object dummy arguments for the function currently being emitted.
    std::set<std::string> current_pass_self_args;

    // True while emitting component declarations inside a derived type definition.
    bool in_struct_member_declaration = false;

    // The names the imports of specific procedures are declared under, see
    // `import_name`.
    std::map<const ASR::symbol_t*, std::string> import_names;

    // Call-site interfaces and the pointer temporaries that hold a
    // FunctionPointerCast. Not Fortran declarations.
    std::set<ASR::symbol_t*> unprinted_symbols;

public:
    ASRToFortranVisitor(bool _use_colors, int _indent)
        : use_colors{_use_colors}, indent_level{0},
            indent_spaces{_indent}
        { }

    /********************************** Utils *********************************/
    void inc_indent() {
        indent_level++;
        indent = std::string(indent_level*indent_spaces, ' ');
    }

    void dec_indent() {
        indent_level--;
        indent = std::string(indent_level*indent_spaces, ' ');
    }

    void visit_expr_with_precedence(const ASR::expr_t &x, int current_precedence) {
        visit_expr(x);
        if (last_expr_precedence == 9 ||
                last_expr_precedence < current_precedence) {
            src = "(" + src + ")";
        }
    }

    std::string binop2str(const ASR::binopType type) {
        switch (type) {
            case (ASR::binopType::Add) : {
                last_expr_precedence = Precedence::Add;
                return " + ";
            } case (ASR::binopType::Sub) : {
                last_expr_precedence = Precedence::Sub;
                return " - ";
            } case (ASR::binopType::Mul) : {
                last_expr_precedence = Precedence::Mul;
                return "*";
            } case (ASR::binopType::Div) : {
                last_expr_precedence = Precedence::Div;
                return "/";
            } case (ASR::binopType::Pow) : {
                last_expr_precedence = Precedence::Pow;
                return "**";
            } case (ASR::binopType::BitOr) : {
                last_expr_precedence = Precedence::Or;
                return " .or. ";
            } case (ASR::binopType::BitAnd) : {
                last_expr_precedence = Precedence::And;
                return " .and. ";
            } case (ASR::binopType::BitXor) : {
                last_expr_precedence = Precedence::Eqv;
                return " .eqv. ";
            } default : {
                throw LCompilersException("Binop type not implemented");
            }
        }
    }

    std::string cmpop2str(const ASR::cmpopType type) {
        last_expr_precedence = Precedence::CmpOp;
        switch (type) {
            case (ASR::cmpopType::Eq)    : return " == ";
            case (ASR::cmpopType::NotEq) : return " /= ";
            case (ASR::cmpopType::Lt)    : return " < " ;
            case (ASR::cmpopType::LtE)   : return " <= ";
            case (ASR::cmpopType::Gt)    : return " > " ;
            case (ASR::cmpopType::GtE)   : return " >= ";
            default : throw LCompilersException("Cmpop type not implemented");
        }
    }

    std::string logicalbinop2str(const ASR::logicalbinopType type) {
        switch (type) {
            case (ASR::logicalbinopType::And) : {
                last_expr_precedence = Precedence::And;
                return " .and. ";
            } case (ASR::logicalbinopType::Or) : {
                last_expr_precedence = Precedence::Or;
                return " .or. ";
            } case (ASR::logicalbinopType::Eqv) : {
                last_expr_precedence = Precedence::Eqv;
                return " .eqv. ";
            } case (ASR::logicalbinopType::NEqv) : {
                last_expr_precedence = Precedence::NEqv;
                return " .neqv. ";
            } default : {
                throw LCompilersException("Logicalbinop type not implemented");
            }
        }
    }

    bool unprinted_symbol(ASR::symbol_t *sym) const {
        if (sym == nullptr) return false;
        sym = ASRUtils::symbol_get_past_external(sym);
        return unprinted_symbols.find(sym) != unprinted_symbols.end();
    }

    // m_dt is the passed object of a type-bound procedure. A
    // FunctionPointerCast there is the procedure itself (a component with an
    // implicit interface), not that object.
    static bool takes_passed_object(ASR::symbol_t *name, ASR::expr_t *dt) {
        if (dt == nullptr || ASR::is_a<ASR::FunctionPointerCast_t>(*dt)) {
            return false;
        }
        return !ASRUtils::get_class_proc_nopass_val(name);
    }

    // The procedure a call spells. A cast's argument is that procedure
    // (a name, or a component designator). A call through the pointer
    // temporary names m_original_name, set when the call was built.
    // `prefer_original` is the function-call rule: a non-generic original
    // name is the name Fortran uses.
    void append_called_procedure(std::string &r, ASR::symbol_t *name,
            ASR::symbol_t *original, ASR::expr_t *dt, bool prefer_original) {
        if (dt && ASR::is_a<ASR::FunctionPointerCast_t>(*dt)) {
            visit_expr(*ASR::down_cast<ASR::FunctionPointerCast_t>(dt)->m_arg);
            r += src;
            return;
        }
        bool named_original = original
            && !ASR::is_a<ASR::GenericProcedure_t>(
                *ASRUtils::symbol_get_past_external(original))
            && !ASR::is_a<ASR::CustomOperator_t>(
                *ASRUtils::symbol_get_past_external(original));
        bool cast_temp = named_original && unprinted_symbol(name)
            && ASR::is_a<ASR::Variable_t>(*ASRUtils::symbol_get_past_external(name));
        if (!dt && cast_temp) {
            r += call_name(original);
            return;
        }
        // A specialised array callee keeps the procedure the user wrote
        // in `original` and takes extra extent arguments. The arguments
        // printed below belong to `name`, so the name does too.
        bool specialised = false;
        if (name != nullptr && original != nullptr) {
            ASR::symbol_t *callee = ASRUtils::symbol_get_past_external(name);
            ASR::symbol_t *user = ASRUtils::symbol_get_past_external(original);
            specialised = callee != user
                && ASR::is_a<ASR::Function_t>(*callee)
                && ASR::is_a<ASR::Function_t>(*user)
                && ASR::down_cast<ASR::Function_t>(callee)->n_args
                    > ASR::down_cast<ASR::Function_t>(user)->n_args;
        }
        if (prefer_original && named_original) {
            // symbol_name, not call_name: this is the path a function call
            // already used, and the specialised callee's symbol name is the
            // name it used when original_name still pointed at that callee.
            r += ASRUtils::symbol_name(specialised ? name : original);
            return;
        }
        if (dt) {
            visit_expr(*dt);
            r += src + "%";
            r += ASRUtils::symbol_name(ASRUtils::symbol_get_past_external(name));
            return;
        }
        r += call_name(name);
    }

    // Whether `x` is an import of a specific procedure of a generic, such as
    // `f@g`, whose name is not a Fortran name.
    static bool is_specific_import(const ASR::ExternalSymbol_t &x) {
        return std::string(x.m_name).find('@') != std::string::npos
            && std::string(x.m_original_name).find('@') == std::string::npos
            && ASR::is_a<ASR::Function_t>(*ASRUtils::symbol_get_past_external(x.m_external));
    }

    // The name the import `x` is declared under. An import of a specific
    // procedure takes the procedure's own name, unless its scope or a host
    // has another entity of that name.
    std::string import_name(const ASR::ExternalSymbol_t &x) {
        if (!is_specific_import(x)) {
            return x.m_name;
        }
        const ASR::symbol_t *sym = (const ASR::symbol_t*)&x;
        auto it = import_names.find(sym);
        if (it != import_names.end()) {
            return it->second;
        }
        ASR::symbol_t *target = ASRUtils::symbol_get_past_external(x.m_external);
        auto taken = [&](const std::string &name) {
            ASR::symbol_t *s = x.m_parent_symtab->resolve_symbol(name);
            if (s != nullptr && ASRUtils::symbol_get_past_external(s) != target) {
                return true;
            }
            for (auto &[other, other_name] : import_names) {
                const ASR::ExternalSymbol_t *e = ASR::down_cast<ASR::ExternalSymbol_t>(other);
                if (other_name == name && ASRUtils::symbol_get_past_external(e->m_external) != target
                        && ASRUtils::is_symbol_of_scope_chain(x.m_parent_symtab,
                            const_cast<ASR::symbol_t*>(other))) {
                    return true;
                }
            }
            return false;
        };
        std::string name = x.m_original_name;
        for (int i = 1; taken(name); i++) {
            name = std::string(x.m_original_name) + "_" + std::to_string(i);
        }
        import_names[sym] = name;
        return name;
    }

    // The name a call spells for procedure `sym`: an import's local name,
    // which is what the scope of the call declares (`use m, only: g => f`
    // calls `g`), and the procedure's own name otherwise.
    std::string call_name(ASR::symbol_t *sym) {
        if (ASR::is_a<ASR::ExternalSymbol_t>(*sym)) {
            ASR::ExternalSymbol_t *x = ASR::down_cast<ASR::ExternalSymbol_t>(sym);
            if (std::string(x->m_name).find('@') == std::string::npos
                    || is_specific_import(*x)) {
                return import_name(*x);
            }
        }
        return ASRUtils::symbol_name(ASRUtils::symbol_get_past_external(sym));
    }

    template <typename T>
    void visit_body(const T &x, std::string &r, bool apply_indent=true) {
        if (apply_indent) {
            inc_indent();
        }
        for (size_t i = 0; i < x.n_body; i++) {
            visit_stmt(*x.m_body[i]);
            r += src;
        }
        if (apply_indent) {
            dec_indent();
        }
    }

    // Break every line of `r` longer than `line_length`, after the last
    // comma that keeps it within, into continuation lines. A line already
    // short enough, one an earlier call broke included, is left as it is.
    void handle_line_truncation(std::string &r, int i_level, int line_length=120) {
        size_t current_pos = 0;
        std::string indent = std::string(i_level * indent_spaces, ' ');
        while (current_pos < r.length()) {
            size_t line_end = r.find('\n', current_pos);
            if (line_end == std::string::npos) line_end = r.length();
            if (line_end - current_pos <= (size_t)line_length) {
                current_pos = line_end + 1;
                continue;
            }
            size_t break_pos = r.find_last_of(',', current_pos + line_length);
            if (break_pos == std::string::npos || break_pos <= current_pos) {
                break_pos = current_pos + line_length - 1;
            }
            r.insert(break_pos + 1, "&\n" + indent);
            current_pos = break_pos + 2 + i_level * indent_spaces;
        }
    }


    std::string get_type(const ASR::ttype_t *t, ASR::symbol_t *type_decl = nullptr) {
        std::string r = "";
        switch (t->type) {
            case ASR::ttypeType::Integer: {
                r = "integer(";
                r += std::to_string(down_cast<ASR::Integer_t>(t)->m_kind);
                r += ")";
                break;
            } case ASR::ttypeType::Real: {
                r = "real(";
                r += std::to_string(down_cast<ASR::Real_t>(t)->m_kind);
                r += ")";
                break;
            } case ASR::ttypeType::Complex: {
                r = "complex(";
                r += std::to_string(down_cast<ASR::Complex_t>(t)->m_kind);
                r += ")";
                break;
            } case ASR::ttypeType::String: {
                ASR::String_t *c = down_cast<ASR::String_t>(t);
                r = "character(len=";
                int str_len;
                if(ASRUtils::extract_value(c->m_len, str_len)) {
                    r += std::to_string(str_len);
                } else {
                    switch(c->m_len_kind){
                        case ASR::string_length_kindType::ExpressionLength:
                            visit_expr(*c->m_len);
                            r += src;
                            break;
                        case ASR::string_length_kindType::AssumedLength:
                            r += "*";
                            break;
                        case ASR::string_length_kindType::DeferredLength:
                            r += ":";
                            break;
                        case ASR::ImplicitLength:
                            throw LCompilersException("Shouldn't be visited (Can't deduce its length, It's not a variable).");
                    }
                }
                r += ", kind=";
                r += std::to_string(c->m_kind);
                r += ")";
                break;
            } case ASR::ttypeType::Logical: {
                r = "logical(";
                r += std::to_string(down_cast<ASR::Logical_t>(t)->m_kind);
                r += ")";
                break;
            } case ASR::ttypeType::Array: {
                ASR::Array_t* arr_type = down_cast<ASR::Array_t>(t);
                std::string bounds = "";
                for (size_t i = 0; i < arr_type->n_dims; i++) {
                    if (i > 0) bounds += ", ";
                    std::string start = "", len = "";
                    if (arr_type->m_dims[i].m_start) {
                        visit_expr(*arr_type->m_dims[i].m_start);
                        start = src;
                    }
                    if (arr_type->m_dims[i].m_length) {
                        visit_expr(*arr_type->m_dims[i].m_length);
                        len = src;
                    }

                    if (len.length() == 0) {
                        bool is_assumed_size_dim = (i + 1 == arr_type->n_dims) &&
                            (arr_type->m_physical_type == ASR::array_physical_typeType::UnboundedPointerArray ||
                             arr_type->m_physical_type == ASR::array_physical_typeType::PointerArray ||
                             arr_type->m_physical_type == ASR::array_physical_typeType::StringArraySinglePointer);
                        if (is_assumed_size_dim) {
                            if (start.length() != 0 && start != "1") {
                                bounds += start + ":*";
                            } else {
                                bounds += "*";
                            }
                        } else if ( start.length() != 0 ) {
                            bounds += start + ":";
                        } else {
                            bounds += ":";
                        }
                    } else {
                        if (start.length() == 0 || start == "1") {
                            bounds += len;
                        } else {
                            bounds += start + ":(" + start + ")+(" + len + ")-1";
                        }
                    }
                }
                if (arr_type->m_physical_type == ASR::array_physical_typeType::AssumedRankArray) {
                    bounds = "..";
                }
                r = get_type(arr_type->m_type, type_decl) + ", dimension(" + bounds + ")";
                break;
            } case ASR::ttypeType::Allocatable: {
                r = get_type(down_cast<ASR::Allocatable_t>(t)->m_type, type_decl) + ", allocatable";
                break;
            } case ASR::ttypeType::Pointer: {
                r = get_type(down_cast<ASR::Pointer_t>(t)->m_type, type_decl) + ", pointer";
                break;
            } case ASR::ttypeType::Reference: {
                // Not Fortran: a member of a host frame (see BindReference)
                r = get_type(down_cast<ASR::Reference_t>(t)->m_type, type_decl) + ", reference";
                break;
            } case ASR::ttypeType::StructType: {
                if (!type_decl) {
                    throw LCompilersException("Missing derived type symbol while generating Fortran type spec");
                }
                std::string struct_name = ASRUtils::symbol_name(type_decl);
                if (struct_name == "~assumed_type") {
                    r = "type(*)";
                    break;
                }
                if (ASRUtils::is_unlimited_polymorphic_type(type_decl) ||
                        struct_name == "~unlimited_polymorphic_type") {
                    r = "class(*)";
                    break;
                }
                r = "type(";
                r += struct_name;
                r += ")";
                if (std::find(import_struct_type.begin(), import_struct_type.end(),
                        struct_name) == import_struct_type.end() && is_interface) {
                    // Push unique struct names;
                    import_struct_type.push_back(struct_name);
                }
                break;
            } case ASR::ttypeType::CPtr: {
                r = "type(c_ptr)";
                break;
            } case ASR::ttypeType::FunctionType: {
                if (!type_decl) {
                    throw LCompilersException("Missing procedure symbol while generating Fortran type spec");
                }
                r = "procedure(";
                r += ASRUtils::symbol_name(type_decl);
                r += ")";
                break;
            }
            default:
                throw LCompilersException("The type `"
                    + ASRUtils::type_to_str_python_symbol(t, type_decl) + "` is not handled yet");
        }
        return r;
    }

    template <typename T>
    void handle_compare(const T& x) {
        std::string r = "", m_op = cmpop2str(x.m_op);
        int current_precedence = last_expr_precedence;
        visit_expr_with_precedence(*x.m_left, current_precedence);
        r += src;
        r += m_op;
        visit_expr_with_precedence(*x.m_right, current_precedence);
        r += src;
        last_expr_precedence = current_precedence;
        src = r;
    }

    void visit_ScopedVariableAttribute(const ASR::ScopedVariableAttribute_t &x) {
        std::string name = call_name(x.m_variable);
        src.clear();
        if (x.m_is_volatile) src += indent + "volatile :: " + name + "\n";
        if (x.m_is_asynchronous) src += indent + "asynchronous :: " + name + "\n";
    }

    void append_scoped_variable_attributes(SymbolTable *symtab, std::string &r) {
        for (auto &item : symtab->get_scope()) {
            if (is_a<ASR::ScopedVariableAttribute_t>(*item.second)) {
                visit_symbol(*item.second);
                r += src;
            }
        }
    }

    void append_namelist_declarations(SymbolTable *symtab, std::string &r) {
        for (auto &item : symtab->get_scope()) {
            if (is_a<ASR::Namelist_t>(*item.second)) {
                ASR::Namelist_t *nml = ASR::down_cast<ASR::Namelist_t>(item.second);
                std::string line = indent;
                line += "namelist /";
                line += nml->m_group_name;
                line += "/ ";
                for (size_t i = 0; i < nml->n_var_list; i++) {
                    line += ASRUtils::symbol_name(nml->m_var_list[i]);
                    if (i + 1 < nml->n_var_list) {
                        line += ", ";
                    }
                }
                handle_line_truncation(line, 2);
                line += "\n";
                r += line;
            }
        }
    }

    // The statements that put the variables of `symtab` into common
    // blocks: the COMMON statement of each block, followed by the
    // EQUIVALENCE statements of its associations, the SAVE statement of a
    // saved block and the DATA statements of its initialized variables.
    void append_common_block_declarations(SymbolTable *symtab, std::string &r) {
        for (auto &item : symtab->get_scope()) {
            if (!is_a<ASR::CommonBlock_t>(*item.second)) {
                continue;
            }
            ASR::CommonBlock_t *block = down_cast<ASR::CommonBlock_t>(item.second);
            std::string name = block->m_block_name ? block->m_block_name : "";
            std::string line = indent + "common /" + name + "/ ";
            for (size_t i = 0; i < block->n_members; i++) {
                if (i > 0) line += ", ";
                line += ASRUtils::symbol_name(block->m_members[i]);
            }
            handle_line_truncation(line, 2);
            r += line + "\n";
            if (block->m_abi == ASR::abiType::BindC) {
                r += indent + "bind(c, name=\"" + std::string(block->m_link_name)
                    + "\") :: /" + name + "/\n";
            }
            for (size_t i = 0; i < block->n_associations; i++) {
                visit_expr(*block->m_associations[i].m_designator);
                line = indent + "equivalence (" + src + ", ";
                visit_expr(*block->m_associations[i].m_anchor);
                line += src + ")";
                handle_line_truncation(line, 2);
                r += line + "\n";
            }
            // Blank common is always saved and cannot be named in a SAVE
            // statement.
            if (block->m_storage == ASR::storage_typeType::Save && block->m_block_name) {
                r += indent + "save /" + name + "/\n";
            }
            auto data = [&](ASR::symbol_t *sym) {
                ASR::Variable_t *v = down_cast<ASR::Variable_t>(sym);
                ASR::expr_t *value = v->m_value ? v->m_value : v->m_symbolic_value;
                if (value == nullptr) return;
                std::string line = indent + "data " + std::string(v->m_name) + " / "
                    + data_values(value) + " /";
                handle_line_truncation(line, 2);
                r += line + "\n";
            };
            for (size_t i = 0; i < block->n_members; i++) {
                data(block->m_members[i]);
            }
            for (size_t i = 0; i < block->n_associations; i++) {
                data(block->m_associations[i].m_variable);
            }
        }
    }

    // The initializer `value_src` of a variable of type `var_type`. An array
    // constant initial value holds the elements in array element order with
    // rank one, while the initializer of a multidimensional array must have
    // its shape.
    std::string reshape_to_variable_shape(ASR::ttype_t *var_type,
            ASR::expr_t *value, const std::string &value_src) {
        ASR::ttype_t *type = ASRUtils::type_get_past_allocatable_pointer(var_type);
        if (!ASR::is_a<ASR::Array_t>(*type)) return value_src;
        ASR::Array_t *arr = down_cast<ASR::Array_t>(type);
        ASR::ttype_t *value_type = ASRUtils::expr_type(value);
        if (arr->n_dims < 2 || !ASRUtils::is_array(value_type)
                || static_cast<size_t>(ASRUtils::extract_n_dims_from_ttype(value_type)) == arr->n_dims) {
            return value_src;
        }
        std::string r = "reshape(" + value_src + ", [";
        for (size_t i = 0; i < arr->n_dims; i++) {
            LCOMPILERS_ASSERT(arr->m_dims[i].m_length);
            if (i > 0) r += ", ";
            visit_expr(*arr->m_dims[i].m_length);
            r += src;
        }
        return r + "])";
    }

    // The value list of a DATA statement that gives a variable the initial
    // value `value`: the elements of an array in array element order.
    std::string data_values(ASR::expr_t *value) {
        ASR::expr_t *constant = ASRUtils::expr_value(value);
        if (constant != nullptr && ASR::is_a<ASR::ArrayConstant_t>(*constant)) {
            ASR::ArrayConstant_t *array = down_cast<ASR::ArrayConstant_t>(constant);
            size_t n = ASRUtils::get_fixed_size_of_array(array->m_type);
            std::string r;
            for (size_t i = 0; i < n; i++) {
                if (i > 0) r += ", ";
                r += array_constant_element(*array, i);
            }
            return r;
        }
        visit_expr(constant ? *constant : *value);
        return src;
    }

    // The derived type, enum and union definitions of `symtab`, each after
    // the ones it depends on.
    void append_struct_definitions(SymbolTable *symtab, std::string &r) {
        std::map<std::string, std::vector<std::string>> struct_dep_graph;
        for (auto &item : symtab->get_scope()) {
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
            ASR::symbol_t* struct_sym = symtab->get_symbol(item);
            if (struct_sym == nullptr ||
                    (!ASR::is_a<ASR::Struct_t>(*struct_sym) &&
                     !ASR::is_a<ASR::Enum_t>(*struct_sym) &&
                     !ASR::is_a<ASR::Union_t>(*struct_sym))) {
                // A dependency declared in an enclosing scope or imported via
                // ExternalSymbol is already emitted elsewhere.
                continue;
            }
            visit_symbol(*struct_sym);
            r += src;
        }
    }

    /********************************** Unit **********************************/
    void visit_TranslationUnit(const ASR::TranslationUnit_t &x) {
        unprinted_symbols = unprinted_call_symbols(x);
        std::string r = "";
        std::vector<std::string> build_order
            = ASRUtils::determine_module_dependencies(x);
        for (auto &item : build_order) {
            LCOMPILERS_ASSERT(x.m_symtab->get_symbol(item)
                != nullptr);
            ASR::symbol_t *mod = x.m_symtab->get_symbol(item);
            visit_symbol(*mod);
            r += src;
            r += "\n";
        }

        tu_functions = "";
        for (auto &item : x.m_symtab->get_scope()) {
            if (is_a<ASR::Function_t>(*item.second) && !unprinted_symbol(item.second)) {
                visit_symbol(*item.second);
                tu_functions += src;
                tu_functions += "\n";
            }
        }

        // Emit Struct/Enum/Union definitions from Translational Unit scope
        std::map<std::string, std::vector<std::string>> struct_deps;
        for (auto &item : x.m_symtab->get_scope()) {
            if (ASR::is_a<ASR::Struct_t>(*item.second) ||
                    ASR::is_a<ASR::Enum_t>(*item.second) ||
                    ASR::is_a<ASR::Union_t>(*item.second)) {
                std::vector<std::string> struct_deps_vec;
                std::pair<char**, size_t> struct_deps_ptr = ASRUtils::symbol_dependencies(item.second);
                for( size_t i = 0; i < struct_deps_ptr.second; i++ ) {
                    struct_deps_vec.push_back(std::string(struct_deps_ptr.first[i]));
                }
                struct_deps[item.first] = struct_deps_vec;
            }
        }
        if (!struct_deps.empty()) {
            std::vector<std::string> tu_struct_deps = ASRUtils::order_deps(struct_deps);
            for (auto &item : tu_struct_deps) {
                ASR::symbol_t* struct_sym = x.m_symtab->get_symbol(item);
                if (struct_sym == nullptr ||
                        (!ASR::is_a<ASR::Struct_t>(*struct_sym) &&
                         !ASR::is_a<ASR::Enum_t>(*struct_sym) &&
                         !ASR::is_a<ASR::Union_t>(*struct_sym))) {
                    continue;
                }
                visit_symbol(*struct_sym);
                r += src;
                r += "\n";
            }
        }

        for (auto &item : x.m_symtab->get_scope()) {
            if (is_a<ASR::BlockData_t>(*item.second)) {
                visit_symbol(*item.second);
                r += src;
                r += "\n";
            }
        }

        // Main program
        bool has_program = false;
        for (auto &item : x.m_symtab->get_scope()) {
            if (is_a<ASR::Program_t>(*item.second)) {
                visit_symbol(*item.second);
                r += src;
                has_program = true;
            }
        }
        // A program contains the external procedures of its file; a file
        // without one has them on their own.
        if (!has_program) {
            r += tu_functions;
        }
        src = r;
    }

    /********************************* Symbol *********************************/
    void visit_Program(const ASR::Program_t &x) {
        std::string r;
        r = "program";
        r += " ";
        r.append(x.m_name);
        handle_line_truncation(r, 2);
        r += "\n";
        for (auto &item : x.m_symtab->get_scope()) {
            if (is_a<ASR::ExternalSymbol_t>(*item.second)) {
                visit_symbol(*item.second);
                r += src;
            }
        }
        r += indent + "implicit none";
        r += "\n";
        append_struct_definitions(x.m_symtab, r);
        std::vector<std::string> var_order = ASRUtils::determine_variable_declaration_order(x.m_symtab);
        for (auto &item : var_order) {
            ASR::symbol_t* var_sym = x.m_symtab->get_symbol(item);
            if (is_a<ASR::Variable_t>(*var_sym)) {
                visit_symbol(*var_sym);
                r += src;
            }
        }
        append_common_block_declarations(x.m_symtab, r);
        append_namelist_declarations(x.m_symtab, r);
        append_scoped_variable_attributes(x.m_symtab, r);

        for (auto &item : x.m_symtab->get_scope()) {
            if (is_a<ASR::Function_t>(*item.second)
                    && ASRUtils::is_bare_implicit_interface(
                        *down_cast<ASR::Function_t>(item.second))) {
                visit_symbol(*item.second);
                r += src;
            }
        }

        visit_body(x, r, false);

        bool prepend_contains_keyword = true;
        for (auto &item : x.m_symtab->get_scope()) {
            if (is_a<ASR::Function_t>(*item.second) && unprinted_symbol(item.second)) {
                continue;
            }
            if (is_a<ASR::Function_t>(*item.second)
                    && ASRUtils::is_bare_implicit_interface(
                        *down_cast<ASR::Function_t>(item.second))) {
                continue;
            }
            if (is_a<ASR::Function_t>(*item.second)) {
                if (prepend_contains_keyword) {
                    prepend_contains_keyword = false;
                    r += "\n";
                    r += "contains";
                    r += "\n\n";
                }
                visit_symbol(*item.second);
                r += src;
                r += "\n";
            }
        }
        if (tu_functions.size() > 0) {
            if (prepend_contains_keyword) {
                r += "\n";
                r += "contains";
                r += "\n\n";
            }
            r += tu_functions;
        }
        r += "end program";
        r += " ";
        r.append(x.m_name);
        r += "\n";
        src = r;
    }

    void visit_Module(const ASR::Module_t &x) {
        std::string r;
        if (x.m_intrinsic && (
            strcmp(x.m_name, "lfortran_intrinsic_iso_c_binding") == 0 ||
            strcmp(x.m_name, "lfortran_intrinsic_iso_fortran_env") == 0)) {
            return;
        }
        std::string mod_name = x.m_name;
        if (auto at = mod_name.rfind('@'); at != std::string::npos) {
            mod_name = mod_name.substr(at + 1);
        }
        r = "module";
        r += " ";
        r.append(mod_name);
        handle_line_truncation(r, 2);
        r += "\n";
        for (auto &item : x.m_symtab->get_scope()) {
            if (is_a<ASR::ExternalSymbol_t>(*item.second)) {
                visit_symbol(*item.second);
                r += src;
            }
        }
        r += indent + "implicit none";
        r += "\n";
        for (auto &item : x.m_symtab->get_scope()) {
            if (is_a<ASR::GenericProcedure_t>(*item.second)) {
                visit_symbol(*item.second);
                r += src;

            }
        }
        append_struct_definitions(x.m_symtab, r);
        std::vector<std::string> var_order = ASRUtils::determine_variable_declaration_order(x.m_symtab);
        for (auto &item : var_order) {
            ASR::symbol_t* var_sym = x.m_symtab->get_symbol(item);
            if (is_a<ASR::Variable_t>(*var_sym)) {
                visit_symbol(*var_sym);
                r += src;
            }
        }
        append_common_block_declarations(x.m_symtab, r);
        append_namelist_declarations(x.m_symtab, r);
        append_scoped_variable_attributes(x.m_symtab, r);
        std::vector<std::string> func_name;
        std::vector<std::string> interface_func_name;
        for (auto &item : x.m_symtab->get_scope()) {
            if (is_a<ASR::Function_t>(*item.second)) {
                ASR::Function_t *f = down_cast<ASR::Function_t>(item.second);
                if (unprinted_symbol(item.second)) {
                    continue;
                } else if (ASRUtils::is_device_kernel(item.second)) {
                    func_name.push_back(item.first);
                } else if (ASRUtils::is_bare_implicit_interface(*f)) {
                    visit_symbol(*item.second);
                    r += src;
                } else if (ASRUtils::get_FunctionType(f)->m_deftype == ASR::deftypeType::Interface) {
                    interface_func_name.push_back(item.first);
                } else {
                    func_name.push_back(item.first);
                }
            }
        }
        for (size_t i = 0; i < interface_func_name.size(); i++) {
            if (i == 0) {
                r += "interface\n";
                is_interface = true;
                inc_indent();
            }
            visit_symbol(*x.m_symtab->get_symbol(interface_func_name[i]));
            r += src;
            if (i < interface_func_name.size() - 1) {
                r += "\n";
            } else {
                dec_indent();
                is_interface = false;
                r += "end interface\n";
            }
        }
        for (size_t i = 0; i < func_name.size(); i++) {
            if (i == 0) {
                r += "\n";
                r += "contains";
                r += "\n\n";
            }
            visit_symbol(*x.m_symtab->get_symbol(func_name[i]));
            r += src;
            if (i < func_name.size()) r += "\n";
        }
        r += "end module";
        r += " ";
        r.append(mod_name);
        r += "\n";
        src = r;
    }

    void visit_BlockData(const ASR::BlockData_t &x) {
        std::string name = x.m_block_data_name ? " " + std::string(x.m_block_data_name) : "";
        std::string r = "block data" + name + "\n";
        for (auto &item : x.m_symtab->get_scope()) {
            if (is_a<ASR::ExternalSymbol_t>(*item.second)) {
                visit_symbol(*item.second);
                r += src;
            }
        }
        r += indent + "implicit none\n";
        append_struct_definitions(x.m_symtab, r);
        std::vector<std::string> var_order = ASRUtils::determine_variable_declaration_order(x.m_symtab);
        for (auto &item : var_order) {
            ASR::symbol_t* var_sym = x.m_symtab->get_symbol(item);
            if (is_a<ASR::Variable_t>(*var_sym)) {
                visit_symbol(*var_sym);
                r += src;
            }
        }
        append_common_block_declarations(x.m_symtab, r);
        append_scoped_variable_attributes(x.m_symtab, r);
        r += "end block data" + name + "\n";
        src = r;
    }

    void visit_Function(const ASR::Function_t &x) {
        if (unprinted_symbol(const_cast<ASR::symbol_t*>(&x.base))) {
            src.clear();
            return;
        }
        if (ASRUtils::is_device_kernel(&x.base)) {
            visit_device_kernel(x);
            return;
        }
        if (ASRUtils::is_bare_implicit_interface(x)) {
            // `integer, external :: f` — not an interface block and not a
            // bodiless implementation.
            std::string r = indent;
            if (x.m_return_var) {
                ASR::Variable_t *return_var = ASRUtils::EXPR2VAR(x.m_return_var);
                r += get_type(return_var->m_type, return_var->m_type_declaration);
                r += ", ";
            }
            r += "external :: ";
            r.append(x.m_name);
            r += "\n";
            src = r;
            return;
        }
        std::string r = indent;
        ASR::FunctionType_t *type = ASR::down_cast<ASR::FunctionType_t>(x.m_function_signature);
        bool wrap_in_interface = false;
        if (type->m_deftype == ASR::deftypeType::Interface && !is_interface) {
            wrap_in_interface = true;
            r += "interface\n";
            inc_indent();
            r += indent;
        }
        current_pass_self_args.clear();
        SymbolTable *parent_symtab = ASRUtils::symbol_parent_symtab(
            (ASR::symbol_t*) &x);
        if (parent_symtab) {
            for (auto &item : parent_symtab->get_scope()) {
                if (!ASR::is_a<ASR::Struct_t>(*item.second)) {
                    continue;
                }
                ASR::Struct_t *st = ASR::down_cast<ASR::Struct_t>(item.second);
                for (auto &st_item : st->m_symtab->get_scope()) {
                    if (!ASR::is_a<ASR::StructMethodDeclaration_t>(*st_item.second)) {
                        continue;
                    }
                    ASR::StructMethodDeclaration_t *decl =
                        ASR::down_cast<ASR::StructMethodDeclaration_t>(st_item.second);
                    if (decl->m_is_nopass) {
                        continue;
                    }
                    if (std::string(decl->m_proc_name) == std::string(x.m_name)) {
                        if (decl->m_self_argument) {
                            current_pass_self_args.insert(std::string(decl->m_self_argument));
                        } else if (x.n_args > 0 && ASR::is_a<ASR::Var_t>(*x.m_args[0])) {
                            ASR::Variable_t *self_var =
                                ASR::down_cast<ASR::Variable_t>(ASR::down_cast<ASR::Var_t>(x.m_args[0])->m_v);
                            current_pass_self_args.insert(std::string(self_var->m_name));
                        }
                    }
                }
            }
        }
        // An elemental procedure is pure unless it is declared impure.
        if (type->m_elemental && !type->m_pure) {
            r += "impure ";
        } else if (type->m_pure && !type->m_elemental) {
            r += "pure ";
        }
        if (type->m_elemental) {
            r += "elemental ";
        }
        bool is_return_var_declared = false;
        if (x.m_return_var) {
            bool return_var_in_function_header = true;
            ASR::Variable_t *return_var = ASRUtils::EXPR2VAR(x.m_return_var);
            if (ASR::is_a<ASR::String_t>(*ASRUtils::expr_type(x.m_return_var)) ||
                    return_var->m_is_volatile || return_var->m_is_asynchronous) {
                // These declarations need the specification part.
                return_var_in_function_header = false;
            }
            if (return_var_in_function_header &&
                !ASRUtils::is_array(ASRUtils::expr_type(x.m_return_var)) &&
                !ASRUtils::is_allocatable(ASRUtils::expr_type(x.m_return_var)) &&
                !ASRUtils::is_pointer(ASRUtils::expr_type(x.m_return_var))) {
                is_return_var_declared = true;
                ASR::Variable_t *return_var = ASRUtils::EXPR2VAR(x.m_return_var);
                r += get_type(return_var->m_type, return_var->m_type_declaration);
                r += " ";
            }
            r += "function";
        } else {
            r += "subroutine";
        }
        r += " ";
        r.append(x.m_name);
        r += "(";
        for (size_t i = 0; i < x.n_args; i ++) {
            visit_expr(*x.m_args[i]);
            r += src;
            if (i < x.n_args-1) r += ", ";
        }
        r += ")";
        handle_line_truncation(r, 2);
        std::string return_var = "";
        if (x.m_return_var) {
            LCOMPILERS_ASSERT(is_a<ASR::Var_t>(*x.m_return_var));
            visit_expr(*x.m_return_var);
            return_var = src;
            if (strcmp(x.m_name, return_var.c_str())) {
                r += " result(" + return_var + ")";
            }
        }
        if (type->m_abi == ASR::abiType::BindC) {
            r += " bind(c";
            if (type->m_bindc_name) {
                r += ", name = \"";
                r += type->m_bindc_name;
                r += "\"";
            }
            r += ")";
        }
        handle_line_truncation(r, 2);
        r += "\n";

        inc_indent();
        // What the procedure imports itself. A module's own procedure never
        // imports from that module, which it reaches by host association.
        if (!is_interface) {
            ASR::Module_t *own = ASRUtils::get_sym_module0(&x.base);
            for (auto &item : x.m_symtab->get_scope()) {
                if (!is_a<ASR::ExternalSymbol_t>(*item.second)) continue;
                ASR::ExternalSymbol_t *e = down_cast<ASR::ExternalSymbol_t>(item.second);
                if (own && strcmp(e->m_module_name, own->m_name) == 0) continue;
                visit_symbol(*item.second);
                r += src;
            }
            // Its own derived types, such as the frame of a host (see
            // nested_vars)
            append_struct_definitions(x.m_symtab, r);
        }
        {
            std::string variable_declaration;
            std::vector<std::string> var_order = ASRUtils::determine_variable_declaration_order(x.m_symtab);
            for (auto &item : var_order) {
                if (is_return_var_declared && item == return_var) continue;
                ASR::symbol_t* var_sym = x.m_symtab->get_symbol(item);
                if (is_a<ASR::Variable_t>(*var_sym)) {
                    visit_symbol(*var_sym);
                    variable_declaration += src;
                }
            }
            append_common_block_declarations(x.m_symtab, variable_declaration);
            append_namelist_declarations(x.m_symtab, variable_declaration);
            append_scoped_variable_attributes(x.m_symtab, variable_declaration);
            for (size_t i = 0; i < import_struct_type.size(); i ++) {
                if (i == 0) {
                    r += indent;
                    r += "import ";
                }
                r += import_struct_type[i];
                if (i < import_struct_type.size() - 1) {
                    r += ", ";
                } else {
                    handle_line_truncation(r, 2);
                    r += "\n";
                }
            }
            import_struct_type.clear();
            r += variable_declaration;
        }

        // Interface
        std::vector<std::string> internal_proc_name;
        for (auto &item : x.m_symtab->get_scope()) {
            if (is_a<ASR::Function_t>(*item.second)) {
                ASR::Function_t *f = down_cast<ASR::Function_t>(item.second);
                if (unprinted_symbol(item.second)) {
                    continue;
                } else if (ASRUtils::is_bare_implicit_interface(*f)) {
                    visit_symbol(*item.second);
                    r += src;
                } else if (ASRUtils::get_FunctionType(f)->m_deftype == ASR::deftypeType::Interface) {
                    is_interface = true;
                    r += indent;
                    r += "interface\n";
                    inc_indent();
                    visit_symbol(*item.second);
                    r += src;
                    handle_line_truncation(r, 2);
                    r += "\n";
                    dec_indent();
                    r += indent;
                    r += "end interface\n";
                    is_interface = false;
                } else {
                    internal_proc_name.push_back(std::string(f->m_name));
                }
            }
        }

        visit_body(x, r, false);

        if (internal_proc_name.size() > 0) {
            r += indent;
            r += "contains\n";
            for (size_t i = 0; i < internal_proc_name.size(); i++) {
                visit_symbol(*x.m_symtab->get_symbol(internal_proc_name[i]));
                r += src;
                if (i < internal_proc_name.size()) r += "\n";
            }
        }

        dec_indent();
        r += indent;
        r += "end ";
        if (x.m_return_var) {
            r += "function";
        } else {
            r += "subroutine";
        }
        r += " ";
        r.append(x.m_name);
        r += "\n";
        if (wrap_in_interface) {
            dec_indent();
            r += indent;
            r += "end interface\n";
        }
        current_pass_self_args.clear();
        src = r;
    }

    // A GPU kernel is subroutine-shaped and its arguments carry no intent
    // or interface attributes, so it is printed directly rather than through
    // the general function printer.
    void visit_device_kernel(const ASR::Function_t &x) {
        std::string r = indent;
        r += "subroutine";
        r += " ";
        r.append(x.m_name);
        r += "(";
        for (size_t i = 0; i < x.n_args; i++) {
            visit_expr(*x.m_args[i]);
            r += src;
            if (i < x.n_args - 1) r += ", ";
        }
        r += ")";
        handle_line_truncation(r, 2);
        r += "\n";
        inc_indent();
        std::vector<std::string> var_order
            = ASRUtils::determine_variable_declaration_order(x.m_symtab);
        for (auto &item : var_order) {
            ASR::symbol_t* var_sym = x.m_symtab->get_symbol(item);
            if (is_a<ASR::Variable_t>(*var_sym)) {
                visit_symbol(*var_sym);
                r += src;
            }
        }
        append_scoped_variable_attributes(x.m_symtab, r);
        visit_body(x, r);
        dec_indent();
        r += indent;
        r += "end subroutine";
        r += " ";
        r.append(x.m_name);
        r += "\n";
        src = r;
    }

    void visit_GenericProcedure(const ASR::GenericProcedure_t &x) {
        std::string r = indent;
        r += "interface ";
        r.append(x.m_name);
        handle_line_truncation(r, 2);
        r += "\n";
        inc_indent();
        r += indent;
        r += "module procedure ";
        for (size_t i = 0; i < x.n_procs; i++) {
            r += call_name(x.m_procs[i]);
            if (i < x.n_procs-1) r += ", ";
        }
        dec_indent();
        handle_line_truncation(r, 2);
        r += "\n";
        r += "end interface ";
        r.append(x.m_name);
        r += "\n";
        src = r;
    }

    // void visit_CustomOperator(const ASR::CustomOperator_t &x) {}

    void visit_ExternalSymbol(const ASR::ExternalSymbol_t &x) {
        // Ensure no stale output leaks when this symbol does not emit a use line.
        src.clear();
        // Skip internal  helper symbols that are not valid Fortran identifiers in a USE ONLY list.
        if ((std::string(x.m_name).find('@') != std::string::npos && !is_specific_import(x)) ||
            std::string(x.m_original_name).find('@') != std::string::npos) {
            return;
        }
        std::string local_name = import_name(x);
        auto append_import_name = [&](std::string &out) {
            if (local_name == x.m_original_name) {
                out += local_name;
            } else {
                out += local_name;
                out += " => ";
                out += std::string(x.m_original_name);
            }
        };
        ASR::symbol_t *sym = down_cast<ASR::symbol_t>(
            ASRUtils::symbol_parent_symtab(x.m_external)->asr_owner);
        if (strcmp(x.m_module_name, "lfortran_intrinsic_iso_c_binding") == 0 &&
            sym && ASR::is_a<ASR::Module_t>(*sym) &&
            ASR::down_cast<ASR::Module_t>(sym)->m_intrinsic) {
            src = indent;
            src += "use";
            src += ", intrinsic :: ";
            src += "iso_c_binding";
            src += ", only: ";
            append_import_name(src);
            src += "\n";
            return;
        }
        if (strcmp(x.m_module_name, "lfortran_intrinsic_iso_fortran_env") == 0 &&
            sym && ASR::is_a<ASR::Module_t>(*sym) &&
            ASR::down_cast<ASR::Module_t>(sym)->m_intrinsic) {
            src = indent;
            src += "use";
            src += ", intrinsic :: ";
            src += "iso_fortran_env";
            src += ", only: ";
            append_import_name(src);
            src += "\n";
            return;
        }
        if (!is_a<ASR::Struct_t>(*sym) && !is_a<ASR::Enum_t>(*sym)) {
            src = indent;
            src += "use ";
            std::string ext_mod_name = x.m_module_name;
            if (auto at = ext_mod_name.rfind('@'); at != std::string::npos) {
                ext_mod_name = ext_mod_name.substr(at + 1);
            }
            src.append(ext_mod_name);
            src += ", only: ";
            std::string import_name;
            append_import_name(import_name);
            if (src.size() + import_name.size() > 120) {
                // Long names do not fit on a line; break it between tokens,
                // where a continuation needs no leading ampersand.
                std::string cont = "&\n" + indent + std::string(2 * indent_spaces, ' ');
                src += cont + local_name;
                if (local_name != x.m_original_name) {
                    src += " => " + cont + std::string(x.m_original_name);
                }
            } else {
                src += import_name;
            }
            src += "\n";
        }
    }

    void visit_Struct(const ASR::Struct_t &x) {
        if (x.m_name[0] == '~') {
            src.clear();
            return;
        }
        std::string r = indent;
        r += "type";
        if (x.m_parent) {
            r += ", extends(";
            r += ASRUtils::symbol_name(x.m_parent);
            r += ")";
        }
        if (x.m_is_abstract) {
            r += ", abstract";
        }
        if (x.m_abi == ASR::abiType::BindC) {
            r += ", bind(c)";
        }
        r += " :: ";
        r.append(x.m_name);
        handle_line_truncation(r, 2);
        r += "\n";
        inc_indent();
        if (x.m_is_sequence) {
            r += indent + "sequence\n";
        }
        bool old_in_struct_member_declaration = in_struct_member_declaration;
        in_struct_member_declaration = true;
        for (size_t i = 0; i < x.n_members; i++) {
            ASR::symbol_t* var_sym = x.m_symtab->get_symbol(x.m_members[i]);
            if (is_a<ASR::Variable_t>(*var_sym)) {
                visit_symbol(*var_sym);
                r += src;
            }
        }
        in_struct_member_declaration = old_in_struct_member_declaration;

        std::vector<std::string> class_procedure_order = ASRUtils::determine_class_procedure_declaration_order(x.m_symtab);
        if (class_procedure_order.size() > 0) r += "contains\n";
        for (auto &item : class_procedure_order) {
            ASR::symbol_t* class_procedure_sym = x.m_symtab->get_symbol(item);
            if (is_a<ASR::StructMethodDeclaration_t>(*class_procedure_sym)) {
                visit_symbol(*class_procedure_sym);
                r += src;
            }
        }

        dec_indent();
        r += indent;
        r += "end type ";
        r.append(x.m_name);
        r += "\n";
        src = r;
    }

    void visit_Enum(const ASR::Enum_t &x) {
        std::string r = indent;
        r += "enum, bind(c)\n";
        inc_indent();
        for (auto it: x.m_symtab->get_scope()) {
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(it.second);
            r += indent;
            r += "enumerator :: ";
            r.append(var->m_name);
            r += " = ";
            visit_expr(*var->m_value);
            r += src;
            r += "\n";
        }
        dec_indent();
        r += indent;
        r += "end enum\n";
        src = r;
    }

    // void visit_Union(const ASR::Union_t &x) {}

    void visit_Variable(const ASR::Variable_t &x) {
        if (unprinted_symbol(const_cast<ASR::symbol_t*>(&x.base))) {
            src.clear();
            return;
        }
        std::string r = indent;
        std::string dims = "(";
        std::string var_type = get_type(x.m_type, x.m_type_declaration);
        ASR::ttype_t *base_type = ASRUtils::type_get_past_allocatable_pointer(x.m_type);
        if (ASR::is_a<ASR::StructType_t>(*base_type)) {
            bool emit_class = current_pass_self_args.find(std::string(x.m_name))
                != current_pass_self_args.end();
            if (!emit_class && x.m_type_declaration) {
                ASR::symbol_t *decl = ASRUtils::symbol_get_past_external(x.m_type_declaration);
                if (ASR::is_a<ASR::Struct_t>(*decl)) {
                    emit_class = ASR::down_cast<ASR::Struct_t>(decl)->m_is_abstract;
                }
            }
            if (emit_class && var_type.rfind("type(", 0) == 0) {
                var_type.replace(0, 5, "class(");
            }
        }
        r += var_type;
        switch (x.m_intent) {
            case ASR::intentType::In : {
                r += ", intent(in)";
                break;
            } case ASR::intentType::InOut : {
                r += ", intent(inout)";
                break;
            } case ASR::intentType::Out : {
                r += ", intent(out)";
                break;
            } case ASR::intentType::Local : {
                // Pass
                break;
            } case ASR::intentType::ReturnVar : {
                // Pass
                break;
            } case ASR::intentType::Unspecified : {
                // Pass
                break;
            }
            default:
                throw LCompilersException("Intent type is not handled");
        }
        if (x.m_presence == ASR::presenceType::Optional) {
            r += ", optional";
        }
        if (x.m_storage == ASR::storage_typeType::Parameter) {
            r += ", parameter";
        } else if (x.m_storage == ASR::storage_typeType::Save && !in_struct_member_declaration
                && ASRUtils::get_common_block(&x) == nullptr) {
            // A variable in a common block cannot have the SAVE attribute: it
            // is saved with its block (`save /blk/`).
            r += ", save";
        } else if (ASRUtils::is_host_associated(x)) {
            // Not Fortran: an alias of a host variable, bound on entry to
            // the variable its symbolic value designates
            r += ", host_associated";
        }
        if (x.m_value_attr) {
            r += ", value";
        }
        if (x.m_target_attr) {
            r += ", target";
        }
        if (x.m_is_volatile) {
            r += ", volatile";
        }
        if (x.m_is_asynchronous) {
            r += ", asynchronous";
        }
        r += " :: ";
        r.append(x.m_name);
        if (ASRUtils::get_common_block(&x) != nullptr) {
            // A variable in a common block cannot be initialized in its
            // declaration; a DATA statement gives it its initial value, see
            // append_common_block_declarations.
            handle_line_truncation(r, 2);
            r += "\n";
            src = r;
            return;
        }
        if (ASRUtils::is_host_associated(x)) {
            r += " => ";
            visit_expr(*x.m_symbolic_value);
            r += src;
        } else if (x.m_symbolic_value && x.m_value && ASR::is_a<ASR::StringChr_t>(*x.m_symbolic_value) && ASR::is_a<ASR::StringConstant_t>(*x.m_value)) {
            r += " = ";
            visit_expr(*x.m_symbolic_value);
            r += src;
        } else if (x.m_value && !ASR::is_a<ASR::ArrayReshape_t>(*x.m_symbolic_value)) {
            ASR::ttype_t *base_type_value = ASRUtils::type_get_past_allocatable_pointer(x.m_type);
            bool is_c_ptr = ASR::is_a<ASR::CPtr_t>(*base_type_value);
            // `p => tgt` and `p => null()` are both pointer assignments and
            // are spelled with an arrow; a c pointer is an ordinary value.
            bool is_pointer_init = ASRUtils::is_pointer(x.m_type)
                && ASRUtils::is_pointer_association_initializer(x.m_value);
            if ((ASR::is_a<ASR::PointerNullConstant_t>(*x.m_value) || is_pointer_init)
                    && !is_c_ptr) {
                r += " => ";
            } else {
                r += " = ";
                // For parameters, prefer the original symbolic expression over the
                // evaluated value. Unwrap any implicit Cast nodes that the compiler
                // added for type compatibility so the output stays readable.
                if (x.m_storage == ASR::storage_typeType::Parameter && x.m_symbolic_value) {
                    const ASR::expr_t* sym = x.m_symbolic_value;
                    while (ASR::is_a<ASR::Cast_t>(*sym)) {
                        sym = ASR::down_cast<ASR::Cast_t>(sym)->m_arg;
                    }
                    if (!ASR::is_a<ASR::IntegerConstant_t>(*sym) &&
                            !ASR::is_a<ASR::RealConstant_t>(*sym) &&
                            !ASR::is_a<ASR::LogicalConstant_t>(*sym) &&
                            !ASR::is_a<ASR::StringConstant_t>(*sym) &&
                            !ASR::is_a<ASR::ComplexConstant_t>(*sym) &&
                            !ASR::is_a<ASR::IntrinsicArrayFunction_t>(*sym)) {
                        visit_expr(*sym);
                        r += src;
                        handle_line_truncation(r, 2);
                        r += "\n";
                        src = r;
                        return;
                    }
                }
            }
            visit_expr(*x.m_value);
            r += reshape_to_variable_shape(x.m_type, x.m_value, src);
        } else if (x.m_symbolic_value) {
            r += " = ";
            visit_expr(*x.m_symbolic_value);
            r += src;
        }
        handle_line_truncation(r, 2);
        r += "\n";
        if (x.m_ignore_tkr != nullptr) {
            std::string letters;
            if (x.m_ignore_tkr->m_type) letters += 't';
            if (x.m_ignore_tkr->m_kind) letters += 'k';
            if (x.m_ignore_tkr->m_rank) letters += 'r';
            if (x.m_ignore_tkr->m_device) letters += 'd';
            if (x.m_ignore_tkr->m_contiguous) letters += 'c';
            r += indent + "!dir$ ignore_tkr (" + letters + ") " + std::string(x.m_name) + "\n";
        }
        src = r;
    }

    void visit_StructMethodDeclaration(const ASR::StructMethodDeclaration_t &x) {
        std::string r = indent;
        r += "procedure";
        if (x.m_is_deferred) {
            if (strcmp(x.m_name, x.m_proc_name)) {
                r += "(";
                r += std::string(x.m_proc_name);
                r += ")";
            }
            r += ", deferred";
            if (x.m_access == ASR::accessType::Private) {
                r += ", private";
            }
            r += " :: ";
            r += std::string(x.m_name);
        } else {
            if (x.m_access == ASR::accessType::Private) {
                r += ", private";
            }
            r += " :: ";
            r += std::string(x.m_name);
            if (strcmp(x.m_name, x.m_proc_name)) {
                r += " => ";
                r += std::string(x.m_proc_name);
            }
        }
        r += "\n";
        src = r;
    }

    // void visit_AssociateBlock(const ASR::AssociateBlock_t &x) {}

    void visit_Block(const ASR::Block_t &x) {
        // Generate Fortran for a Block symbol in place
        std::string r = indent;
        if (x.m_name) {
            r += std::string(x.m_name) + " : ";
        }
        r += "block\n";

        inc_indent();
        // Emit any use statements from this scope
        for (auto &item : x.m_symtab->get_scope()) {
            if (is_a<ASR::ExternalSymbol_t>(*item.second)) {
                visit_symbol(*item.second);
                r += src;
            }
        }
        // Emit local variable declarations
        std::vector<std::string> var_order = ASRUtils::determine_variable_declaration_order(x.m_symtab);
        for (auto &item : var_order) {
            ASR::symbol_t* var_sym = x.m_symtab->get_symbol(item);
            if (is_a<ASR::Variable_t>(*var_sym)) {
                visit_symbol(*var_sym);
                r += src;
            }
        }

        append_scoped_variable_attributes(x.m_symtab, r);
        // Emit the block body
        for (size_t i = 0; i < x.n_body; i++) {
            visit_stmt(*x.m_body[i]);
            r += src;
        }
        dec_indent();

        r += indent;
        r += "end block";
        if (x.m_name) {
            r += " " + std::string(x.m_name);
        }
        r += "\n";
        src = r;
    }

    // void visit_Requirement(const ASR::Requirement_t &x) {}

    // void visit_Template(const ASR::Template_t &x) {}

    /********************************** Stmt **********************************/
    void visit_Allocate(const ASR::Allocate_t &x) {
        bool has_source_expr = x.m_source != nullptr;
        bool prefer_mold_clause = false;
        bool has_object_type_spec = false;
        std::vector<std::string> type_specs, objects;
        for (size_t i = 0; i < x.n_args; i ++) {
            std::string type_spec;
            bool emit_type_spec = x.m_args[i].m_type != nullptr;
            if (emit_type_spec) {
                ASR::ttype_t *base_type = ASRUtils::type_get_past_allocatable_pointer(x.m_args[i].m_type);
                if ((ASR::is_a<ASR::StructType_t>(*base_type) ||
                     ASR::is_a<ASR::FunctionType_t>(*base_type)) &&
                    x.m_args[i].m_sym_subclass == nullptr) {
                    emit_type_spec = false;
                    prefer_mold_clause = true;
                }
            }
            if (emit_type_spec && x.m_args[i].m_len_expr && !has_source_expr) {
                emit_type_spec = false;
            }
            if (emit_type_spec && has_source_expr) {
                has_object_type_spec = true;
                emit_type_spec = false;
            }
            if (emit_type_spec) {
                has_object_type_spec = true;
                type_spec += get_type(x.m_args[i].m_type, x.m_args[i].m_sym_subclass);
                type_spec += " :: ";
            }
            if (x.m_args[i].m_len_expr) {
                has_object_type_spec = true;
                if (!has_source_expr) {
                    type_spec += "character(len=";
                    visit_expr(*x.m_args[i].m_len_expr);
                    type_spec += src;
                    type_spec += ") :: ";
                }
            }
            visit_expr(*x.m_args[i].m_a);
            std::string object = src;
            if (x.m_args[i].n_dims > 0) {
                object += "(";
                for (size_t j = 0; j < x.m_args[i].n_dims; j ++) {
                    visit_expr(*x.m_args[i].m_dims[j].m_length);
                    object += src;
                    if (j < x.m_args[i].n_dims-1) object += ", ";
                }
                object += ")";
            }
            type_specs.push_back(type_spec);
            objects.push_back(object);
        }
        std::string keywords;
        if (x.m_stat) {
            keywords += ", stat=";
            visit_expr(*x.m_stat);
            keywords += src;
        }
        if (x.m_errmsg) {
            keywords += ", errmsg=";
            visit_expr(*x.m_errmsg);
            keywords += src;
        }
        if (x.m_source) {
            bool emit_mold_clause = prefer_mold_clause || has_object_type_spec;
            keywords += emit_mold_clause ? ", mold=" : ", source=";
            visit_expr(*x.m_source);
            keywords += src;
        }
        // A type-spec applies to every object of an allocate statement, so
        // consecutive objects with the same type-spec share one statement
        // and objects with a different type-spec start a new one.
        std::string r;
        size_t i = 0;
        while (i < objects.size()) {
            r += indent + "allocate(" + type_specs[i] + objects[i];
            size_t j = i + 1;
            while (j < objects.size() && type_specs[j] == type_specs[i]) {
                r += ", " + objects[j];
                j++;
            }
            r += keywords + ")\n";
            i = j;
        }
        handle_line_truncation(r, 2);
        src = r;
    }

    // void visit_ReAlloc(const ASR::ReAlloc_t &x) {}

    void visit_Assign(const ASR::Assign_t &x) {
        std::string r;
        r += "assign";
        r += " ";
        // Preserves the existing character append of the label value.
        r += static_cast<char>(x.m_label);
        r += " ";
        r += "to";
        r += " ";
        r += x.m_variable;
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    void visit_Assignment(const ASR::Assignment_t &x) {
        std::string r = indent;
        visit_expr(*x.m_target);
        r += src;
        r += " = ";
        visit_expr(*x.m_value);
        r += src;
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    void visit_DebugCheckArrayBounds(const ASR::DebugCheckArrayBounds_t &x) {
        std::string r = indent;
        r += "! CheckBounds LHS = ";
        visit_expr(*x.m_target);
        r += src;
        r += ", RHS = ";
        for (size_t i = 0; i < x.n_components; i++) {
            visit_expr(*x.m_components[i]);
            r += src;
            r += ", ";
            handle_line_truncation(r, 2);
        }
        r += "\n";
        src = r;
    }

    void visit_Associate(const ASR::Associate_t &x) {
        // Association of the temporary that holds a procedure cast.
        // The cast is not Fortran; the call prints the procedure itself.
        if (ASR::is_a<ASR::Var_t>(*x.m_target)
                && unprinted_symbol(ASR::down_cast<ASR::Var_t>(x.m_target)->m_v)) {
            src.clear();
            return;
        }
        std::string t;
        if (x.m_form == ASR::pointer_bounds_formType::PointerBoundsSpec) {
            // The upper bounds follow from the data target: `p(lb:) => a`
            ASR::ArraySection_t* section = ASR::down_cast<ASR::ArraySection_t>(x.m_target);
            visit_expr(*section->m_v);
            t = std::move(src) + "(";
            for (size_t i = 0; i < section->n_args; i++) {
                visit_expr(*section->m_args[i].m_left);
                t += src + ":";
                if (i < section->n_args - 1) t += ", ";
            }
            t += ")";
        } else {
            visit_expr(*x.m_target);
            t = std::move(src);
        }
        visit_expr(*x.m_value);
        std::string v = std::move(src);
        src = indent + t + " => " + v + "\n";
    }

    // Not Fortran: binds the reference member of a host frame
    void visit_BindReference(const ASR::BindReference_t &x) {
        std::string r = indent + "bind_reference(";
        visit_expr(*x.m_reference);
        r += src + ", ";
        visit_expr(*x.m_variable);
        r += src + ")";
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    void visit_Cycle(const ASR::Cycle_t &x) {
        src = indent + "cycle";
        if (x.m_stmt_name) {
            src += " " + std::string(x.m_stmt_name);
        }
        src += "\n";
    }

    void visit_ExplicitDeallocate(const ASR::ExplicitDeallocate_t &x) {
        std::string r = indent;
        r += "deallocate(";
        for (size_t i = 0; i < x.n_vars; i ++) {
            visit_expr(*x.m_vars[i]);
            r += src;
            if (i < x.n_vars-1) r += ", ";
        }
        if (x.m_stat) {
            visit_expr(*x.m_stat);
            r += ", stat=" + src;
        }
        if (x.m_errmsg) {
            visit_expr(*x.m_errmsg);
            r += ", errmsg=" + src;
        }
        r += ")";
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    void visit_ImplicitDeallocate(const ASR::ImplicitDeallocate_t &x) {
        std::string r = indent;
        r += "deallocate(";
        for (size_t i = 0; i < x.n_vars; i ++) {
            visit_expr(*x.m_vars[i]);
            r += src;
            if (i < x.n_vars-1) r += ", ";
        }
        r += ") ";
        r += "! Implicit deallocate\n";
        src = r;
    }

    // A unit step is the default and is not written.
    static bool is_unit_step(ASR::expr_t *increment) {
        int64_t step = 0;
        return ASRUtils::extract_int64_from_constant(increment, step) && step == 1;
    }

    void visit_DoConcurrentLoop(const ASR::DoConcurrentLoop_t &x) {
        std::string r = indent;

        r += "do concurrent";
        r += " ( ";
        for (size_t i = 0; i < x.n_head; i++) {
            visit_expr(*x.m_head[i].m_v);
            r += src;
            r += " = ";
            visit_expr(*x.m_head[i].m_start);
            r += src;
            r += ": ";
            visit_expr(*x.m_head[i].m_end);
            r += src;
            if (!is_unit_step(x.m_head[i].m_increment)) {
                r += ":";
                visit_expr(*x.m_head[i].m_increment);
                r += src;
            }
            if ( i < x.n_head - 1 ) {
                r+=", ";
            }
        }
        r+=" )";
        handle_line_truncation(r, 2);
        r += "\n";
        visit_body(x, r);
        r += indent;
        r += "end do";
        r += "\n";
        src = r;
    }

    void visit_DoLoop(const ASR::DoLoop_t &x) {
        std::string r = indent;
        if (x.m_name) {
            r += std::string(x.m_name);
            r += " : ";
        }

        r += "do ";
        visit_expr(*x.m_head.m_v);
        r += src;
        r += " = ";
        visit_expr(*x.m_head.m_start);
        r += src;
        r += ", ";
        visit_expr(*x.m_head.m_end);
        r += src;
        if (!is_unit_step(x.m_head.m_increment)) {
            r += ", ";
            visit_expr(*x.m_head.m_increment);
            r += src;
        }
        handle_line_truncation(r, 2);
        r += "\n";
        visit_body(x, r);
        r += indent;
        r += "end do";
        if (x.m_name) {
            r += " " + std::string(x.m_name);
        }
        r += "\n";
        src = r;
    }

    void visit_ErrorStop(const ASR::ErrorStop_t &/*x*/) {
        src = indent;
        src += "error stop";
        src += "\n";
    }

    void visit_Exit(const ASR::Exit_t &x) {
        src = indent + "exit";
        if (x.m_stmt_name) {
            src += " " + std::string(x.m_stmt_name);
        }
        src += "\n";
    }

    // void visit_ForAllSingle(const ASR::ForAllSingle_t &x) {}

    void visit_GoTo(const ASR::GoTo_t &x) {
        std::string r = indent;
        r += "go to";
        r += " ";
        r += std::to_string(x.m_target_id);
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    void visit_GoToTarget(const ASR::GoToTarget_t &x) {
        std::string r = "";
        r += std::to_string(x.m_id);
        r += " ";
        r += "continue";
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    void visit_If(const ASR::If_t &x) {
        std::string r = indent;
        r += "if";
        r += " (";
        visit_expr(*x.m_test);
        r += src;
        r += ") ";
        r += "then";
        handle_line_truncation(r, 2);
        r += "\n";
        visit_body(x, r);
        if (x.n_orelse > 0) {
            r += indent;
            r += "else";
            r += "\n";
            inc_indent();
            for (size_t i = 0; i < x.n_orelse; i++) {
                visit_stmt(*x.m_orelse[i]);
                r += src;
            }
            dec_indent();
        }
        r += indent;
        r += "end if";
        r += "\n";
        src = r;
    }

    // void visit_IfArithmetic(const ASR::IfArithmetic_t &x) {}

    void visit_Print(const ASR::Print_t &x) {
        std::string r = indent;
        r += "print";
        r += " ";
        if (is_a<ASR::StringFormat_t>(*x.m_text)) {
            ASR::StringFormat_t *sf = down_cast<ASR::StringFormat_t>(x.m_text);
            if(sf->m_fmt){
                visit_expr(*(sf->m_fmt));
                if (is_a<ASR::StringConstant_t>(*sf->m_fmt)
                        && (!startswith(src, "\"(") || !endswith(src, ")\""))) {
                    src = "\"(" + src.substr(1, src.size()-2) + ")\"";
                }
                r += src;
            } else {
                r += "*";
            }
            for (size_t i = 0; i < sf->n_args; i++) {
                r += ", ";
                visit_expr(*sf->m_args[i]);
                r += src;
            }
        } else if (ASR::is_a<ASR::String_t>(*ASRUtils::expr_type(x.m_text))) {
            r += "*";
            r += ", ";
            visit_expr(*x.m_text);
            r += src;
        } else {
            throw CodeGenError("print statment supported for stringformat and single character argument",
                x.base.base.loc);
        }
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    void visit_FileOpen(const ASR::FileOpen_t &x) {
        std::string r;
        r = indent;
        r += "open";
        r += "(";
        if (x.m_newunit) {
            visit_expr(*x.m_newunit);
            r += src;
        } else {
            throw CodeGenError("open() function must be called with a file unit number");
        }
        if (x.m_filename) {
            r += ", ";
            r += "file=";
            visit_expr(*x.m_filename);
            r += src;
        }
        if (x.m_status) {
            r += ", ";
            r += "status=";
            visit_expr(*x.m_status);
            r += src;
        }
        if (x.m_form) {
            r += ", ";
            r += "form=";
            visit_expr(*x.m_form);
            r += src;
        }
        if (x.m_sign) {
            r += ", ";
            r += "sign=";
            visit_expr(*x.m_sign);
            r += src;
        }
        r += ")";
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    void visit_FileClose(const ASR::FileClose_t &x) {
        std::string r;
        r = indent;
        r += "close";
        r += "(";
        if (x.m_unit) {
            visit_expr(*x.m_unit);
            r += src;
        } else {
            throw CodeGenError("close() function must be called with a file unit number");
        }
        r += ")";
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

   void visit_FileRead(const ASR::FileRead_t &x) {
        std::string r;
        r = indent;
        r += "read";
        r += "(";
        if (x.m_unit) {
            visit_expr(*x.m_unit);
            r += src;
        } else {
            r += "*";
        }
        if (x.m_nml) {
            r += ", nml=";
            r += ASRUtils::symbol_name(x.m_nml);
        } else if (x.m_fmt) {
            r += ", ";
            r += "fmt=";
            visit_expr(*x.m_fmt);
            r += src;
        } else {
            r += ", *";
        }
        if (x.m_iomsg) {
            r += ", ";
            r += "iomsg=";
            visit_expr(*x.m_iomsg);
            r += src;
        }
        if (x.m_iostat) {
            r += ", ";
            r += "iostat=";
            visit_expr(*x.m_iostat);
            r += src;
        }
        if (x.m_id) {
            r += ", ";
            r += "id=";
            visit_expr(*x.m_id);
            r += src;
        }
        r += ")";
        if (x.n_values > 0) {
            r += " ";
            for (size_t i = 0; i < x.n_values; i++) {
                visit_expr(*x.m_values[i]);
                r += src;
                if (i < x.n_values - 1) r += ", ";
            }
        }
        handle_line_truncation(r, 2);
        r += "\n";
        // Fortran has no statement for one item of a READ that has been
        // lowered, so its body is only shown as comments
        std::string indent_copy = indent;
        indent = "";
        for (size_t i = 0; i < x.n_body; i++) {
            visit_stmt(*x.m_body[i]);
            std::istringstream lines(src);
            for (std::string line; std::getline(lines, line);) {
                r += indent_copy + "! " + line + "\n";
            }
        }
        indent = indent_copy;
        src = r;
    }

    void visit_FileReadItem(const ASR::FileReadItem_t &x) {
        visit_expr(*x.m_value);
        std::string r = indent + "read item " + src;
        if (x.m_last) {
            visit_expr(*x.m_last);
            r += ", ..., " + src;
        }
        src = r + "\n";
    }

    // void visit_FileBackspace(const ASR::FileBackspace_t &x) {}

    // void visit_FileRewind(const ASR::FileRewind_t &x) {}

    // void visit_FileEndfile(const ASR::FileEndfile_t &x) {}

    void visit_FileInquire(const ASR::FileInquire_t &x) {
        std::string r;
        r = indent;
        r += "inquire";
        r += "(";
        bool need_comma = false;
        auto emit_specifier = [&](const char *keyword, ASR::expr_t *value) {
            if (!value) {
                return;
            }
            if (need_comma) {
                r += ", ";
            }
            need_comma = true;
            r += keyword;
            r += "=";
            visit_expr(*value);
            r += src;
        };
        emit_specifier("unit", x.m_unit);
        emit_specifier("file", x.m_file);
        emit_specifier("iostat", x.m_iostat);
        emit_specifier("err", x.m_err);
        emit_specifier("exist", x.m_exist);
        emit_specifier("opened", x.m_opened);
        emit_specifier("number", x.m_number);
        emit_specifier("named", x.m_named);
        emit_specifier("name", x.m_name);
        emit_specifier("access", x.m_access);
        emit_specifier("sequential", x.m_sequential);
        emit_specifier("direct", x.m_direct);
        emit_specifier("form", x.m_form);
        emit_specifier("formatted", x.m_formatted);
        emit_specifier("unformatted", x.m_unformatted);
        emit_specifier("recl", x.m_recl);
        emit_specifier("nextrec", x.m_nextrec);
        emit_specifier("blank", x.m_blank);
        emit_specifier("position", x.m_position);
        emit_specifier("action", x.m_action);
        emit_specifier("read", x.m_read);
        emit_specifier("write", x.m_write);
        emit_specifier("readwrite", x.m_readwrite);
        emit_specifier("delim", x.m_delim);
        emit_specifier("pad", x.m_pad);
        emit_specifier("flen", x.m_flen);
        emit_specifier("blocksize", x.m_blocksize);
        emit_specifier("convert", x.m_convert);
        emit_specifier("carriagecontrol", x.m_carriagecontrol);
        emit_specifier("size", x.m_size);
        emit_specifier("pos", x.m_pos);
        emit_specifier("iolength", x.m_iolength);
        emit_specifier("decimal", x.m_decimal);
        emit_specifier("sign", x.m_sign);
        emit_specifier("encoding", x.m_encoding);
        emit_specifier("stream", x.m_stream);
        emit_specifier("iomsg", x.m_iomsg);
        emit_specifier("round", x.m_round);
        emit_specifier("pending", x.m_pending);
        emit_specifier("asynchronous", x.m_asynchronous);
        r += ")";
        if (x.n_iolength_vars > 0) {
            r += " ";
            for (size_t i = 0; i < x.n_iolength_vars; i++) {
                if (i > 0) {
                    r += ", ";
                }
                visit_expr(*x.m_iolength_vars[i]);
                r += src;
            }
        }
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    void visit_FileWrite(const ASR::FileWrite_t &x) {
        ASR::StringFormat_t *sf = nullptr;
        if (x.n_values > 0 && is_a<ASR::StringFormat_t>(*x.m_values[0])) {
            sf = down_cast<ASR::StringFormat_t>(x.m_values[0]);
        }

        std::string unit_src;
        if (x.m_unit) {
            visit_expr(*x.m_unit);
            unit_src = src;
        } else {
            unit_src = "*";
        }

        std::string fmt_src = "*";
        if (sf) {
            if (sf->m_fmt) {
                visit_expr(*sf->m_fmt);
                fmt_src = src;
                if (is_a<ASR::StringConstant_t>(*sf->m_fmt)
                        && (!startswith(fmt_src, "\"(") || !endswith(fmt_src, ")\""))) {
                    fmt_src = "\"(" + fmt_src.substr(1, fmt_src.size()-2) + ")\"";
                }
            } else {
                fmt_src = "*";
            }
        }
        std::string nml_src;
        if (x.m_nml) {
            nml_src = ASRUtils::symbol_name(x.m_nml);
        }

        std::string iomsg_src, iostat_src, id_src, end_src;
        if (x.m_iomsg) {
            visit_expr(*x.m_iomsg);
            iomsg_src = src;
        }
        if (x.m_iostat) {
            visit_expr(*x.m_iostat);
            iostat_src = src;
        }
        if (x.m_id) {
            visit_expr(*x.m_id);
            id_src = src;
        }
        if (x.m_end) {
            visit_expr(*x.m_end);
            end_src = src;
        }

        auto build_prefix = [&](std::string &out) {
            out = indent;
            out += "write";
            out += "(";
            out += unit_src;
            if (!nml_src.empty()) {
                out += ", nml=";
                out += nml_src;
            } else {
                out += ", ";
                out += fmt_src;
            }
            if (!iomsg_src.empty()) {
                out += ", iomsg=";
                out += iomsg_src;
            }
            if (!iostat_src.empty()) {
                out += ", iostat=";
                out += iostat_src;
            }
            if (!id_src.empty()) {
                out += ", id=";
                out += id_src;
            }
            if (x.m_end && nml_src.empty()) {
                out += ", advance='no'";
            }
            if (x.m_delim) {
                visit_expr(*x.m_delim);
                out += ", delim=";
                out += src;
            }
            out += ") ";
        };

        std::string r;
        build_prefix(r);
        if (!nml_src.empty()) {
            // NAMELIST write has no explicit I/O list.
        } else if (sf) {
            for (size_t i = 0; i < sf->n_args; i++) {
                visit_expr(*sf->m_args[i]);
                r += src;
                if (i < sf->n_args - 1) r += ", ";
            }
        } else {
            for (size_t i = 0; i < x.n_values; i++) {
                visit_expr(*x.m_values[i]);
                r += src;
                if (i < x.n_values - 1) r += ", ";
            }
        }
        handle_line_truncation(r, 2);
        r += "\n";

        if (x.m_end && nml_src.empty()) {
            std::string end_stmt = indent;
            end_stmt += "write(";
            end_stmt += unit_src;
            end_stmt += ", '(A)', advance='no') ";
            end_stmt += end_src;
            handle_line_truncation(end_stmt, 2);
            end_stmt += "\n";
            r += end_stmt;
        }

        src = r;
    }

    void visit_Return(const ASR::Return_t &/*x*/) {
        std::string r = indent;
        r += "return";
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    void visit_Select(const ASR::Select_t &x) {
        std::string r = indent;
        r += "select case";
        r += " (";
        visit_expr(*x.m_test);
        r += src;
        r += ")";
        handle_line_truncation(r, 2);
        r += "\n";
        inc_indent();
        if (x.n_body > 0) {
            for(size_t i = 0; i < x.n_body; i ++) {
                visit_case_stmt(*x.m_body[i]);
                r += src;
            }
        }

        if (x.n_default > 0) {
            r += indent;
            r += "case default\n";
            inc_indent();
            for(size_t i = 0; i < x.n_default; i ++) {
                visit_stmt(*x.m_default[i]);
                r += src;
            }
            dec_indent();
        }
        dec_indent();
        r += indent;
        r += "end select\n";
        src = r;
    }

    void visit_SelectRank(const ASR::SelectRank_t &x) {
        std::string r = indent;
        r += "select rank";
        r += " (";
        visit_expr(*x.m_selector);
        r += src;
        r += ")";
        handle_line_truncation(r, 2);
        r += "\n";
        inc_indent();
        if (x.n_body > 0) {
            for(size_t i=0; i < x.n_body; i++) {
                ASR::stmt_t** rank_body = nullptr;
                size_t n_rank_body = 0;
                r += indent;
                if (ASR::is_a<ASR::RankExpr_t>(*x.m_body[i])) {
                    ASR::RankExpr_t* rank_expr = ASR::down_cast<ASR::RankExpr_t>(x.m_body[i]);
                    r += "rank(";
                    visit_expr(*rank_expr->m_rank);
                    r += src;
                    r += ")\n";
                    rank_body = rank_expr->m_body;
                    n_rank_body = rank_expr->n_body;
                } else {
                    ASR::RankStar_t* rank_star = ASR::down_cast<ASR::RankStar_t>(x.m_body[i]);
                    r += "rank(*)\n";
                    rank_body = rank_star->m_body;
                    n_rank_body = rank_star->n_body;
                }
                inc_indent();
                for(size_t j=0; j < n_rank_body; j++) {
                    if (ASR::is_a<ASR::BlockCall_t>(*rank_body[j])) {
                        ASR::BlockCall_t* block_call = ASR::down_cast<ASR::BlockCall_t>(rank_body[j]);
                        LCOMPILERS_ASSERT(ASR::is_a<ASR::Block_t>(*block_call->m_m));
                        ASR::Block_t* block = ASR::down_cast<ASR::Block_t>(block_call->m_m);
                        for(size_t k=0; k < block->n_body; k++) {
                            visit_stmt(*block->m_body[k]);
                            r += src;
                        }
                    }
                }
                dec_indent();
            }
        }
        // Rank Default
        if (x.n_default > 0) {
            r += indent;
            r += "rank default\n";
            inc_indent();
            for(size_t i = 0; i < x.n_default; i ++) {
                // Like the other arms, the body may be a block
                if (ASR::is_a<ASR::BlockCall_t>(*x.m_default[i])) {
                    ASR::BlockCall_t* block_call = ASR::down_cast<ASR::BlockCall_t>(x.m_default[i]);
                    LCOMPILERS_ASSERT(ASR::is_a<ASR::Block_t>(*block_call->m_m));
                    ASR::Block_t* block = ASR::down_cast<ASR::Block_t>(block_call->m_m);
                    for(size_t k=0; k < block->n_body; k++) {
                        visit_stmt(*block->m_body[k]);
                        r += src;
                    }
                    continue;
                }
                visit_stmt(*x.m_default[i]);
                r += src;
            }
            dec_indent();
        }
        dec_indent();
        r += indent;
        r += "end select\n";
        src = r;
    }

    void visit_Stop(const ASR::Stop_t /*x*/) {
        src = indent;
        src += "stop";
        src += "\n";
    }

    void visit_SyncAll(const ASR::SyncAll_t & /* x */) {
        src = indent;
        src += "sync all";
        src += "\n";
    }

    void visit_AtomicAdd(const ASR::AtomicAdd_t &x) {
        visit_expr(*x.m_target);
        std::string target = src;
        visit_expr(*x.m_increment);
        src = indent + "!$omp atomic update relaxed\n" + indent + target
            + " = " + target + " + (" + src + ")\n";
    }

    void visit_SyncMemory(const ASR::SyncMemory_t & /* x */) {
        src = indent;
        src += "sync memory";
        src += "\n";
    }

    void visit_SyncImages(const ASR::SyncImages_t &x) {
        std::string r = indent;
        r += "sync images(";
        if (x.m_image_set) {
            visit_expr(*x.m_image_set);
            r += src;
        } else {
            r += "*";
        }
        if (x.m_stat) {
            r += ", stat=";
            visit_expr(*x.m_stat);
            r += src;
        }
        if (x.m_errmsg) {
            r += ", errmsg=";
            visit_expr(*x.m_errmsg);
            r += src;
        }
        r += ")\n";
        src = r;
    }

    // void visit_Assert(const ASR::Assert_t &x) {}

    void visit_SubroutineCall(const ASR::SubroutineCall_t &x) {
        std::string r = indent;
        r += "call ";
        append_called_procedure(r, x.m_name, x.m_original_name, x.m_dt, false);
        r += "(";
        bool is_method = takes_passed_object(x.m_name, x.m_dt);
        size_t start_idx = is_method ? 1 : 0;
        ASR::symbol_t *callee = ASRUtils::symbol_get_past_external(x.m_name);
        ASR::Function_t *callee_fn = ASR::is_a<ASR::Function_t>(*callee)
            ? ASR::down_cast<ASR::Function_t>(callee) : nullptr;
        bool first_arg = true;
        // Once an optional argument is absent, the arguments after it must be
        // passed by keyword, or they would bind to the wrong dummy argument.
        bool skipped_arg = false;
        for (size_t i = start_idx; i < x.n_args; i ++) {
            if (!x.m_args[i].m_value) {
                skipped_arg = true;
                continue;
            }
            if (!first_arg) r += ", ";
            if (skipped_arg && callee_fn && i < callee_fn->n_args
                    && ASR::is_a<ASR::Var_t>(*callee_fn->m_args[i])) {
                r += ASRUtils::symbol_name(
                    ASR::down_cast<ASR::Var_t>(callee_fn->m_args[i])->m_v);
                r += "=";
            }
            visit_expr(*x.m_args[i].m_value);
            r += src;
            first_arg = false;
        }

        r += ")";
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    void visit_GpuKernelLaunch(const ASR::GpuKernelLaunch_t &x) {
        std::string r = indent;
        r += "call ";
        r += ASRUtils::symbol_name(x.m_kernel);
        // The execution configuration as CUDA writes it: whole blocks.
        visit_expr(*x.m_thread_count);
        std::string thread_count = src;
        visit_expr(*x.m_block_size);
        std::string block_size = src;
        r += "<<<(" + thread_count + " + " + block_size + " - 1)/"
            + block_size + ", " + block_size + ">>>(";
        for (size_t i = 0; i < x.n_args; i++) {
            visit_expr(*x.m_args[i].m_value);
            r += src;
            if (i < x.n_args - 1) r += ", ";
        }
        r += ")";
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    void visit_GpuSync(const ASR::GpuSync_t &/*x*/) {
        std::string r = indent;
        r += "gpu sync";
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    void visit_GpuWideLoad(const ASR::GpuWideLoad_t &x) {
        std::string r = indent;
        r += "gpu wide load";
        for (size_t i = 0; i < x.n_targets; i++) {
            visit_expr(*x.m_targets[i]);
            r += " " + src;
        }
        visit_expr(*x.m_source);
        r += " from " + src;
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    void visit_GpuReduceCombine(const ASR::GpuReduceCombine_t &x) {
        std::string r = indent;
        r += "gpu reduce combine";
        for (size_t i = 0; i < x.n_items; i++) {
            visit_expr(*x.m_items[i].m_target);
            r += " " + src;
            visit_expr(*x.m_items[i].m_value);
            r += " <- " + src;
        }
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    void visit_GpuLaneBarrier(const ASR::GpuLaneBarrier_t &/*x*/) {
        std::string r = indent;
        r += "gpu lane barrier";
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    void visit_GpuWait(const ASR::GpuWait_t &/*x*/) {
        std::string r = indent;
        r += "gpu wait";
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    void visit_GpuDiscard(const ASR::GpuDiscard_t &x) {
        std::string r = indent;
        r += "gpu discard(";
        for (size_t i = 0; i < x.n_vars; i++) {
            visit_expr(*x.m_vars[i]);
            r += src;
            if (i < x.n_vars - 1) r += ", ";
        }
        r += ")";
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    void visit_GpuKeep(const ASR::GpuKeep_t &x) {
        std::string r = indent;
        r += "gpu keep(";
        for (size_t i = 0; i < x.n_vars; i++) {
            visit_expr(*x.m_vars[i]);
            r += src;
            if (i < x.n_vars - 1) r += ", ";
        }
        r += ")";
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    void visit_Where(const ASR::Where_t &x) {
        std::string r;
        r = indent;
        r += "where";
        r += " ";
        r += "(";
        visit_expr(*x.m_test);
        r += src;
        r += ")";
        handle_line_truncation(r, 2);
        r += "\n";
        visit_body(x, r);
        for (size_t i = 0; i < x.n_orelse; i++) {
            r += indent;
            r += "else where";
            handle_line_truncation(r, 2);
            r += "\n";
            inc_indent();
            visit_stmt(*x.m_orelse[i]);
            r += src;
            dec_indent();
        }
        r += indent;
        r += "end where";
        r += "\n";
        src = r;
    }

    void visit_WhileLoop(const ASR::WhileLoop_t &x) {
        std::string r = indent;
        if (x.m_name) {
            r += std::string(x.m_name);
            r += " : ";
        }
        r += "do while";
        r += " (";
        visit_expr(*x.m_test);
        r += src;
        r += ")";
        handle_line_truncation(r, 2);
        r += "\n";
        visit_body(x, r);
        r += indent;
        r += "end do";
        if (x.m_name) {
            r += " " + std::string(x.m_name);
        }
        r += "\n";
        src = r;
    }

    void visit_Nullify(const ASR::Nullify_t &x) {
        std::string r = indent;
        r += "nullify (";
        for (int i = 0; i < static_cast<int>(x.n_vars); i++) {
            visit_expr(*x.m_vars[i]);
            r += src;
            if(i != static_cast<int>(x.n_vars-1)) {
                r += ", ";
            }
        }
        r += ")";
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }

    // void visit_Flush(const ASR::Flush_t &x) {}

    void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
        LCOMPILERS_ASSERT(ASR::is_a<ASR::AssociateBlock_t>(*x.m_m));
        ASR::AssociateBlock_t* ab = ASR::down_cast<ASR::AssociateBlock_t>(x.m_m);

        // Build the association header from leading Associate statements
        std::vector<std::pair<std::string, std::string>> assoc_pairs;
        size_t body_start = 0;
        for (; body_start < ab->n_body; body_start++) {
            ASR::stmt_t* s = ab->m_body[body_start];
            if (ASR::is_a<ASR::Associate_t>(*s)) {
                ASR::Associate_t* as = ASR::down_cast<ASR::Associate_t>(s);
                visit_expr(*as->m_target);
                std::string t = src;
                visit_expr(*as->m_value);
                std::string v = src;
                assoc_pairs.emplace_back(std::move(t), std::move(v));
            } else {
                break;
            }
        }

        std::string r = indent;
        if (ab->m_name) {
            r += std::string(ab->m_name) + " : ";
        }
        r += "associate (";
        for (size_t i = 0; i < assoc_pairs.size(); i++) {
            r += assoc_pairs[i].first + " => " + assoc_pairs[i].second;
            if (i + 1 < assoc_pairs.size()) r += ", ";
        }
        r += ")\n";

        inc_indent();

        // Emit any use statements from this scope
        for (auto &item : ab->m_symtab->get_scope()) {
            if (is_a<ASR::ExternalSymbol_t>(*item.second)) {
                visit_symbol(*item.second);
                r += src;
            }
        }
        // Emit variable declarations that are not associate names
        std::set<std::string> assoc_names;
        for (auto &p: assoc_pairs) assoc_names.insert(p.first);
        std::vector<std::string> var_order = ASRUtils::determine_variable_declaration_order(ab->m_symtab);
        for (auto &item : var_order) {
            if (assoc_names.find(item) != assoc_names.end()) continue;
            ASR::symbol_t* var_sym = ab->m_symtab->get_symbol(item);
            if (is_a<ASR::Variable_t>(*var_sym)) {
                visit_symbol(*var_sym);
                r += src;
            }
        }

        // Emit the rest of the body (after the Associate statements)
        for (size_t i = body_start; i < ab->n_body; i++) {
            visit_stmt(*ab->m_body[i]);
            r += src;
        }
        dec_indent();
        r += indent + "end associate";
        if (ab->m_name) {
            r += " " + std::string(ab->m_name);
        }
        r += "\n";
        src = r;
    }

    void visit_SelectType(const ASR::SelectType_t &x) {
        auto emit_select_type_stmt = [&](ASR::stmt_t* stmt, std::string &out) {
            if (ASR::is_a<ASR::Associate_t>(*stmt)) {
                if (x.m_assoc_name) {
                    ASR::Associate_t* assoc_stmt = ASR::down_cast<ASR::Associate_t>(stmt);
                    if (ASR::is_a<ASR::Var_t>(*assoc_stmt->m_target)) {
                        ASR::Var_t* target_var = ASR::down_cast<ASR::Var_t>(assoc_stmt->m_target);
                        if (std::string(ASRUtils::symbol_name(target_var->m_v)) == std::string(x.m_assoc_name)) {
                            return;
                        }
                    }
                }
            }
            visit_stmt(*stmt);
            out += src;
        };

        auto emit_select_type_body = [&](ASR::stmt_t** body, size_t n_body,
                                         std::string &out) {
            for (size_t i = 0; i < n_body; i++) {
                if (ASR::is_a<ASR::BlockCall_t>(*body[i])) {
                    ASR::BlockCall_t* block_call = ASR::down_cast<ASR::BlockCall_t>(body[i]);
                    LCOMPILERS_ASSERT(ASR::is_a<ASR::Block_t>(*block_call->m_m));
                    ASR::Block_t* block = ASR::down_cast<ASR::Block_t>(block_call->m_m);
                    for (size_t j = 0; j < block->n_body; j++) {
                        emit_select_type_stmt(block->m_body[j], out);
                    }
                } else {
                    emit_select_type_stmt(body[i], out);
                }
            }
        };

        std::string r = indent;
        if (x.m_name) {
            r += std::string(x.m_name) + " : ";
        }
        r += "select type (";
        if (x.m_assoc_name) {
            r += std::string(x.m_assoc_name);
            r += " => ";
        }
        visit_expr(*x.m_selector);
        r += src;
        r += ")";
        handle_line_truncation(r, 2);
        r += "\n";

        inc_indent();
        for (size_t i = 0; i < x.n_body; i++) {
            if (ASR::is_a<ASR::TypeStmtName_t>(*x.m_body[i])) {
                ASR::TypeStmtName_t* type_stmt = ASR::down_cast<ASR::TypeStmtName_t>(x.m_body[i]);
                r += indent;
                r += "type is (";
                r += ASRUtils::symbol_name(type_stmt->m_sym);
                r += ")\n";
                inc_indent();
                emit_select_type_body(type_stmt->m_body, type_stmt->n_body, r);
                dec_indent();
            } else if (ASR::is_a<ASR::ClassStmt_t>(*x.m_body[i])) {
                ASR::ClassStmt_t* class_stmt = ASR::down_cast<ASR::ClassStmt_t>(x.m_body[i]);
                r += indent;
                r += "class is (";
                r += ASRUtils::symbol_name(class_stmt->m_sym);
                r += ")\n";
                inc_indent();
                emit_select_type_body(class_stmt->m_body, class_stmt->n_body, r);
                dec_indent();
            } else if (ASR::is_a<ASR::TypeStmtType_t>(*x.m_body[i])) {
                ASR::TypeStmtType_t* type_stmt = ASR::down_cast<ASR::TypeStmtType_t>(x.m_body[i]);
                r += indent;
                r += "type is (";
                ASR::ttype_t *guard_type = ASRUtils::type_get_past_allocatable_pointer(type_stmt->m_type);
                if (ASR::is_a<ASR::String_t>(*guard_type)) {
                    ASR::String_t *str_t = ASR::down_cast<ASR::String_t>(guard_type);
                    if (str_t->m_len_kind == ASR::string_length_kindType::DeferredLength) {
                        // In a TYPE IS guard, character length must be assumed, not deferred.
                        r += "character(len=*, kind=" + std::to_string(str_t->m_kind) + ")";
                    } else {
                        r += get_type(type_stmt->m_type);
                    }
                } else {
                    r += get_type(type_stmt->m_type);
                }
                r += ")\n";
                inc_indent();
                emit_select_type_body(type_stmt->m_body, type_stmt->n_body, r);
                dec_indent();
            }
        }

        if (x.n_default > 0) {
            r += indent;
            r += "class default\n";
            inc_indent();
            emit_select_type_body(x.m_default, x.n_default, r);
            dec_indent();
        }

        dec_indent();
        r += indent;
        r += "end select";
        if (x.m_name) {
            r += " " + std::string(x.m_name);
        }
        r += "\n";
        src = r;
    }

    void visit_CPtrToPointer(const ASR::CPtrToPointer_t &x) {
        std::string r = indent;
        r += "call c_f_pointer(";
        
        visit_expr(*x.m_cptr);
        r += src + ", ";
        
        visit_expr(*x.m_ptr);
        r += src;
        
        if (x.m_shape) {
            r += ", ";
            visit_expr(*x.m_shape);
            r += src;
        }    
            
        if (x.m_lower_bounds) {
            r += ", ";
            visit_expr(*x.m_lower_bounds);
            r += src;
        }
        
        r += ")\n";
        src = r;
    }

    void visit_BlockCall(const ASR::BlockCall_t &x) {
        LCOMPILERS_ASSERT(ASR::is_a<ASR::Block_t>(*x.m_m));
        ASR::Block_t* block = ASR::down_cast<ASR::Block_t>(x.m_m);
        std::string r = indent;
        if (block->m_name) {
            r += std::string(block->m_name) + " : ";
        }
        r += "block\n";

        inc_indent();
        // Declarations from this block's scope
        for (auto &item : block->m_symtab->get_scope()) {
            if (is_a<ASR::ExternalSymbol_t>(*item.second)) {
                visit_symbol(*item.second);
                r += src;
            }
        }
        std::vector<std::string> var_order = ASRUtils::determine_variable_declaration_order(block->m_symtab);
        for (auto &item : var_order) {
            ASR::symbol_t* var_sym = block->m_symtab->get_symbol(item);
            if (is_a<ASR::Variable_t>(*var_sym)) {
                visit_symbol(*var_sym);
                r += src;
            }
        }
        append_scoped_variable_attributes(block->m_symtab, r);
        // If this block is a goto target (used by select-case lowering), emit the label target
        if (x.m_label != -1) {
            r += std::to_string(x.m_label) + " continue\n";
        }
        // Emit body
        for (size_t i = 0; i < block->n_body; i++) {
            visit_stmt(*block->m_body[i]);
            r += src;
        }
        dec_indent();

        r += indent;
        r += "end block";
        if (block->m_name) {
            r += " " + std::string(block->m_name);
        }
        r += "\n";
        src = r;
    }

    // void visit_Expr(const ASR::Expr_t &x) {}

    /********************************** Expr **********************************/
    void visit_IfExp(const ASR::IfExp_t &x) {
        // Fortran 2023 conditional expression, 10.1.2.3 R1002. The enclosing
        // parentheses are part of the syntax, not decoration, so they must
        // always be printed. A nested conditional expression in the `orelse`
        // position is printed flat, as the repeating group of R1002.
        std::string r = "(";
        const ASR::IfExp_t *e = &x;
        while (true) {
            visit_expr(*e->m_test);
            r += src;
            r += " ? ";
            visit_expr(*e->m_body);
            r += src;
            r += " : ";
            if (ASR::is_a<ASR::IfExp_t>(*e->m_orelse)) {
                e = ASR::down_cast<ASR::IfExp_t>(e->m_orelse);
            } else {
                visit_expr(*e->m_orelse);
                r += src;
                break;
            }
        }
        r += ")";
        src = r;
    }

    void visit_ComplexConstructor(const ASR::ComplexConstructor_t &x) {
        visit_expr(*x.m_re);
        std::string re = src;
        visit_expr(*x.m_im);
        std::string im = src;
        int kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
        src = "cmplx(" + re + ", " + im + ", kind=" + std::to_string(kind) + ")";
    }

    // void visit_NamedExpr(const ASR::NamedExpr_t &x) {}

    void visit_FunctionCall(const ASR::FunctionCall_t &x) {
        std::string r = "";
        // A call through a generic or an operator calls its specific.
        append_called_procedure(r, x.m_name, x.m_original_name, x.m_dt, true);
        r += "(";
        bool is_method = takes_passed_object(x.m_name, x.m_dt);
        size_t start_idx = is_method ? 1 : 0;
        for (size_t i = start_idx; i < x.n_args; i ++) {
            visit_expr(*x.m_args[i].m_value);
            r += src;
            if (i < x.n_args-1) r += ", ";
        }
        r += ")";
        src = r;
    }

    void visit_IntrinsicImpureSubroutine( const ASR::IntrinsicImpureSubroutine_t &x ) {
        std::string out;
        if (x.m_sub_intrinsic_id == static_cast<int64_t>(
                ASRUtils::IntrinsicImpureSubroutines::Pause)) {
            out = indent + "pause";
            if (x.n_args == 1) {
                visit_expr(*x.m_args[0]);
                out += " " + src;
            }
            src = out + "\n";
            return;
        }
        out = "call ";
        switch ( x.m_sub_intrinsic_id ) {
            SET_INTRINSIC_SUBROUTINE_NAME(RandomNumber, "random_number");
            SET_INTRINSIC_SUBROUTINE_NAME(RandomInit, "random_init");
            SET_INTRINSIC_SUBROUTINE_NAME(RandomSeed, "random_seed");
            SET_INTRINSIC_SUBROUTINE_NAME(GetCommand, "get_command");
            SET_INTRINSIC_SUBROUTINE_NAME(GetCommandArgument, "get_command_argument");
            SET_INTRINSIC_SUBROUTINE_NAME(GetEnvironmentVariable, "get_environment_variable");
            SET_INTRINSIC_SUBROUTINE_NAME(ExecuteCommandLine, "execute_command_line");
            SET_INTRINSIC_SUBROUTINE_NAME(Srand, "srand");
            SET_INTRINSIC_SUBROUTINE_NAME(SystemClock, "system_clock");
            SET_INTRINSIC_SUBROUTINE_NAME(DateAndTime, "date_and_time");
            SET_INTRINSIC_SUBROUTINE_NAME(MoveAlloc, "move_alloc");
            SET_INTRINSIC_SUBROUTINE_NAME(Mvbits, "mvbits")
            SET_INTRINSIC_SUBROUTINE_NAME(Abort, "abort")
            SET_INTRINSIC_SUBROUTINE_NAME(Exit, "exit")
            SET_INTRINSIC_SUBROUTINE_NAME(System, "system")
            SET_INTRINSIC_SUBROUTINE_NAME(Sleep, "sleep")
            SET_INTRINSIC_SUBROUTINE_NAME(Chdir, "chdir")
            SET_INTRINSIC_SUBROUTINE_NAME(Rename, "rename")
            SET_INTRINSIC_SUBROUTINE_NAME(Etime, "etime")
            SET_INTRINSIC_SUBROUTINE_NAME(GetLog, "getlog")
            SET_INTRINSIC_SUBROUTINE_NAME(Dtime, "dtime")
            SET_INTRINSIC_SUBROUTINE_NAME(Itime, "itime")
            SET_INTRINSIC_SUBROUTINE_NAME(FDate, "fdate")
            SET_INTRINSIC_SUBROUTINE_NAME(HostNm, "hostnm")
            SET_INTRINSIC_SUBROUTINE_NAME(CoSum, "co_sum")
            SET_INTRINSIC_SUBROUTINE_NAME(CoBroadcast, "co_broadcast")
            SET_INTRINSIC_SUBROUTINE_NAME(CoMax, "co_max")
            SET_INTRINSIC_SUBROUTINE_NAME(CoMin, "co_min")
            SET_INTRINSIC_SUBROUTINE_NAME(AtomicDefine, "atomic_define")
            SET_INTRINSIC_SUBROUTINE_NAME(AtomicRef, "atomic_ref")
            SET_INTRINSIC_SUBROUTINE_NAME(EventQuery, "event_query")
            SET_INTRINSIC_SUBROUTINE_NAME(Tokenize, "tokenize")
            default : {
                throw LCompilersException("IntrinsicImpureSubroutine: `"
                    + ASRUtils::get_intrinsic_subroutine_name(x.m_sub_intrinsic_id)
                    + "` is not implemented");
            }
        }
        out += "(";
        for (size_t i = 0; i < x.n_args; i ++) {
            if (x.m_sub_intrinsic_id == static_cast<int64_t>(
                    ASRUtils::IntrinsicImpureSubroutines::MoveAlloc) &&
                    i == 2 && (x.m_overload_id & (1 << 0)) == 0 &&
                    (x.m_overload_id & (1 << 1)) != 0) {
                out += "errmsg=";
            }
            visit_expr(*x.m_args[i]);
            out += src;
            if (i < x.n_args-1) out += ", ";
        }
        out += ")\n";
        src = out;
    }

    void handle_cmplx_intrinsic(std::string &out, const ASR::IntrinsicElementalFunction_t &x) {
        visit_expr(*x.m_args[0]);
        std::string arg1 = src;

        bool first_is_complex = ASR::is_a<ASR::Complex_t>(*ASRUtils::expr_type(x.m_args[0]));

        out += "(" + arg1;

        if (!first_is_complex && x.n_args >= 2) {
            visit_expr(*x.m_args[1]);
            out += ", " + src;
        }

        if (x.n_args == 3) {
            visit_expr(*x.m_args[2]);
            out += ", kind=" + src;
        }

        out += ")";
        src = out;
    }

    int get_default_kind_for_intrinsic(const ASR::IntrinsicElementalFunction_t &x) {
        using IEF = ASRUtils::IntrinsicElementalFunctions;
        switch (static_cast<IEF>(x.m_intrinsic_id)) {
            case IEF::Floor:
            case IEF::Ceiling:
            case IEF::Nint:
            case IEF::Int:
            case IEF::Maskl:
            case IEF::Maskr:
            case IEF::Ichar:
            case IEF::Iachar:
            case IEF::StorageSize:
                return 4;
            case IEF::Aint:
            case IEF::Anint:
            case IEF::Logical:
                if (x.n_args > 0) {
                    return ASRUtils::extract_kind_from_ttype_t(
                        ASRUtils::expr_type(x.m_args[0]));
                }
                return -1;
            case IEF::Real:
                if (x.n_args > 0 && ASRUtils::is_complex(
                        *ASRUtils::expr_type(x.m_args[0]))) {
                    return ASRUtils::extract_kind_from_ttype_t(
                        ASRUtils::expr_type(x.m_args[0]));
                }
                return 4;
            case IEF::Char:
            case IEF::Achar:
                return -1;
            default:
                return -1;
        }
    }

    void visit_IntrinsicElementalFunction_helper(std::string &out, std::string func_name, const ASR::IntrinsicElementalFunction_t &x) {
        if ( x.m_intrinsic_id == static_cast<int64_t>(ASRUtils::IntrinsicElementalFunctions::CompilerVersion) ) {
            src = "";
            visit_expr(*x.m_value); // we will always have a value
            out += src;
            src = out;
            return;
        }
        src = "";
        out += func_name;
        if (to_lower(func_name) == "cmplx") {
            handle_cmplx_intrinsic(out, x);
            return;
        }
        if (x.n_args > 0) visit_expr(*x.m_args[0]);
        out += "(" + src;
        for (size_t i = 1; i < x.n_args; i++) {
            out += ", ";
            visit_expr(*x.m_args[i]);
            out += src;
        }
        if (x.m_type != nullptr) {
            using IEF = ASRUtils::IntrinsicElementalFunctions;
            if (static_cast<IEF>(x.m_intrinsic_id) == IEF::Char ||
                    static_cast<IEF>(x.m_intrinsic_id) == IEF::Achar) {
                int kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
                out += ", kind=" + std::to_string(kind);
            } else {
                int default_kind = get_default_kind_for_intrinsic(x);
                if (default_kind > 0) {
                    int return_kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
                    if (return_kind != default_kind) {
                        out += ", " + std::to_string(return_kind);
                    }
                }
            }
        }
        out += ")";
        src = out;
    }

    void visit_IntrinsicElementalFunction(const ASR::IntrinsicElementalFunction_t &x) {
        std::string out;
        std::string intrinsic_func_name = ASRUtils::get_intrinsic_name(static_cast<int64_t>(x.m_intrinsic_id));
        if(intrinsic_func_name == "StringFindSet") intrinsic_func_name = "scan";
        else if(intrinsic_func_name == "StringContainsSet") intrinsic_func_name = "verify";
        else if(intrinsic_func_name == "SubstrIndex") intrinsic_func_name = "index";
        else if(intrinsic_func_name == "SelectedRealKind") intrinsic_func_name = "selected_real_kind";
        else if(intrinsic_func_name == "SelectedIntKind") intrinsic_func_name = "selected_int_kind";
        else if(intrinsic_func_name == "SelectedCharKind") intrinsic_func_name = "selected_char_kind";
        else if(intrinsic_func_name == "SelectedLogicalKind") intrinsic_func_name = "selected_logical_kind";
        else if(intrinsic_func_name == "LogGamma") intrinsic_func_name = "log_gamma";
        else if(intrinsic_func_name == "SetExponent") intrinsic_func_name = "set_exponent";
        else if(intrinsic_func_name == "Mergebits") intrinsic_func_name = "merge_bits";
        else if(intrinsic_func_name == "StringLenTrim") intrinsic_func_name = "len_trim";
        else if(intrinsic_func_name == "StringTrim") intrinsic_func_name = "trim";
        else if(intrinsic_func_name == "MoveAlloc") intrinsic_func_name = "move_alloc";
        else if(intrinsic_func_name == "CompilerVersion") intrinsic_func_name = "compiler_version";
        else if(intrinsic_func_name == "CommandArgumentCount") intrinsic_func_name = "command_argument_count";
        else if(intrinsic_func_name == "Rand") intrinsic_func_name = "rand";
        else if(intrinsic_func_name == "ThisImage") intrinsic_func_name = "this_image";
        else if(intrinsic_func_name == "NumImages") intrinsic_func_name = "num_images";
        else if(intrinsic_func_name == "GetTeam") intrinsic_func_name = "get_team";
        else if(intrinsic_func_name == "TeamNumber") intrinsic_func_name = "team_number";
        else if(intrinsic_func_name == "ErfcScaled") intrinsic_func_name = "erfc_scaled";
        else if(intrinsic_func_name == "StringConcat") {{visit_expr(*x.m_args[0]);out+=src;} out+="//"; {visit_expr(*x.m_args[1]);out+=src;} src=std::move(out);return;}
        visit_IntrinsicElementalFunction_helper(out, intrinsic_func_name, x);
    }

    void visit_TypeInquiry_helper(std::string &out, std::string func_name, const ASR::TypeInquiry_t &x) {
        out += func_name;
        visit_expr(*x.m_arg);
        out += "(" + src + ")";
        src = out;
    }

    void visit_TypeInquiry(const ASR::TypeInquiry_t &x) {
        std::string out;
        std::string intrinsic_func_name = ASRUtils::get_intrinsic_name(static_cast<int64_t>(x.m_inquiry_id));
        if(intrinsic_func_name == "BitSize") intrinsic_func_name = "bit_size";
        else if(intrinsic_func_name == "NewLine") intrinsic_func_name = "new_line";
        else if(intrinsic_func_name == "StorageSize") intrinsic_func_name = "storage_size";
        visit_TypeInquiry_helper(out, intrinsic_func_name, x);
    }

    void visit_IntrinsicArrayFunction(const ASR::IntrinsicArrayFunction_t &x) {
        std::string intrinsic_func_name = ASRUtils::get_array_intrinsic_name(static_cast<int64_t>(x.m_arr_intrinsic_id));
        if(intrinsic_func_name == "DotProduct") intrinsic_func_name = "dot_product";
        if(intrinsic_func_name == "Reduce") intrinsic_func_name = "reduce";
        if(intrinsic_func_name == "ImageIndex") intrinsic_func_name = "image_index";
        std::string out = intrinsic_func_name + "(";
        if(intrinsic_func_name == "Spread" && x.m_overload_id == -1){
            // A scalar `source` is stored as a one element array (verified
            // by `Spread::verify_args`): `[source]`, or a temporary holding
            // it once a pass moved the array constructor out. Print its
            // element, `spread([source], ...)` would have rank 2.
            ASR::expr_t* source = x.m_args[0];
            if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*source)) {
                source = ASR::down_cast<ASR::ArrayPhysicalCast_t>(source)->m_arg;
            }
            if (ASR::is_a<ASR::ArrayConstant_t>(*source)) {
                out += array_constant_element(
                    *ASR::down_cast<ASR::ArrayConstant_t>(source), 0);
            } else if (ASR::is_a<ASR::ArrayConstructor_t>(*source)) {
                visit_expr(*ASR::down_cast<ASR::ArrayConstructor_t>(source)->m_args[0]);
                out += src;
            } else if (ASR::is_a<ASR::Var_t>(*source)) {
                visit_expr(*source);
                out += src + "(1)";
            } else {
                throw CodeGenError("`spread` of a scalar `source` held in "
                    "this kind of expression is not supported yet",
                    x.base.base.loc);
            }
        } else {
            visit_expr(*x.m_args[0]);
            out += src;
        }
        size_t n_print_args = x.n_args;
        switch (static_cast<ASRUtils::IntrinsicArrayFunctions>(x.m_arr_intrinsic_id)) {
            case ASRUtils::IntrinsicArrayFunctions::Sum:
            case ASRUtils::IntrinsicArrayFunctions::Product:
            case ASRUtils::IntrinsicArrayFunctions::MaxVal:
            case ASRUtils::IntrinsicArrayFunctions::MinVal:
            case ASRUtils::IntrinsicArrayFunctions::Iany:
            case ASRUtils::IntrinsicArrayFunctions::Iall:
            case ASRUtils::IntrinsicArrayFunctions::Iparity: {
                if ((x.m_overload_id == 2 && x.n_args == 3) ||
                    (x.m_overload_id == 3 && x.n_args == 4)) {
                    n_print_args = x.n_args - 1;
                }
                break;
            }
            case ASRUtils::IntrinsicArrayFunctions::Reduce: {
                if ((x.m_overload_id == 2 && x.n_args == 4) ||
                    (x.m_overload_id == 3 && x.n_args == 5)) {
                    n_print_args = x.n_args - 1;
                }
                break;
            }
            case ASRUtils::IntrinsicArrayFunctions::MaxLoc:
            case ASRUtils::IntrinsicArrayFunctions::MinLoc: {
                if (x.n_args == 6) {
                    n_print_args = 5;
                }
                break;
            }
            case ASRUtils::IntrinsicArrayFunctions::FindLoc: {
                if (x.n_args == 7) {
                    n_print_args = 6;
                }
                break;
            }
            default:
                break;
        }
        for (size_t i = 1; i < n_print_args; i++) {
            out += ", ";
            visit_expr(*x.m_args[i]);
            out += src;
        }
        out += ")";
        src = out;
    }

    void visit_IntrinsicImpureFunction_helper(std::string &out, std::string func_name, const ASR::IntrinsicImpureFunction_t &x) {
        src = "";
        out += func_name;
        if (x.n_args > 0) visit_expr(*x.m_args[0]);
        out += "(" + src;
        for (size_t i = 1; i < x.n_args; i++) {
            out += ", ";
            visit_expr(*x.m_args[i]);
            out += src;
        }
        out += ")";
        src = out;
    }

    void visit_IntrinsicImpureFunction(const ASR::IntrinsicImpureFunction_t &x) {
        std::string out;
        std::string intrinsic_func_name = ASRUtils::get_impure_intrinsic_name(static_cast<int64_t>(x.m_impure_intrinsic_id));
        visit_IntrinsicImpureFunction_helper(out, intrinsic_func_name, x);
    }

    void visit_StructConstructor(const ASR::StructConstructor_t &x) {
        std::string r = indent;
        r += ASRUtils::symbol_name(x.m_dt_sym);
        r += "(";
        for(size_t i = 0; i < x.n_args; i++) {
            visit_expr(*x.m_args[i].m_value);
            r += src;
            if (i < x.n_args - 1) r += ", ";
        }
        r += ")";
        src = r;
    }

    // A component without a value is zero, blank or not associated. One of a
    // derived type is left out, and the components after it are named.
    void visit_StructConstant(const ASR::StructConstant_t &x) {
        std::vector<ASR::symbol_t*> members;
        for (ASR::Struct_t *type = ASR::down_cast<ASR::Struct_t>(
                ASRUtils::symbol_get_past_external(x.m_dt_sym)); type != nullptr;
                type = ASRUtils::get_struct_parent(type)) {
            for (size_t i = 0; i < type->n_members; i++) {
                members.insert(members.begin() + i,
                    type->m_symtab->get_symbol(type->m_members[i]));
            }
        }
        LCOMPILERS_ASSERT(members.size() == x.n_args);
        std::string r;
        bool named = false;
        for (size_t i = 0; i < x.n_args; i++) {
            ASR::ttype_t *type = ASRUtils::symbol_type(members[i]);
            if (x.m_args[i].m_value != nullptr) {
                visit_expr(*x.m_args[i].m_value);
            } else if (ASR::is_a<ASR::Variable_t>(*members[i])
                    && ASRUtils::has_static_default_target(
                        *ASR::down_cast<ASR::Variable_t>(members[i]))) {
                // The component keeps its default target
                named = true;
                continue;
            } else if (ASRUtils::is_allocatable_or_pointer(type)) {
                src = "null()";
            } else if (ASRUtils::is_logical(*type)) {
                src = ".false.";
            } else if (ASRUtils::is_character(*type)) {
                src = "''";
            } else if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(type))) {
                named = true;
                continue;
            } else {
                src = "0";
            }
            if (!r.empty()) r += ", ";
            if (named) r += std::string(ASRUtils::symbol_name(members[i])) + " = ";
            r += src;
        }
        src = std::string(ASRUtils::symbol_name(x.m_dt_sym)) + "(" + r + ")";
        last_expr_precedence = Precedence::Ext;
    }

    // void visit_EnumConstructor(const ASR::EnumConstructor_t &x) {}

    // void visit_UnionConstructor(const ASR::UnionConstructor_t &x) {}

    void visit_ImpliedDoLoop(const ASR::ImpliedDoLoop_t &x) {
        std::string r = "(";
        for (size_t i = 0; i < x.n_values; i++) {
            visit_expr(*x.m_values[i]);
            r += src;
            if (i != x.n_values - 1) r += ", ";
        }
        r += ", ";
        visit_expr(*x.m_var);
        r += src;
        r += " = ";
        visit_expr(*x.m_start);
        r += src;
        r += ", ";
        visit_expr(*x.m_end);
        r += src;
        if (x.m_increment) {
            r += ", ";
            visit_expr(*x.m_increment);
            r += src;
            }
        r += ")";
        src = r;
        return;
    }

    void visit_IntegerConstant(const ASR::IntegerConstant_t &x) {
        // TODO: handle IntegerBOZ
        int kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
        if (kind == 16) {
            char buf[48];
            lf_i128_to_decimal(buf, sizeof(buf), ASRUtils::int128_constant_get(&x));
            src = buf;
        } else {
            src = std::to_string(x.m_n);
        }
        if (kind != 4) {
            // We skip this for default kind
            src += "_";
            src += std::to_string(kind);
        }
        last_expr_precedence = Precedence::Ext;
    }

    // void visit_IntegerBitNot(const ASR::IntegerBitNot_t &x) {}

    void visit_IntegerUnaryMinus(const ASR::IntegerUnaryMinus_t &x) {
        visit_expr_with_precedence(*x.m_arg, 9);
        src = "-" + src;
        last_expr_precedence = Precedence::UnaryMinus;
    }

    void visit_IntegerCompare(const ASR::IntegerCompare_t &x) {
        handle_compare(x);
    }

    void visit_IntegerBinOp(const ASR::IntegerBinOp_t &x) {
        std::string r = "", m_op = binop2str(x.m_op);
        int current_precedence = last_expr_precedence;
        visit_expr_with_precedence(*x.m_left, current_precedence);
        r += src;
        r += m_op;
        visit_expr_with_precedence(*x.m_right, current_precedence);
        if ((x.m_op == ASR::binopType::Sub && last_expr_precedence <= 8) ||
            (x.m_op == ASR::binopType::Div && last_expr_precedence <= 10)) {
            src = "(" + src + ")";
        }
        r += src;
        last_expr_precedence = current_precedence;
        src = r;
    }

    // void visit_UnsignedIntegerConstant(const ASR::UnsignedIntegerConstant_t &x) {}

    // void visit_UnsignedIntegerUnaryMinus(const ASR::UnsignedIntegerUnaryMinus_t &x) {}

    // void visit_UnsignedIntegerBitNot(const ASR::UnsignedIntegerBitNot_t &x) {}

    // void visit_UnsignedIntegerCompare(const ASR::UnsignedIntegerCompare_t &x) {}

    // void visit_UnsignedIntegerBinOp(const ASR::UnsignedIntegerBinOp_t &x) {}

    void visit_RealConstant(const ASR::RealConstant_t &x) {
        int kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
        if (kind >= 8) {
            src = ASRUtils::to_string_with_precision(x.m_r, 16) + "_8";
        } else {
            src = ASRUtils::to_string_with_precision(x.m_r, 8);
        }
        last_expr_precedence = Precedence::Ext;
    }

    void visit_RealUnaryMinus(const ASR::RealUnaryMinus_t &x) {
        visit_expr_with_precedence(*x.m_arg, 9);
        src = "-" + src;
        last_expr_precedence = Precedence::UnaryMinus;
    }

    void visit_RealCompare(const ASR::RealCompare_t &x) {
        handle_compare(x);
    }

    void visit_RealBinOp(const ASR::RealBinOp_t &x) {
        std::string r = "", m_op = binop2str(x.m_op);
        int current_precedence = last_expr_precedence;
        visit_expr_with_precedence(*x.m_left, current_precedence);
        r += src;
        r += m_op;
        visit_expr_with_precedence(*x.m_right, current_precedence);
        r += src;
        last_expr_precedence = current_precedence;
        src = r;
    }

    // void visit_RealCopySign(const ASR::RealCopySign_t &x) {}

    void visit_ComplexConstant(const ASR::ComplexConstant_t &x) {
        int kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
        std::string re, im;
        if (kind >= 8) {
            re = ASRUtils::to_string_with_precision(x.m_re, 16) + "_" + std::to_string(kind);
            im = ASRUtils::to_string_with_precision(x.m_im, 16) + "_" + std::to_string(kind);
        } else {
            re = ASRUtils::to_string_with_precision(x.m_re, 8);
            im = ASRUtils::to_string_with_precision(x.m_im, 8);
        }
        src = "(" + re + ", " + im + ")";
    }

    void visit_ComplexUnaryMinus(const ASR::ComplexUnaryMinus_t &x) {
        visit_expr_with_precedence(*x.m_arg, 9);
        src = "-" + src;
        last_expr_precedence = Precedence::UnaryMinus;
    }

    void visit_ComplexCompare(const ASR::ComplexCompare_t &x) {
        handle_compare(x);
    }

    void visit_ComplexBinOp(const ASR::ComplexBinOp_t &x) {
        std::string r = "", m_op = binop2str(x.m_op);
        int current_precedence = last_expr_precedence;
        visit_expr_with_precedence(*x.m_left, current_precedence);
        r += src;
        r += m_op;
        visit_expr_with_precedence(*x.m_right, current_precedence);
        r += src;
        last_expr_precedence = current_precedence;
        src = r;
    }

    void visit_LogicalConstant(const ASR::LogicalConstant_t &x) {
        src = ".";
        if (x.m_value) {
            src += "true";
        } else {
            src += "false";
        }
        src += ".";
        last_expr_precedence = Precedence::Ext;
    }

    void visit_LogicalNot(const ASR::LogicalNot_t &x) {
        visit_expr_with_precedence(*x.m_arg, 5);
        src = ".not. " + src;
        last_expr_precedence = Precedence::Not;
    }

    void visit_LogicalCompare(const ASR::LogicalCompare_t &x) {
        handle_compare(x);
    }

    void visit_LogicalBinOp(const ASR::LogicalBinOp_t &x) {
        std::string r = "", m_op = logicalbinop2str(x.m_op);
        int current_precedence = last_expr_precedence;
        visit_expr_with_precedence(*x.m_left, current_precedence);
        r += src;
        r += m_op;
        visit_expr_with_precedence(*x.m_right, current_precedence);
        r += src;
        last_expr_precedence = current_precedence;
        src = r;
    }

    void visit_StringSection(const ASR::StringSection_t &x) {
        std::string r = "";
        visit_expr(*x.m_arg);
        r += src;
        r += "(";
        if (x.m_start) {
            visit_expr(*x.m_start);
            r += src;
        }
        r += ":";
        if (x.m_end) {
            visit_expr(*x.m_end);
            r += src;
        }
        r += ")";
        src = r;
    }

    void visit_StringConstant(const ASR::StringConstant_t &x) {
        src = "\"";
        if(std::strcmp(x.m_s, "\n") == 0) {
            src.append("\\n");
        } else {
            src.append(x.m_s);
        }
        src += "\"";
        last_expr_precedence = Precedence::Ext;
    }

    void visit_CompilerOptions(const ASR::CompilerOptions_t &/*x*/) {
        src = "compiler_options()";
        last_expr_precedence = Precedence::Ext;
    }

    void visit_StringConcat(const ASR::StringConcat_t &x) {
        this->visit_expr(*x.m_left);
        std::string left = std::move(src);
        this->visit_expr(*x.m_right);
        std::string right = std::move(src);
        src = left + "//" + right;
    }

    void visit_StringRepeat(const ASR::StringRepeat_t &x) {
        this->visit_expr(*x.m_left);
        std::string str = src;
        this->visit_expr(*x.m_right);
        std::string n = src;
        src = "repeat(" + str + ", " + n + ")";
    }

    void visit_StringLen(const ASR::StringLen_t &x) {
        visit_expr(*x.m_arg);
        src = "len(" + src + ")";
    }

    void visit_StringItem(const ASR::StringItem_t &x) {
        std::string r = "";
        this->visit_expr(*x.m_arg);
        r += src;
        r += "(";
        this->visit_expr(*x.m_idx);
        r += src;
        r += ":";
        r += src;
        r += ")";
        src = r;
    }

    // void visit_StringSection(const ASR::StringSection_t &x) {}

    void visit_StringCompare(const ASR::StringCompare_t &x) {
        handle_compare(x);
    }

    // void visit_StringOrd(const ASR::StringOrd_t &x) {}

    void visit_StringChr(const ASR::StringChr_t &x) {
        visit_expr(*x.m_arg);
        int kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
        src = "char(" + src + ", kind=" + std::to_string(kind) + ")";
    }

    void visit_StringFormat(const ASR::StringFormat_t &x) {
        std::string r = "";
        if (format_string.size() > 0) {
            visit_expr(*x.m_fmt);
            format_string = src;
        }
        for (size_t i = 0; i < x.n_args; i++) {
            visit_expr(*x.m_args[i]);
            r += src;
            if (i < x.n_args-1) r += ", ";
        }
        src = r;
    }

    void visit_StringPhysicalCast(const ASR::StringPhysicalCast_t &x) {
        visit_expr(*x.m_arg);
    }

    // void visit_CPtrCompare(const ASR::CPtrCompare_t &x) {}

    // void visit_SymbolicCompare(const ASR::SymbolicCompare_t &x) {}

    void visit_Var(const ASR::Var_t &x) {
        src = ASRUtils::symbol_name(x.m_v);
        last_expr_precedence = Precedence::Ext;
    }

    // void visit_FunctionParam(const ASR::FunctionParam_t &x) {}

    std::string get_array_constructor_type_spec(const ASR::ttype_t *t,
            const ASR::expr_t *struct_var=nullptr) {
        ASR::ttype_t *elem_type = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable_pointer(const_cast<ASR::ttype_t*>(t)));

        if (ASR::is_a<ASR::StructType_t>(*elem_type)) {
            if (struct_var && ASR::is_a<ASR::Var_t>(*struct_var)) {
                ASR::symbol_t *dt_sym = ASR::down_cast<ASR::Var_t>(struct_var)->m_v;
                return ASRUtils::symbol_name(ASRUtils::symbol_get_past_external(dt_sym));
            }
            throw LCompilersException(
                "missing derived type symbol while emitting empty array constructor");
        }

        return get_type(elem_type);
    }

    void visit_ArrayConstructor(const ASR::ArrayConstructor_t &x) {
        if (x.n_args == 0 && x.m_type) {
            src = "[" + get_array_constructor_type_spec(x.m_type, x.m_struct_var) + " :: ]";
            last_expr_precedence = Precedence::Ext;
            return;
        }

        std::string r = "[";
        for(size_t i = 0; i < x.n_args; i++) {
            visit_expr(*x.m_args[i]);
            r += src;
            if (i < x.n_args-1) r += ", ";
        }
        r += "]";
        src = r;
        last_expr_precedence = Precedence::Ext;
    }

    // The element `i` of an array constant, in array element order.
    std::string array_constant_element(const ASR::ArrayConstant_t &x, size_t i) {
        ASR::ttype_t* elem_type = ASRUtils::type_get_past_array(
            ASRUtils::type_get_past_allocatable(x.m_type));
        if (ASR::is_a<ASR::StructType_t>(*elem_type) || ASR::is_a<ASR::CPtr_t>(*elem_type)) {
            visit_expr(*ASRUtils::fetch_ArrayConstant_value(al, x, i));
            return src;
        }
        int kind = ASRUtils::extract_kind_from_ttype_t(elem_type);
        std::string kind_suffix = "";
        if (ASR::is_a<ASR::Real_t>(*elem_type) && kind >= 8) {
            kind_suffix = "_8";
        } else if (ASR::is_a<ASR::Integer_t>(*elem_type) && kind != 4) {
            kind_suffix = "_" + std::to_string(kind);
        }
        return ASRUtils::fetch_ArrayConstant_value(x, i) + kind_suffix;
    }

    void visit_ArrayConstant(const ASR::ArrayConstant_t &x) {
        bool needs_reshape = false;
        ASR::Array_t* arr_type = nullptr;
        if (ASR::is_a<ASR::Array_t>(*x.m_type)) {
            arr_type = ASR::down_cast<ASR::Array_t>(x.m_type);
            needs_reshape = (arr_type->n_dims > 1);
        }
        size_t fixed_size = static_cast<size_t>(ASRUtils::get_fixed_size_of_array(x.m_type));
        std::string r = "";
        if (needs_reshape) r += "reshape(";
        if (fixed_size == 0) {
            r += "[" + get_array_constructor_type_spec(x.m_type) + " :: ]";
        } else {
            r += "[";
            for(size_t i = 0; i < fixed_size; i++) {
                r += array_constant_element(x, i);
                if (i < fixed_size - 1) r += ", ";
            }
            r += "]";
        }
        if (needs_reshape) {
            r += ", [";
            for (size_t i = 0; i < arr_type->n_dims; i++) {
                if (i > 0) r += ", ";
                visit_expr(*arr_type->m_dims[i].m_length);
                r += src;
            }
            r += "])";
        }
        src = r;
        last_expr_precedence = Precedence::Ext;
    }

    void visit_ArrayItem(const ASR::ArrayItem_t &x) {
        std::string r = "";
        visit_expr(*x.m_v);
        r += src;
        r += "(";
        for(size_t i = 0; i < x.n_args; i++) {
            if (x.m_args[i].m_right) {
                visit_expr(*x.m_args[i].m_right);
                r += src;
            }
            if (i < x.n_args-1) r += ", ";
        }
        r += ")";
        src = r;
        last_expr_precedence = Precedence::Ext;
    }

    void visit_ArraySection(const ASR::ArraySection_t &x) {
        std::string r = "";
        visit_expr(*x.m_v);
        r += src;
        r += "(";
        for (size_t i = 0; i < x.n_args; i++) {
            if (i > 0) {
                r += ", ";
            }
            std::string left, right, step;
            if (x.m_args[i].m_left) {
                visit_expr(*x.m_args[i].m_left);
                left = std::move(src);
                r += left + ":";
            }
            if (x.m_args[i].m_right) {
                visit_expr(*x.m_args[i].m_right);
                right = std::move(src);
                r += right;
            }
            if (x.m_args[i].m_step ) {
                visit_expr(*x.m_args[i].m_step);
                step = std::move(src);
                if (step != "1") {
                    r += ":" + step;
                }
            }
        }
        r += ")";
        src = r;
        last_expr_precedence = Precedence::Ext;
    }

    void visit_ArraySize(const ASR::ArraySize_t &x) {
        visit_expr(*x.m_v);
        std::string r = "size(" + src;
        if (x.m_dim) {
            r += ", ";
            visit_expr(*x.m_dim);
            r += src;
        }
        int kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
        if (kind != 4) r += ", kind=" + std::to_string(kind);
        r += ")";
        src = r;
    }

    void visit_ArrayRank(const ASR::ArrayRank_t &x) {
        visit_expr(*x.m_v);
        src = "rank(" + src + ")";
    }

    void visit_ArrayBound(const ASR::ArrayBound_t &x) {
        std::string r = "";
        if (x.m_bound == ASR::arrayboundType::UBound) {
            r += "ubound(";
        } else if (x.m_bound == ASR::arrayboundType::LBound) {
            r += "lbound(";
        }
        visit_expr(*x.m_v);
        r += src;
        r += ", ";
        visit_expr(*x.m_dim);
        r += src;
        int kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
        if (kind != 4) r += ", kind=" + std::to_string(kind);
        r += ")";
        src = r;
    }

    void visit_ArrayTranspose(const ASR::ArrayTranspose_t &x) {
        visit_expr(*x.m_matrix);
        src = "transpose(" + src + ")";
    }

    void visit_ArrayReshape(const ASR::ArrayReshape_t &x) {
        std::string r = "reshape(";
        visit_expr(*x.m_array);
        r += src;
        r += ", ";
        visit_expr(*x.m_shape);
        r += src;
        if (x.m_pad) {
            r += ", ";
            visit_expr(*x.m_pad);
            r += src;
        }
        r += ")";
        src = r;
    }

    void visit_BitCast(const ASR::BitCast_t &x) {
        std::string r = "transfer(";
        visit_expr(*x.m_source);
        r += src;
        r += ", ";
        visit_expr(*x.m_mold);
        r += src;
        if (x.m_size) {
            r += ", ";
            visit_expr(*x.m_size);
            r += src;
        }
        r += ")";
        src = r;
    }

    void visit_StructInstanceMember(const ASR::StructInstanceMember_t &x) {
        std::string r;
        visit_expr(*x.m_v);
        r += src;
        r += "%";
        r += ASRUtils::symbol_name(ASRUtils::symbol_get_past_external(x.m_m));
        src = r;
    }
    
    void visit_CoarrayRef(const ASR::CoarrayRef_t &x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
            return;
        }
        visit_expr(*x.m_var);
    }

    // void visit_StructStaticMember(const ASR::StructStaticMember_t &x) {}

    // void visit_EnumStaticMember(const ASR::EnumStaticMember_t &x) {}

    // void visit_UnionInstanceMember(const ASR::UnionInstanceMember_t &x) {}

    // void visit_EnumName(const ASR::EnumName_t &x) {}

    // void visit_EnumValue(const ASR::EnumValue_t &x) {}

    // void visit_OverloadedCompare(const ASR::OverloadedCompare_t &x) {}

    // void visit_OverloadedBinOp(const ASR::OverloadedBinOp_t &x) {}

    // void visit_OverloadedUnaryMinus(const ASR::OverloadedUnaryMinus_t &x) {}

    // A procedure-type view is not Fortran syntax. Print the procedure.
    void visit_FunctionPointerCast(const ASR::FunctionPointerCast_t &x) {
        visit_expr(*x.m_arg);
    }

    void visit_Cast(const ASR::Cast_t &x) {
        visit_expr(*x.m_arg);
        int dest_kind = ASRUtils::extract_kind_from_ttype_t(x.m_type);
        std::string type_str;

        if (x.m_kind == ASR::cast_kindType::IntegerToLogical ||
            x.m_kind == ASR::cast_kindType::ClassToStruct ||
            x.m_kind == ASR::cast_kindType::ClassToClass ||
            x.m_kind == ASR::cast_kindType::ClassToIntrinsic ||
            x.m_kind == ASR::cast_kindType::StringToArray) {
            return;
        }

        if (x.m_kind == ASR::cast_kindType::LogicalToLogical) {
            // Implicit conversion between logical kinds
            return;
        }

        if (x.m_kind == ASR::cast_kindType::CPtrToUnsignedInteger) {
            // The address a C pointer holds, as an integer of the same size.
            src = "transfer(" + src + ", 0_" + std::to_string(dest_kind) + ")";
            last_expr_precedence = Precedence::Ext;
            return;
        }

        // Mapping cast kinds to their corresponding Fortran type names and valid kinds
        std::map<ASR::cast_kindType, std::pair<std::string, std::vector<int>>> cast_map = {
            {ASR::cast_kindType::IntegerToReal, {"real", {1, 2, 4, 8}}},
            {ASR::cast_kindType::RealToInteger, {"int", {1, 2, 4, 8}}},
            {ASR::cast_kindType::RealToReal, {"real", {1, 2, 4, 8}}},
            {ASR::cast_kindType::IntegerToInteger, {"int", {1, 2, 4, 8}}},
            {ASR::cast_kindType::ComplexToComplex, {"cmplx", {4, 8}}},
            {ASR::cast_kindType::IntegerToComplex, {"cmplx", {4, 8}}},
            {ASR::cast_kindType::ComplexToReal, {"real", {4, 8}}},
            {ASR::cast_kindType::RealToComplex, {"cmplx", {4, 8}}},
            {ASR::cast_kindType::LogicalToInteger, {"int", {1, 2, 4, 8}}},
            {ASR::cast_kindType::ComplexToInteger, {"int", {4, 8}}},
            {ASR::cast_kindType::UnsignedIntegerToInteger, {"int", {1, 2, 4, 8}}},
        };

        if (cast_map.find(x.m_kind) != cast_map.end()) {
            type_str = cast_map[x.m_kind].first;
            auto &valid_kinds = cast_map[x.m_kind].second;
            if (std::find(valid_kinds.begin(), valid_kinds.end(), dest_kind) == valid_kinds.end()) {
                throw CodeGenError("Cast " + type_str + ": Unsupported Kind " + std::to_string(dest_kind));
            }
        } else {
            throw CodeGenError("Cast kind " + std::to_string(x.m_kind) + " not implemented", x.base.base.loc);
        }

        // Construct the string based on the type, with special handling for ComplexToComplex
        if (x.m_kind == ASR::cast_kindType::ComplexToComplex) {
            src = "cmplx(" + src + ", kind=" + std::to_string(dest_kind) + ")";
        } else {
            src = type_str + "(" + src + ((type_str == "cmplx") ? ", 0.0" : "") + ", kind=" + std::to_string(dest_kind) + ")";
        }
        last_expr_precedence = Precedence::Ext;
    }

    void visit_ArrayBroadcast(const ASR::ArrayBroadcast_t &x) {
        // TODO
        visit_expr(*x.m_array);
    }

    void visit_ArrayPhysicalCast(const ASR::ArrayPhysicalCast_t &x) {
        this->visit_expr(*x.m_arg);
    }

    void visit_BufferCast(const ASR::BufferCast_t &x) {
        this->visit_expr(*x.m_arg);
    }

    // `arg%re` for a designator (it can be an assignment target), else `real(arg)`
    void visit_complex_part(ASR::expr_t *arg, const std::string &part,
            const std::string &intrinsic) {
        visit_expr(*arg);
        ASR::expr_t *base = arg;
        if (ASR::is_a<ASR::ArrayPhysicalCast_t>(*base)) {
            base = ASR::down_cast<ASR::ArrayPhysicalCast_t>(base)->m_arg;
        }
        if (ASR::is_a<ASR::Var_t>(*base) || ASR::is_a<ASR::ArrayItem_t>(*base) ||
                ASR::is_a<ASR::ArraySection_t>(*base) ||
                ASR::is_a<ASR::StructInstanceMember_t>(*base)) {
            src += "%" + part;
        } else {
            src = intrinsic + "(" + src + ")";
        }
    }

    void visit_ComplexRe(const ASR::ComplexRe_t &x) {
        visit_complex_part(x.m_arg, "re", "real");
    }

    void visit_ComplexIm(const ASR::ComplexIm_t &x) {
        visit_complex_part(x.m_arg, "im", "aimag");
    }

    // void visit_CLoc(const ASR::CLoc_t &x) {}

    void visit_PointerToCPtr(const ASR::PointerToCPtr_t &x) {
        visit_expr(*x.m_arg);
        src = "c_loc(" + src + ")";
    }

    void visit_GetPointer(const ASR::GetPointer_t &x) {
        visit_expr(*x.m_arg);
    }

    void visit_FrameAddress(const ASR::FrameAddress_t &x) {
        // Not Fortran: the frame of a procedure value (see FrameAddress)
        src = "frame_address(" + std::string(ASRUtils::symbol_name(
            x.m_procedure)) + ")";
    }

    void visit_IntegerBitLen(const ASR::IntegerBitLen_t &x) {
        visit_expr(*x.m_a);
        src = "bit_size(" + src + ")";
    }

    void visit_Ichar(const ASR::Ichar_t &x) {
        visit_expr(*x.m_arg);
        src = "ichar(" + src + ")";
    }

    void visit_Iachar(const ASR::Iachar_t &x) {
        visit_expr(*x.m_arg);
        src = "iachar(" + src + ")";
    }

    void visit_ArrayIsContiguous(const ASR::ArrayIsContiguous_t &x) {
        visit_expr(*x.m_array);
        src = "is_contiguous(" + src + ")";
    }

    void visit_ReAlloc(const ASR::ReAlloc_t &x) {
        std::string r = indent;
        r += "reallocate(";
        for (size_t i = 0; i < x.n_args; i++) {
            visit_expr(*x.m_args[i].m_a);
            r += src;
            if (x.m_args[i].n_dims > 0) {
                r += "(";
                for (size_t j = 0; j < x.m_args[i].n_dims; j++) {
                    visit_expr(*x.m_args[i].m_dims[j].m_length);
                    r += src;
                    if (j < x.m_args[i].n_dims - 1) r += ", ";
                }
                r += ")";
            }
            if (i < x.n_args - 1) r += ", ";
        }
        r += ")";
        handle_line_truncation(r, 2);
        r += "\n";
        src = r;
    }


    void visit_SizeOfType(const ASR::SizeOfType_t &x) {
        src = "c_sizeof(" + ASRUtils::type_to_str_fortran_symbol(x.m_arg, nullptr) + ")";
    }

    void visit_PointerNullConstant(const ASR::PointerNullConstant_t &x) {
        if (ASR::is_a<ASR::CPtr_t>(*x.m_type)) {
            src = "c_null_ptr";
        } else {
            src = "null()";
        }
    }

    void visit_PointerAssociated(const ASR::PointerAssociated_t &x) {
        if (x.m_value) {
            visit_expr(*x.m_value);
            return;
        }
        visit_expr(*x.m_ptr);
        std::string ptr = src;
        bool is_c_ptr = ASR::is_a<ASR::CPtr_t>(*ASRUtils::expr_type(x.m_ptr));
        std::string func_name = is_c_ptr ? "c_associated" : "associated";
        std::string r = func_name + "(" + ptr;
        if (x.m_tgt) {
            visit_expr(*x.m_tgt);
            std::string tgt = src;
            r += ", " + tgt;
        }
        r += ")";
        src = r;
        last_expr_precedence = Precedence::Ext;
    }

    void visit_RealSqrt(const ASR::RealSqrt_t &x) {
        visit_expr(*x.m_arg);
        src = "sqrt(" + src + ")";
    }

    void visit_GpuThreadIndex(const ASR::GpuThreadIndex_t &x) {
        src = "gpu_thread_index(" + std::to_string(x.m_dim) + ")";
    }

    void visit_GpuBlockIndex(const ASR::GpuBlockIndex_t &x) {
        src = "gpu_block_index(" + std::to_string(x.m_dim) + ")";
    }

    void visit_GpuBlockSize(const ASR::GpuBlockSize_t &x) {
        src = "gpu_block_size(" + std::to_string(x.m_dim) + ")";
    }

    void visit_GpuLaneIndex(const ASR::GpuLaneIndex_t &/*x*/) {
        src = "gpu_lane_index()";
    }

    void visit_GpuLaneBroadcast(const ASR::GpuLaneBroadcast_t &x) {
        visit_expr(*x.m_arg);
        src = "gpu_lane_broadcast(" + src + ")";
    }

    void visit_GpuLaneReduce(const ASR::GpuLaneReduce_t &x) {
        visit_expr(*x.m_arg);
        const char *op = x.m_op == ASR::reduction_opType::ReduceAdd ? "+"
            : x.m_op == ASR::reduction_opType::ReduceMul ? "*"
            : x.m_op == ASR::reduction_opType::ReduceMIN ? "min" : "max";
        src = std::string("gpu_lane_reduce(") + op + ", " + src
            + (x.m_width > 0 ? ", " + std::to_string(x.m_width) : "") + ")";
    }

    void visit_GpuAtomicFetchAdd(const ASR::GpuAtomicFetchAdd_t &x) {
        visit_expr(*x.m_target);
        std::string target = src;
        visit_expr(*x.m_increment);
        src = "gpu_atomic_fetch_add(" + target + ", " + src + ")";
    }

    /******************************* Case Stmt ********************************/
    void visit_CaseStmt(const ASR::CaseStmt_t &x) {
        std::string r = indent;
        r += "case (";
        for(size_t i = 0; i < x.n_test; i ++) {
            visit_expr(*x.m_test[i]);
            r += src;
            if (i < x.n_test-1) r += ", ";
        }
        r += ")";
        handle_line_truncation(r, 2);
        r += "\n";
        inc_indent();
        for(size_t i = 0; i < x.n_body; i ++) {
            visit_stmt(*x.m_body[i]);
            r += src;
        }
        dec_indent();
        src = r;
    }

    void visit_CaseStmt_Range(const ASR::CaseStmt_Range_t &x) {
        std::string r = indent;
        r += "case (";
        if (x.m_start) {
            visit_expr(*x.m_start);
            r += src;
        }
        r += ":";
        if (x.m_end) {
            visit_expr(*x.m_end);
            r += src;
        }
        r += ")";
        handle_line_truncation(r, 2);
        r += "\n";
        inc_indent();
        for(size_t i = 0; i < x.n_body; i ++) {
            visit_stmt(*x.m_body[i]);
            r += src;
        }
        dec_indent();
        src = r;
    }

    /******************************* Ttype ********************************/
    void visit_StructType(const ASR::StructType_t &/*x*/) {
        std::string r = indent;
        // r += ASRUtils::symbol_name(x.m_derived_type);
        src = r;
    }
};

Result<std::string> asr_to_fortran(ASR::TranslationUnit_t &asr,
        diag::Diagnostics &diagnostics, bool color, int indent) {
    ASRToFortranVisitor v(color, indent);
    try {
        v.visit_TranslationUnit(asr);
    } catch (const CodeGenError &e) {
        diagnostics.diagnostics.push_back(e.d);
        return Error();
    }
    return v.src;
}

} // namespace LCompilers
