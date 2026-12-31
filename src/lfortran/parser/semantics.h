#ifndef LFORTRAN_PARSER_SEM4b_H
#define LFORTRAN_PARSER_SEM4b_H

/*
   This header file contains parser semantics: how the AST classes get
   constructed from the parser. This file only gets included in the generated
   parser cpp file, nowhere else.

   Note that this is part of constructing the AST from the source code, not the
   LFortran semantic phase (AST -> ASR).
*/

#include <cstring>

#include <lfortran/ast.h>
#include <lfortran/ast_kind.h>
#include <libasr/string_utils.h>
#include <lfortran/parser/parser_exception.h>

// This is only used in parser.tab.cc, nowhere else, so we simply include
// everything from LCompilers::LFortran::AST to save typing:
using namespace LCompilers::LFortran::AST;
using LCompilers::LFortran::StrPrefix;
using LCompilers::LFortran::IntSuffix;
using LCompilers::Location;
using LCompilers::Vec;
using LCompilers::LFortran::FnArg;
using LCompilers::LFortran::CoarrayArg;
using LCompilers::LFortran::VarType;
using LCompilers::LFortran::ArgStarKw;
using LCompilers::LFortran::EndStmt;
using LCompilers::LFortran::StmtEnd;
using LCompilers::LFortran::ContainsEnd;
using LCompilers::LFortran::SelectBodyEnd;


static inline expr_t* EXPR(const ast_t *f)
{
    return down_cast<expr_t>(f);
}

static inline expr_t* EXPR_OPT(const ast_t *f)
{
    if (f) {
        return EXPR(f);
    } else {
        return nullptr;
    }
}

static inline bind_t* bind_opt(const ast_t *f)
{
    if (f) {
        return down_cast<bind_t>(f);
    } else {
        return nullptr;
    }
}

static inline trivia_t* trivia_cast(const ast_t *f) {
    if (f == nullptr) {
        return nullptr;
    } else {
        return down_cast<trivia_t>(f);
    }
}

static inline char* name2char(const ast_t *n)
{
    return down_cast2<Name_t>(n)->m_id;
}

static inline void set_stmt_name(decl_stmt_t &stmt, char *name) {
    switch (stmt.type) {
        case decl_stmtType::If:                ((If_t&)stmt).m_stmt_name = name; break;
        case decl_stmtType::DoLoop:            ((DoLoop_t&)stmt).m_stmt_name = name; break;
        case decl_stmtType::InferDoLoop:       ((InferDoLoop_t&)stmt).m_stmt_name = name; break;
        case decl_stmtType::Block:             ((Block_t&)stmt).m_stmt_name = name; break;
        case decl_stmtType::AssociateBlock:    ((AssociateBlock_t&)stmt).m_stmt_name = name; break;
        case decl_stmtType::Critical:          ((Critical_t&)stmt).m_stmt_name = name; break;
        case decl_stmtType::WhileLoop:         ((WhileLoop_t&)stmt).m_stmt_name = name; break;
        case decl_stmtType::ChangeTeam:        ((ChangeTeam_t&)stmt).m_stmt_name = name; break;
        case decl_stmtType::ForAll:            ((ForAll_t&)stmt).m_stmt_name = name; break;
        case decl_stmtType::Select:            ((Select_t&)stmt).m_stmt_name = name; break;
        case decl_stmtType::SelectRank:        ((SelectRank_t&)stmt).m_stmt_name = name; break;
        case decl_stmtType::SelectType:        ((SelectType_t&)stmt).m_stmt_name = name; break;
        case decl_stmtType::Where:             ((Where_t&)stmt).m_stmt_name = name; break;
        case decl_stmtType::DoConcurrentLoop:  ((DoConcurrentLoop_t&)stmt).m_stmt_name = name; break;
        default: LCOMPILERS_ASSERT_MSG(false, "Unknown statement type in set_stmt_name"); break;
    }
}

static inline bool streql(const char *s1, const char *s2)
{
#if defined(_MSC_VER)
    return _stricmp(s1, s2) == 0;
#else
    return strcasecmp(s1, s2) == 0;
#endif
}

static inline char* name2char_with_check(const ast_t *n1, const ast_t *n2,
        Location &loc, std::string unit, LCompilers::diag::Diagnostics &diagnostics) {
    char* n1c = name2char(n1);
    if(n2) {
        char* n2c = name2char(n2);
        if (!streql(n1c, n2c)) {
            diagnostics.add(LCompilers::diag::Diagnostic(
                "End " + unit + " name does not match " + unit + " name",
                LCompilers::diag::Level::Error, LCompilers::diag::Stage::Parser, {LCompilers::diag::Label("", {loc})}));
        }
    }
    return n1c;
}

template <typename T, astType type>
static inline T** vec_cast(const Vec<ast_t*> &x) {
    T **s = (T**)x.p;
    for (size_t i=0; i < x.size(); i++) {
        LCOMPILERS_ASSERT((s[i]->base.type == type))
    }
    return s;
}

#define VEC_CAST(x, type) vec_cast<type##_t, astType::type>(x)
#define DECLS(x) VEC_CAST(x, decl_stmt)
#define STMTS(x) VEC_CAST(x, decl_stmt)
#define CONTAINS(x) VEC_CAST(x, program_unit)
#define ATTRS(x) VEC_CAST(x, attribute)
#define EXPRS(x) VEC_CAST(x, expr)
#define CASE_STMTS(x) VEC_CAST(x, case_stmt)
#define RANK_STMTS(x) VEC_CAST(x, rank_stmt)
#define TYPE_STMTS(x) VEC_CAST(x, type_stmt)
#define USE_SYMBOLS(x) VEC_CAST(x, use_symbol)
#define CONCURRENT_CONTROLS(x) VEC_CAST(x, concurrent_control)
#define CONCURRENT_LOCALITIES(x) VEC_CAST(x, concurrent_locality)
#define INTERFACE_ITEMS(x) VEC_CAST(x, interface_item)

Vec<ast_t*> A2LIST(Allocator &al, ast_t *x) {
    Vec<ast_t*> v;
    v.reserve(al, 1);
    v.push_back(al, x);
    return v;
}

// The parser collects all `use`, `import`, `implicit`, declaration and
// executable statements of a program unit into a single list, in the order
// they appear in the source code, and the AST stores that list as it is.
// `check_decl_order()` below only validates it, reporting any violation of the
// statement ordering rules (F2018 R508) as an error.

// Which of the five kinds of statements a given scope accepts.
enum class DeclContext {
    Program,     // main program
    Subprogram,  // subroutine, function, procedure
    Module,      // module, submodule
    BlockData,   // block data
    Block,       // block construct
    Template,    // template, requirement
};

// The five ordered sections of a program unit (F2018 R508). `Flexible` marks
// the statements that F2018 R506 allows to appear anywhere in the
// specification part, they never trigger an ordering error.
enum class DeclPhase {
    Use, Import, Implicit, Decl, Exec, Flexible
};

static inline const char* decl_context_name(DeclContext ctx) {
    switch (ctx) {
        case DeclContext::Program: return "main program";
        case DeclContext::Subprogram: return "subprogram";
        case DeclContext::Module: return "module";
        case DeclContext::BlockData: return "block data";
        case DeclContext::Block: return "block construct";
        case DeclContext::Template: return "template";
    }
    return "program unit";
}

// True for the `parameter (a = 1)` form, which F2018 R506 allows to appear
// before the `implicit` statement (unlike `integer, parameter :: a = 1`).
static inline bool is_parameter_stmt(const ast_t &x) {
    if (!is_a<decl_stmt_t>(x)) return false;
    const decl_stmt_t &d = *(const decl_stmt_t*)&x;
    if (!is_a<Declaration_t>(d)) return false;
    const Declaration_t &decl = *(const Declaration_t*)&x;
    return decl.m_vartype == nullptr && decl.n_attributes == 1
        && is_a<SimpleAttribute_t>(*decl.m_attributes[0])
        && ((const SimpleAttribute_t*)decl.m_attributes[0])->m_attr
            == simple_attributeType::AttrParameter;
}

static inline DeclPhase decl_phase(const ast_t &x) {
    if (!is_a<decl_stmt_t>(x)) return DeclPhase::Exec;
    const decl_stmt_t &s = *(const decl_stmt_t*)&x;
    switch (decl_stmt_kind(s)) {
        case DeclStmtKind::Use: return DeclPhase::Use;
        case DeclStmtKind::Import: return DeclPhase::Import;
        case DeclStmtKind::Implicit: return DeclPhase::Implicit;
        case DeclStmtKind::Declaration:
            return is_parameter_stmt(x) ? DeclPhase::Flexible : DeclPhase::Decl;
        case DeclStmtKind::Statement:
            // `format` and `entry` may appear anywhere (F2018 R506, R514)
            if (is_a<Format_t>(s) || is_a<Entry_t>(s)) return DeclPhase::Flexible;
            // `data` is a declaration construct but is stored in the body
            if (is_a<DataStmt_t>(s)) return DeclPhase::Decl;
            return DeclPhase::Exec;
    }
    return DeclPhase::Exec;
}

static inline void decl_order_error(const std::string &msg, const Location &loc,
        LCompilers::diag::Diagnostics &diag) {
    diag.add(LCompilers::diag::Diagnostic(msg, LCompilers::diag::Level::Error,
        LCompilers::diag::Stage::Parser, {LCompilers::diag::Label("", {loc})}));
}

// Validates the statement order of a program unit and drops the null entries
// that a failed declaration leaves behind under `--continue-compilation`. The
// list is compacted in place, the AST then stores it as it is.
static inline void check_decl_order(Vec<ast_t*> &items,
        DeclContext ctx, LCompilers::diag::Diagnostics &diag) {
    bool use_allowed = (ctx != DeclContext::Template);
    bool import_allowed = (ctx == DeclContext::Subprogram
        || ctx == DeclContext::Block);
    bool implicit_allowed = (ctx != DeclContext::Block
        && ctx != DeclContext::Template);
    bool exec_allowed = (ctx != DeclContext::Module
        && ctx != DeclContext::Template);
    DeclPhase seen = DeclPhase::Use;
    size_t n = 0;
    for (size_t i=0; i < items.size(); i++) {
        if (!items[i]) continue;
        ast_t *x = items[i];
        items.p[n++] = x;
        LCOMPILERS_ASSERT(is_a<decl_stmt_t>(*x))
        DeclPhase phase = decl_phase(*x);
        if (phase != DeclPhase::Flexible && phase > seen) seen = phase;
        switch (decl_stmt_kind(*(const decl_stmt_t*)x)) {
            case DeclStmtKind::Use: {
                if (!use_allowed) {
                    decl_order_error(std::string("use statement is not allowed "
                        "in a ") + decl_context_name(ctx), x->loc, diag);
                } else if (seen > DeclPhase::Use) {
                    decl_order_error("use statement must appear before all "
                        "other declarations and statements", x->loc, diag);
                }
                break;
            }
            case DeclStmtKind::Import: {
                if (!import_allowed) {
                    decl_order_error(std::string("import statement is not "
                        "allowed in a ") + decl_context_name(ctx), x->loc, diag);
                } else if (seen > DeclPhase::Import) {
                    decl_order_error("import statement must appear before "
                        "implicit and declaration statements", x->loc, diag);
                }
                break;
            }
            case DeclStmtKind::Implicit: {
                if (!implicit_allowed) {
                    decl_order_error(std::string("implicit statement is not "
                        "allowed in a ") + decl_context_name(ctx), x->loc, diag);
                } else if (seen > DeclPhase::Implicit) {
                    decl_order_error("implicit statement must appear before "
                        "declaration and executable statements", x->loc, diag);
                }
                break;
            }
            case DeclStmtKind::Declaration: {
                break;
            }
            case DeclStmtKind::Statement: {
                if (!exec_allowed && phase != DeclPhase::Decl) {
                    decl_order_error(std::string("executable statement is not "
                        "allowed in a ") + decl_context_name(ctx), x->loc, diag);
                }
                break;
            }
        }
    }
    items.n = n;
}


static inline decl_stmt_t** IFSTMTS(Allocator &al, ast_t* x)
{
    decl_stmt_t **s = al.allocate<decl_stmt_t*>();
    *s = down_cast<decl_stmt_t>(x);
    return s;
}

static inline kind_item_t *make_kind_item_t(Allocator &al,
    Location &loc, char *id, ast_t *value, kind_item_typeType type)
{
    kind_item_t *r = al.allocate<kind_item_t>(1);
    r->loc = loc;
    r->m_id = id;
    if (value) {
        r->m_value = down_cast<expr_t>(value);
    } else {
        r->m_value = nullptr;
    }
    r->m_type = type;
    return r;
}

// The length selector of `character(:)` and `character*(:)`
static inline Vec<kind_item_t> deferred_length(Allocator &al, Location &loc)
{
    Vec<kind_item_t> v;
    v.reserve(al, 1);
    v.push_back(al, *make_kind_item_t(al, loc, nullptr, nullptr,
        kind_item_typeType::Colon));
    return v;
}

static inline Vec<kind_item_t> a2kind_list(Allocator &al,
    Location &loc, ast_t *value)
{
    kind_item_t r;
    r.loc = loc;
    r.m_id = nullptr;
    r.m_value = down_cast<expr_t>(value);
    r.m_type = kind_item_typeType::Value;
    Vec<kind_item_t> v;
    v.reserve(al, 1);
    v.push_back(al, r);
    return v;
}

#define KIND_ARG1(k, l) make_kind_item_t(p.m_a, l, nullptr, k, \
        kind_item_typeType::Value)
#define KIND_ARG1S(l) make_kind_item_t(p.m_a, l, nullptr, nullptr, \
        kind_item_typeType::Star)
#define KIND_ARG1C(l) make_kind_item_t(p.m_a, l, nullptr, nullptr, \
        kind_item_typeType::Colon)
#define KIND_ARG2(id, k, l) make_kind_item_t(p.m_a, l, name2char(id), k, \
        kind_item_typeType::Value)
#define KIND_ARG2S(id, l) make_kind_item_t(p.m_a, l, name2char(id), nullptr, \
        kind_item_typeType::Star)
#define KIND_ARG2C(id, l) make_kind_item_t(p.m_a, l, name2char(id), nullptr, \
        kind_item_typeType::Colon)

// The value of a type parameter in a type parameter list whose values were
// parsed as the arguments of a function reference: `4`, `n=4` or `:`.
static inline kind_item_t fnarg_to_kind_item(const FnArg &a,
        LCompilers::diag::Diagnostics &diag) {
    kind_item_t r;
    r.m_id = nullptr;
    r.m_value = nullptr;
    r.m_type = kind_item_typeType::Value;
    if (a.keyword) {
        r.loc = a.kw.loc;
        r.m_id = a.kw.m_arg;
        r.m_value = a.kw.m_value;
        return r;
    }
    const fnarg_t &x = a.arg;
    r.loc = x.loc;
    if (!x.m_start && x.m_end && !x.m_step && x.m_label == 0) {
        r.m_value = x.m_end;
        return r;
    }
    r.m_type = kind_item_typeType::Colon;
    // `:` is parsed with a step of 1 located at the `:` itself, which tells
    // it apart from `::1`.
    if (!(!x.m_start && !x.m_end && x.m_step && x.m_label == 0
            && x.m_step->base.loc.first == x.loc.first
            && x.m_step->base.loc.last == x.loc.last)) {
        diag.add(LCompilers::diag::Diagnostic(
            "a type parameter value must be an expression, `*` or `:`",
            LCompilers::diag::Level::Error, LCompilers::diag::Stage::Parser,
            {LCompilers::diag::Label("", {x.loc})}));
    }
    return r;
}

static inline Vec<kind_item_t> fnargs_to_kind_items(Allocator &al,
        const Vec<FnArg> &args, LCompilers::diag::Diagnostics &diag) {
    Vec<kind_item_t> v;
    v.reserve(al, args.size());
    for (auto &a : args) {
        v.push_back(al, fnarg_to_kind_item(a, diag));
    }
    return v;
}

#define SIMPLE_ATTR(x, l) make_SimpleAttribute_t( \
            p.m_a, l, simple_attributeType::Attr##x)
#define SIMPLE_ATTR_INVALID(l) make_SimpleAttribute_t( \
            p.m_a, l, (simple_attributeType)-1)
#define INTENT(x, l) make_AttrIntent_t( \
            p.m_a, l, attr_intentType::x)
#define BIND(x, l) make_AttrBind_t( \
            p.m_a, l, bind_opt(x))
#define EXTENDS(x, l) make_AttrExtends_t( \
            p.m_a, l, name2char(x))
#define DIMENSION(x, l) make_AttrDimension_t( \
            p.m_a, l, \
            x.p, x.size())
// F2028 R1619 rank-clause: `RANK ( rank-spec-list )`
#define ATTR_RANK(x, l) make_AttrRank_t( \
            p.m_a, l, \
            EXPRS(x), x.size())
#define DIMENSION0(l) make_AttrDimension_t( \
            p.m_a, l, \
            nullptr, 0)
#define CODIMENSION(dim, l) make_AttrCodimension_t( \
            p.m_a, l, \
            dim.p, dim.size())

decl_attribute_t** COMMON(Allocator &al, Location &loc,
            common_block_t* args, size_t n_args) {
    Vec<decl_attribute_t*> v;
    v.reserve(al, 1);
    ast_t* a = make_AttrCommon_t(al, loc, args, n_args);
    v.push_back(al, down_cast<decl_attribute_t>(a));
    return v.p;
}

ast_t* PASS1(Allocator &al, Location &loc, ast_t* id) {
    char* name;
    if(id == nullptr) {
        name = nullptr;
    } else {
        name = name2char(id);
    }
    return make_AttrPass_t(al, loc, name);
}
#define PASS(id, l) PASS1(p.m_a, l, id)

decl_attribute_t** EQUIVALENCE(Allocator &al, Location &loc,
            equi_t* args, size_t n_args) {
    Vec<decl_attribute_t*> v;
    v.reserve(al, 1);
    ast_t* a = make_AttrEquivalence_t(al, loc, args, n_args);
    v.push_back(al, down_cast<decl_attribute_t>(a));
    return v.p;
}

static inline equi_t* EQUIVALENCE1(Allocator &al, Location &loc,
        const Vec<ast_t*> set_list)
{
    equi_t *r = al.allocate<equi_t>(1);
    r->loc = loc;
    r->m_set_list = EXPRS(set_list);
    r->n_set_list = set_list.size();
    return r;
}

static inline LCompilers::LFortran::IntSuffix divide_int_by_2(
        const LCompilers::LFortran::IntSuffix &n) {
    LCompilers::LFortran::IntSuffix n2 = n;
    n2.int_n.n /= 2;
    return n2;
}

static inline ast_t* VAR_DECL_PRAGMA2(Allocator &al, Location &loc,
        const LCompilers::Str &text, trivia_t *trivia, LCompilers::diag::Diagnostics &diagnostics)
{
    std::string t = text.str();
    if (LCompilers::startswith(t, "!LF$")) {
        if (LCompilers::startswith(t, "!LF$ ")) {
            t = t.substr(5);
            return make_DeclarationPragma_t(al, loc,
                LCompilers::LFortran::AST::LFortranPragma, LCompilers::s2c(al, t),
                trivia);
        } else {
            diagnostics.add(LCompilers::diag::Diagnostic(
                "The LFortran pragma !LF$ must be followed by a space",
                LCompilers::diag::Level::Error, LCompilers::diag::Stage::Parser, {LCompilers::diag::Label("", {loc})}));
            return nullptr;
        }
    } else if (t.size() >= 5 && t[0] == '!' && t[4] == '$') {
        LCompilers::LFortran::CompilerDirectiveKind kind =
            LCompilers::LFortran::classify_directive_sentinel(
                (const unsigned char*)t.c_str(), false);
        if (kind != LCompilers::LFortran::CompilerDirectiveKind::None) {
            std::string body = t.substr(5);
            size_t pos = 0;
            while (pos < body.size() &&
                    (body[pos] == ' ' || body[pos] == '\t' || body[pos] == '\v' || body[pos] == '\r')) {
                pos++;
            }
            std::string trimmed = body.substr(pos);
            LCompilers::LFortran::AST::pragma_typeType ptype =
                LCompilers::LFortran::AST::DirPragma;
            if (kind == LCompilers::LFortran::CompilerDirectiveKind::GCC) {
                ptype = LCompilers::LFortran::AST::GCCPragma;
            } else if (kind == LCompilers::LFortran::CompilerDirectiveKind::Dir) {
                ptype = LCompilers::LFortran::AST::DirPragma;
            } else if (kind == LCompilers::LFortran::CompilerDirectiveKind::Dec) {
                if (LCompilers::LFortran::directive_starts_with_word_ci(trimmed, 0, "attributes")) {
                    ptype = LCompilers::LFortran::AST::GCCPragma;
                } else {
                    ptype = LCompilers::LFortran::AST::DirPragma;
                }
            }
            return make_DeclarationPragma_t(al, loc, ptype,
                LCompilers::s2c(al, trimmed), trivia);
        }
    }
    diagnostics.add(LCompilers::diag::Diagnostic(
        "Unsupported compiler directive (pragma)",
        LCompilers::diag::Level::Error, LCompilers::diag::Stage::Parser, {LCompilers::diag::Label("", {loc})}));
    return nullptr;
}

#define VAR_DECL_PRAGMA(text, trivia, l) \
        VAR_DECL_PRAGMA2(p.m_a, l, text, trivia_cast(trivia), p.diag)

#define VAR_DECL_EQUIVALENCE(args, trivia, l) make_Declaration_t(p.m_a, l, \
        nullptr, EQUIVALENCE(p.m_a, l, args.p, args.n), 1, \
        nullptr, 0, trivia_cast(trivia))
#define EQUIVALENCE_SET(set_list, l) EQUIVALENCE1(p.m_a, l, set_list)

#define DIV2(x) divide_int_by_2(x)

#define ATTR_TYPE(x, l) make_AttrType_t( \
            p.m_a, l, \
            decl_typeType::Type##x, \
            nullptr, 0, nullptr, \
            nullptr, None)

#define ATTR_TYPE_INT(x, n, l) make_AttrType_t( \
            p.m_a, l, \
            decl_typeType::Type##x, \
            a2kind_list(p.m_a, l, INTEGER(n, l)).p, 1, \
            nullptr, nullptr, None)

#define ATTR_TYPE_EXPR(x, e, l) make_AttrType_t( \
            p.m_a, l, \
            decl_typeType::Type##x, \
            a2kind_list(p.m_a, l, e).p, 1, \
            nullptr, nullptr, None)

#define ATTR_TYPE_KIND(x, kind, l) make_AttrType_t( \
            p.m_a, l, \
            decl_typeType::Type##x, \
            kind.p, kind.size(), \
            nullptr, nullptr, None)

#define ATTR_TYPE_NAME(x, name, l) make_AttrType_t( \
            p.m_a, l, \
            decl_typeType::Type##x, \
            nullptr, 0, nullptr, \
            name2char(name), None)

#define ATTR_TYPE_NAME_KIND(x, name, kind, l) make_AttrType_t( \
            p.m_a, l, \
            decl_typeType::Type##x, \
            kind.p, kind.size(), nullptr, \
            name2char(name), None)

#define ATTR_TYPE_STAR(x, sym, l) make_AttrType_t( \
            p.m_a, l, \
            decl_typeType::Type##x, \
            nullptr, 0, nullptr, \
            nullptr, sym)

#define ATTR_TYPE_ATTR(x, attr, l) make_AttrType_t( \
            p.m_a, l, \
            decl_typeType::Type##x, \
            nullptr, 0, \
            down_cast<decl_attribute_t>(attr), \
            nullptr, None)

#define ATTR_NAME(x, l) make_AttrName_t \
            (p.m_a, l, name2char(x))

// R1630 `keyword = instantiation-arg`
#define ATTR_KEYWORD(kw, arg, l) make_AttrKeyword_t \
            (p.m_a, l, name2char(kw), down_cast<decl_attribute_t>(arg))

// R1630 instantiation-arg: a plain name (type, procedure, named constant) is
// an AttrName, any other expression (deferred-constant value) is an AttrExpr.
static inline ast_t* instantiate_arg_expr(Allocator &al, ast_t *x,
        const Location &l) {
    expr_t *e = EXPR(x);
    if (is_a<Name_t>(*e) && down_cast<Name_t>(e)->n_member == 0) {
        return make_AttrName_t(al, l, down_cast<Name_t>(e)->m_id);
    }
    return make_AttrExpr_t(al, l, e);
}

#define ATTR_TYPE_LIST(x, attr_list, l) make_AttrTypeList_t( \
            p.m_a, l, \
            decl_typeType::Type##x, \
            VEC_CAST(attr_list, decl_attribute), \
            attr_list.n)

#define IMPORT0(x, trivia, l) make_Import_t( \
            p.m_a, l, \
            nullptr, 0, \
            import_modifierType::Import##x, \
            trivia_cast(trivia))
#define IMPORT1(args, x, trivia, l) make_Import_t( \
            p.m_a, l, \
            REDUCE_ARGS(p.m_a, args), args.size(), \
            import_modifierType::Import##x, \
            trivia_cast(trivia))

 #define VAR_DECL1a(vartype, xattr, varsym, trivia, l) \
        make_Declaration_t(p.m_a, l, \
        down_cast<decl_attribute_t>(vartype), \
        VEC_CAST(xattr, decl_attribute), xattr.n, \
        varsym.p, varsym.n, trivia_cast(trivia))

 #define VAR_DECL1b(vartype,  varsym, trivia, l) \
        make_Declaration_t(p.m_a, l, \
        down_cast<decl_attribute_t>(vartype), \
        nullptr, 0, \
        varsym.p, varsym.n, trivia_cast(trivia))

ast_t* fn_VAR_DECL1c(Allocator &al,
    ast_t *vartype, const Vec<var_sym_t> &varsym, ast_t *trivia,
            Location l, LCompilers::diag::Diagnostics &diagnostics) {
    for (size_t i=0; i<varsym.size(); i++) {
        if (varsym[i].m_sym == symbolType::Equal) {
            diagnostics.add(LCompilers::diag::Diagnostic(
                "Invalid syntax for variable initialization (try inserting '::' after the type)",
                LCompilers::diag::Level::Error, LCompilers::diag::Stage::Parser, {LCompilers::diag::Label("", {l})}));
        }
    }
    return make_Declaration_t(al, l,
        down_cast<decl_attribute_t>(vartype),
        nullptr, 0,
        varsym.p, varsym.n, trivia_cast(trivia));
}

#define VAR_DECL1c(vartype, varsym, trivia, l) \
    fn_VAR_DECL1c(p.m_a, vartype, varsym, trivia, l, p.diag)

// `CHARACTER*len, name-list` (F2023 R723: char-selector is `* char-length
// [,]`): the comma is permitted only after a `*` length selector and only
// when the declaration has no `::`.
ast_t* fn_VAR_DECL1d(Allocator &al,
    ast_t *vartype, const Vec<var_sym_t> &varsym, ast_t *trivia,
            Location l, LCompilers::diag::Diagnostics &diagnostics) {
    bool star_length = false;
    decl_attribute_t *attr = down_cast<decl_attribute_t>(vartype);
    if (is_a<AttrType_t>(*attr)) {
        AttrType_t *t = down_cast<AttrType_t>(attr);
        if (t->m_type == decl_typeType::TypeCharacter) {
            // `*(*)` is stored as a symbol; `*n` and `*(expr)` as a kind item
            // that, unlike `(n)`, starts where the type starts.
            star_length = t->m_sym == symbolType::DoubleAsterisk ||
                (t->n_kind == 1 && t->m_kind[0].m_id == nullptr &&
                 t->m_kind[0].loc.first == t->base.base.loc.first);
        }
    }
    if (!star_length) {
        diagnostics.add(LCompilers::diag::Diagnostic(
            "a comma after the type is only allowed after a character length selector `*len`; use `::` to separate attributes",
            LCompilers::diag::Level::Error, LCompilers::diag::Stage::Parser,
            {LCompilers::diag::Label("", {vartype->loc})}));
    }
    return fn_VAR_DECL1c(al, vartype, varsym, trivia, l, diagnostics);
}

decl_attribute_t** VAR_DECL2b(Allocator &al,
            ast_t *xattr0) {
    decl_attribute_t** a = al.allocate<decl_attribute_t*>(1);
    *a = down_cast<decl_attribute_t>(xattr0);
    return a;
}

decl_attribute_t** VAR_DECL_NAMELISTb(Allocator &al, Location &loc,
        namelist_group_t* groups, size_t n_groups) {
    Vec<decl_attribute_t*> v;
    v.reserve(al, 1);
    ast_t* a = make_AttrNamelist_t(al, loc, groups, n_groups);
    v.push_back(al, down_cast<decl_attribute_t>(a));
    return v.p;
}

decl_attribute_t** VAR_DECL_PARAMETERb(Allocator &al,
        Location &loc) {
    Vec<decl_attribute_t*> v;
    v.reserve(al, 1);
    ast_t* a = make_SimpleAttribute_t(al, loc,
            simple_attributeType::AttrParameter);
    v.push_back(al, down_cast<decl_attribute_t>(a));
    return v.p;
}

#define VAR_DECL2(xattr0, trivia, l) \
        make_Declaration_t(p.m_a, l, \
        nullptr, \
        VAR_DECL2b(p.m_a, xattr0), 1, \
        nullptr, 0, trivia_cast(trivia))

#define VAR_DECL3(xattr0, varsym, trivia, l) \
        make_Declaration_t(p.m_a, l, \
        nullptr, \
        VAR_DECL2b(p.m_a, xattr0), 1, \
        varsym.p, varsym.n, trivia_cast(trivia))

#define VAR_DECL_NAMELIST(groups, trivia, l) \
        make_Declaration_t(p.m_a, l, \
        nullptr, \
        VAR_DECL_NAMELISTb(p.m_a, l, groups.p, groups.n), 1, \
        nullptr, 0, \
        trivia_cast(trivia))

#define VAR_DECL_PARAMETER(varsym, trivia, l) \
        make_Declaration_t(p.m_a, l, \
        nullptr, \
        VAR_DECL_PARAMETERb(p.m_a, l), 1, \
        varsym.p, varsym.n, \
        trivia_cast(trivia))



static inline bool has_num_val(expr_t const * const expr, int64_t val) {
    if (expr && is_a<Num_t>(*expr)) {
	Num_t const *num = down_cast<Num_t>(expr);
	return (num->m_n == val);
    }
    return false;
}

/* Convert a var_sym_t to an expr_t*.  This is used to mimic the old way that common block
   objects were stored as an expr, and decoded in ast_common_visitor. */
static inline expr_t* dims2expr(Allocator &al, var_sym_t const &vs) {
    if (vs.n_dim == 0) {
	// There aren't any dimensions, just make a name
	return EXPR(make_Name_t(al, vs.loc, vs.m_name, nullptr, 0));
    } else {
	// Convert each dimension_t to fnarg_t
	fnarg_t* args = al.allocate<fnarg_t>(vs.n_dim);
	fnarg_t* ca = args;
	for (size_t i = 0; i < vs.n_dim; ++i) {
	    dimension_t const &d = vs.m_dim[i];
	    ca->loc = d.loc;
	    if (has_num_val(d.m_start, 1)) {
		ca->m_start = nullptr;
		ca->m_step = nullptr;
	    } else {
		ca->m_start = d.m_start;
		ca->m_step = EXPR(make_Num_t(al, vs.loc, 1, nullptr));
	    }
	    ca->m_end = d.m_end;
	    ca->m_label = 0;
	    ++ca;
	}
	return EXPR(make_FuncCallOrArray_t(al, vs.loc, vs.m_name,
					   nullptr, 0, /* member */
					   args, vs.n_dim,
					   nullptr, 0, /* keywords */
					   nullptr, 0, /* subargs */
					   nullptr, 0 /* temp_args */ ));
    }
}

#define VAR_DECL_COMMON(blks, trivia, l) \
    make_Declaration_t(p.m_a, l, \
		       nullptr, \
		       COMMON(p.m_a, l, blks.p, blks.n), 1, nullptr, 0, trivia_cast(trivia))

static inline namelist_group_t *make_namelist_group(Allocator &al,
        Location const &loc, char *name, Vec<var_sym_t> const &objects) {
    namelist_group_t *r = al.allocate<namelist_group_t>(1);
    r->loc = loc;
    r->m_name = name;
    r->m_objects = objects.p;
    r->n_objects = objects.n;
    return r;
}

#define NAMELIST_GROUP_1(out, name, object) \
    LIST_NEW(out); \
    Vec<LCompilers::LFortran::AST::var_sym_t> v; \
    LIST_NEW(v); PLIST_ADD(v, object); \
    PLIST_ADD(out, make_namelist_group(p.m_a, name->loc, name->m_name, v));

#define NAMELIST_GROUP_2(out, groups, object) \
    out = groups; \
    LCompilers::LFortran::AST::namelist_group_t last = out.back(); \
    Vec<LCompilers::LFortran::AST::var_sym_t> v; \
    v.from_pointer_n(last.m_objects, last.n_objects); \
    PLIST_ADD(v, object); \
    out.back().m_objects = v.data(); \
    out.back().n_objects = v.size();

#define NAMELIST_GROUP_3(out, groups, name, object) \
    out = groups; \
    Vec<LCompilers::LFortran::AST::var_sym_t> v; \
    LIST_NEW(v); PLIST_ADD(v, object); \
    PLIST_ADD(out, make_namelist_group(p.m_a, name->loc, name->m_name, v));

static inline common_block_t *make_common_block(Allocator &al, Location const &loc,
        ast_t const *name, Vec<var_sym_t> const & varsym) {
    common_block_t * r = al.allocate<common_block_t>(1);
    r->loc = loc;
    if (name)
	r->m_name = name2char(name);
    else
	r->m_name = nullptr;
    r->m_objects = varsym.p;
    r->n_objects = varsym.n;
    for (size_t i = 0; i < varsym.n; ++i) {
        r->m_objects[i].m_initializer = dims2expr(al, r->m_objects[i]);
    }
    return r;
}

static inline common_block_t *make_common_block2(Allocator &al, Location const &loc,
        char *name, Vec<var_sym_t> const & varsym) {
    common_block_t * r = al.allocate<common_block_t>(1);
    r->loc = loc;
	r->m_name = name;
    r->m_objects = varsym.p;
    r->n_objects = varsym.n;
    for (size_t i = 0; i < varsym.n; ++i) {
        r->m_objects[i].m_initializer = dims2expr(al, r->m_objects[i]);
    }
    return r;
}

#define COMMON_BLOCK(name, varsym, l) \
    make_common_block(p.m_a, l, name, varsym)

#define COMMON_BLOCK2(name, varsym, l) \
    make_common_block2(p.m_a, l, name, varsym)

#define COMMON_BLOCK_1(out, one, l) \
        LIST_NEW(out); \
        Vec<LCompilers::LFortran::AST::var_sym_t> v; \
        LIST_NEW(v); PLIST_ADD(v, one); \
        PLIST_ADD(out, COMMON_BLOCK(nullptr, v, l));

#define COMMON_BLOCK_2(out, one, two, l) \
        LIST_NEW(out); \
        Vec<LCompilers::LFortran::AST::var_sym_t> v; \
        LIST_NEW(v); PLIST_ADD(v, two); \
        PLIST_ADD(out, COMMON_BLOCK2(one->m_name, v, l));

#define COMMON_BLOCK_3(out, one, three, l) \
        out = one; \
        LCompilers::LFortran::AST::common_block_t last = out.back(); \
        Vec<LCompilers::LFortran::AST::var_sym_t> v; \
        v.from_pointer_n(last.m_objects, last.n_objects); \
        PLIST_ADD(v, three); \
        v.back().m_initializer = dims2expr(p.m_a, v.back()); \
        out.back().m_objects = v.data(); \
        out.back().n_objects = v.size();

#define COMMON_BLOCK_5(out, one, three, four, l) \
        out = one; \
        Vec<LCompilers::LFortran::AST::var_sym_t> v; \
        LIST_NEW(v); PLIST_ADD(v, four); \
        PLIST_ADD(out, COMMON_BLOCK2(three->m_name, v, l)); \

/* Add (name,varsym) to curr_list, then append other_list */
static inline void  merge_common_block_lists(Allocator &al,
            Location const &loc,
            Vec<common_block_t> &curr_list, ast_t const *name,
            Vec<var_sym_t> const & varsym,
            Vec<common_block_t> const &other_list) {
    curr_list.reserve(al, 1+other_list.size());
    curr_list.push_back(al, *make_common_block(al, loc, name, varsym));
    for(common_block_t const & o : other_list) {
        curr_list.push_back(al, o);
    }
}

#define COMMON_BLOCK_MERGE(curr_list, name, varsym, other_list, loc) \
    merge_common_block_lists(p.m_a, loc, curr_list, name, varsym, other_list)

ast_t* data_implied_do(Allocator &al, Location &loc,
        Vec<ast_t*> obj_list,
        ast_t* type,
        char* id,
        expr_t* start, expr_t* end, expr_t* incr) {
    decl_attribute_t* t;
    if(type == nullptr){
        t = nullptr;
    } else {
        t = down_cast<decl_attribute_t>(type);
    }
    return make_DataImpliedDo_t(al, loc, EXPRS(obj_list), obj_list.size(),
                                t, id, start, end, incr);
}

#define DATA_IMPLIED_DO1(obj_list, type, id, start, end, l) \
        data_implied_do(p.m_a, l, obj_list, type, \
        name2char(id), EXPR(start), EXPR(end), nullptr)
#define DATA_IMPLIED_DO2(obj_list, type, id, start, end, incr, l) \
        data_implied_do(p.m_a, l, obj_list, type, \
        name2char(id), EXPR(start), EXPR(end), EXPR(incr))

#define ENUM(attr, trivia, decl, l) make_Enum_t(p.m_a, l, \
        VEC_CAST(attr, decl_attribute), attr.n, \
        trivia_cast(trivia), \
        DECLS(decl), decl.size())

#define IMPLICIT_NONE(trivia, l) make_ImplicitNone_t(p.m_a, l, \
        nullptr, 0, trivia_cast(trivia))
#define IMPLICIT_NONE2(x, trivia, l) make_ImplicitNone_t(p.m_a, l, \
        VEC_CAST(x, implicit_none_spec), x.size(), \
        trivia_cast(trivia))
#define IMPLICIT_NONE_EXTERNAL(l) make_ImplicitNoneExternal_t(p.m_a, l, 0)
#define IMPLICIT_NONE_TYPE(l) make_ImplicitNoneType_t(p.m_a, l)


static inline char * id_if_Name_t(expr_t const * exprNode) {
  char *id = nullptr;
  if(exprNode->type == LCompilers::LFortran::AST::exprType::Name) {
    Name_t const * nameNode = down_cast<Name_t>(exprNode);
    id = const_cast<char*>(nameNode->m_id);
  }
  return id;
}

Vec<ast_t*> vec_kind_item2ast(Allocator &al, const Vec<kind_item_t> &kind_items, LCompilers::diag::Diagnostics &diagnostics) {
    Vec<ast_t*> ast_nodes;
    ast_nodes.reserve(al, kind_items.size());

    for (const auto &kind_item : kind_items) {
      /*  Each of these kind_items should be of the form:
	     : letter
	     | letter - letter
	  We need to convert each one into a LetterSpec, which we
	  return a list of.
      */
      expr_t const * exprNode = kind_item.m_value;
      Location const & loc = exprNode->base.loc;
      ast_t *ls_node = nullptr;
      char *end_name = id_if_Name_t(exprNode);
      if(end_name) {
	ls_node = make_LetterSpec_t(al, loc, nullptr, end_name);
      } else if (exprNode->type == LCompilers::LFortran::AST::exprType::BinOp) {
	BinOp_t const * binOpNode = down_cast<BinOp_t>(exprNode);
	if (binOpNode->m_op == LCompilers::LFortran::AST::operatorType::Sub) {
	  char *start_name = id_if_Name_t(binOpNode->m_left);
	  end_name = id_if_Name_t(binOpNode->m_right);
	  if (start_name && end_name) {
	    ls_node = make_LetterSpec_t(al, loc, start_name, end_name);
	  }
	}
      }
      if (ls_node) {
	ast_nodes.push_back(al, ls_node);
      } else {
        diagnostics.add(LCompilers::diag::Diagnostic(
            "Bad implicit letter specification",
            LCompilers::diag::Level::Error, LCompilers::diag::Stage::Parser, {LCompilers::diag::Label("", {loc})}));
      }
    }

    return ast_nodes;
}
#define IMPLICIT(specs, trivia, l) make_Implicit_t(p.m_a, l, \
	VEC_CAST(specs, implicit_spec), specs.size(), trivia_cast(trivia))
#define IMPLICIT_SPEC(t, specs, l) make_ImplicitSpec_t(p.m_a, l, \
        down_cast<decl_attribute_t>(t), \
        VEC_CAST(vec_kind_item2ast(p.m_a, specs, p.diag), letter_spec), specs.size())

static inline var_sym_t* VARSYM(Allocator &al, Location &l,
        char* name, dimension_t* dim, size_t n_dim,
        codimension_t* codim, size_t n_codim, expr_t* length, expr_t* init,
        LCompilers::LFortran::AST::symbolType sym, decl_attribute_t* x)
{
    var_sym_t *r = al.allocate<var_sym_t>(1);
    r->loc = l;
    r->m_name = name;
    r->m_dim = dim;
    r->n_dim = n_dim;
    r->m_codim = codim;
    r->n_codim = n_codim;
    r->m_length = length;
    r->m_initializer = init;
    r->m_sym = sym;
    r->m_spec = x;
    return r;
}

static inline ast_t* slash_init_to_expr(Allocator &al, Location &l, const Vec<ast_t*> &values) {
    if (values.size() == 1) {
        return values[0];
    } else {
        expr_t** exprs = al.allocate<expr_t*>(values.size());
        for (size_t i = 0; i < values.size(); i++) {
            exprs[i] = down_cast<expr_t>(values[i]);
        }
        return make_ArrayInitializer_t(al, l,
            nullptr, nullptr, exprs, values.size());
    }
}
#define SLASH_INIT_EXPR(values, l) slash_init_to_expr(p.m_a, l, values)

#define VAR_SYM_NAME(name, sym, loc) VARSYM(p.m_a, loc, \
        name2char(name), nullptr, 0, nullptr, 0, nullptr, nullptr, sym, nullptr)
#define VAR_SYM_EMPTY(loc) VARSYM(p.m_a, loc, \
        nullptr, nullptr, 0, nullptr, 0, nullptr, nullptr, None, nullptr)
#define VAR_SYM_DIM_EXPR(exp, sym, loc) VARSYM(p.m_a, loc, nullptr, \
        nullptr, 0, nullptr, 0, nullptr, down_cast<expr_t>(exp), sym, nullptr)
#define VAR_SYM_DIM_INIT(name, dim, n_dim, init, sym, loc) VARSYM(p.m_a, loc, \
        name2char(name), dim, n_dim, nullptr, 0, nullptr, \
        down_cast<expr_t>(init), sym, nullptr)
#define VAR_SYM_DIM_LEN(name, dim, n_dim, len, sym, loc) VARSYM(p.m_a, loc, \
        name2char(name), dim, n_dim, nullptr, 0, down_cast<expr_t>(len), \
        nullptr, sym, nullptr)
#define VAR_SYM_DIM_LEN_INIT(name, dim, n_dim, len, init, sym, loc) VARSYM(p.m_a, loc, \
        name2char(name), dim, n_dim, nullptr, 0, down_cast<expr_t>(len), \
        down_cast<expr_t>(init), sym, nullptr)
#define VAR_SYM_DIM(name, dim, n_dim, sym, loc) VARSYM(p.m_a, loc, \
        name2char(name), dim, n_dim, nullptr, 0, nullptr, nullptr, sym, nullptr)
#define VAR_SYM_CODIM(name, codim, n_codim, sym, loc) VARSYM(p.m_a, loc, \
        name2char(name), nullptr, 0, codim, n_codim, nullptr, nullptr, sym, nullptr)
#define VAR_SYM_DIM_CODIM(name, dim, n_dim, codim, n_codim, sym, loc) \
        VARSYM(p.m_a, loc, name2char(name), \
        dim, n_dim, codim, n_codim, nullptr, nullptr, sym, nullptr)
#define VAR_SYM_CODIM_INIT(name, codim, n_codim, init, sym, loc) VARSYM(p.m_a, loc, \
        name2char(name), nullptr, 0, codim, n_codim, nullptr, \
        down_cast<expr_t>(init), sym, nullptr)
#define VAR_SYM_DIM_CODIM_INIT(name, dim, n_dim, codim, n_codim, init, sym, loc) \
        VARSYM(p.m_a, loc, name2char(name), \
        dim, n_dim, codim, n_codim, nullptr, \
        down_cast<expr_t>(init), sym, nullptr)
#define VAR_SYM_SPEC(x, sym, loc) VARSYM(p.m_a, loc, \
        nullptr, nullptr, 0, nullptr, 0, nullptr, nullptr, sym, \
        down_cast<decl_attribute_t>(x))
#define DECL_ASSIGNMENT(l) make_AttrAssignment_t(p.m_a, l)
#define DECL_OP(op, l) make_AttrIntrinsicOperator_t(p.m_a, l, op)
#define DECL_DEFOP(optype, l) make_AttrDefinedOperator_t(p.m_a, l, \
        def_op_to_str(p.m_a, optype))

static inline expr_t** DIMS2EXPRS(Allocator &al, const Vec<FnArg> &d)
{
    if (d.size() == 0) {
        return nullptr;
    } else {
        expr_t **s = al.allocate<expr_t*>(d.size());
        for (size_t i=0; i < d.size(); i++) {
            // TODO: we need to change this to allow both array and fn arguments
            // Right now we assume everything is a function argument
            if (d[i].keyword) {
                if (d[i].kw.m_value) {
                    s[i] = d[i].kw.m_value;
                } else {
                    Location l;
                    s[i] = EXPR(make_Num_t(al, l, 1, nullptr));
                }
            } else {
                if (d[i].arg.m_end) {
                    s[i] = d[i].arg.m_end;
                } else {
                    Location l;
                    s[i] = EXPR(make_Num_t(al, l, 1, nullptr));
                }
            }
        }
        return s;
    }
}

static inline Vec<kind_item_t> empty()
{
    Vec<kind_item_t> r;
    r.from_pointer_n(nullptr, 0);
    return r;
}

static inline Vec<ast_t*> empty_vecast()
{
    Vec<ast_t*> r;
    r.from_pointer_n(nullptr, 0);
    return r;
}

static inline Vec<struct_member_t> empty5()
{
    Vec<struct_member_t> r;
    r.from_pointer_n(nullptr, 0);
    return r;
}
static inline Vec<FnArg> empty1()
{
    Vec<FnArg> r;
    r.from_pointer_n(nullptr, 0);
    return r;
}

static inline VarType* VARTYPE0_(Allocator &al,
        const LCompilers::Str &s, const Vec<kind_item_t> kind, Location &l)
{
    VarType *r = al.allocate<VarType>(1);
    r->loc = l;
    r->string = s;
    r->identifier = nullptr;
    r->kind = kind;
    return r;
}

static inline VarType* VARTYPE4_(Allocator &al,
        const LCompilers::Str &s, const ast_t *id, Location &l)
{
    VarType *r = al.allocate<VarType>(1);
    r->loc = l;
    r->string = s;
    char *derived_type_name = name2char(id);
    r->identifier = derived_type_name;
    Vec<kind_item_t> kind;
    kind.reserve(al, 1);
    r->kind = kind;
    return r;
}

#define VARTYPE0(s, l) VARTYPE0_(p.m_a, s, empty(), l)
#define VARTYPE3(s, k, l) VARTYPE0_(p.m_a, s, k, l)
#define VARTYPE4(s, k, l) VARTYPE4_(p.m_a, s, k, l)

static inline FnArg* DIM1(Allocator &al, Location &l,
    expr_t *a, expr_t *b, expr_t *c, int64_t label)
{
    FnArg *s = al.allocate<FnArg>();
    s->keyword = false;
    s->arg.loc = l;
    s->arg.m_start = a;
    s->arg.m_end = b;
    s->arg.m_step = c;
    s->arg.m_label = label;
    return s;
}

static inline FnArg* DIM1k(Allocator &al, Location &l,
        ast_t *id, expr_t */*a*/, expr_t *b)
{
    FnArg *s = al.allocate<FnArg>();
    s->keyword = true;
    s->kw.loc = l;
    s->kw.m_arg = name2char(id);
    s->kw.m_value = b;
    return s;
}

static inline CoarrayArg* CODIM1(Allocator &al, Location &l,
    expr_t *a, expr_t *b)
{
    CoarrayArg *s = al.allocate<CoarrayArg>();
    s->keyword = false;
    s->arg.loc = l;
    s->arg.m_start = a;
    s->arg.m_end = b;
    s->arg.m_star = codimension_typeType::CodimensionExpr;
    return s;
}

static inline CoarrayArg* CODIM1star(Allocator &al, Location &l)
{
    CoarrayArg *s = al.allocate<CoarrayArg>();
    s->keyword = false;
    s->arg.loc = l;
    s->arg.m_start = nullptr;
    s->arg.m_end = nullptr;
    s->arg.m_star = codimension_typeType::CodimensionStar;
    return s;
}

static inline CoarrayArg* CODIM1astar(Allocator &al, Location &l, expr_t *a)
{
    CoarrayArg *s = al.allocate<CoarrayArg>();
    s->keyword = false;
    s->arg.loc = l;
    s->arg.m_start = a;
    s->arg.m_end = nullptr;
    s->arg.m_star = codimension_typeType::CodimensionStar;
    return s;
}

static inline CoarrayArg* CODIM1k(Allocator &al, Location &l,
        ast_t *id, expr_t */*a*/, expr_t *b)
{
    CoarrayArg *s = al.allocate<CoarrayArg>();
    s->keyword = true;
    s->kw.loc = l;
    s->kw.m_arg = name2char(id);
    s->kw.m_value = b;
    return s;
}

static inline dimension_t* DIM1d(Allocator &al, Location &l, expr_t *a, expr_t *b)
{
    dimension_t *s = al.allocate<dimension_t>();
    s->loc = l;
    s->m_start = a;
    s->m_end = b;
    s->m_end_star = dimension_typeType::DimensionExpr;
    return s;
}

static inline dimension_t* DIM1d_type(Allocator &al, Location &l,
        expr_t *a, dimension_typeType type) {
    dimension_t *s = al.allocate<dimension_t>();
    s->loc = l;
    s->m_start = a;
    s->m_end = nullptr;
    s->m_end_star = type;
    return s;
}

static inline codimension_t* CODIM1d(Allocator &al, Location &l, expr_t *a, expr_t *b)
{
    codimension_t *s = al.allocate<codimension_t>();
    s->loc = l;
    s->m_start = a;
    s->m_end = b;
    s->m_end_star = codimension_typeType::CodimensionExpr;
    return s;
}

static inline codimension_t* CODIM1d_star(Allocator &al, Location &l, expr_t *a)
{
    codimension_t *s = al.allocate<codimension_t>();
    s->loc = l;
    s->m_start = a;
    s->m_end = nullptr;
    s->m_end_star = codimension_typeType::CodimensionStar;
    return s;
}


static inline arg_t* ARGS(Allocator &al, const Vec<ast_t*> args)
{
    arg_t *a = al.allocate<arg_t>(args.size());
    for (size_t i=0; i < args.size(); i++) {
        if (args.p[i]) {
            a[i].loc = args.p[i]->loc;
            a[i].m_arg = name2char(args.p[i]);
        } else {
            a[i].loc = Location();
            a[i].m_arg = nullptr;
        }
    }
    return a;
}

static inline char** REDUCE_ARGS(Allocator &al, const Vec<ast_t*> args)
{
    char **a = al.allocate<char*>(args.size());
    for (size_t i=0; i < args.size(); i++) {
        a[i] = name2char(args.p[i]);
    }
    return a;
}


static inline reduce_opType convert_id_to_reduce_type(
        const Location &loc, const ast_t *id, LCompilers::diag::Diagnostics &diagnostics)
{
        std::string s_id = down_cast2<Name_t>(id)->m_id;
        std::string s_lower = LCompilers::to_lower(s_id);
        if (s_lower == "min" ) {
        return reduce_opType::ReduceMIN;
        } else if (s_lower == "max") {
        return reduce_opType::ReduceMAX;
        } else if (s_lower == "iand") {
        return reduce_opType::ReduceIAND;
        } else if (s_lower == "ior") {
        return reduce_opType::ReduceIOR;
        } else if (s_lower == "ieor") {
        return reduce_opType::ReduceIEOR;
    } else {
        diagnostics.add(LCompilers::diag::Diagnostic(
            "Unsupported operation in reduction",
            LCompilers::diag::Level::Error, LCompilers::diag::Stage::Parser, {LCompilers::diag::Label("", {loc})}));
        throw LCompilers::LFortran::parser_local::ParserAbort();
    }
}

#define TYPE ast_t*

// Assign last_* location to `a` from `b`
#define LLOC(a, b) a.last = b.last;

#define ADD(x, y, l) make_BinOp_t(p.m_a, l, EXPR(x), operatorType::Add, EXPR(y))
#define SUB(x, y, l) make_BinOp_t(p.m_a, l, EXPR(x), operatorType::Sub, EXPR(y))
#define MUL(x, y, l) make_BinOp_t(p.m_a, l, EXPR(x), operatorType::Mul, EXPR(y))
#define DIV(x, y, l) make_BinOp_t(p.m_a, l, EXPR(x), operatorType::Div, EXPR(y))
#define POW(x, y, l) make_BinOp_t(p.m_a, l, EXPR(x), operatorType::Pow, EXPR(y))
#define UNARY_MINUS(x, l) make_UnaryOp_t(p.m_a, l, unaryopType::USub, EXPR(x))
#define UNARY_PLUS(x, l) make_UnaryOp_t(p.m_a, l, unaryopType::UAdd, EXPR(x))
#define TRUE(x, l) make_Logical_t(p.m_a, l, true, str2str_null(p.m_a, x))
#define FALSE(x, l) make_Logical_t(p.m_a, l, false, str2str_null(p.m_a, x))

// Parentheses are kept around a name, an array element or section and a
// function reference (the parser cannot tell the last ones apart): around a
// designator, `(x)` is an expression, not a variable (F2018 R1001, 9.1), so
// semantics needs to know about them, e.g. for an ASSOCIATE selector. Around
// any other expression they only group and are dropped.
ast_t* parenthesis(Allocator &al, Location &loc, expr_t *op) {
    switch (op->type) {
        case LCompilers::LFortran::AST::exprType::Name:
        case LCompilers::LFortran::AST::exprType::FuncCallOrArray:
        case LCompilers::LFortran::AST::exprType::CoarrayRef: {
            return make_Parenthesis_t(al, loc, op); }
        default : { return (ast_t*)op; }
    }
}

#define PAREN(x, l) parenthesis(p.m_a, l, EXPR(x))

// Fortran 2023 conditional expression (R1002): ( test ? body : orelse )
#define COND_EXPR(c, a, b, l) make_ConditionalExpr_t(p.m_a, l, EXPR(c), EXPR(a), EXPR(b))

// `.NIL.` (R1527), a consequent that means the dummy argument is not present
#define NIL(l) make_Nil_t(p.m_a, l)

#define STRCONCAT(x, y, l) make_StrOp_t(p.m_a, l, EXPR(x), stroperatorType::Concat, EXPR(y))

#define EQ(x, y, l)  make_Compare_t(p.m_a, l, EXPR(x), cmpopType::Eq, EXPR(y))
#define NE(x, y, l)  make_Compare_t(p.m_a, l, EXPR(x), cmpopType::NotEq, EXPR(y))
#define LT(x, y, l)  make_Compare_t(p.m_a, l, EXPR(x), cmpopType::Lt, EXPR(y))
#define LE(x, y, l)  make_Compare_t(p.m_a, l, EXPR(x), cmpopType::LtE, EXPR(y))
#define GT(x, y, l)  make_Compare_t(p.m_a, l, EXPR(x), cmpopType::Gt, EXPR(y))
#define GE(x, y, l)  make_Compare_t(p.m_a, l, EXPR(x), cmpopType::GtE, EXPR(y))

#define NOT(x, l) make_UnaryOp_t(p.m_a, l, unaryopType::Not, EXPR(x))
#define AND(x, y, l) make_BoolOp_t(p.m_a, l, EXPR(x), boolopType::And, EXPR(y))
#define OR(x, y, l)  make_BoolOp_t(p.m_a, l, EXPR(x), boolopType::Or,  EXPR(y))
#define XOR(x, y, l) make_BoolOp_t(p.m_a, l, EXPR(x), boolopType::Xor, EXPR(y))
#define EQV(x, y, l) make_BoolOp_t(p.m_a, l, EXPR(x), boolopType::Eqv, EXPR(y))
#define NEQV(x, y, l) make_BoolOp_t(p.m_a, l, EXPR(x), boolopType::NEqv, EXPR(y))
#define DEFOP(x, op, y, l) make_DefBinOp_t(p.m_a, l, EXPR(x), \
        def_op_to_str(p.m_a, op), EXPR(y))
#define UNARY_DEFOP(op, y, l) make_DefUnaryOp_t(p.m_a, l, \
        def_op_to_str(p.m_a, op), EXPR(y))

#define ARRAY_IN1(a, l) make_ArrayInitializer_t(p.m_a, l, \
        nullptr, nullptr, EXPRS(a), a.size())
#define ARRAY_IN2(vartype, a, l) make_ArrayInitializer_t(p.m_a, l, \
        down_cast<decl_attribute_t>(vartype), nullptr, EXPRS(a), a.size())
#define ARRAY_IN3(classtype, a, l) make_ArrayInitializer_t(p.m_a, l, \
        nullptr, name2char(classtype), EXPRS(a), a.size())
// `[t(4) :: a, b]`: the type name is `classtype` and the derived-type-spec
// with its type parameter values is `vartype`. The invalid `[type(t(4)) :: a]`
// (ARRAY_IN2) has the same `vartype`, but no `classtype`.
#define ARRAY_IN4(classtype, vartype, a, l) make_ArrayInitializer_t(p.m_a, l, \
        down_cast<decl_attribute_t>(vartype), name2char(classtype), \
        EXPRS(a), a.size())

ast_t* implied_do_loop(Allocator &al, Location &loc,
        Vec<ast_t*> &ex_list,
        ast_t* i,
        ast_t* low,
        ast_t* high,
        ast_t* incr, bool infer = false) {
    if (infer) {
        return make_InferImpliedDoLoop_t(al, loc, EXPRS(ex_list),
            ex_list.size(), name2char(i), EXPR(low), EXPR(high), EXPR_OPT(incr));
    }
    return make_ImpliedDoLoop_t(al, loc,
            EXPRS(ex_list), ex_list.size(),
            name2char(i),
            EXPR(low),
            EXPR(high),
            EXPR_OPT(incr));
}

ast_t* implied_do1(Allocator &al, Location &loc,
        ast_t* ex,
        ast_t* i,
        ast_t* low,
        ast_t* high,
        ast_t* incr, bool infer = false) {
    Vec<ast_t*> v;
    v.reserve(al, 1);
    v.push_back(al, ex);
    return implied_do_loop(al, loc, v, i, low, high, incr, infer);
}

ast_t* implied_do2(Allocator &al, Location &loc,
        ast_t* ex1,
        ast_t* ex2,
        ast_t* i,
        ast_t* low,
        ast_t* high,
        ast_t* incr, bool infer = false) {
    Vec<ast_t*> v;
    v.reserve(al, 2);
    v.push_back(al, ex1);
    v.push_back(al, ex2);
    return implied_do_loop(al, loc, v, i, low, high, incr, infer);
}

ast_t* implied_do3(Allocator &al, Location &loc,
        ast_t* ex1,
        ast_t* ex2,
        Vec<ast_t*> ex_list,
        ast_t* i,
        ast_t* low,
        ast_t* high,
        ast_t* incr, bool infer = false) {
    Vec<ast_t*> v;
    v.reserve(al, 2+ex_list.size());
    v.push_back(al, ex1);
    v.push_back(al, ex2);
    for (size_t i=0; i<ex_list.size(); i++) {
        v.push_back(al, ex_list[i]);
    }
    return implied_do_loop(al, loc, v, i, low, high, incr, infer);
}

#define IMPLIED_DO_LOOP1(ex, i, low, high, l) \
    implied_do1(p.m_a, l, ex, i, low, high, nullptr)
#define IMPLIED_DO_LOOP2(ex1, ex2, i, low, high, l) \
    implied_do2(p.m_a, l, ex1, ex2, i, low, high, nullptr)
#define IMPLIED_DO_LOOP3(ex1, ex2, ex_list, i, low, high, l) \
    implied_do3(p.m_a, l, ex1, ex2, ex_list, i, low, high, nullptr)
// with incr
#define IMPLIED_DO_LOOP4(ex, i, low, high, incr, l) \
    implied_do1(p.m_a, l, ex, i, low, high, incr)
#define IMPLIED_DO_LOOP5(ex1, ex2, i, low, high, incr, l) \
    implied_do2(p.m_a, l, ex1, ex2, i, low, high, incr)
#define IMPLIED_DO_LOOP6(ex1, ex2, ex_list, i, low, high, incr, l) \
    implied_do3(p.m_a, l, ex1, ex2, ex_list, i, low, high, incr)

char *str2str_null(Allocator &al, const LCompilers::Str &s) {
    if (s.p == nullptr) {
        LCOMPILERS_ASSERT(s.n == 0)
        return nullptr;
    } else {
        LCOMPILERS_ASSERT(s.n > 0)
        return s.c_str(al);
    }
}

char *strptr2str_null(Allocator &al, const LCompilers::Str *s) {
    if (s == nullptr) {
        return nullptr;
    } else {
        return str2str_null(al, *s);
    }
}

static inline ast_t* make_hollerith(Allocator &al, const Location &l,
        const LCompilers::Str &token) {
    return make_Hollerith_t(al, l,
        LCompilers::s2c(al, LCompilers::LFortran::hollerith_text(token.str())));
}

#define SYMBOL(x, l) make_Name_t(p.m_a, l, x.c_str(p.m_a), nullptr, 0)
// `x.int_n` is of type BigInt but we store the int64_t directly in AST
#define INTEGER(x, l) make_Num_t(p.m_a, l, x.int_n.n, str2str_null(p.m_a, x.int_kind))
#define INT1(l) make_Num_t(p.m_a, l, 1, nullptr)
#define INTEGER3(x) (x.int_n.as_smallint())
#define REAL(x, l) make_Real_t(p.m_a, l, x.c_str(p.m_a))
#define COMPLEX(x, y, l) make_Complex_t(p.m_a, l, EXPR(x), EXPR(y))
#define STRING(x, l) make_String_t(p.m_a, l, x.str_s.c_str(p.m_a), strptr2str_null(p.m_a, x.str_kind))
#define BOZ(x, l) make_BOZ_t(p.m_a, l, x.c_str(p.m_a))
#define ASSIGN(label, variable, l) make_Assign_t(p.m_a, l, 0, label, name2char(variable), nullptr)
#define ASSIGNMENT(x, y, l) make_Assignment_t(p.m_a, l, 0, EXPR(x), EXPR(y), nullptr)
#define INFER_ASSIGNMENT(x, y, l) make_InferAssignment_t(p.m_a, l, 0, EXPR(x), EXPR(y), nullptr)
#define ASSOCIATE(x, y, l) make_Associate_t(p.m_a, l, 0, EXPR(x), EXPR(y), nullptr)
#define GOTO(x, l) make_GoTo_t(p.m_a, l, 0, nullptr, \
        EXPR(INTEGER(x, l)), nullptr, 0, nullptr)
#define GOTO1(labels, e, l) make_GoTo_t(p.m_a, l, 0, nullptr, \
        EXPR(e), EXPRS(labels), labels.size(), nullptr)
#define GOTO2(id, l) make_GoTo_t(p.m_a, l, 0, name2char(id), \
        nullptr, nullptr, 0, nullptr)
#define GOTO3(id, labels, l) make_GoTo_t(p.m_a, l, 0, name2char(id), \
        nullptr, EXPRS(labels), labels.size(), nullptr)


// Reserves room for exactly `n` items; an empty list allocates nothing
template <typename T>
static inline void reserve_exact(Allocator &al, Vec<T> &v, size_t n) {
    if (n == 0) {
        v.from_pointer_n(nullptr, 0);
    } else {
        v.reserve(al, n);
    }
}

static inline size_t count_keywords(const Vec<FnArg> &args) {
    size_t n = 0;
    for (auto &item : args) {
        if (item.keyword) n++;
    }
    return n;
}

ast_t* SUBROUTINE_CALL0(Allocator &al, struct_member_t* mem, size_t n,
        const ast_t *id, const Vec<FnArg> &args,
        const Vec<ast_t*> &temp_args, Location &l) {
    size_t n_kw = count_keywords(args);
    Vec<fnarg_t> v;
    reserve_exact(al, v, args.size() - n_kw);
    Vec<keyword_t> v2;
    reserve_exact(al, v2, n_kw);
    for (auto &item : args) {
        if (item.keyword) {
            v2.push_back(al, item.kw);
        } else {
            v.push_back(al, item.arg);
        }
    }
    Vec<decl_attribute_t*> v3;
    reserve_exact(al, v3, temp_args.size());
    for (size_t i=0; i<temp_args.size(); i++) {
        v3.push_back(al, down_cast<decl_attribute_t>(temp_args[i]));
    }
    return make_SubroutineCall_t(al, l, 0,
        /*char* a_func*/ name2char(id),
        /*struct_member_t* a_member*/ mem, /*size_t n_member*/ n,
        /*expr_t** a_args*/ v.p, /*size_t n_args*/ v.size(),
        /*keyword_t* a_keywords*/ v2.p, /*size_t n_keywords*/ v2.size(),
        /*temp_args*/ v3.p, /*n_temp_args*/ v3.size(), nullptr);
}
#define SUBROUTINE_CALL(name, args, l) SUBROUTINE_CALL0(p.m_a, \
        nullptr, 0, name, args, empty_vecast(), l)
#define SUBROUTINE_CALL1(mem, name, args, l) SUBROUTINE_CALL0(p.m_a, \
        mem.p, mem.n, name, args, empty_vecast(), l)
#define SUBROUTINE_CALL2(name, l) make_SubroutineCall_t(p.m_a, l, 0, \
        name2char(name), nullptr, 0, nullptr, 0, nullptr, 0, nullptr, 0, nullptr)
#define SUBROUTINE_CALL3(mem, name, l) make_SubroutineCall_t(p.m_a, l, 0, \
        name2char(name), mem.p, mem.n, nullptr, 0, nullptr, 0, nullptr, 0, nullptr)
#define SUBROUTINE_CALL4(name, temp_args, args, l) SUBROUTINE_CALL0(p.m_a, \
        nullptr, 0, name, args, temp_args, l)

ast_t* DEALLOCATE_STMT1(Allocator &al,
        const Vec<FnArg> &args, Location &l) {
    Vec<fnarg_t> v;
    v.reserve(al, args.size());
    Vec<keyword_t> v2;
    v2.reserve(al, args.size());
    for (auto &item : args) {
        if (item.keyword) {
            v2.push_back(al, item.kw);
        } else {
            v.push_back(al, item.arg);
        }
    }
    return make_Deallocate_t(al, l, 0,
        /*expr_t** a_args*/ v.p, /*size_t n_args*/ v.size(),
        /*keyword_t* a_keywords*/ v2.p, /*size_t n_keywords*/ v2.size(), nullptr);
}
ast_t* ALLOCATE_STMT0(Allocator &al,
        const Vec<FnArg> &args, Location &l) {
    Vec<fnarg_t> v;
    v.reserve(al, args.size());
    Vec<keyword_t> v2;
    v2.reserve(al, args.size());
    for (auto &item : args) {
        if (item.keyword) {
            v2.push_back(al, item.kw);
        } else {
            v.push_back(al, item.arg);
        }
    }
    return make_Allocate_t(al, l, 0,
        /*expr_t** a_args*/ v.p, /*size_t n_args*/ v.size(),
        /*keyword_t* a_keywords*/ v2.p, /*size_t n_keywords*/ v2.size(), nullptr);
}
#define ALLOCATE_STMT(args, l) ALLOCATE_STMT0(p.m_a, args, l)
// `allocate(t(*) :: a, b)`: as in `allocate(t(4) :: a, b)`, the type-spec
// is the `start` of the first allocation, whose object is its `step`. Without
// a first allocation object, as in `allocate(t(*) :: stat=i)`, the type-spec
// is the `start` of an allocation with no object, which the semantics
// reports.
ast_t* ALLOCATE_STMT_TYPE_SPEC0(Allocator &al, ast_t *type_spec,
        const Vec<FnArg> &args, Location &l) {
    ast_t* allocate = ALLOCATE_STMT0(al, args, l);
    Allocate_t* a = down_cast2<Allocate_t>(allocate);
    expr_t* spec = down_cast<expr_t>(make_TypeSpec_t(al, type_spec->loc,
        down_cast<decl_attribute_t>(type_spec)));
    if (a->n_args > 0 && !a->m_args[0].m_start && a->m_args[0].m_end
            && !a->m_args[0].m_step && a->m_args[0].m_label == 0) {
        a->m_args[0].m_start = spec;
        a->m_args[0].m_step = a->m_args[0].m_end;
        a->m_args[0].m_end = nullptr;
    } else {
        Vec<fnarg_t> v;
        v.reserve(al, a->n_args + 1);
        fnarg_t arg;
        arg.loc = type_spec->loc;
        arg.m_start = spec;
        arg.m_end = nullptr;
        arg.m_step = nullptr;
        arg.m_label = 0;
        v.push_back(al, arg);
        for (size_t i = 0; i < a->n_args; i++) {
            v.push_back(al, a->m_args[i]);
        }
        a->m_args = v.p;
        a->n_args = v.size();
    }
    return allocate;
}
#define ALLOCATE_STMT_TYPE_SPEC(type_spec, args, l) \
        ALLOCATE_STMT_TYPE_SPEC0(p.m_a, type_spec, args, l)
#define DEALLOCATE_STMT(args, l) DEALLOCATE_STMT1(p.m_a, args, l)

char* def_op_to_str(Allocator &al, const LCompilers::Str &s) {
    LCOMPILERS_ASSERT(s.p[0] == '.');
    LCOMPILERS_ASSERT(s.p[s.size()-1] == '.');
    std::string s0 = s.str();
    s0 = s0.substr(1, s.size()-2);
    LCompilers::Str s2;
    s2.from_str_view(s0);
    return s2.c_str(al);
}

ast_t* PRINT1(Allocator &al, Location &l,
        ast_t* fmt,
        expr_t** m_args, size_t n_args) {
    expr_t* x;
    if(fmt == nullptr) {
        x = nullptr;
    } else {
        x = down_cast<expr_t>(fmt);
    }
    return make_Print_t(al, l, 0, x, m_args, n_args, nullptr);
}

#define PRINT0(fmt, l) PRINT1(p.m_a, l, fmt, nullptr, 0)
#define PRINT(fmt, args, l) PRINT1(p.m_a, l, fmt, \
        EXPRS(args), args.size())

ast_t* WRITE1(Allocator &al,
        const Vec<ArgStarKw> &args0,
        const Vec<ast_t*> &args,
        Location &l) {
    Vec<argstar_t> v;
    v.reserve(al, args0.size());
    Vec<kw_argstar_t> v2;
    v2.reserve(al, args0.size());
    for (auto &item : args0) {
        if (item.keyword) {
            v2.push_back(al, item.kw);
        } else {
            v.push_back(al, item.arg);
        }
    }
    return make_Write_t(al, l, 0,
        v.p, v.size(),
        v2.p, v2.size(),
        EXPRS(args), args.size(), nullptr);
}

ast_t* READ1(Allocator &al,
        const Vec<ArgStarKw> &args0,
        const Vec<ast_t*> &args,
        Location &l) {
    Vec<argstar_t> v;
    v.reserve(al, args0.size());
    Vec<kw_argstar_t> v2;
    v2.reserve(al, args0.size());
    for (auto &item : args0) {
        if (item.keyword) {
            v2.push_back(al, item.kw);
        } else {
            v.push_back(al, item.arg);
        }
    }
    return make_Read_t(al, l, 0, nullptr,
        v.p, v.size(),
        v2.p, v2.size(),
        EXPRS(args), args.size(), nullptr);
}

void extract_args1(Allocator &al, LCompilers::diag::Diagnostics &diagnostics,
        Vec<expr_t*> &v,
        Vec<keyword_t> &v2,
        const Vec<ArgStarKw> &args0, const Location &loc) {
    v.reserve(al, args0.size());
    v2.reserve(al, args0.size());
    for (auto &item : args0) {
        // The list is shared with READ and WRITE, where `*` is a unit or format
        if ((item.keyword ? item.kw.m_value : item.arg.m_value) == nullptr) {
            diagnostics.add(LCompilers::diag::Diagnostic(
                "`*` is not allowed as an argument of this statement",
                LCompilers::diag::Level::Error, LCompilers::diag::Stage::Parser,
                {LCompilers::diag::Label("", {loc})}));
            throw LCompilers::LFortran::parser_local::ParserAbort();
        }
        if (item.keyword) {
            keyword_t kw;
            kw.loc = item.kw.loc;
            kw.m_value = item.kw.m_value;
            kw.m_arg = item.kw.m_arg;
            v2.push_back(al, kw);
        } else {
            v.push_back(al, item.arg.m_value);
        }
    }
}

template <typename ASTConstructor>
ast_t* builtin1(Allocator &al, LCompilers::diag::Diagnostics &diagnostics,
        const Vec<ArgStarKw> &args0,
        Location &l, ASTConstructor cons) {
    Vec<expr_t*> v;
    Vec<keyword_t> v2;
    extract_args1(al, diagnostics, v, v2, args0, l);
    return cons(al, l, 0,
        v.p, v.size(),
        v2.p, v2.size(), nullptr);
}

template <typename ASTConstructor>
ast_t* builtin2(Allocator &al, LCompilers::diag::Diagnostics &diagnostics,
        const Vec<ArgStarKw> &args0,
        const Vec<ast_t*> &ex_list,
        Location &l, ASTConstructor cons) {
    Vec<expr_t*> v;
    Vec<keyword_t> v2;
    extract_args1(al, diagnostics, v, v2, args0, l);
    return cons(al, l, 0,
        v.p, v.size(),
        v2.p, v2.size(), EXPRS(ex_list), ex_list.size(), nullptr);
}

template <typename ASTConstructor>
ast_t* builtin3(Allocator &al, LCompilers::diag::Diagnostics &diagnostics,
        const Vec<ArgStarKw> &args0,
        Location &l, ASTConstructor cons) {
    Vec<expr_t*> v;
    Vec<keyword_t> v2;
    extract_args1(al, diagnostics, v, v2, args0, l);
    return cons(al, l,
        v.p, v.size(),
        v2.p, v2.size());
}

#define WRITE_ARG1(out, arg0) \
        out = p.m_a.make_new<ArgStarKw>(); \
        out->keyword = false; \
        if (arg0 == nullptr) { \
            out->arg.m_value = nullptr; \
        } else { \
            out->arg.m_value = down_cast< \
                    expr_t>(arg0); \
        }

#define WRITE_ARG2(out, id0, arg0) \
        out = p.m_a.make_new<ArgStarKw>(); \
        out->keyword = true; \
        out->kw.m_arg = name2char(id0); \
        if (arg0 == nullptr) { \
            out->kw.m_value = nullptr; \
        } else { \
            out->kw.m_value = down_cast<expr_t>(arg0); \
        }


#define WRITE0(args0, l) WRITE1(p.m_a, args0, empty_vecast(), l)
#define WRITE(args0, args, l) WRITE1(p.m_a, args0, args, l)

#define READ0(args0, l) READ1(p.m_a, args0, empty_vecast(), l)
#define READ(args0, args, l) READ1(p.m_a, args0, args, l)
#define READ2(arg, args, l) make_Read_t(p.m_a, l, 0, \
        EXPR(arg), nullptr, 0, nullptr, 0, EXPRS(args), args.size(), nullptr)
#define READ3(args, l) make_Read_t(p.m_a, l, 0, \
        nullptr, nullptr, 0, nullptr, 0, EXPRS(args), args.size(), nullptr)
#define READ4(arg, l) make_Read_t(p.m_a, l, 0, \
        EXPR(arg), nullptr, 0, nullptr, 0, nullptr, 0, nullptr)
#define READ6(l) make_Read_t(p.m_a, l, 0, \
        nullptr, nullptr, 0, nullptr, 0, nullptr, 0, nullptr)

#define OPEN(args0, l) builtin1(p.m_a, p.diag, args0, l, make_Open_t)
#define CLOSE(args0, l) builtin1(p.m_a, p.diag, args0, l, make_Close_t)
#define REWIND(args0, l) builtin1(p.m_a, p.diag, args0, l, make_Rewind_t)
#define NULLIFY(args0, l) builtin1(p.m_a, p.diag, args0, l, make_Nullify_t)
#define BACKSPACE(args0, l) builtin1(p.m_a, p.diag, args0, l, make_Backspace_t)
#define FLUSH(args0, l) builtin1(p.m_a, p.diag, args0, l, make_Flush_t)
#define WAIT(args0, l) builtin1(p.m_a, p.diag, args0, l, make_Wait_t)
#define ENDFILE(args0, l) builtin1(p.m_a, p.diag, args0, l, make_Endfile_t)

#define INCLUDE(arg, l) make_Include_t(p.m_a, l, 0, arg.str_s.c_str(p.m_a), nullptr)
#define INQUIRE0(args0, l) builtin2(p.m_a, p.diag, args0, empty_vecast(), l, \
            make_Inquire_t)
#define INQUIRE(args0, args, l) builtin2(p.m_a, p.diag, args0, args, l, make_Inquire_t)
#define REWIND2(arg, l) make_Rewind_t(p.m_a, l, 0, \
        EXPRS(A2LIST(p.m_a, arg)), 1, nullptr, 0, nullptr)
#define BACKSPACE2(arg, l) make_Backspace_t(p.m_a, l, 0, \
        EXPRS(A2LIST(p.m_a, arg)), 1, nullptr, 0, nullptr)
#define FLUSH2(arg, l) make_Flush_t(p.m_a, l, 0, \
        EXPRS(A2LIST(p.m_a, arg)), 1, nullptr, 0, nullptr)
#define ENDFILE2(arg, l) make_Endfile_t(p.m_a, l, 0, \
        EXPRS(A2LIST(p.m_a, arg)), 1, nullptr, 0, nullptr)
#define BIND2(args0, l) builtin3(p.m_a, p.diag, args0, l, make_Bind_t)


void CONVERT_FNARRAYARG_FNARG(Allocator &al,
        struct_member_t &s,
        const Vec<FnArg> &args)
{
    Vec<fnarg_t> v;
    v.reserve(al, args.size());
    for (auto &item : args) {
        LCOMPILERS_ASSERT(!item.keyword);
        v.push_back(al, item.arg);
    }
    s.m_args = v.p;
    s.n_args = v.size();
}

void CONVERT_COARRAYARG_COARG(Allocator &al,
        struct_member_t &s,
        const Vec<CoarrayArg> &coargs)
{
    Vec<coarrayarg_t> coarr;
    coarr.reserve(al, coargs.size());
    Vec<keyword_t> coarrkw;
    coarrkw.reserve(al, coargs.size());
    for (auto &item : coargs) {
        if (item.keyword) {
            coarrkw.push_back(al, item.kw);
        } else {
            coarr.push_back(al, item.arg);
        }
    }
    s.m_coargs = coarr.p;
    s.n_coargs = coarr.size();
    s.m_cokw = coarrkw.p;
    s.n_cokw = coarrkw.size();
}

#define STRUCT_MEMBER1(out, id) \
            out = p.m_a.make_new<struct_member_t>(); \
            out->m_name = name2char(id); \
            out->m_args = nullptr; \
            out->n_args = 0; \
            out->m_coargs = nullptr; \
            out->n_coargs = 0; \
            out->m_cokw = nullptr; \
            out->n_cokw = 0;

#define STRUCT_MEMBER2(out, id, member) \
            out = p.m_a.make_new<struct_member_t>(); \
            out->m_name = name2char(id); \
            CONVERT_FNARRAYARG_FNARG(p.m_a, *out, member); \
            out->m_coargs = nullptr; \
            out->n_coargs = 0; \
            out->m_cokw = nullptr; \
            out->n_cokw = 0;

#define STRUCT_MEMBER3(out, id, coargs) \
            out = p.m_a.make_new<struct_member_t>(); \
            out->m_name = name2char(id); \
            out->m_args = nullptr; \
            out->n_args = 0; \
            CONVERT_COARRAYARG_COARG(p.m_a, *out, coargs);

#define STRUCT_MEMBER4(out, id, member, coargs) \
            out = p.m_a.make_new<struct_member_t>(); \
            out->m_name = name2char(id); \
            CONVERT_FNARRAYARG_FNARG(p.m_a, *out, member); \
            CONVERT_COARRAYARG_COARG(p.m_a, *out, coargs);

#define NAME1(out, id, member, l) \
            out = make_Name_t(p.m_a, l, \
                name2char(id), \
                member.p, member.n);

// Converts (line, col) to a linear position.
uint64_t linecol_to_pos(const std::string &s, uint16_t line, uint16_t col) {
    uint64_t pos = 0;
    uint64_t l = 1;
    while (true) {
        if (l == line) break;
        if (pos >= s.size()) return 0;
        while (s[pos] != '\n' && pos < s.size()) pos++;
        l++;
        pos++;
    }
    pos += col-1;
    if (pos >= s.size()) return 0;
    return pos;
}

// Converts a linear position `position` to a (line, col) tuple
void pos_to_linecol(const std::string &s, uint32_t position,
            uint32_t &line, uint32_t &col) {
    uint32_t pos = 0;
    uint32_t nlpos = 0;
    line = 1;
    while (true) {
        nlpos = pos;
        if (pos == position) break;
        while (s[pos] != '\n') {
            pos++;
            if (pos == position) break;
            if (pos == s.size()) break;
        }
        line++;
        pos++;
    }
    col = pos-nlpos+1;
}

#define FORMAT(s, l) make_Format_t(p.m_a, l, 0, s.c_str(p.m_a), nullptr)

#define DATASTMT(x, l) make_DataStmt_t(p.m_a, l, \
        0, VEC_CAST(x, data_stmt_set), x.size(), nullptr)
#define DATA(objects, values, l) make_DataStmtSet_t(p.m_a, l, \
        EXPRS(objects), objects.size(), \
        EXPRS(values), values.size())


#define STOP(l) make_Stop_t(p.m_a, l, 0, nullptr, nullptr, nullptr)
#define STOP1(stop_code, l) make_Stop_t(p.m_a, l, 0, EXPR(stop_code), nullptr, nullptr)
#define STOP2(quiet, l) make_Stop_t(p.m_a, l, 0, nullptr, EXPR(quiet), nullptr)
#define STOP3(stop_code, quiet, l) make_Stop_t(p.m_a, l, 0, \
        EXPR(stop_code), EXPR(quiet), nullptr)
#define ERROR_STOP(l) make_ErrorStop_t(p.m_a, l, 0, \
        nullptr, nullptr, nullptr)
#define ERROR_STOP1(stop_code, l) make_ErrorStop_t(p.m_a, l, 0, \
        EXPR(stop_code), nullptr, nullptr)
#define ERROR_STOP2(quiet, l) make_ErrorStop_t(p.m_a, l, 0, \
        nullptr, EXPR(quiet), nullptr)
#define ERROR_STOP3(stop_code, quiet, l) make_ErrorStop_t(p.m_a, l, 0, \
        EXPR(stop_code), EXPR(quiet), nullptr)

#define EXIT(l) make_Exit_t(p.m_a, l, 0, nullptr, nullptr)
#define EXIT2(id, l) make_Exit_t(p.m_a, l, 0, name2char(id), nullptr)
#define RETURN(l) make_Return_t(p.m_a, l, 0, nullptr, nullptr)
#define RETURN1(e, l) make_Return_t(p.m_a, l, 0, EXPR(e), nullptr)
#define CYCLE(l) make_Cycle_t(p.m_a, l, 0, nullptr, nullptr)
#define CYCLE2(id, l) make_Cycle_t(p.m_a, l, 0, name2char(id), nullptr)
#define CONTINUE(l) make_Continue_t(p.m_a, l, 0, nullptr)

#define EVENT_POST(eventVar, l) make_EventPost_t(p.m_a, l, 0, \
        EXPR(eventVar), nullptr, 0, nullptr)
#define EVENT_POST1(eventVar, x, l) make_EventPost_t(p.m_a, l, 0, \
        EXPR(eventVar), VEC_CAST(x, event_attribute), x.size(), nullptr)
#define EVENT_WAIT(eventVar, l) make_EventWait_t(p.m_a, l, 0, \
        EXPR(eventVar), nullptr, 0, nullptr)
#define EVENT_WAIT1(eventVar, x, l) make_EventWait_t(p.m_a, l, 0, \
        EXPR(eventVar), VEC_CAST(x, event_attribute), x.size(), nullptr)
#define NOTIFY_WAIT(notifyVar, l) make_NotifyWait_t(p.m_a, l, 0, \
        EXPR(notifyVar), nullptr, 0, nullptr)
#define NOTIFY_WAIT1(notifyVar, x, l) make_NotifyWait_t(p.m_a, l, 0, \
        EXPR(notifyVar), VEC_CAST(x, event_attribute), x.size(), nullptr)

Vec<ast_t*> empty_sync(Allocator &al) {
    Vec<ast_t*> v; v.reserve(al, 1);
    return v;
}
#define SYNC_ALL(l) make_SyncAll_t(p.m_a, l, 0, nullptr, 0, nullptr)
#define SYNC_ALL1(l) make_SyncAll_t(p.m_a, l, 0, \
        VEC_CAST(empty_sync(p.m_a), event_attribute), empty_sync(p.m_a).size(), nullptr)
#define SYNC_ALL2(x, l) make_SyncAll_t(p.m_a, l, 0, \
        VEC_CAST(x, event_attribute), x.size(), nullptr)

#define SYNC_IMAGE1(sym, l) make_SyncImages_t(p.m_a, l, 0, \
        nullptr, sym, nullptr, 0, nullptr)
#define SYNC_IMAGE2(e, l) make_SyncImages_t(p.m_a, l, 0, \
        EXPR(e), None, nullptr, 0, nullptr)
#define SYNC_IMAGE3(sym, sync_stat, l) make_SyncImages_t(p.m_a, l, 0, nullptr, \
        sym, VEC_CAST(sync_stat, event_attribute), sync_stat.size(), nullptr)
#define SYNC_IMAGE4(e, sync_stat, l) make_SyncImages_t(p.m_a, l, 0, EXPR(e), \
        None, VEC_CAST(sync_stat, event_attribute), sync_stat.size(), nullptr)

#define SYNC_MEMORY(l) make_SyncMemory_t(p.m_a, l, 0, nullptr, 0, nullptr)
#define SYNC_MEMORY1(l) make_SyncMemory_t(p.m_a, l, 0, \
        VEC_CAST(empty_sync(p.m_a), event_attribute), empty_sync(p.m_a).size(), nullptr)
#define SYNC_MEMORY2(x, l) make_SyncMemory_t(p.m_a, l, 0, \
        VEC_CAST(x, event_attribute), x.size(), nullptr)

#define STAT(var, l) make_AttrStat_t(p.m_a, l, name2char(var))
#define ERRMSG(var, l) make_AttrErrmsg_t(p.m_a, l, name2char(var))
#define NEW_INDEX(e, l) make_AttrNewIndex_t(p.m_a, l, EXPR(e))
#define EVENT_WAIT_KW_ARG(id, e, l) make_AttrEventWaitKwArg_t(p.m_a, l, \
        name2char(id), EXPR(e))

void append_labeled_end(Allocator &al, Vec<ast_t*> &decl_stmts,
        int64_t end_label, const Location &end_loc) {
    if (end_label == 0) return;
    // A labeled END is a branch target immediately before implicit termination.
    decl_stmts.push_back(al, make_Continue_t(
        al, end_loc, end_label, nullptr));
}

// The END statement of a program unit: the name it optionally repeats, and
// the label it optionally carries.
EndStmt END_STMT(ast_t *name, int64_t label, const Location &loc) {
    return {name, label, loc};
}

StmtEnd STMT_END(ast_t *stmt, int64_t end_label, const Location &end_loc) {
    return {stmt, end_label, end_loc};
}

#define STMT_END_STMT(s) ((s).stmt)
#define STMT_END_LABEL(s) ((s).end_label)
#define STMT_END_LOC(s) ((s).end_loc)

#define LIST_ADD_STMT_END(l, s) do { \
        LIST_ADD(l, STMT_END_STMT(s)); \
        append_labeled_end(p.m_a, l, STMT_END_LABEL(s), STMT_END_LOC(s)); \
    } while (0)

SelectBodyEnd* select_body_end_empty(Allocator &al, int64_t end_label,
        const Location &end_loc) {
    SelectBodyEnd *result = al.make_new<SelectBodyEnd>();
    result->stmts.reserve(al, 0);
    result->end_label = end_label;
    result->end_loc = end_loc;
    return result;
}

SelectBodyEnd* select_body_end(Allocator &al, Vec<ast_t*> stmts,
        ast_t *last_stmt, int64_t end_label, const Location &end_loc) {
    stmts.push_back(al, last_stmt);
    SelectBodyEnd *result = al.make_new<SelectBodyEnd>();
    result->stmts = stmts;
    result->end_label = end_label;
    result->end_loc = end_loc;
    return result;
}

#define SELECT_BODY_END_EMPTY(end_label, end_loc) \
    select_body_end_empty(p.m_a, end_label, end_loc)
#define SELECT_BODY_END(stmts, last_stmt, end_label, end_loc) \
    select_body_end(p.m_a, stmts, last_stmt, end_label, end_loc)
#define SBE_STMTS(sbe) ((sbe)->stmts)
#define SBE_END_LABEL(sbe) ((sbe)->end_label)
#define SBE_END_LOC(sbe) ((sbe)->end_loc)

// A program unit's contains block together with its END statement. The two
// are parsed as one symbol so that a label on the END does not have to be
// distinguished from a label starting a statement in the contains block.
// CONTAINS_END1 is the unit with no contains block, CONTAINS_END2 the one
// that has it.
ContainsEnd* CONTAINS_END1(Allocator &al, EndStmt end) {
    ContainsEnd *result = al.make_new<ContainsEnd>();
    result->contains.reserve(al, 0);
    result->end = end;
    return result;
}

ContainsEnd* CONTAINS_END2(Allocator &al, Vec<ast_t*> contains, EndStmt end) {
    ContainsEnd *result = al.make_new<ContainsEnd>();
    result->contains = contains;
    result->end = end;
    return result;
}

// A program unit's contains block and END statement reach these macros as one
// value. Reading them here keeps their layout out of the grammar actions. The
// field names live in these accessors rather than in the program-unit macros,
// where a parameter of the same name would capture them.
#define CE_CONTAINS(ce) ((ce)->contains)
#define CE_END(ce) ((ce)->end)
#define END_NAME(e) ((e).name)
#define END_LABEL(e) ((e).label)
#define END_LOC(e) ((e).loc)
#define END_NAME_LOC(e) (END_NAME(e) ? &(END_NAME(e)->loc) : nullptr)

ast_t* SUBROUTINE2(Allocator &al, const Location &l, char* a_name,
        arg_t* a_args, size_t n_args, decl_attribute_t** a_attributes,
        size_t n_attributes, bind_t* a_bind, trivia_t* a_trivia,
        Vec<ast_t*> decl_stmts, program_unit_t** a_contains, size_t n_contains,
        char** a_temp_args, size_t n_temp_args, Location* a_start_name,
        Location* a_end_name, int64_t end_label, const Location &end_loc,
        LCompilers::diag::Diagnostics &diag) {
    append_labeled_end(al, decl_stmts, end_label, end_loc);
    check_decl_order(decl_stmts, DeclContext::Subprogram, diag);
    return make_Subroutine_t(al, l, a_name, a_args, n_args,
        a_attributes, n_attributes, a_bind, a_trivia,
        DECLS(decl_stmts), decl_stmts.size(),
        a_contains, n_contains, a_temp_args, n_temp_args,
        a_start_name, a_end_name);
}

ast_t* PROCEDURE2(Allocator &al, const Location &l, char* a_name,
        arg_t* a_args, size_t n_args, decl_attribute_t** a_attributes,
        size_t n_attributes, trivia_t* a_trivia, Vec<ast_t*> decl_stmts,
        program_unit_t** a_contains, size_t n_contains,
        int64_t end_label, const Location &end_loc,
        LCompilers::diag::Diagnostics &diag) {
    append_labeled_end(al, decl_stmts, end_label, end_loc);
    check_decl_order(decl_stmts, DeclContext::Subprogram, diag);
    return make_Procedure_t(al, l, a_name, a_args, n_args,
        a_attributes, n_attributes, a_trivia,
        DECLS(decl_stmts), decl_stmts.size(),
        a_contains, n_contains);
}

#define SUBROUTINE(name, args, bind, trivia, decl_stmts, ce, l) \
    SUBROUTINE2(p.m_a, l, \
        /*name*/ name2char_with_check(name, END_NAME(CE_END(ce)), l, "subroutine", \
            p.diag), \
        /*args*/ ARGS(p.m_a, args), \
        /*n_args*/ args.size(), \
        /*m_attributes*/ nullptr, \
        /*n_attributes*/ 0, \
        /*bind*/ bind_opt(bind), \
        trivia_cast(trivia), \
        decl_stmts, \
        /*contains*/ CONTAINS(CE_CONTAINS(ce)), \
        /*n_contains*/ CE_CONTAINS(ce).size(), \
        /*temp_args*/ nullptr, \
        /*n_temp_args*/ 0, \
        /*start_name*/ &(name->loc), \
        /*end_name*/ END_NAME_LOC(CE_END(ce)), \
        END_LABEL(CE_END(ce)), END_LOC(CE_END(ce)), p.diag)
#define SUBROUTINE1(fn_mod, name, args, bind, trivia, decl_stmts, ce, l) \
    SUBROUTINE2(p.m_a, l, \
        /*name*/ name2char_with_check(name, END_NAME(CE_END(ce)), l, "subroutine", \
            p.diag), \
        /*args*/ ARGS(p.m_a, args), \
        /*n_args*/ args.size(), \
        /*m_attributes*/ VEC_CAST(fn_mod, decl_attribute), \
        /*n_attributes*/ fn_mod.size(), \
        /*bind*/ bind_opt(bind), \
        trivia_cast(trivia), \
        decl_stmts, \
        /*contains*/ CONTAINS(CE_CONTAINS(ce)), \
        /*n_contains*/ CE_CONTAINS(ce).size(), \
        /*temp_args*/ nullptr, \
        /*n_temp_args*/ 0, \
        /*start_name*/ &(name->loc), \
        /*end_name*/ END_NAME_LOC(CE_END(ce)), \
        END_LABEL(CE_END(ce)), END_LOC(CE_END(ce)), p.diag)
#define PROCEDURE(fn_mod, name, args, trivia, decl_stmts, ce, l) \
    PROCEDURE2(p.m_a, l, \
        /*name*/ name2char(name), \
        /*args*/ ARGS(p.m_a, args), \
        /*n_args*/ args.size(), \
        /*m_attributes*/ VEC_CAST(fn_mod, decl_attribute), \
        /*n_attributes*/ fn_mod.size(), \
        trivia_cast(trivia), \
        decl_stmts, \
        /*contains*/ CONTAINS(CE_CONTAINS(ce)), \
        /*n_contains*/ CE_CONTAINS(ce).size(), \
        END_LABEL(CE_END(ce)), END_LOC(CE_END(ce)), p.diag)

char *str_or_null(Allocator &al, const LCompilers::Str &s) {
    if (s.size() == 0) {
        return nullptr;
    } else {
        return s.c_str(al);
    }
}

ast_t* FUNCTION2(Allocator &al, const Location &l, char* a_name,
        arg_t* a_args, size_t n_args, decl_attribute_t** a_attributes,
        size_t n_attributes, expr_t* a_return_var, bind_t* a_bind,
        trivia_t* a_trivia, Vec<ast_t*> decl_stmts,
        program_unit_t** a_contains, size_t n_contains,
        char** a_temp_args, size_t n_temp_args, Location* a_start_name,
        Location* a_end_name, int64_t end_label, const Location &end_loc,
        LCompilers::diag::Diagnostics &diag) {
    append_labeled_end(al, decl_stmts, end_label, end_loc);
    check_decl_order(decl_stmts, DeclContext::Subprogram, diag);
    return make_Function_t(al, l, a_name, a_args, n_args,
        a_attributes, n_attributes, a_return_var, a_bind, a_trivia,
        DECLS(decl_stmts), decl_stmts.size(),
        a_contains, n_contains, a_temp_args, n_temp_args,
        a_start_name, a_end_name);
}

#define FUNCTION(fn_type, name, args, return_var, bind, trivia, decl_stmts, \
        ce, l) FUNCTION2(p.m_a, l, \
        /*name*/ name2char_with_check(name, END_NAME(CE_END(ce)), l, "function", \
            p.diag), \
        /*args*/ ARGS(p.m_a, args), \
        /*n_args*/ args.size(), \
        /*m_attributes*/ VEC_CAST(fn_type, decl_attribute), \
        /*n_attributes*/ fn_type.size(), \
        /*return_var*/ EXPR_OPT(return_var), \
        /*bind*/ bind_opt(bind), \
        trivia_cast(trivia), \
        decl_stmts, \
        /*contains*/ CONTAINS(CE_CONTAINS(ce)), \
        /*n_contains*/ CE_CONTAINS(ce).size(), \
        /*temp_args*/ nullptr, \
        /*n_temp_args*/ 0, \
        /*start_name*/ &(name->loc), \
        /*end_name*/ END_NAME_LOC(CE_END(ce)), \
        END_LABEL(CE_END(ce)), END_LOC(CE_END(ce)), p.diag)
#define FUNCTION0(name, args, return_var, bind, trivia, decl_stmts, ce, l) \
    FUNCTION2(p.m_a, l, \
        /*name*/ name2char_with_check(name, END_NAME(CE_END(ce)), l, "function", \
            p.diag), \
        /*args*/ ARGS(p.m_a, args), \
        /*n_args*/ args.size(), \
        /*m_attributes*/ nullptr, \
        /*n_attributes*/ 0, \
        /*return_var*/ EXPR_OPT(return_var), \
        /*bind*/ bind_opt(bind), \
        trivia_cast(trivia), \
        decl_stmts, \
        /*contains*/ CONTAINS(CE_CONTAINS(ce)), \
        /*n_contains*/ CE_CONTAINS(ce).size(), \
        /*temp_args*/ nullptr, \
        /*n_temp_args*/ 0, \
        /*start_name*/ &(name->loc), \
        /*end_name*/ END_NAME_LOC(CE_END(ce)), \
        END_LABEL(CE_END(ce)), END_LOC(CE_END(ce)), p.diag)

#define TEMPLATED_FUNCTION(fn_type, name, temp_args, fn_args, return_var, \
        bind, trivia, decl_stmts, end, l) \
    FUNCTION2(p.m_a, l, \
        /*name*/ name2char_with_check(name, END_NAME(end), l, "function", \
            p.diag), \
        /*args*/ ARGS(p.m_a, fn_args), \
        /*n_args*/ fn_args.size(), \
        /*m_attributes*/ VEC_CAST(fn_type, decl_attribute), \
        /*n_attributes*/ fn_type.size(), \
        /*return_var*/ EXPR_OPT(return_var), \
        /*bind*/ bind_opt(bind), \
        trivia_cast(trivia), \
        decl_stmts, \
        /*contains*/ nullptr, \
        /*n_contains*/ 0, \
        /*temp_args*/ REDUCE_ARGS(p.m_a, temp_args), \
        /*n_temp_args*/ temp_args.size(), \
        /*start_name*/ &(name->loc), \
        /*end_name*/ END_NAME_LOC(end), \
        END_LABEL(end), END_LOC(end), p.diag)
#define TEMPLATED_SUBROUTINE1(fn_type, name, temp_args, fn_args, bind, \
        trivia, decl_stmts, end, l) SUBROUTINE2(p.m_a, l, \
        /*name*/ name2char(name), \
        /*args*/ ARGS(p.m_a, fn_args), \
        /*n_args*/ fn_args.size(), \
        /*m_attributes*/ VEC_CAST(fn_type, decl_attribute), \
        /*n_attributes*/ fn_type.size(), \
        /*bind*/ bind_opt(bind), \
        trivia_cast(trivia), \
        decl_stmts, \
        /*contains*/ nullptr, \
        /*n_contains*/ 0, \
        /*temp_args*/ REDUCE_ARGS(p.m_a, temp_args), \
        /*n_temp_args*/ temp_args.size(), \
        /*start_name*/ &(name->loc), \
        /*end_name*/ &(name->loc), END_LABEL(end), END_LOC(end), p.diag)

ast_t* PROGRAM2(Allocator &al, const Location &a_loc, char* a_name,
        trivia_t* a_trivia, Vec<ast_t*> decl_stmts, program_unit_t** a_contains,
        size_t n_contains, Location *start_name, Location *end_name,
        int64_t end_label, const Location &end_loc,
        LCompilers::diag::Diagnostics &diag) {

append_labeled_end(al, decl_stmts, end_label, end_loc);
check_decl_order(decl_stmts, DeclContext::Program, diag);

return make_Program_t(al, a_loc,
        /*name*/ a_name,
        a_trivia,
        /*items*/ DECLS(decl_stmts),
        /*n_items*/ decl_stmts.size(),
        /*contains*/ a_contains,
        /*n_contains*/ n_contains,
        /*m_start_name*/ start_name,
        /*m_end_name*/ end_name);

}


#define PROGRAM(name, trivia, decl_stmts, ce, l) \
    PROGRAM2(p.m_a, l, \
        /*name*/ name2char_with_check(name, END_NAME(CE_END(ce)), l, "program", \
            p.diag), \
        trivia_cast(trivia), \
        decl_stmts, \
        /*contains*/ CONTAINS(CE_CONTAINS(ce)), \
        /*n_contains*/ CE_CONTAINS(ce).size(), \
        /*start_name*/ &(name->loc), \
        /*end_name*/ END_NAME_LOC(CE_END(ce)), \
        END_LABEL(CE_END(ce)), END_LOC(CE_END(ce)), p.diag)
#define RESULT(x) p.result.push_back(p.m_a, x)
// A labeled END terminating an implicit main program. The label is a branch
// target immediately before termination, and the END still ends the unit.
#define LABELED_END(label, end_kw, l) \
    (RESULT(make_Continue_t(p.m_a, l, label, nullptr)), SYMBOL(end_kw, l))

static inline StmtEnd stmt_end_name(ast_t *id_first, ast_t *id_last,
        StmtEnd stmt_end) {
    set_stmt_name(*(decl_stmt_t*)(stmt_end.stmt), name2char(id_first));
    std::string first = name2char(id_first),
                last  = name2char(id_last);
    if (LCompilers::to_lower(first) != LCompilers::to_lower(last)) {
        throw LCompilers::LCompilersException("statement name is inconsistent");
    }
    return stmt_end;
}

#define STMT_NAME(id_first, id_last, stmt_end) \
    stmt_end_name(id_first, id_last, stmt_end)

#define LABEL(stmt, label) ((Print_t*)stmt)->m_label = label

ast_t* BLOCK2(Allocator &al, const Location &l, trivia_t* a_trivia,
        Vec<ast_t*> decl_stmts, LCompilers::diag::Diagnostics &diag) {
    check_decl_order(decl_stmts, DeclContext::Block, diag);
    return make_Block_t(al, l, 0, nullptr,
        /*items*/ DECLS(decl_stmts),
        /*n_items*/ decl_stmts.size(), a_trivia, nullptr);
}

#define BLOCK(trivia, decl_stmts, l) BLOCK2(p.m_a, l, trivia_cast(trivia), \
        decl_stmts, p.diag)

#define ASSOCIATE_BLOCK(syms, trivia, body, l) make_AssociateBlock_t(p.m_a, l, 0, \
        nullptr, \
        syms.p, syms.size(), \
        STMTS(body), body.size(), trivia_cast(trivia), nullptr)

#define IFSINGLE(cond, body, l) make_If_t(p.m_a, l, 0, nullptr, \
        /*test*/ EXPR(cond), \
        /*body*/ IFSTMTS(p.m_a, body), \
        /*n_body*/ 1, \
        /*a_orelse*/ nullptr, \
        /*n_orelse*/ 0, /*single*/ true, nullptr, nullptr, nullptr)

#define IFARITHMETIC(cond, lt_label, eq_label, gt_label, l) \
        make_IfArithmetic_t(p.m_a, l, 0, nullptr, \
        /*test*/ EXPR(cond), \
        /*lt_label*/ lt_label, \
        /*eq_label*/ eq_label, \
        /*gt_label*/ gt_label, nullptr)

#define IF1(cond, trivia, body, end_label, end_loc, l) \
    STMT_END(make_If_t(p.m_a, l, 0, nullptr, \
        /*test*/ EXPR(cond), \
        /*body*/ STMTS(body), \
        /*n_body*/ body.size(), \
        /*a_orelse*/ nullptr, \
        /*n_orelse*/ 0, /*single*/ false, trivia_cast(trivia), nullptr, nullptr), \
        end_label, end_loc)

#define IF2(cond, trivia, body, orelse, end_label, end_loc, l) \
    STMT_END(make_If_t(p.m_a, l, 0, nullptr, \
        /*test*/ EXPR(cond), \
        /*body*/ STMTS(body), \
        /*n_body*/ body.size(), \
        /*a_orelse*/ STMTS(orelse), \
        /*n_orelse*/ orelse.size(), /*single*/ false, nullptr, \
        trivia_cast(trivia), nullptr), \
        end_label, end_loc)

#define IF3(cond, trivia, body, ifblock, l) \
    STMT_END(make_If_t(p.m_a, l, 0, nullptr, \
        /*test*/ EXPR(cond), \
        /*body*/ STMTS(body), \
        /*n_body*/ body.size(), \
        /*a_orelse*/ IFSTMTS(p.m_a, STMT_END_STMT(ifblock)), \
        /*n_orelse*/ 1, /*single*/ false, trivia_cast(trivia), nullptr, nullptr), \
        STMT_END_LABEL(ifblock), STMT_END_LOC(ifblock))

#define WHERESINGLE(cond, body, l) make_Where_t(p.m_a, l, 0, nullptr, \
        /*test*/ EXPR(cond), \
        /*body*/ IFSTMTS(p.m_a, body), \
        /*n_body*/ 1, \
        /*a_orelse*/ nullptr, \
        /*n_orelse*/ 0, nullptr, nullptr)

#define WHERE1(cond, trivia, body, l) make_Where_t(p.m_a, l, 0, nullptr, \
        /*test*/ EXPR(cond), \
        /*body*/ STMTS(body), \
        /*n_body*/ body.size(), \
        /*a_orelse*/ nullptr, \
        /*n_orelse*/ 0, trivia_cast(trivia), nullptr)

#define WHERE2(cond, trivia, body, orelse, l) make_Where_t(p.m_a, l, 0, nullptr, \
        /*test*/ EXPR(cond), \
        /*body*/ STMTS(body), \
        /*n_body*/ body.size(), \
        /*a_orelse*/ STMTS(orelse), \
        /*n_orelse*/ orelse.size(), trivia_cast(trivia), nullptr)

#define WHERE3(cond, trivia, body, whereblock, l) make_Where_t(p.m_a, l, 0, nullptr, \
        /*test*/ EXPR(cond), \
        /*body*/ STMTS(body), \
        /*n_body*/ body.size(), \
        /*a_orelse*/ IFSTMTS(p.m_a, whereblock), \
        /*n_orelse*/ 1, trivia_cast(trivia), nullptr)

// Most lists have one or two items. The memory of a list is never given
// back, so lists of large items start with room for one item only.
template <typename T>
static inline void list_new(Allocator &al, Vec<T> &l) {
    l.reserve(al, sizeof(T) > 16 ? 1 : 4);
}
#define LIST_NEW(l) list_new(p.m_a, l)
#define LIST_ADD(l, x) l.push_back(p.m_a, x)
#define PLIST_ADD(l, x) l.push_back(p.m_a, *x)

static inline Vec<ast_t*> concat_prefix(Allocator &al, Vec<ast_t*> first,
        Vec<ast_t*> second) {
    for (size_t i=0; i < second.size(); i++) {
        first.push_back(al, second[i]);
    }
    return first;
}

static inline void repeat_list_add(Vec<ast_t*> &v, Allocator &al,
        ast_t *repeat, ast_t *e) {
    // Keep small literal repeats expanded in the AST for backwards
    // compatibility with existing AST tests, while keeping large repeats as
    // `repeat * e` so parsing `100000000*1` stays O(1) in memory and time.
    constexpr int64_t MAX_PARSER_DATA_REPEAT_EXPAND = 1024;
    if (LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::expr_t>(*repeat)) {
        LCompilers::LFortran::AST::expr_t* repeat_expr = 
            LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::expr_t>(repeat);
        if (LCompilers::LFortran::AST::is_a<LCompilers::LFortran::AST::Num_t>(*repeat_expr)) {
            int64_t n = LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::Num_t>(repeat_expr)->m_n;
            if (n >= 0 && n <= MAX_PARSER_DATA_REPEAT_EXPAND) {
                for (int64_t i=0; i<n; i++) {
                    v.push_back(al, e);
                }
                return;
            }
        }
    }
    Location loc = repeat->loc;
    ast_t* binop = LCompilers::LFortran::AST::make_BinOp_t(al, loc,
        EXPR(repeat), LCompilers::LFortran::AST::operatorType::Mul, EXPR(e));
    v.push_back(al, binop);
}
#define REPEAT_LIST_ADD(l, r, x) repeat_list_add(l, p.m_a, r, x)

static inline ast_t* while_loop(Allocator &al, const Location &loc,
        ast_t* cond, ast_t* trivia, Vec<ast_t*> body, int64_t end_label,
        const Location &end_loc) {
    append_labeled_end(al, body, end_label, end_loc);
    return make_WhileLoop_t(al, loc, 0, nullptr, EXPR(cond),
        STMTS(body), body.size(), trivia_cast(trivia), nullptr);
}

#define WHILE(cond, trivia, body, end_label, end_loc, l) \
        while_loop(p.m_a, l, cond, trivia, body, end_label, end_loc)

// Splits `word`, a word of an OpenMP directive name, into the keywords it is
// made of and appends them to `words`: blanks between the keywords of a
// directive name are optional, so `enddo` is `end do` and `endparalleldo` is
// `end parallel do`. Text from a `(` on (`critical(name)`) stays with the last
// keyword. `end` is accepted only at the start of the first word, as
// `allow_end` says. Returns false, appending nothing, if `word` is not made of
// directive-name keywords only.
static inline bool split_omp_directive_word(const std::string &word,
        bool allow_end, std::vector<std::string> &words) {
    // `taskloop` comes before its prefix `task`
    static const std::string keywords[] = {"distribute", "workshare", "critical",
        "parallel", "sections", "taskloop", "ordered", "atomic", "master", "single",
        "target", "teams", "task", "simd", "do"};
    std::string name = word.substr(0, word.find('('));
    std::vector<std::string> parts;
    size_t pos = 0;
    if (allow_end && LCompilers::startswith(name, "end")) {
        parts.push_back("end");
        pos = 3;
    }
    while (pos < name.size()) {
        const std::string *keyword = nullptr;
        for (const std::string &k : keywords) {
            if (name.compare(pos, k.size(), k) == 0) {
                keyword = &k;
                break;
            }
        }
        if (keyword == nullptr) return false;
        parts.push_back(*keyword);
        pos += keyword->size();
    }
    if (parts.empty()) return false;
    parts.back() += word.substr(name.size());
    words.insert(words.end(), parts.begin(), parts.end());
    return true;
}

static inline ast_t* OMP_PRAGMA2(Allocator &al,
        Location &loc, std::string omp_str) {
    std::string lower_text = LCompilers::to_lower(omp_str);
    size_t start = lower_text.find_first_not_of(" \t\r\n");
    if (start != std::string::npos && lower_text.compare(start, 5, "!$omp") == 0) {
        start = lower_text.find_first_not_of(" \t\r\n", start + 5);
        std::string directive = start == std::string::npos ? "" : lower_text.substr(start);
        const std::string keyword = "threadprivate";
        if (LCompilers::startswith(directive, keyword) &&
                (directive.size() == keyword.size() ||
                 directive[keyword.size()] == '(' ||
                 directive[keyword.size()] == ' ' ||
                 directive[keyword.size()] == '\t')) {
            return make_DeclarationPragma_t(al, loc,
                LCompilers::LFortran::AST::OMPPragma,
                LCompilers::s2c(al, omp_str), nullptr);
        }
    }
    std::vector<std::string> words = LCompilers::string_split_avoid_parentheses(omp_str);
    // Spell the directive name with blanks between its keywords
    std::vector<std::string> omp_stmt(words.begin(), words.begin() + 1);
    size_t j = 1;
    while (j < words.size() && split_omp_directive_word(words[j], j == 1, omp_stmt)) {
        j++;
    }
    omp_stmt.insert(omp_stmt.end(), words.begin() + j, words.end());
    size_t i = 1;
    bool m_end = false;
    std::string construct_name = omp_stmt[i++];
    if (construct_name == "end") {
        m_end = true;
        construct_name = omp_stmt[i++];
    }
    auto is_construct_keyword = [&construct_name](const std::string &w) {
        return w == "do" || w == "sections" || w == "workshare" ||
               w == "section" || w == "parallel" || w == "distribute" ||
               (w == "simd" && construct_name != "declare");
    };
    Vec<expr_t *> m_clauses; m_clauses.reserve(al, 1);
    for (; i < omp_stmt.size(); i++) {
        if (m_clauses.size() == 0 && is_construct_keyword(omp_stmt[i])) {
            construct_name += " " + omp_stmt[i];
        } else if (omp_stmt[i] == "," &&
                (m_clauses.size() > 0 ||
                    LCompilers::startswith(construct_name, "critical(")) &&
                i + 1 < omp_stmt.size() && omp_stmt[i + 1] != "," &&
                !is_construct_keyword(omp_stmt[i + 1])) {
            // Optional comma separating OpenMP clauses (or after critical(name))
            continue;
        } else {
            m_clauses.push_back(al, EXPR(make_String_t(al, loc,
                LCompilers::s2c(al, omp_stmt[i]), nullptr)));
        }
    }
    return make_Pragma_t(al, loc, 0, LCompilers::LFortran::AST::OMPPragma, m_end,
        LCompilers::s2c(al, construct_name), m_clauses.p, m_clauses.n, nullptr);
}

#define OMP_PRAGMA(omp_str, l) OMP_PRAGMA2(p.m_a, l, omp_str.c_str(p.m_a))

void add_ws_warning(const Location &loc,
        LCompilers::diag::Diagnostics &diagnostics, bool fixed_form,
        int end_token, int64_t a_kind = 4) {
    if (!fixed_form) {
        if (end_token == yytokentype::KW_ENDDO) {
            diagnostics.parser_style_label(
                "Use 'end do' instead of 'enddo'",
                {loc},
                "help: write this as 'end do'");
        } else if (end_token == yytokentype::KW_ENDIF) {
            diagnostics.parser_style_label(
                "Use 'end if' instead of 'endif'",
                {loc},
                "help: write this as 'end if'");
        } else if (end_token == yytokentype::KW_REAL) {
                if (a_kind == 4 || a_kind == 8 || a_kind == 10 || a_kind == 16) {
                        std::string k = std::to_string(a_kind);
                        diagnostics.parser_style_label(
                        "Use real(" + k + ") instead of real*" + k,
                        {loc},
                        "help: write this as 'real(" + k + ")'");
                } else {
                        diagnostics.add(LCompilers::diag::Diagnostic(
                            "kind " + std::to_string(a_kind) + " is not supported yet.",
                            LCompilers::diag::Level::Error, LCompilers::diag::Stage::Parser, {LCompilers::diag::Label("", {loc})}));
                }
        } else if (end_token == yytokentype::KW_INTEGER) {
                if (a_kind == 1 || a_kind == 2 || a_kind == 4 || a_kind == 8 || a_kind == 16) {
                        std::string k = std::to_string(a_kind);
                        diagnostics.parser_style_label(
                        "Use integer(" + k + ") instead of integer*" + k,
                        {loc},
                        "help: write this as 'integer(" + k + ")'");
                } else {
                        diagnostics.add(LCompilers::diag::Diagnostic(
                            "kind " + std::to_string(a_kind) + " is not supported yet.",
                            LCompilers::diag::Level::Error, LCompilers::diag::Stage::Parser, {LCompilers::diag::Label("", {loc})}));
                }
        } else if (end_token == yytokentype::KW_CHARACTER) {
                std::string msg1;
                std::string msg2;
                if (a_kind == -1) {
                        // Expression form: character*(<expr>)
                        msg1 = "Use character(<len>) instead of character*(<len>)";
                        msg2 = "help: write this as 'character(<len>)'";
                } else {
                        msg1 = "Use character("+std::to_string(a_kind)+") instead of character*"+std::to_string(a_kind);
                        msg2 = "help: write this as 'character("+std::to_string(a_kind)+")'";
                }
                diagnostics.parser_style_label(
                msg1,
                {loc},
                msg2);
        } else if (end_token == yytokentype::KW_COMPLEX) {
            // complex*N has kind N/2 (the size of each component); suggest
            // only for the supported kinds, unsupported ones are reported
            // by the semantic phase
            if (a_kind == 8 || a_kind == 16) {
                std::string k = std::to_string(a_kind / 2);
                diagnostics.parser_style_label(
                "Use complex(" + k + ") instead of complex*" + std::to_string(a_kind),
                {loc},
                "help: write this as 'complex(" + k + ")'");
            }
        } else if (end_token == yytokentype::KW_LOGICAL) {
            // suggest only for the supported kinds, unsupported ones are
            // reported by the semantic phase
            if (a_kind == 1 || a_kind == 2 || a_kind == 4 || a_kind == 8) {
                std::string k = std::to_string(a_kind);
                diagnostics.parser_style_label(
                "Use logical(" + k + ") instead of logical*" + k,
                {loc},
                "help: write this as 'logical(" + k + ")'");
            }
        } else if (end_token == yytokentype::KW_BYTE) {
            diagnostics.parser_style_label(
                "The 'byte' type is non-standard, use integer(1) instead",
                {loc},
                "help: write this as 'integer(1)'");
        }

    }
}

#define WARN_ENDDO(l) add_ws_warning(l, p.diag, p.fixed_form, KW_ENDDO)
#define WARN_ENDIF(l) add_ws_warning(l, p.diag, p.fixed_form, KW_ENDIF)
#define WARN_REALSTAR(x, l) add_ws_warning(l, p.diag, p.fixed_form, KW_REAL, x.int_n.n)
#define WARN_COMPLEXSTAR(x, l) add_ws_warning(l, p.diag, p.fixed_form, KW_COMPLEX, x.int_n.n)
#define WARN_INTEGERSTAR(x, l) add_ws_warning(l, p.diag, p.fixed_form, KW_INTEGER, x.int_n.n)
#define WARN_CHARACTERSTAR(x, l) add_ws_warning(l, p.diag, p.fixed_form, KW_CHARACTER, x.int_n.n)
#define WARN_BYTE(l) add_ws_warning(l, p.diag, p.fixed_form, KW_BYTE)
#define WARN_CHARACTERSTAR_EXPR(l) add_ws_warning(l, p.diag, p.fixed_form, KW_CHARACTER, -1)
#define WARN_LOGICALSTAR(x, l) add_ws_warning(l, p.diag, p.fixed_form, KW_LOGICAL, x.int_n.n)

// Drop a trailing `<label> CONTINUE` from a DO-loop body when it is the
// labelled terminator (its label equals the loop's `do_label`). The legacy
// fixed-form `DO <label> ... <label> CONTINUE` and free-form `DO <label> ...
// <label> CONTINUE` (where the `CONTINUE` line is matched as the loop's
// terminator) are equivalent to the modern `DO ... <label> END DO` form.
// We keep the AST shape minimal by representing both as the latter.
//
// `do_label != 0` carries the label that any `GO TO <label>` reference must
// resolve to; AST->ASR appends a `GoToTarget` at the end of the loop body so
// such branches still resolve inside the loop range and cycle the iteration
// (F2018 §11.1.7.5).
static inline void drop_trailing_matching_continue(
        const LCompilers::Vec<LCompilers::LFortran::AST::ast_t*> &body, int64_t label) {
    if (label == 0 || body.size() == 0) return;
    LCompilers::LFortran::AST::ast_t *last = body.p[body.size() - 1];
    if (last->type != LCompilers::LFortran::AST::astType::decl_stmt) return;
    LCompilers::LFortran::AST::decl_stmt_t *st = (LCompilers::LFortran::AST::decl_stmt_t*)last;
    if (st->type != LCompilers::LFortran::AST::decl_stmtType::Continue) return;
    LCompilers::LFortran::AST::Continue_t *c =
        (LCompilers::LFortran::AST::Continue_t*)last;
    if (c->m_label == label) {
        const_cast<LCompilers::Vec<LCompilers::LFortran::AST::ast_t*>&>(body).n--;
    }
}

// `DO <label>` without loop control
static inline ast_t* labeled_endless_loop(Allocator &al,
        LCompilers::diag::Diagnostics &diagnostics, Location &loc, int64_t label,
        ast_t* trivia, Vec<ast_t*> body) {
    if (label == 0) {
        diagnostics.add(LCompilers::diag::Diagnostic(
            "Zero is not a valid statement label",
            LCompilers::diag::Level::Error, LCompilers::diag::Stage::Parser,
            {LCompilers::diag::Label("", {loc})}));
        throw LCompilers::LFortran::parser_local::ParserAbort();
    }
    drop_trailing_matching_continue(body, label);
    return make_DoLoop_t(al, loc, 0, nullptr, label,
        nullptr, nullptr, nullptr, nullptr,
        STMTS(body), body.size(), trivia_cast(trivia), nullptr, nullptr);
}

static inline ast_t* inferred_do_loop(Allocator &al, Location &loc,
        ast_t* var, ast_t* start, ast_t* end, ast_t* increment,
        ast_t* trivia, Vec<ast_t*> body, int64_t end_label) {
    drop_trailing_matching_continue(body, end_label);
    return make_InferDoLoop_t(al, loc, 0, nullptr, end_label,
        name2char(var), EXPR(start), EXPR(end), EXPR_OPT(increment),
        STMTS(body), body.size(), trivia_cast(trivia), nullptr, &var->loc);
}

static inline void check_do_label(LCompilers::diag::Diagnostics &diagnostics, int64_t label,
        const Location &loc) {
    if (label != 0) return;
    diagnostics.add(LCompilers::diag::Diagnostic("Zero is not a valid statement label",
        LCompilers::diag::Level::Error, LCompilers::diag::Stage::Parser, {LCompilers::diag::Label("", {loc})}));
    throw LCompilers::LFortran::parser_local::ParserAbort();
}

// `DO <label> WHILE (test)`. A WhileLoop has no `do_label`. If the label is on
// the END DO (also the fixed-form tokenizer puts that of a terminal CONTINUE
// there), the body gets a labeled CONTINUE as its last statement, so that a
// branch to it goes on with the next iteration.
static inline ast_t* labeled_while_loop(Allocator &al, LCompilers::diag::Diagnostics &diagnostics,
        Location &loc, int64_t label, ast_t* test, ast_t* trivia, Vec<ast_t*> body,
        int64_t end_label, const Location &end_loc) {
    check_do_label(diagnostics, label, loc);
    append_labeled_end(al, body, end_label, end_loc);
    return make_WhileLoop_t(al, loc, 0, nullptr, EXPR(test),
        STMTS(body), body.size(), trivia_cast(trivia), nullptr);
}

#define DO1(trivia, body, end_label, l) ( \
        drop_trailing_matching_continue(body, end_label), \
        make_DoLoop_t(p.m_a, l, 0, nullptr, end_label, \
        nullptr, nullptr, nullptr, nullptr, \
        /*body*/ STMTS(body), \
        /*n_body*/ body.size(), trivia_cast(trivia), nullptr))

#define DO2(i, a, b, trivia, body, end_label, l) ( \
        drop_trailing_matching_continue(body, end_label), \
        make_DoLoop_t(p.m_a, l, 0, nullptr, end_label, \
        name2char(i), EXPR(a), EXPR(b), nullptr, \
        /*body*/ STMTS(body), \
        /*n_body*/ body.size(), trivia_cast(trivia), nullptr, &((i)->loc)))
#define DO2_LABEL(label, i, a, b, trivia, body, end_label, l) ( \
        drop_trailing_matching_continue(body, label), \
        make_DoLoop_t(p.m_a, l, 0, nullptr, \
        label, name2char(i), EXPR(a), EXPR(b), nullptr, \
        /*body*/ STMTS(body), \
        /*n_body*/ body.size(), trivia_cast(trivia), nullptr, &((i)->loc))); \
        check_do_label(p.diag, label, l)

#define DO3_LABEL(label, i, a, b, c, trivia, body, end_label, l) ( \
        drop_trailing_matching_continue(body, label), \
        make_DoLoop_t(p.m_a, l, 0, nullptr, \
        label, name2char(i), EXPR(a), EXPR(b), EXPR(c), \
        /*body*/ STMTS(body), \
        /*n_body*/ body.size(), trivia_cast(trivia), nullptr, &((i)->loc))); \
        check_do_label(p.diag, label, l)
#define DO3(i, a, b, c, trivia, body, end_label, l) ( \
        drop_trailing_matching_continue(body, end_label), \
        make_DoLoop_t(p.m_a, l, 0, nullptr, end_label, \
        name2char(i), EXPR(a), EXPR(b), EXPR(c), \
        /*body*/ STMTS(body), \
        /*n_body*/ body.size(), trivia_cast(trivia), nullptr, &((i)->loc)))

#define DO_CONCURRENT1(h, loc, trivia, body, l) make_DoConcurrentLoop_t(p.m_a, l, 0, nullptr, \
        CONCURRENT_CONTROLS(h), h.size(), \
        nullptr, \
        CONCURRENT_LOCALITIES(loc), loc.size(), \
        STMTS(body), body.size(), trivia_cast(trivia), nullptr)

#define DO_CONCURRENT2(h, m, loc, trivia, body, l) make_DoConcurrentLoop_t(p.m_a, l, 0, nullptr, \
        CONCURRENT_CONTROLS(h), h.size(), \
        EXPR(m), \
        CONCURRENT_LOCALITIES(loc), loc.size(), \
        STMTS(body), body.size(), trivia_cast(trivia), nullptr)


#define DO_CONCURRENT_REDUCE(i, a, b, reduce, body, l) make_DoConcurrentLoop_t(p.m_a, l, \
        name2char(i), EXPR(a), EXPR(b), nullptr, \
        /*reduce*/ REDUCE_TYPE(reduce), \
        /*body*/ STMTS(body), \
        /*n_body*/ body.size(), nullptr)

#define FORALL1(conlist, loc, trivia, body, l) make_ForAll_t(p.m_a, l, 0, nullptr, \
        CONCURRENT_CONTROLS(conlist), conlist.size(), \
        nullptr, \
        CONCURRENT_LOCALITIES(loc), loc.size(), \
        STMTS(body), body.size(), trivia_cast(trivia), nullptr)

#define FORALL2(conlist, mask, loc, trivia, body, l) make_ForAll_t(p.m_a, l, 0, nullptr, \
        CONCURRENT_CONTROLS(conlist), conlist.size(), \
        EXPR(mask), \
        CONCURRENT_LOCALITIES(loc), loc.size(), \
        STMTS(body), body.size(), trivia_cast(trivia), nullptr)

#define FORALLSINGLE1(conlist, assign, l) make_ForAllSingle_t(p.m_a, l, \
        0, nullptr, CONCURRENT_CONTROLS(conlist), conlist.size(), \
        nullptr, down_cast<decl_stmt_t>(assign), nullptr)
#define FORALLSINGLE2(conlist, mask, assign, l) make_ForAllSingle_t(p.m_a, l, \
        0, nullptr, CONCURRENT_CONTROLS(conlist), conlist.size(), \
        EXPR(mask), down_cast<decl_stmt_t>(assign), nullptr)

#define CONCURRENT_CONTROL1(t, i, a, b, l) \
    make_ConcurrentControl_t(p.m_a, l, \
        ((t) ? \
            LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::decl_attribute_t>((LCompilers::LFortran::AST::ast_t*)(t)) \
            : nullptr), \
        name2char(i), EXPR(a), EXPR(b), nullptr)

#define CONCURRENT_CONTROL2(t, i, a, b, c, l) \
    make_ConcurrentControl_t(p.m_a, l, \
        ((t) ? \
            LCompilers::LFortran::AST::down_cast<LCompilers::LFortran::AST::decl_attribute_t>((LCompilers::LFortran::AST::ast_t*)(t)) \
            : nullptr), \
        name2char(i), EXPR(a), EXPR(b), EXPR(c))


#define CONCURRENT_LOCAL(var_list, l) make_ConcurrentLocal_t(p.m_a, l, \
        REDUCE_ARGS(p.m_a, var_list), var_list.size())

#define CONCURRENT_LOCAL_INIT(var_list, l) make_ConcurrentLocalInit_t(p.m_a, l,\
        REDUCE_ARGS(p.m_a, var_list), var_list.size())

#define CONCURRENT_SHARED(var_list, l) make_ConcurrentShared_t(p.m_a, l,\
        REDUCE_ARGS(p.m_a, var_list), var_list.size())

#define CONCURRENT_DEFAULT(l) make_ConcurrentDefault_t(p.m_a, l)

#define CONCURRENT_REDUCE(op, var_list, l) make_ConcurrentReduce_t(p.m_a, l, \
        op, \
        REDUCE_ARGS(p.m_a, var_list), var_list.size())

#define REDUCE_OP_TYPE_ADD(l) reduce_opType::ReduceAdd
#define REDUCE_OP_TYPE_MUL(l) reduce_opType::ReduceMul
#define REDUCE_OP_TYPE_ID(id, l) convert_id_to_reduce_type(l, id, p.diag)
#define REDUCE_OP_TYPE_INVALID (reduce_opType)-1

#define VAR_SYM_DECL1(id, l)         DECL3(p.m_a, id, nullptr, nullptr)
#define VAR_SYM_DECL2(id, e, l)      DECL3(p.m_a, id, nullptr, EXPR(e))
#define VAR_SYM_DECL3(id, a, l)      DECL3(p.m_a, id, &a, nullptr)
#define VAR_SYM_DECL4(id, a, e, l)   DECL3(p.m_a, id, &a, EXPR(e))
// TODO: Extend AST to express a => b()
#define VAR_SYM_DECL5(id, e, l)      DECL3(p.m_a, id, nullptr, EXPR(e))
// TODO: Extend AST to express a(:) => b()
#define VAR_SYM_DECL6(id, a, e, l)   DECL3(p.m_a, id, &a, EXPR(e))
#define VAR_SYM_DECL7(l)             DECL2c(p.m_a, l)

#define ARRAY_COMP_DECL_0i0(a,l)     DIM1(p.m_a, l, nullptr, EXPR(a), nullptr, 0)
#define ARRAY_COMP_DECL_001(l)       DIM1(p.m_a, l, nullptr, nullptr, EXPR(INT1(l)), 0)
#define ARRAY_COMP_DECL_a01(a,l)     DIM1(p.m_a, l, EXPR(a), nullptr, EXPR(INT1(l)), 0)
#define ARRAY_COMP_DECL_0b1(b,l)     DIM1(p.m_a, l, nullptr, EXPR(b), EXPR(INT1(l)), 0)
#define ARRAY_COMP_DECL_ab1(a,b,l)   DIM1(p.m_a, l, EXPR(a), EXPR(b), EXPR(INT1(l)), 0)
#define ARRAY_COMP_DECL_00c(c,l)     DIM1(p.m_a, l, nullptr, nullptr, EXPR(c), 0)
#define ARRAY_COMP_DECL_a0c(a,c,l)   DIM1(p.m_a, l, EXPR(a), nullptr, EXPR(c), 0)
#define ARRAY_COMP_DECL_0bc(b,c,l)   DIM1(p.m_a, l, nullptr, EXPR(b), EXPR(c), 0)
#define ARRAY_COMP_DECL_abc(a,b,c,l) DIM1(p.m_a, l, EXPR(a), EXPR(b), EXPR(c), 0)
#define ARRAY_COMP_DECL_label(x, l)   DIM1(p.m_a, l, nullptr, nullptr, nullptr, x.int_n.n);

#define ARRAY_COMP_DECL1k(id, a, l)   DIM1k(p.m_a, l, id, EXPR(INT1(l)), EXPR(a))

#define ARRAY_COMP_DECL1d(a, l)       DIM1d(p.m_a, l, EXPR(INT1(l)), EXPR(a))
#define ARRAY_COMP_DECL2d(a, b, l)    DIM1d(p.m_a, l, EXPR(a), EXPR(b))
#define ARRAY_COMP_DECL3d(a, l)       DIM1d(p.m_a, l, EXPR(a), nullptr)
#define ARRAY_COMP_DECL4d(b, l)       DIM1d(p.m_a, l, nullptr, EXPR(b))
#define ARRAY_COMP_DECL5d(l)          DIM1d(p.m_a, l, nullptr, nullptr)
#define ARRAY_COMP_DECL6d(l)          DIM1d_type(p.m_a, l, nullptr, DimensionStar)
#define ARRAY_COMP_DECL7d(a, l)       DIM1d_type(p.m_a, l, EXPR(a), DimensionStar)
#define ARRAY_COMP_DECL8d(l)          DIM1d_type(p.m_a, l, nullptr, AssumedRank)

#define COARRAY_COMP_DECL1d(a, l)       CODIM1d(p.m_a, l, EXPR(INT1(l)), EXPR(a))
#define COARRAY_COMP_DECL2d(a, b, l)    CODIM1d(p.m_a, l, EXPR(a), EXPR(b))
#define COARRAY_COMP_DECL3d(a, l)       CODIM1d(p.m_a, l, EXPR(a), nullptr)
#define COARRAY_COMP_DECL4d(b, l)       CODIM1d(p.m_a, l, nullptr, EXPR(b))
#define COARRAY_COMP_DECL5d(l)          CODIM1d(p.m_a, l, nullptr, nullptr)
#define COARRAY_COMP_DECL6d(l)          CODIM1d_star(p.m_a, l, nullptr)
#define COARRAY_COMP_DECL7d(a, l)       CODIM1d_star(p.m_a, l, EXPR(a))

#define COARRAY_COMP_DECL_0i0(a,l)     CODIM1(p.m_a, l, nullptr, EXPR(a))
#define COARRAY_COMP_DECL_001(l)       CODIM1(p.m_a, l, \
        nullptr, nullptr)
#define COARRAY_COMP_DECL_a01(a,l)     CODIM1(p.m_a, l, \
        EXPR(a), nullptr)
#define COARRAY_COMP_DECL_0b1(b,l)     CODIM1(p.m_a, l, \
        nullptr, EXPR(b))
#define COARRAY_COMP_DECL_ab1(a,b,l)   CODIM1(p.m_a, l, \
        EXPR(a), EXPR(b))

#define COARRAY_COMP_DECL1k(id, a, l)   CODIM1k(p.m_a, l, \
        id, EXPR(INT1(l)), EXPR(a))
#define COARRAY_COMP_DECL_star(l)       CODIM1star(p.m_a, l)
#define COARRAY_COMP_DECL_astar(a, l)   CODIM1astar(p.m_a, l, EXPR(a))

#define VARMOD(a, l) make_Attribute_t(p.m_a, l, \
        a.c_str(p.m_a), \
        /*args*/ nullptr, \
        /*n_args*/ 0, \
        nullptr, \
        0)

#define VARMOD2(a, b, l) make_Attribute_t(p.m_a, l, \
        a.c_str(p.m_a), \
        /*args*/ ATTR_ARG(p.m_a, l, b), \
        /*n_args*/ 1, \
        nullptr, \
        0)

#define FN_MOD1(a, l) make_FnMod_t(p.m_a, l, \
        a->string.c_str(p.m_a))

#define FN_MOD_PURE(l) make_Attribute_t(p.m_a, l, \
        nullptr, \
        /*args*/ nullptr, \
        /*n_args*/ 0, \
        nullptr, \
        0)

#define FN_MOD_ELEMENTAL(l) make_Attribute_t(p.m_a, l, \
        nullptr, \
        /*args*/ nullptr, \
        /*n_args*/ 0, \
        nullptr, \
        0)

#define FN_MOD_RECURSIVE(l) make_Attribute_t(p.m_a, l, \
        nullptr, \
        /*args*/ nullptr, \
        /*n_args*/ 0, \
        nullptr, \
        0)

#define FN_MOD_MODULE(l) make_Attribute_t(p.m_a, l, \
        nullptr, \
        /*args*/ nullptr, \
        /*n_args*/ 0, \
        nullptr, \
        0)

#define FN_MOD_IMPURE(l) make_Attribute_t(p.m_a, l, \
        nullptr, \
        /*args*/ nullptr, \
        /*n_args*/ 0, \
        nullptr, \
        0)

LCompilers::Str Str_from_string(Allocator &al, const std::string &s) {
        LCompilers::Str r;
        r.from_str(al, s);
        return r;
}

#define VARMOD3(a, l) make_Attribute_t(p.m_a, l, \
        a.c_str(p.m_a), \
        /*args*/ ATTR_ARG(p.m_a, l, Str_from_string(p.m_a, "inout")), \
        /*n_args*/ 1, \
        nullptr, \
        0)

#define VARMOD_DIM(a, b, l) make_Attribute_t(p.m_a, l, \
        a.c_str(p.m_a), \
        /*args*/ nullptr, \
        /*n_args*/ 0, \
        b.p, \
        b.size())

ast_t* FUNCCALLORARRAY0(Allocator &al, const ast_t *id,
        const Vec<struct_member_t> &member,
        const Vec<FnArg> &args,
        const Vec<FnArg> &subargs,
        const Vec<ast_t*> &temp_args,
        Location &l) {
    size_t n_kw = count_keywords(args);
    size_t n_subkw = count_keywords(subargs);
    Vec<fnarg_t> v;
    reserve_exact(al, v, args.size() - n_kw);
    Vec<keyword_t> v2;
    reserve_exact(al, v2, n_kw + n_subkw);
    for (auto &item : args) {
        if (item.keyword) {
            v2.push_back(al, item.kw);
        } else {
            v.push_back(al, item.arg);
        }
    }
    Vec<fnarg_t> v1;
    reserve_exact(al, v1, subargs.size() - n_subkw);
    for (auto &item : subargs) {
        if (item.keyword) {
            v2.push_back(al, item.kw);
        } else {
            v1.push_back(al, item.arg);
        }
    }
    Vec<decl_attribute_t*> v3;
    reserve_exact(al, v3, temp_args.size());
    for (size_t i=0; i<temp_args.size(); i++) {
        v3.push_back(al, down_cast<decl_attribute_t>(temp_args[i]));
    }
    return make_FuncCallOrArray_t(al, l,
        /*char* a_func*/ name2char(id),
        /* struct_member_t* */member.p, /* size_t */member.size(),
        /*fnarg_t* a_args*/ v.p, /*size_t n_args*/ v.size(),
        /*keyword_t* a_keywords*/ v2.p, /*size_t n_keywords*/ v2.size(),
        /*fnarg_t* a_subargs*/ v1.p , /*size_t n_subargs*/ v1.size(),
        /*m_temp_args*/ v3.p, /*n_temp_args*/ v3.size());
}
#define FUNCCALLORARRAY(id, args, l) FUNCCALLORARRAY0(p.m_a, id, empty5(), \
        args, empty1(), empty_vecast(), l)
#define FUNCCALLORARRAY2(members, id, args, l) FUNCCALLORARRAY0(p.m_a, id, \
        members, args, empty1(), empty_vecast(), l)
#define FUNCCALLORARRAY3(id, args, subargs, l) FUNCCALLORARRAY0(p.m_a, id, \
        empty5(), args, subargs, empty_vecast(), l)
#define FUNCCALLORARRAY4(mem, id, args, subargs, l) FUNCCALLORARRAY0(p.m_a, id, \
        mem, args, subargs, empty_vecast(), l)
#define FUNCCALLORARRAY5(id, args, temp_args, l) FUNCCALLORARRAY0(p.m_a, id, empty5(), \
        args, empty1(), temp_args, l)

ast_t* SUBSTRING_(Allocator &al, const StrPrefix &str,
        const Vec<FnArg> &args, Location &l, LCompilers::diag::Diagnostics &diagnostics) {
    Vec<fnarg_t> v;
    v.reserve(al, args.size());
    for (auto &item : args) {
        if(item.keyword) {
            diagnostics.add(LCompilers::diag::Diagnostic(
                "Keyword Assignment is not allowed in Character Substring",
                LCompilers::diag::Level::Error, LCompilers::diag::Stage::Parser, {LCompilers::diag::Label("", {l})}));
        }
        v.push_back(al, item.arg);
    }
    return make_Substring_t(al, l, str.str_s.c_str(al), v.p, v.size());
}

#define SUBSTRING(str, args, l) SUBSTRING_(p.m_a, str, args, l, p.diag)

ast_t* COARRAY(Allocator &al, const ast_t *id,
        const Vec<struct_member_t> &member,
        const Vec<FnArg> &args, const Vec<CoarrayArg> &coargs,
        Location &l) {
    Vec<fnarg_t> fn;
    fn.reserve(al, args.size());
    Vec<keyword_t> fnkw;
    fnkw.reserve(al, args.size());
    for (auto &item : args) {
        if (item.keyword) {
            fnkw.push_back(al, item.kw);
        } else {
            fn.push_back(al, item.arg);
        }
    }
    Vec<coarrayarg_t> coarr;
    coarr.reserve(al, coargs.size());
    Vec<keyword_t> coarrkw;
    coarrkw.reserve(al, coargs.size());
    for (auto &item : coargs) {
        if (item.keyword) {
            coarrkw.push_back(al, item.kw);
        } else {
            coarr.push_back(al, item.arg);
        }
    }
    return make_CoarrayRef_t(al, l,
        /*char* a_func*/ name2char(id),
        /* struct_member_t* */member.p, /* size_t */member.size(),
        /*fnarg_t* */ fn.p, /*size_t */ fn.size(),
        /*keyword_t* */ fnkw.p, /*size_t */ fnkw.size(),
        /*coarrayarg_t* */ coarr.p, /*size_t s*/ coarr.size(),
        /*keyword_t* */ coarrkw.p, /*size_t */ coarrkw.size());
}
#define COARRAY1(id, coargs, l) COARRAY(p.m_a, id, \
        empty5(), empty1(), coargs, l)
#define COARRAY2(id, args, coargs, l) COARRAY(p.m_a, id, \
        empty5(), args, coargs, l)
#define COARRAY3(mem, id, coargs, l) COARRAY(p.m_a, id, \
        mem, empty1(), coargs, l)
#define COARRAY4(mem, id, args, coargs, l) COARRAY(p.m_a, id, \
        mem, args, coargs, l)

#define SELECT(cond, trivia, body_end, l) \
    STMT_END(make_Select_t(p.m_a, l, 0, nullptr, \
        EXPR(cond), \
        CASE_STMTS(SBE_STMTS(body_end)), SBE_STMTS(body_end).size(), \
        trivia_cast(trivia), nullptr), \
        SBE_END_LABEL(body_end), SBE_END_LOC(body_end))

#define CASE_STMT(cond, trivia, body, l) make_CaseStmt_t(p.m_a, l, \
        VEC_CAST(cond, case_cond), cond.size(), \
        trivia_cast(trivia), STMTS(body), body.size())
#define CASE_STMT_DEFAULT(trivia, body, l) make_CaseStmt_Default_t(p.m_a, l, \
        trivia_cast(trivia), STMTS(body), body.size())

#define CASE_EXPR(cond, l) make_CaseCondExpr_t(p.m_a, l, EXPR(cond))
#define CASE_RANGE1(cond, l) make_CaseCondRange_t(p.m_a, l, EXPR(cond), nullptr)
#define CASE_RANGE2(cond, l) make_CaseCondRange_t(p.m_a, l, nullptr, EXPR(cond))
#define CASE_RANGE3(cond1, cond2, l) make_CaseCondRange_t(p.m_a, l, \
        EXPR(cond1), EXPR(cond2))

#define SELECT_RANK1(sel, trivia, body_end, l) \
    STMT_END(make_SelectRank_t(p.m_a, l, 0, nullptr, \
        nullptr, EXPR(sel), RANK_STMTS(SBE_STMTS(body_end)), \
        SBE_STMTS(body_end).size(), trivia_cast(trivia), nullptr), \
        SBE_END_LABEL(body_end), SBE_END_LOC(body_end))
#define SELECT_RANK2(assoc, sel, trivia, body_end, l) \
    STMT_END(make_SelectRank_t(p.m_a, l, \
        0, nullptr, name2char(assoc), EXPR(sel), \
        RANK_STMTS(SBE_STMTS(body_end)), SBE_STMTS(body_end).size(), \
        trivia_cast(trivia), nullptr), \
        SBE_END_LABEL(body_end), SBE_END_LOC(body_end))

#define RANK_EXPR(e, trivia, body, l) make_RankExpr_t(p.m_a, l, \
        EXPR(e), trivia_cast(trivia), STMTS(body), body.size())
#define RANK_STAR(trivia, body, l) make_RankStar_t(p.m_a, l, trivia_cast(trivia), \
        STMTS(body), body.size())
#define RANK_DEFAULT(trivia, body, l) make_RankDefault_t(p.m_a, l, trivia_cast(trivia), \
        STMTS(body), body.size())

#define SELECT_TYPE1(sel, trivia, body_end, l) \
    STMT_END(make_SelectType_t(p.m_a, l, 0, nullptr, \
        nullptr, EXPR(sel), TYPE_STMTS(SBE_STMTS(body_end)), \
        SBE_STMTS(body_end).size(), trivia_cast(trivia), nullptr), \
        SBE_END_LABEL(body_end), SBE_END_LOC(body_end))
#define SELECT_TYPE2(id, sel, trivia, body_end, l) \
    STMT_END(make_SelectType_t(p.m_a, l, 0, nullptr, \
        name2char(id), EXPR(sel), \
        TYPE_STMTS(SBE_STMTS(body_end)), SBE_STMTS(body_end).size(), \
        trivia_cast(trivia), nullptr), \
        SBE_END_LABEL(body_end), SBE_END_LOC(body_end))

#define TYPE_STMTNAME(x, trivia, body, l) make_TypeStmtName_t(p.m_a, l, \
        x.c_str(p.m_a), trivia_cast(trivia), STMTS(body), body.size())
#define TYPE_STMTVAR(vartype, trivia, body, l) make_TypeStmtType_t(p.m_a, l, \
        down_cast<decl_attribute_t>(vartype), trivia_cast(trivia), STMTS(body), body.size())
#define CLASS_STMT(id, trivia, body, l) make_ClassStmt_t(p.m_a, l, \
        name2char(id), trivia_cast(trivia), STMTS(body), body.size())
#define CLASS_DEFAULT(trivia, body, l) make_ClassDefault_t(p.m_a, l, \
        trivia_cast(trivia), STMTS(body), body.size())

#define USE1(nature, mod, trivia, l) make_Use_t(p.m_a, l, \
        VEC_CAST(nature, decl_attribute), nature.size(), name2char(mod), \
        nullptr, 0, false, trivia_cast(trivia))
#define USE2(nature, mod, syms, trivia, l) make_Use_t(p.m_a, l, \
        VEC_CAST(nature, decl_attribute), nature.size(), name2char(mod), \
        USE_SYMBOLS(syms), syms.size(), true, \
        trivia_cast(trivia))
#define USE3(nature, mod, trivia, l) make_Use_t(p.m_a, l, \
        VEC_CAST(nature, decl_attribute), nature.size(), name2char(mod), \
        nullptr, 0, true, trivia_cast(trivia))
#define USE4(nature, mod, syms, trivia, l) make_Use_t(p.m_a, l, \
        VEC_CAST(nature, decl_attribute), nature.size(), name2char(mod), \
        USE_SYMBOLS(syms), syms.size(), false, \
        trivia_cast(trivia))

#define USE_SYMBOL1(x, l) make_UseSymbol_t(p.m_a, l, \
        name2char(x), nullptr)
#define USE_SYMBOL2(x, y, l) make_UseSymbol_t(p.m_a, l, \
        name2char(y), name2char(x))
#define USE_ASSIGNMENT(l) make_UseAssignment_t(p.m_a, l)
#define INTRINSIC_OPERATOR(op, l) make_IntrinsicOperator_t(p.m_a, l, op)
#define DEFINED_OPERATOR(optype, l) make_DefinedOperator_t(p.m_a, l, \
        def_op_to_str(p.m_a, optype))
#define RENAME_OPERATOR(op1, op2, l) make_RenameOperator_t(p.m_a, l, \
        def_op_to_str(p.m_a, op1), def_op_to_str(p.m_a, op2))
#define USE_WRITE(x, l) make_UseWrite_t(p.m_a, l, name2char(x))
#define USE_READ(x, l) make_UseRead_t(p.m_a, l, name2char(x))

ast_t* MODULE2(Allocator &al, const Location &a_loc, char* a_name,
        trivia_t* a_trivia, Vec<ast_t*> decl_stmts, program_unit_t** a_contains,
        size_t n_contains, LCompilers::diag::Diagnostics &diag,
        Location* a_start_name = nullptr, Location* a_end_name = nullptr) {

check_decl_order(decl_stmts, DeclContext::Module, diag);

return make_Module_t(al, a_loc,
        /*name*/ a_name,
        a_trivia,
        /*items*/ DECLS(decl_stmts),
        /*n_items*/ decl_stmts.size(),
        /*contains*/ a_contains,
        /*n_contains*/ n_contains,
        /*m_start_name*/ a_start_name,
        /*m_end_name*/ a_end_name);

}

#define MODULE(name, trivia, decl_stmts, contains, name_opt, l) \
    MODULE2(p.m_a, l, \
        /*name*/ name2char_with_check(name, name_opt, l, "module", p.diag), \
        trivia_cast(trivia), \
        decl_stmts, \
        /*contains*/ CONTAINS(contains), \
        /*n_contains*/ contains.size(), p.diag, \
        /*start_name*/ &(name->loc), \
        /*end_name*/ &(name_opt->loc))

ast_t* SUBMODULE2(Allocator &al, const Location &a_loc, char* a_id,
        char* a_parent_name, char* a_name, trivia_t* a_trivia,
        Vec<ast_t*> decl_stmts, program_unit_t** a_contains,
        size_t n_contains, LCompilers::diag::Diagnostics &diag,
        Location* a_start_name = nullptr, Location* a_end_name = nullptr) {

check_decl_order(decl_stmts, DeclContext::Module, diag);

return make_Submodule_t(al, a_loc,
        /*id*/ a_id,
        /*a_parent_name*/ a_parent_name,
        /*name*/ a_name,
        a_trivia,
        /*items*/ DECLS(decl_stmts),
        /*n_items*/ decl_stmts.size(),
        /*contains*/ a_contains,
        /*n_contains*/ n_contains,
        /*m_start_name*/ a_start_name,
        /*m_end_name*/ a_end_name);
}


#define SUBMODULE(id, name, trivia, decl_stmts, contains, name_opt, l) \
    SUBMODULE2(p.m_a, l, \
        name2char(id), \
        nullptr, \
        /*name*/ name2char_with_check(name, name_opt, l, "submodule", p.diag), \
        trivia_cast(trivia), \
        decl_stmts, \
        /*contains*/ CONTAINS(contains), \
        /*n_contains*/ contains.size(), p.diag, \
        /*start_name*/ &(name->loc), \
        /*end_name*/ &(name_opt->loc))

#define SUBMODULE1(id, parent_name, name, trivia, decl_stmts, contains, \
        name_opt, l) SUBMODULE2(p.m_a, l, \
        name2char(id), \
        name2char(parent_name), \
        /*name*/ name2char_with_check(name, name_opt, l, "submodule", p.diag), \
        trivia_cast(trivia), \
        decl_stmts, \
        /*contains*/ CONTAINS(contains), \
        /*n_contains*/ contains.size(), p.diag, \
        /*start_name*/ &(name->loc), \
        /*end_name*/ &(name_opt->loc))

ast_t* BLOCKDATA2(Allocator &al, const Location &l, char* a_name,
        trivia_t* a_trivia, Vec<ast_t*> decl_stmts,
        LCompilers::diag::Diagnostics &diag) {
    check_decl_order(decl_stmts, DeclContext::BlockData, diag);
    return make_BlockData_t(al, l, a_name, a_trivia,
        DECLS(decl_stmts), decl_stmts.size());
}

#define BLOCKDATA(trivia, decl_stmts, l) BLOCKDATA2(p.m_a, l, nullptr, \
        trivia_cast(trivia), decl_stmts, p.diag)
#define BLOCKDATA1(name, trivia, decl_stmts, l) BLOCKDATA2(p.m_a, l, \
        name2char(name), trivia_cast(trivia), decl_stmts, p.diag)

#define INTERFACE_HEADER(l) make_InterfaceHeader_t(p.m_a, l)
#define INTERFACE_HEADER_NAME(id, l) make_InterfaceHeaderName_t(p.m_a, l, \
        name2char(id))
#define INTERFACE_HEADER_ASSIGNMENT(l) make_InterfaceHeaderAssignment_t(p.m_a, l)
#define INTERFACE_HEADER_OPERATOR(op, l) make_InterfaceHeaderOperator_t(p.m_a, l, op)
#define INTERFACE_HEADER_DEFOP(op, l) make_InterfaceHeaderDefinedOperator_t( \
        p.m_a, l, def_op_to_str(p.m_a, op))
#define ABSTRACT_INTERFACE_HEADER(l) make_AbstractInterfaceHeader_t(p.m_a, l)
#define DEFERRED_INTERFACE_HEADER(l) make_DeferredInterfaceHeader_t(p.m_a, l)
#define INTERFACE_HEADER_WRITE(x, l) make_InterfaceHeaderWrite_t(p.m_a, l, name2char(x))
#define INTERFACE_HEADER_READ(x, l) make_InterfaceHeaderRead_t(p.m_a, l, name2char(x))

#define OPERATOR(op, l) intrinsicopType::op
#define OPERATOR_INVALID(l) (intrinsicopType)-1

#define INTERFACE(header, trivia, contains, l) make_Interface_t(p.m_a, l, \
        down_cast<interface_header_t>(header), \
        trivia_cast(trivia), \
        INTERFACE_ITEMS(contains), contains.size())
#define INTERFACE_MODULE_PROC1(fn_mod, names, trivia, l) \
        make_InterfaceModuleProcedure_t(p.m_a, l, \
        REDUCE_ARGS(p.m_a, names), names.size(), \
        VEC_CAST(fn_mod, decl_attribute), fn_mod.size(), \
        trivia_cast(trivia))
#define INTERFACE_MODULE_PROC(names, trivia, l) \
        make_InterfaceModuleProcedure_t(p.m_a, l, \
        REDUCE_ARGS(p.m_a, names), names.size(), nullptr, 0, \
        trivia_cast(trivia))
#define INTERFACE_PROC(proc, l) \
        make_InterfaceProc_t(p.m_a, l, \
        down_cast<program_unit_t>(proc))

#define DERIVED_TYPE(attr, name, trivia, decl, contains, l) make_DerivedType_t(p.m_a, l, \
        name2char(name), nullptr, 0, \
        trivia_cast(trivia), \
        VEC_CAST(attr, decl_attribute), attr.size(),  \
        DECLS(decl), decl.size(), \
        VEC_CAST(contains, procedure_decl), contains.size())
#define DERIVED_TYPE1(attr, name, namelist, trivia, decl, contains, l) \
        make_DerivedType_t(p.m_a, l, name2char(name), \
        REDUCE_ARGS(p.m_a, namelist), namelist.size(), \
        trivia_cast(trivia), \
        VEC_CAST(attr, decl_attribute), attr.size(),  \
        DECLS(decl), decl.size(), \
        VEC_CAST(contains, procedure_decl), contains.size())

#define UNION_TYPE(attr, name, trivia, decl, l) make_Union_t(p.m_a, l, \
        name2char(name), \
        trivia_cast(trivia), \
        VEC_CAST(attr, decl_attribute), attr.size(), \
        DECLS(decl), decl.size())

ast_t* TYPEPARAMETER0(Allocator &al,
        const ast_t *attr,
        ast_t **extra_attrs,
        size_t n_extra_attrs,
        const ast_t *id,
        const ast_t *trivia,
        Location &l) {
    Vec<decl_attribute_t*> v;
    v.reserve(al, 1 + n_extra_attrs);
    v.push_back(al, down_cast<decl_attribute_t>(attr));
    for (size_t i = 0; i < n_extra_attrs; i++) {
        v.push_back(al, down_cast<decl_attribute_t>(extra_attrs[i]));
    }
    return make_DerivedType_t(al, l,
        name2char(id), nullptr, 0, trivia_cast(trivia), v.p, v.size(),
        nullptr, 0, nullptr, 0);
}

// A `deferred type [, deferred-type-attr-list] :: t1, t2` statement (F2028
// R1616) declares one deferred type argument per name, each of which becomes
// its own DerivedType node whose first attribute is `deferred`, followed by the
// deferred-type-attrs (R1617: `abstract` or `extensible`) of the statement.
// Each node is located at its own name, so that diagnostics about one declared
// type (a redeclaration, for example) point at that name only, exactly like the
// individual names of an `integer :: a, b` declaration. The attributes and the
// trivia (the comments following the statement) belong to the statement as a
// whole: the `deferred` attribute keeps the statement location and the trivia
// is attached to the last node only.
Vec<ast_t*> DEFERRED_TYPES(Allocator &al,
        ast_t **attrs,
        size_t n_attrs,
        const Vec<ast_t*> &names,
        const ast_t *trivia,
        Location &l) {
    Vec<ast_t*> types;
    types.reserve(al, names.size());
    for (size_t i = 0; i < names.size(); i++) {
        const ast_t *t = (i + 1 == names.size()) ? trivia : nullptr;
        types.push_back(al, TYPEPARAMETER0(al,
            make_SimpleAttribute_t(al, l, simple_attributeType::AttrDeferred),
            attrs, n_attrs, names[i], t, names[i]->loc));
    }
    return types;
}

// A `deferred procedure (iface) :: p, q` statement (F2028 R1622) declares one
// deferred procedure argument per name, all sharing the interface named by
// `iface`. The names are stored as an `arg` list, like the deferred-arg-name-list
// of a REQUIREMENT, so that each name keeps its own location and a diagnostic
// about one declared name points at that name only.
// The location a statement's rule reports spans the statement separator that
// closes it too; SPAN() narrows a diagnostic to the statement itself.
static inline Location SPAN(const Location &first, const Location &last) {
    Location l;
    l.first = first.first;
    l.last = last.last;
    return l;
}

#define DEFERRED_PROCEDURE(iface, names, trivia, l) \
        make_DeferredProcedure_t(p.m_a, l, \
        name2char(iface), ARGS(p.m_a, names), names.size(), \
        trivia_cast(trivia))

// A `deferred <type>, <attrs> :: <entities>` statement (F2028 R1618) declares
// deferred constants. It is an ordinary type declaration statement carrying one
// extra attribute, so it reuses the `Declaration` node: the only difference from
// `integer, parameter :: x` is the `deferred` attribute, which is prepended to
// the attribute list so that the semantic stage recognises the statement from
// the attributes alone, exactly as `deferred type ::` is recognised by the
// `deferred` attribute on a `DerivedType` node. Keeping one node type means the
// statement ordering rules (F2018 R508), the declaration visitors and the
// `--show-ast` output need no special case for it.
ast_t* DEFERRED_CONST_DECL(Allocator &al,
        ast_t *vartype,
        const Vec<ast_t*> &attrs,
        const Vec<var_sym_t> &syms,
        ast_t *trivia,
        Location &l) {
    Vec<decl_attribute_t*> v;
    v.reserve(al, attrs.size() + 1);
    v.push_back(al, down_cast<decl_attribute_t>(
        make_SimpleAttribute_t(al, l, simple_attributeType::AttrDeferred)));
    for (size_t i=0; i < attrs.size(); i++) {
        v.push_back(al, down_cast<decl_attribute_t>(attrs[i]));
    }
    return make_Declaration_t(al, l, down_cast<decl_attribute_t>(vartype),
        v.p, v.size(), syms.p, syms.size(), trivia_cast(trivia));
}

// The same statement with no attribute list at all, `deferred integer :: n`.
// C1618 requires the PARAMETER attribute, so this always ends in a diagnostic,
// but it is parsed so that the message can say which attribute is missing.
ast_t* DEFERRED_CONST_DECL_NOATTR(Allocator &al,
        ast_t *vartype,
        const Vec<var_sym_t> &syms,
        ast_t *trivia,
        Location &l) {
    Vec<ast_t*> empty;
    empty.reserve(al, 0);
    return DEFERRED_CONST_DECL(al, vartype, empty, syms, trivia, l);
}

// Appends all `items` at the end of `list`; used by declaration statements
// that expand into more than one AST node.
Vec<ast_t*> LIST_EXTEND(Allocator &al, Vec<ast_t*> list,
        const Vec<ast_t*> &items) {
    for (size_t i = 0; i < items.size(); i++) {
        list.push_back(al, items[i]);
    }
    return list;
}

ast_t* TEMPLATE2(Allocator &al, const Location &l, char* a_name,
        char** a_namelist, size_t n_namelist, Vec<ast_t*> decl_stmts,
        program_unit_t** a_contains, size_t n_contains,
        LCompilers::diag::Diagnostics &diag) {
    check_decl_order(decl_stmts, DeclContext::Template, diag);
    return make_Template_t(al, l, a_name, a_namelist, n_namelist,
        /*items*/ DECLS(decl_stmts), /*n_items*/ decl_stmts.size(),
        /*contains*/ a_contains, /*n_contains*/ n_contains);
}

// R1626 `instantiate :: local-name => templated-subp-name {args}`. A templated
// subprogram is held in an implicit template of the same name, so instantiating
// it under a local name is the same as instantiating that template while
// renaming its single subprogram, i.e. `{args}, only: local-name => name`.
ast_t* INSTANTIATE_SUBP2(Allocator &al, const Location &l, char* a_name,
        char* a_local_name, decl_attribute_t** a_args, size_t n_args) {
    Vec<ast_t*> syms;
    syms.reserve(al, 1);
    syms.push_back(al, make_UseSymbol_t(al, l, a_name, a_local_name));
    return make_Instantiate_t(al, l, a_name, a_args, n_args,
        VEC_CAST(syms, use_symbol), syms.size());
}

// R1636 takes exactly one requirement-name, but AST::Require stores a list of
// them, so wrap the single requirement into a one element list.
ast_t* REQUIRE2(Allocator &al, const Location &l, ast_t* a_req) {
    Vec<ast_t*> reqs;
    reqs.reserve(al, 1);
    reqs.push_back(al, a_req);
    return make_Require_t(al, l, VEC_CAST(reqs, unit_require), reqs.size());
}

ast_t* REQUIREMENT2(Allocator &al, const Location &l, char* a_name,
        arg_t* a_namelist, size_t n_namelist, Vec<ast_t*> decl_stmts,
        LCompilers::diag::Diagnostics &diag) {
    check_decl_order(decl_stmts, DeclContext::Template, diag);
    return make_Requirement_t(al, l, a_name, a_namelist, n_namelist,
        DECLS(decl_stmts), decl_stmts.size(), nullptr, 0);
}

#define TEMPLATE(name, namelist, decl_stmts, contains, name_opt, l) \
        TEMPLATE2(p.m_a, l, \
        name2char_with_check(name, name_opt, l, "template", p.diag), \
        REDUCE_ARGS(p.m_a, namelist), namelist.size(), \
        decl_stmts, \
        /*contains*/ CONTAINS(contains), /*n_contains*/ contains.size(), p.diag)
#define REQUIREMENT(name, namelist, decl_stmts, name_opt, l) \
        REQUIREMENT2(p.m_a, l, \
        name2char_with_check(name, name_opt, l, "requirement", p.diag), \
        ARGS(p.m_a, namelist), namelist.size(), \
        decl_stmts, p.diag)
#define REQUIRE(req, l) REQUIRE2(p.m_a, l, req)
#define UNIT_REQUIRE(name, namelist, l) \
        make_UnitRequire_t(p.m_a, l, name2char(name), \
        VEC_CAST(namelist, decl_attribute), namelist.size())
#define INSTANTIATE1(name, args, l) \
        make_Instantiate_t(p.m_a, l, name2char(name), \
        VEC_CAST(args, decl_attribute), args.size(), \
        nullptr, 0)
#define INSTANTIATE2(name, args, syms, l) \
        make_Instantiate_t(p.m_a, l, name2char(name), \
        VEC_CAST(args, decl_attribute), args.size(), \
        USE_SYMBOLS(syms), syms.size())
#define INSTANTIATE_SUBP(name, local_name, args, l) \
        INSTANTIATE_SUBP2(p.m_a, l, name2char(name), name2char(local_name), \
        VEC_CAST(args, decl_attribute), args.size())

#define DERIVED_TYPE_PROC(attr, syms, trivia, l) make_DerivedTypeProc_t(p.m_a, l, \
        nullptr, VEC_CAST(attr, decl_attribute), attr.size(), \
        USE_SYMBOLS(syms), syms.size(), \
        trivia_cast(trivia))
#define DERIVED_TYPE_PROC1(name, attr, syms, trivia, l) make_DerivedTypeProc_t(p.m_a, l, \
        name2char(name), VEC_CAST(attr, decl_attribute), attr.size(), \
        USE_SYMBOLS(syms), syms.size(), \
        trivia_cast(trivia))
#define GENERIC_OPERATOR(attr, optype, namelist, trivia, l) make_GenericOperator_t(p.m_a, l, \
        VEC_CAST(attr, decl_attribute), attr.size(), \
        optype, REDUCE_ARGS(p.m_a, namelist), namelist.size(), \
        trivia_cast(trivia))
#define GENERIC_DEFOP(attr, optype, namelist, trivia, l) make_GenericDefinedOperator_t( \
        p.m_a, l, VEC_CAST(attr, decl_attribute), attr.size(), \
        def_op_to_str(p.m_a, optype), \
        REDUCE_ARGS(p.m_a, namelist), namelist.size(), \
        trivia_cast(trivia))
#define GENERIC_ASSIGNMENT(attr, namelist, trivia, l) make_GenericAssignment_t(p.m_a, l, \
        VEC_CAST(attr, decl_attribute), attr.size(), \
        REDUCE_ARGS(p.m_a, namelist), namelist.size(), \
        trivia_cast(trivia))
#define GENERIC_NAME(attr, name, namelist, trivia, l) make_GenericName_t(p.m_a, l, \
        VEC_CAST(attr, decl_attribute), attr.size(), \
        name2char(name), REDUCE_ARGS(p.m_a, namelist), namelist.size(), \
        trivia_cast(trivia))
#define GENERIC_WRITE(attr, id, namelist, trivia, l) make_GenericWrite_t(p.m_a, l, \
        VEC_CAST(attr, decl_attribute), attr.size(), name2char(id), \
        REDUCE_ARGS(p.m_a, namelist), namelist.size(), \
        trivia_cast(trivia))
#define GENERIC_READ(attr, id, namelist, trivia, l) make_GenericRead_t(p.m_a, l, \
        VEC_CAST(attr, decl_attribute), attr.size(), name2char(id), \
        REDUCE_ARGS(p.m_a, namelist), namelist.size(), \
        trivia_cast(trivia))
// One FINAL statement may name several subroutines (F2018 R753). Each name
// is the same FinalName node a one-name statement already produces, so
// semantics registers every subroutine. Trailing trivia stays on the last
// name; with one name that is the whole statement, as before.
static inline Vec<ast_t*> final_subroutine_names(Allocator &al,
        const Vec<ast_t*> &names, ast_t *trivia, const Location &l) {
    Vec<ast_t*> out;
    out.reserve(al, names.size());
    for (size_t i = 0; i < names.size(); i++) {
        ast_t *item_trivia = (i + 1 == names.size()) ? trivia : nullptr;
        out.push_back(al, make_FinalName_t(al, l, name2char(names.p[i]),
            trivia_cast(item_trivia)));
    }
    return out;
}
// Grammar rules pass the allocator through a macro, same as FINAL_NAME.
#define FINAL_SUBROUTINE_NAMES(names, trivia, l) \
    final_subroutine_names(p.m_a, names, trivia, l)
#define PRIVATE(syms, trivia, l) make_Private_t(p.m_a, l, trivia_cast(trivia))

#define CRITICAL(trivia, stmts, l) make_Critical_t(p.m_a, l, 0, nullptr, \
        nullptr, 0, STMTS(stmts), stmts.size(), trivia_cast(trivia), nullptr)
#define CRITICAL1(trivia, stmts, l) make_Critical_t(p.m_a, l, 0, nullptr, \
        VEC_CAST(empty_sync(p.m_a), event_attribute), empty_sync(p.m_a).size(), \
        STMTS(stmts), stmts.size(), trivia_cast(trivia), nullptr)
#define CRITICAL2(x, trivia, stmts, l) make_Critical_t(p.m_a, l, 0, nullptr, \
        VEC_CAST(x, event_attribute), x.size(), \
        STMTS(stmts), stmts.size(), trivia_cast(trivia), nullptr)

#define CHANGETEAM1(e, co_assoc, trivia, stmts, l) make_ChangeTeam_t(p.m_a, l, \
        0, nullptr, EXPR(e), \
        VEC_CAST(co_assoc, team_attribute), co_assoc.size(), \
        nullptr, 0, \
        STMTS(stmts), stmts.size(), \
        trivia_cast(trivia), nullptr, nullptr, 0)
#define CHANGETEAM2(e, co_assoc, trivia, stmts, sync_stat, l) \
        make_ChangeTeam_t(p.m_a, l, 0, nullptr, EXPR(e), \
        VEC_CAST(co_assoc, team_attribute), co_assoc.size(), \
        nullptr, 0, \
        STMTS(stmts), stmts.size(), \
        trivia_cast(trivia), nullptr, \
        VEC_CAST(sync_stat, event_attribute), sync_stat.size())
#define CHANGETEAM3(e, co_assoc, sync, trivia, stmts, l) make_ChangeTeam_t(p.m_a, l, \
        0, nullptr, EXPR(e), \
        VEC_CAST(co_assoc, team_attribute), co_assoc.size(), \
        VEC_CAST(sync, event_attribute), sync.size(), \
        STMTS(stmts), stmts.size(), \
        trivia_cast(trivia), nullptr, nullptr, 0)
#define CHANGETEAM4(e, co_assoc, sync, trivia, stmts, sync_stat, l) \
        make_ChangeTeam_t(p.m_a, l, 0, nullptr, EXPR(e), \
        VEC_CAST(co_assoc, team_attribute), co_assoc.size(), \
        VEC_CAST(sync, event_attribute), sync.size(),\
        STMTS(stmts), stmts.size(), \
        trivia_cast(trivia), nullptr, \
        VEC_CAST(sync_stat, event_attribute), sync_stat.size())
#define COARRAY_ASSOC(id, coarray, e, l) make_CoarrayAssociation_t(p.m_a, l, \
        EXPR(COARRAY(p.m_a, id, empty5(), empty1(), coarray, l)), EXPR(e))

#define FORMTEAM1(e, id, l) make_FormTeam_t(p.m_a, l, 0, \
        EXPR(e), EXPR(id), nullptr, 0, nullptr)
#define FORMTEAM2(e, id, sync_stat, l) make_FormTeam_t(p.m_a, l, 0, EXPR(e), \
        EXPR(id), VEC_CAST(sync_stat, event_attribute), sync_stat.size(), nullptr)

#define SYNCTEAM1(e, l) make_SyncTeam_t(p.m_a, l, 0, EXPR(e), nullptr, 0, nullptr)
#define SYNCTEAM2(e, x, l) make_SyncTeam_t(p.m_a, l, 0, EXPR(e), \
        VEC_CAST(x, event_attribute), x.size(), nullptr)

#define ENTRY1(id, args, l) make_Entry_t(p.m_a, l, 0, name2char(id), \
        ARGS(p.m_a, args), args.size(), nullptr, nullptr, nullptr)
#define ENTRY2(id, args, bind, return, l) make_Entry_t(p.m_a, l, 0, \
        name2char(id), ARGS(p.m_a, args), args.size(), \
        EXPR_OPT(return), bind_opt(bind), nullptr)
#define ENTRY3(id, args, return, bind, l) make_Entry_t(p.m_a, l, 0, \
        name2char(id), ARGS(p.m_a, args), args.size(), \
        EXPR_OPT(return), bind_opt(bind), nullptr)

#define TRIVIA_SET(x) case LCompilers::LFortran::AST::decl_stmtType::x: { \
            down_cast<x##_t>(s)->m_trivia = trivia; break; }

void set_m_trivia(decl_stmt_t *s, trivia_t *trivia) {
    switch (s->type) {
        TRIVIA_SET(Allocate)
        TRIVIA_SET(Assign)
        TRIVIA_SET(Assignment)
        TRIVIA_SET(InferAssignment)
        TRIVIA_SET(Associate)
        TRIVIA_SET(Backspace)
        TRIVIA_SET(Close)
        TRIVIA_SET(Continue)
        TRIVIA_SET(Cycle)
        TRIVIA_SET(Deallocate)
        TRIVIA_SET(Endfile)
        TRIVIA_SET(Entry)
        TRIVIA_SET(ErrorStop)
        TRIVIA_SET(EventPost)
        TRIVIA_SET(EventWait)
        TRIVIA_SET(NotifyWait)
        TRIVIA_SET(Exit)
        TRIVIA_SET(Flush)
        TRIVIA_SET(Wait)
        TRIVIA_SET(ForAllSingle)
        TRIVIA_SET(Format)
        TRIVIA_SET(DataStmt)
        TRIVIA_SET(FormTeam)
        TRIVIA_SET(GoTo)
        TRIVIA_SET(Include)
        TRIVIA_SET(Inquire)
        TRIVIA_SET(Nullify)
        TRIVIA_SET(Pragma)
        TRIVIA_SET(DeclarationPragma)
        TRIVIA_SET(Open)
        TRIVIA_SET(Pause)
        TRIVIA_SET(Return)
        TRIVIA_SET(Print)
        TRIVIA_SET(Read)
        TRIVIA_SET(Rewind)
        TRIVIA_SET(Stop)
        TRIVIA_SET(SubroutineCall)
        TRIVIA_SET(SyncAll)
        TRIVIA_SET(SyncImages)
        TRIVIA_SET(SyncMemory)
        TRIVIA_SET(SyncTeam)
        TRIVIA_SET(Write)
        TRIVIA_SET(AssociateBlock)
        TRIVIA_SET(Block)
        TRIVIA_SET(ChangeTeam)
        TRIVIA_SET(Critical)
        TRIVIA_SET(DoConcurrentLoop)
        TRIVIA_SET(DoLoop)
        TRIVIA_SET(InferDoLoop)
        TRIVIA_SET(ForAll)
        TRIVIA_SET(If)
        TRIVIA_SET(IfArithmetic)
        TRIVIA_SET(Select)
        TRIVIA_SET(SelectRank)
        TRIVIA_SET(SelectType)
        TRIVIA_SET(Where)
        TRIVIA_SET(WhileLoop)
        default : { throw LCompilers::LCompilersException("Not implemented"); }
    }
}

ast_t* set_trivia(Allocator &al, const Location &l,
        trivia_node_t** m_t1, size_t n_t1,
        trivia_node_t** m_t2, size_t n_t2) {
    if(m_t1 == nullptr || (n_t1 == 1 && is_a<EndOfLine_t>(*m_t1[0]))) {
        m_t1 = nullptr;
        n_t1 = 0;
    }
    if (n_t2 == 1 && is_a<EndOfLine_t>(*m_t2[0])) {
        m_t2 = nullptr;
        n_t2 = 0;
    }
    if(n_t1 > 0 || n_t2 > 0){
        return make_TriviaNode_t(al, l, m_t1, n_t1, m_t2, n_t2);
    } else {
        return nullptr;
    }
}

// A list of separators that holds just one end of line is the common case,
// and set_trivia() treats it like an empty list. Such a list is therefore
// represented by a null pointer and allocates nothing: `item` is null for an
// end of line. The end of line and the list are created only when another
// separator follows; `first_loc` is then the location of that end of line.
static inline Vec<ast_t*> sep_new(Allocator &al, ast_t *item) {
    Vec<ast_t*> v;
    if (item == nullptr) {
        v.from_pointer_n(nullptr, 0);
    } else {
        v.reserve(al, 4);
        v.push_back(al, item);
    }
    return v;
}

static inline Vec<ast_t*> sep_add(Allocator &al, Vec<ast_t*> v,
        const Location &first_loc, ast_t *item, const Location &item_loc) {
    if (v.p == nullptr) {
        v.reserve(al, 4);
        v.push_back(al, make_EndOfLine_t(al, first_loc));
    }
    if (item == nullptr) {
        item = make_EndOfLine_t(al, item_loc);
    }
    v.push_back(al, item);
    return v;
}
#define SEMICOLON(l) make_Semicolon_t(p.m_a, l)
#define COMMENT(cmt, l) make_Comment_t(p.m_a, l, cmt.c_str(p.m_a))
#define EOLCOMMENT(cmt, l) make_EOLComment_t(p.m_a, l, cmt.c_str(p.m_a))

#define TRIVIA_(stmt, trivia) if(trivia != nullptr) \
        set_m_trivia(down_cast<decl_stmt_t>(stmt), down_cast<trivia_t>(trivia));
#define TRIVIA2_(stmt, trivia) if(trivia != nullptr) \
        down_cast2<Use_t>(stmt)->m_trivia = down_cast<trivia_t>(trivia);
#define TRIVIA(x, y, l) set_trivia(p.m_a, l, \
        VEC_CAST(x, trivia_node), x.size(), \
        VEC_CAST(y, trivia_node), y.size())
#define TRIVIA_AFTER(x, l) set_trivia(p.m_a, l, nullptr, 0, \
        VEC_CAST(x, trivia_node), x.size())

#endif
