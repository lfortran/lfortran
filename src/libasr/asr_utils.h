#ifndef LFORTRAN_ASR_UTILS_H
#define LFORTRAN_ASR_UTILS_H

#include <functional>
#include <map>
#include <set>
#include <algorithm>
#include <limits>
#include <optional>
#include <vector>
#include <utility>
#include <cstdint>
#include <cstdlib>
#include <cstring>
#include <new>

#include <libasr/assert.h>
#include <libasr/asr.h>
#include <libasr/asr_type_table.h>
#include <libasr/string_utils.h>
#include <libasr/utils.h>
#include <libasr/casting_utils.h>
#include <libasr/checked_cast.h>
#include <libasr/asr_expr_stmt_duplicator_visitor.h>
#include <libasr/asr_expr_base_replacer_visitor.h>
#include <libasr/asr_stmt_base_replacer_visitor.h>
#include <libasr/asr_expr_call_replacer_visitor.h>
#include <libasr/asr_expr_type_visitor.h>
#include <libasr/asr_expr_value_visitor.h>
#include <libasr/asr_walk_visitor.h>
#include <libasr/runtime/lfortran_float128_quadmath.h>
#include <libasr/runtime/lfortran_complex128.h>
#include <libasr/runtime/lfortran_int128.h>

#include <cmath>
#include <complex>
#include <string>

#define ADD_ASR_DEPENDENCIES(current_scope, final_sym, current_function_dependencies) ASR::symbol_t* asr_owner_sym = nullptr; \
    if(current_scope->asr_owner && ASR::is_a<ASR::symbol_t>(*current_scope->asr_owner) ) { \
        asr_owner_sym = ASR::down_cast<ASR::symbol_t>(current_scope->asr_owner); \
    } \
    SymbolTable* temp_scope = current_scope; \
    if (asr_owner_sym && !ASR::is_a<ASR::ExternalSymbol_t>(*final_sym) && !ASR::is_a<ASR::Variable_t>(*final_sym)) { \
        while (temp_scope->parent && temp_scope->asr_owner && ASR::is_a<ASR::symbol_t>(*temp_scope->asr_owner)) { \
            ASR::symbol_t* temp_owner_sym = ASR::down_cast<ASR::symbol_t>(temp_scope->asr_owner); \
            if (!ASR::is_a<ASR::AssociateBlock_t>(*temp_owner_sym) && !ASR::is_a<ASR::Block_t>(*temp_owner_sym)) { \
                break; \
            } \
            temp_scope = temp_scope->parent; \
        } \
        if (!ASRUtils::is_scope_between(ASRUtils::symbol_parent_symtab(final_sym), current_scope, temp_scope)) { \
            current_function_dependencies.push_back(al, ASRUtils::symbol_name(final_sym)); \
        } \
    } \

#define ADD_ASR_DEPENDENCIES_WITH_NAME(current_scope, final_sym, current_function_dependencies, dep_name) ASR::symbol_t* asr_owner_sym = nullptr; \
    if(current_scope->asr_owner && ASR::is_a<ASR::symbol_t>(*current_scope->asr_owner) ) { \
        asr_owner_sym = ASR::down_cast<ASR::symbol_t>(current_scope->asr_owner); \
    } \
    SymbolTable* temp_scope = current_scope; \
    if (asr_owner_sym && !ASR::is_a<ASR::ExternalSymbol_t>(*final_sym) && !ASR::is_a<ASR::Variable_t>(*final_sym)) { \
        while (temp_scope->parent && temp_scope->asr_owner && ASR::is_a<ASR::symbol_t>(*temp_scope->asr_owner)) { \
            ASR::symbol_t* temp_owner_sym = ASR::down_cast<ASR::symbol_t>(temp_scope->asr_owner); \
            if (!ASR::is_a<ASR::AssociateBlock_t>(*temp_owner_sym) && !ASR::is_a<ASR::Block_t>(*temp_owner_sym)) { \
                break; \
            } \
            temp_scope = temp_scope->parent; \
        } \
        if (!ASRUtils::is_scope_between(ASRUtils::symbol_parent_symtab(final_sym), current_scope, temp_scope)) { \
            current_function_dependencies.push_back(al, dep_name); \
        } \
    } \

namespace LCompilers  {

    namespace ASRUtils  {

// A specific procedure that shares its generic interface's name is stored in
// the symbol table under "<name>~genericprocedure" to avoid clashing with the
// GenericProcedure symbol. This is the disambiguating suffix; the real
// external (link) name is "<name>". Semantics appends it; codegen strips it.
inline const std::string genericprocedure_suffix = "~genericprocedure";

// Recover the original name from a possibly-disambiguated symbol name by
// removing the genericprocedure_suffix if present.
inline std::string strip_genericprocedure_suffix(const std::string &sym_name) {
    if (sym_name.size() > genericprocedure_suffix.size() &&
        sym_name.compare(sym_name.size() - genericprocedure_suffix.size(),
                         genericprocedure_suffix.size(),
                         genericprocedure_suffix) == 0) {
        return sym_name.substr(0, sym_name.size() - genericprocedure_suffix.size());
    }
    return sym_name;
}

// True for compiler-provided runtime modules loaded from a `.mod` file that
// do not ship a separate compiled object file; their procedures are emitted
// into each translation unit that uses them and merged by the linker.
inline bool is_header_only_runtime_module(const ASR::Module_t &m) {
    return m.m_intrinsic || startswith(m.m_name, "lfortran_intrinsic");
}

inline constexpr const char *runtime_module_alias_prefix = "__lcompilers_runtime_";

// True for compiler-provided runtime `omp_lib` modules (including prefixed or
// aliased instances created when a user defines a non-intrinsic `module omp_lib`).
// Returns false for non-intrinsic user modules named `omp_lib`.
inline bool is_runtime_omp_lib_module(const ASR::Module_t &m) {
    if (!m.m_intrinsic || m.m_name == nullptr) {
        return false;
    }
    std::string name = to_lower(m.m_name);
    return name == "omp_lib"
        || endswith(name, "_intrinsic_omp_lib")
        || startswith(name, std::string(runtime_module_alias_prefix) + "omp_lib");
}

// True when a module loaded from its `.mod` file already has its procedures
// and globals defined in its own object file (either because this translation
// unit is compiled with `--separate-compilation`, or because the module itself
// was compiled separately for the host).
inline bool is_module_defined_separately(const ASR::Module_t &m,
        bool separate_compilation) {
    return m.m_loaded_from_mod
        && (separate_compilation || m.m_host_only_object);
}

ASR::symbol_t* import_class_procedure(Allocator &al, const Location& loc,
        ASR::symbol_t* original_sym, SymbolTable *current_scope);

ASR::asr_t* make_Binop_util(Allocator &al, const Location& loc, ASR::binopType binop,
                        ASR::expr_t* lexpr, ASR::expr_t* rexpr, ASR::ttype_t* ttype);

ASR::asr_t* make_Cmpop_util(Allocator &al, const Location& loc, ASR::cmpopType cmpop,
                        ASR::expr_t* lexpr, ASR::expr_t* rexpr, ASR::ttype_t* ttype);

bool check_equal_type(ASR::ttype_t* x, ASR::ttype_t* y, ASR::expr_t* x_expr, ASR::expr_t* y_expr, bool check_for_dimensions=false);
bool types_equal(ASR::ttype_t *a, ASR::ttype_t *b, ASR::expr_t* a_expr, ASR::expr_t* b_expr, bool check_for_dimensions=false);

static inline std::string type_to_str_python_expr(const ASR::ttype_t *t, ASR::expr_t* expr);

std::string type_to_str_python_symbol(const ASR::ttype_t *t, ASR::symbol_t* sym);

const ASR::Function_t* get_function_from_expr(ASR::expr_t* expr);

ASR::symbol_t* get_struct_sym_from_struct_expr(ASR::expr_t* expression);
void set_struct_sym_to_struct_expr(ASR::expr_t* expression, ASR::symbol_t* struct_sym);
ASR::cptr_kindType get_cptr_kind_from_type(ASR::ttype_t* type);
ASR::symbol_t* get_cptr_type_declaration_from_expr(ASR::expr_t* expression);
ASR::symbol_t* get_iso_c_binding_symbol(SymbolTable* scope,
        const std::string &original_name);
bool is_iso_c_binding_symbol(SymbolTable* scope, ASR::symbol_t* sym,
        const std::string &original_name);
bool is_iso_c_null_symbol(SymbolTable* scope, ASR::symbol_t* sym);
bool is_iso_c_ptr_type_symbol(SymbolTable* scope, ASR::symbol_t* sym);
bool is_iso_c_funptr_type_symbol(SymbolTable* scope, ASR::symbol_t* sym);
bool is_iso_fortran_env_team_type_symbol(SymbolTable* scope, ASR::symbol_t* sym);
bool is_iso_fortran_env_event_type_symbol(SymbolTable* scope, ASR::symbol_t* sym);
// Whether `sym` is the type `type_name` of the intrinsic iso_fortran_env
bool is_iso_fortran_env_type_symbol(SymbolTable* scope, ASR::symbol_t* sym,
    const std::string &type_name);
ASR::cptr_kindType cptr_kind_from_type_declaration(SymbolTable* scope,
        ASR::symbol_t* type_decl);
ASR::ttype_t* make_cptr_type(Allocator& al, const Location& loc,
        SymbolTable* scope, ASR::symbol_t* type_decl);
ASR::expr_t* make_iso_c_null_constant(Allocator& al, const Location& loc,
        SymbolTable* scope, ASR::symbol_t* null_sym);
ASR::expr_t* anchor_cptr_null_constant_to_type_declaration(Allocator& al,
        ASR::expr_t* expr, ASR::Variable_t* var);
// A parameter array of a use-associated derived type stores each element as a
// StructConstant whose type symbol lives in the module that defined the type.
// That symbol table is not part of this module's file. Copy such constants
// (the originals belong to the defining module) and name the type with a
// symbol `scope` can reach, so the module file can be loaded again.
bool expr_symbols_visible_from(ASR::expr_t* expr, SymbolTable* scope);
ASR::expr_t* anchor_struct_constants(Allocator& al, ASR::expr_t* expr,
        SymbolTable* scope);
ASR::Variable_t* get_variable_from_symbol(ASR::symbol_t* sym);
ASR::FunctionType_t* get_procedure_type_from_expr(ASR::expr_t* expr);
ASR::FunctionType_t* get_procedure_pointer_component_type(
        ASR::Variable_t* member_var);
bool is_procedure_pointer_value(ASR::Variable_t* member_var,
        ASR::expr_t* value);
bool is_valid_pointer_assignment_target(ASR::expr_t* expr);
void set_null_context_from_variable(Allocator& al, const Location& loc,
        SymbolTable* scope, ASR::Variable_t* var,
        ASR::ttype_t*& current_variable_type,
        ASR::expr_t*& current_struct_type_var_expr);

// Resolve type-bound assignment(=) (~assign) on a struct or its ancestors.
// Returns the CustomOperator symbol, or nullptr if none is found.
ASR::symbol_t* resolve_struct_assign_symbol(ASR::Struct_t* s);
ASR::symbol_t* resolve_struct_assign_symbol(ASR::expr_t* expression);

struct StructDefinedAssignment {
    ASR::Function_t* procedure = nullptr;
    ASR::StructMethodDeclaration_t* dispatch_binding = nullptr;
};

// Resolve scalar assignment of `s` to `s`, including inherited overrides.
// A polymorphic component retains its binding for dynamic dispatch; otherwise
// only an executable procedure can be returned, never a deferred interface.
StructDefinedAssignment resolve_struct_defined_assignment(
    ASR::Struct_t* s, bool is_polymorphic);

// An intrinsic assignment whose variable is of derived type does more than
// copy the components across. F2018 7.5.6.3 p1: the variable is finalized
// after the expression is evaluated and before the variable is defined.
// F2018 10.2.1.3 p13: every nonpointer component of derived type that has a
// type-bound defined assignment is assigned through that defined assignment.
// Both belong to the assignment and are carried out when the value is copied
// into the variable, so this reports whether assigning to `struct_sym` does
// either, in which case the value has to exist before the variable is
// written: built straight into the variable it would skip them.
// A component the type inherits is written through the parent component,
// which is a component of derived type in its own right (F2018 7.5.7.2): the
// parent type's defined assignment applies to it, and when it has none, the
// parent component is assigned component by component in the same way.
bool struct_assignment_is_more_than_a_copy(ASR::symbol_t* struct_sym);

// Whether finalizing an entity of the derived type `struct_sym` does anything
// (F2018 7.5.6.2): the type or a type it extends has a final subroutine, or
// a nonpointer, nonallocatable, nonpolymorphic scalar component (inherited
// ones included) is of a type for which this holds.
bool struct_needs_finalization(ASR::symbol_t* struct_sym);

// Whether the derived type `struct_type`, or a type it extends, has a
// character member (directly or inside a nested nonpointer component). Such
// a member's storage is set up at run time when the type is a parameter, so
// the scope that declares the parameter owns that storage.
bool struct_has_character_member(ASR::Struct_t* struct_type);

// Whether `procedure` copies the elements of its array dummy argument `dummy`
// with the VALUE attribute when it starts. If it does not, a variable that is the
// actual argument is copied before the call (see array_struct_temporary).
bool is_value_array_copied_by_procedure(const ASR::Variable_t& dummy,
        const ASR::Function_t& procedure);

// Whether an entity of the derived type `struct_type` owns storage outside
// its own bytes, so that a bytewise copy of it would share that storage: the
// type, a type it extends, or a nonpointer component of derived type has an
// allocatable, array pointer or polymorphic component, or a character
// component that is not stored inline (see is_inline_character_struct_member).
bool struct_has_owning_component(ASR::Struct_t* struct_type);

// Whether a function result of type `type`, declared by `struct_sym`, is one
// that F2018 7.5.6.3 p5 finalizes after the statement that references the
// function: a nonpointer, nonallocatable, nonpolymorphic scalar of a derived
// type whose finalization does anything. Such a result is not finalized when
// the function is invoked, as an intent(out) dummy argument would be.
bool is_finalizable_function_result(ASR::ttype_t* type,
        ASR::symbol_t* struct_sym);

// Whether `expr` is a function reference whose result is one of those.
bool is_finalizable_function_reference(ASR::expr_t* expr);

// Whether `expr` or one of its subexpressions is such a reference.
bool contains_finalizable_function_reference(ASR::expr_t* expr);

// Whether `expr` or one of its subexpressions is a function reference.
bool contains_function_reference(ASR::expr_t* expr);

// Whether `x` contains no other statement and does not transfer control
// elsewhere, so that it can be made the body of a BLOCK that is left only
// by completing it (or by terminating the program).
bool is_single_statement(const ASR::stmt_t &x);

ASR::symbol_t* get_union_sym_from_union_expr(ASR::expr_t* expression);
static inline bool is_unlimited_polymorphic_type(ASR::Struct_t* st);
static inline bool is_unlimited_polymorphic_type(ASR::ttype_t* const t);

static inline std::string extract_real(const char *s) {
    // TODO: this is inefficient. We should
    // convert this in the tokenizer where we know most information
    std::string x = s;
    x = replace(x, "d", "e");
    x = replace(x, "D", "E");
    // Fortran quad-precision exponent letter (e.g. 1.5q10 == 1.5e10 in real(16))
    x = replace(x, "q", "e");
    x = replace(x, "Q", "E");
    return x;
}

static inline std::string extract_real_16_str(const char *s) {
    std::string r = extract_real(s);         // normalise d/D/q/Q → e/E
    auto pos = r.rfind('_');
    if (pos != std::string::npos) {
        r = r.substr(0, pos);
    }
    return r;
}

// --- real(16) value access ---------------------------------------------------
//
// The `RealConstant_t.m_r` field is a 64-bit payload whose meaning depends on
// the constant's kind:
//   kind=4,8:  m_r is the IEEE-754 double approximation / exact value.
//   kind=16:   m_r is bit-cast from a `uint8_t*` pointing at 16 arena-allocated
//              bytes that hold the binary128 representation. Reading m_r as a
//              `double` for kind=16 is undefined behaviour.
//
// All access to m_r MUST go through these kind-aware helpers (and through
// `extract_value<double>`, which refuses for kind=16). Constructing a kind=16
// constant from a decimal string is `make_RealConstant_r16_from_str`.

// Recover the pointer to the 16 binary128 bytes from an m_r payload. Inverse of
// `real_constant_pack_r16`. Only valid for a kind=16 payload.
static inline const uint8_t* real_constant_unpack_r16(double m_r) {
    static_assert(sizeof(double) == sizeof(uint64_t),
        "real_constant_unpack_r16 requires 64-bit double");
    static_assert(sizeof(uintptr_t) <= sizeof(uint64_t),
        "real_constant_unpack_r16 requires pointer width <= 64 bits");
    uint64_t bits = 0;
    std::memcpy(&bits, &m_r, sizeof(bits));
    return reinterpret_cast<const uint8_t*>(static_cast<uintptr_t>(bits));
}

// Read the 16 raw bytes of a kind=16 RealConstant (binary128, little-endian).
// Asserts that the constant is kind=16. Lifetime: tied to the ASR allocator
// that built the node.
static inline const uint8_t* real_constant_get_r16_bytes(
        const ASR::RealConstant_t* c) {
    return real_constant_unpack_r16(c->m_r);
}

// Pack 16 bytes into the m_r payload (compose the pointer-encoded double).
// Used by the literal handler and by f_t when constructing kind=16 constants.
static inline double real_constant_pack_r16(const uint8_t* bytes) {
    static_assert(sizeof(double) == sizeof(uint64_t),
        "real_constant_pack_r16 requires 64-bit double");
    static_assert(sizeof(uintptr_t) <= sizeof(uint64_t),
        "real_constant_pack_r16 requires pointer width <= 64 bits");
    uint64_t bits = static_cast<uint64_t>(reinterpret_cast<uintptr_t>(bytes));
    double m_r = 0;
    std::memcpy(&m_r, &bits, sizeof(m_r));
    return m_r;
}

// Read the binary128 value of a kind=16 RealConstant.
static inline lf_float128 real_constant_get_r16(const ASR::RealConstant_t* c) {
    lf_float128 v;
    std::memcpy(v.bytes, real_constant_get_r16_bytes(c), 16);
    return v;
}

// Build a kind=16 RealConstant from a binary128 value: allocate 16 bytes on the
// ASR arena, copy the bytes in, and pack the pointer into m_r. This is the only
// supported way to materialise a computed (non-literal) kind=16 constant.
static inline ASR::expr_t* make_RealConstant_r16(Allocator& al,
        const Location& loc, lf_float128 v, ASR::ttype_t* type) {
    uint8_t* bytes = static_cast<uint8_t*>(al.alloc(16));
    std::memcpy(bytes, v.bytes, 16);
    return ASR::down_cast<ASR::expr_t>(ASR::make_RealConstant_t(
        al, loc, real_constant_pack_r16(bytes), type));
}

// --- real(10) value access ---------------------------------------------------
static inline const uint8_t* real_constant_unpack_r10(double m_r) {
    static_assert(sizeof(double) == sizeof(uint64_t),
        "real_constant_unpack_r10 requires 64-bit double");
    static_assert(sizeof(uintptr_t) <= sizeof(uint64_t),
        "real_constant_unpack_r10 requires pointer width <= 64 bits");
    uint64_t bits = 0;
    std::memcpy(&bits, &m_r, sizeof(bits));
    return reinterpret_cast<const uint8_t*>(static_cast<uintptr_t>(bits));
}

static inline const uint8_t* real_constant_get_r10_bytes(
        const ASR::RealConstant_t* c) {
    return real_constant_unpack_r10(c->m_r);
}

// Read the value of a kind=10 RealConstant as a host long double.
static inline long double real_constant_get_r10(const ASR::RealConstant_t* c) {
    long double v;
    std::memcpy(&v, real_constant_get_r10_bytes(c), sizeof(long double));
    return v;
}

static inline double real_constant_pack_r10(const uint8_t* bytes) {
    static_assert(sizeof(double) == sizeof(uint64_t),
        "real_constant_pack_r10 requires 64-bit double");
    static_assert(sizeof(uintptr_t) <= sizeof(uint64_t),
        "real_constant_pack_r10 requires pointer width <= 64 bits");
    uint64_t bits = static_cast<uint64_t>(reinterpret_cast<uintptr_t>(bytes));
    double m_r = 0;
    std::memcpy(&m_r, &bits, sizeof(m_r));
    return m_r;
}

// The number of bytes of a host `long double` that hold its value: the x87
// extended format keeps 80 bits in a larger, padded storage.
constexpr size_t real10_value_size =
    std::numeric_limits<long double>::digits == 64 ? 10 : sizeof(long double);

// Allocate zero-initialized arena storage for a host `long double`, copy its
// value bytes (leaving any x87 padding bytes deterministic zero), and return
// the pointer-encoded m_r payload for a kind=10 RealConstant.
static inline double real_constant_alloc_pack_r10(Allocator& al, long double v) {
    uint8_t* bytes = static_cast<uint8_t*>(al.alloc(sizeof(long double)));
    std::memset(bytes, 0, sizeof(long double));
    std::memcpy(bytes, &v, real10_value_size);
    return real_constant_pack_r10(bytes);
}

static inline ASR::expr_t* make_RealConstant_r10(Allocator& al,
        const Location& loc, long double v, ASR::ttype_t* type) {
    return ASR::down_cast<ASR::expr_t>(ASR::make_RealConstant_t(
        al, loc, real_constant_alloc_pack_r10(al, v), type));
}

// --- integer(16) value access -----------------------------------------------
// IntegerConstant_t.m_n is a 64-bit integer field whose interpretation depends
// on the constant's kind:
//   kind=1,2,4,8: m_n holds the signed integer value directly.
//   kind=16:      m_n packs a pointer to 16 arena-allocated bytes storing the
//                 little-endian two's-complement 128-bit integer (`lf_int128`).
//                 Reading m_n directly as an integer for kind=16 is invalid.

static inline const uint8_t* int128_constant_unpack(int64_t m_n) {
    uint64_t bits = 0;
    std::memcpy(&bits, &m_n, sizeof(bits));
    return reinterpret_cast<const uint8_t*>(static_cast<uintptr_t>(bits));
}

static inline int64_t int128_constant_pack(const uint8_t* bytes) {
    uint64_t bits = static_cast<uint64_t>(reinterpret_cast<uintptr_t>(bytes));
    int64_t m_n = 0;
    std::memcpy(&m_n, &bits, sizeof(m_n));
    return m_n;
}

static inline const uint8_t* int128_constant_get_bytes(
        const ASR::IntegerConstant_t* c) {
    return int128_constant_unpack(c->m_n);
}

static inline lf_int128 int128_constant_get(const ASR::IntegerConstant_t* c) {
    lf_int128 v;
    std::memcpy(v.bytes, int128_constant_get_bytes(c), 16);
    return v;
}

static inline ASR::expr_t* make_IntegerConstant_i16(Allocator& al,
        const Location& loc, lf_int128 v, ASR::ttype_t* type,
        ASR::integerbozType boz = ASR::integerbozType::Decimal) {
    uint8_t* bytes = static_cast<uint8_t*>(al.alloc(16));
    std::memcpy(bytes, v.bytes, 16);
    return ASR::down_cast<ASR::expr_t>(ASR::make_IntegerConstant_t(
        al, loc, int128_constant_pack(bytes), type, boz));
}

// ----------------------------------------------------------------------------

static inline double extract_real_4(const char *s) {
    std::string r_str = ASRUtils::extract_real(s);
    float r = std::strtof(r_str.c_str(), nullptr);
    return r;
}

static inline double extract_real_8(const char *s) {
    std::string r_str = ASRUtils::extract_real(s);
    return std::strtod(r_str.c_str(), nullptr);
}

static inline ASR::expr_t* EXPR(const ASR::asr_t *f)
{
    return ASR::down_cast<ASR::expr_t>(f);
}

static inline ASR::stmt_t* STMT(const ASR::asr_t *f)
{
    return ASR::down_cast<ASR::stmt_t>(f);
}

static inline ASR::case_stmt_t* CASE_STMT(const ASR::asr_t *f)
{
    return ASR::down_cast<ASR::case_stmt_t>(f);
}

static inline ASR::ttype_t* TYPE(const ASR::asr_t *f)
{
    return ASR::down_cast<ASR::ttype_t>(f);
}

static inline ASR::FunctionType_t* get_FunctionType(const ASR::Function_t* x) {
    return ASR::down_cast<ASR::FunctionType_t>(x->m_function_signature);
}

static inline ASR::FunctionType_t* get_FunctionType(const ASR::Function_t& x) {
    return ASR::down_cast<ASR::FunctionType_t>(x.m_function_signature);
}

// The code of a procedure that another translation unit defines, such as
// one of a module loaded from its module file under separate compilation, is
// generated there, together with the helpers its body calls. A code
// generator that only declares it here sets
// `PassOptions::skip_bodies_defined_elsewhere`. Such a procedure is an
// Interface, or has the ExternalUndefined ABI. A module loaded from its
// module file marks a bind(c) procedure as an Interface, keeping its BindC
// ABI for its C name (SymbolTable::mark_all_variables_external), so its body
// is still in the ASR but is not compiled here either.
static inline bool is_defined_elsewhere(const ASR::Function_t& x) {
    ASR::FunctionType_t* type = get_FunctionType(x);
    return type->m_deftype == ASR::deftypeType::Interface
        || (type->m_abi == ASR::abiType::ExternalUndefined
            && type->m_deftype == ASR::deftypeType::Implementation);
}

// The execution space a function runs in. Host runs on the CPU only, Device
// on the GPU only, HostDevice is compiled for both, and Kernel is the entry
// point of a GPU kernel: it runs on the device and the host launches it.
static inline ASR::exec_spaceType get_exec_space(const ASR::Function_t& x) {
    return ASRUtils::get_FunctionType(x)->m_exec_space;
}

// True when the function is compiled for the device, whether as a kernel, as
// a routine the device call graph reaches, or as one compiled for both. The
// device-preparation passes and the device code generators ask this.
bool runs_on_device(const ASR::Function_t& x);

static inline bool runs_on_device(const ASR::symbol_t* s) {
    if (s == nullptr || !ASR::is_a<ASR::Function_t>(*s)) {
        return false;
    }
    return ASRUtils::runs_on_device(*ASR::down_cast<ASR::Function_t>(s));
}

// True when the function exists on the device only, so a host code generator
// has nothing to emit for it.
static inline bool is_device_only_function(const ASR::Function_t& x) {
    ASR::exec_spaceType space = ASRUtils::get_exec_space(x);
    return space == ASR::exec_spaceType::Device ||
           space == ASR::exec_spaceType::Kernel;
}

// True when `s` is the entry point of a GPU kernel: the host launches it with
// a GpuKernelLaunch, and the device code generators give it the kernel
// qualifier, its buffer bindings and its registration.
static inline bool is_device_kernel(const ASR::symbol_t* s) {
    if (s == nullptr || !ASR::is_a<ASR::Function_t>(*s)) {
        return false;
    }
    return ASRUtils::get_exec_space(*ASR::down_cast<ASR::Function_t>(s))
        == ASR::exec_spaceType::Kernel;
}
class ExprStmtDuplicator: public ASR::BaseExprStmtDuplicator<ExprStmtDuplicator>
{
    public:

    ExprStmtDuplicator(Allocator &al): BaseExprStmtDuplicator(al) {}

};

static inline ASR::symbol_t *symbol_get_past_external(ASR::symbol_t *f)
{
    if (f && f->type == ASR::symbolType::ExternalSymbol) {
        ASR::ExternalSymbol_t *e = ASR::down_cast<ASR::ExternalSymbol_t>(f);
        if( e->m_external == nullptr ) {
            return nullptr;
        }
        LCOMPILERS_ASSERT(!ASR::is_a<ASR::ExternalSymbol_t>(*e->m_external));
        return e->m_external;
    } else {
        return f;
    }
}

// A walk visitor that also walks the body of a BLOCK or ASSOCIATE construct.
//
// `BlockCall` and `AssociateBlockCall` name their construct through a symbol,
// and the generated `BaseWalkVisitor` does not follow a symbol out of a
// statement, so a plain walk stops at the construct and never sees the
// statements inside it. A visitor that has to see the whole executable part
// of a scope -- most collectors and most checkers do -- says so by deriving
// from this instead, rather than by carrying its own copy of the descent.
template <class StructType>
class BlockBodyWalkVisitor : public ASR::BaseWalkVisitor<StructType> {
public:

    void visit_BlockCall(const ASR::BlockCall_t &x) {
        ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_m);
        if (s == nullptr || !ASR::is_a<ASR::Block_t>(*s)) return;
        ASR::Block_t *block = ASR::down_cast<ASR::Block_t>(s);
        for (size_t i = 0; i < block->n_body; i++) {
            this->visit_stmt(*block->m_body[i]);
        }
    }

    void visit_AssociateBlockCall(const ASR::AssociateBlockCall_t &x) {
        ASR::symbol_t *s = ASRUtils::symbol_get_past_external(x.m_m);
        if (s == nullptr || !ASR::is_a<ASR::AssociateBlock_t>(*s)) return;
        ASR::AssociateBlock_t *block =
            ASR::down_cast<ASR::AssociateBlock_t>(s);
        for (size_t i = 0; i < block->n_body; i++) {
            this->visit_stmt(*block->m_body[i]);
        }
    }

};

static inline ASR::symbol_t* symbol_get_past_StructMethodDeclaration(ASR::symbol_t* f){
    LCOMPILERS_ASSERT(f != nullptr);
    if(ASR::is_a<ASR::StructMethodDeclaration_t>(*f)){
        ASR::symbol_t* func = ASR::down_cast<ASR::StructMethodDeclaration_t>(f)->m_proc;
        LCOMPILERS_ASSERT(func != nullptr);
        return symbol_get_past_external(func);
    }
    return f;
}

/*
Returns true, when the symbol 'f' is a procedure variable
*/
static inline bool is_symbol_procedure_variable(ASR::symbol_t* f) {
    if (ASR::is_a<ASR::Variable_t>(*f)) {
        ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(f);
        ASR::ttype_t* t = v->m_type;
        if (ASR::is_a<ASR::Pointer_t>(*t)) {
            t = ASR::down_cast<ASR::Pointer_t>(t)->m_type;
        }
        return ASR::is_a<ASR::FunctionType_t>(*t);
    }
    return false;
}

static inline bool is_symbol_procedure_variable(const ASR::symbol_t* f) {
    if (ASR::is_a<ASR::Variable_t>(*f)) {
        ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(f);
        ASR::ttype_t* t = v->m_type;
        if (ASR::is_a<ASR::Pointer_t>(*t)) {
            t = ASR::down_cast<ASR::Pointer_t>(t)->m_type;
        }
        return ASR::is_a<ASR::FunctionType_t>(*t);
    }
    return false;
}

template <typename T>
Location get_vec_loc(const Vec<T>& args) {
    LCOMPILERS_ASSERT(args.size() > 0);
    Location args_loc;
    args_loc.first = args[0].loc.first;
    args_loc.last = args[args.size() - 1].loc.last;
    return args_loc;
}

ASR::FunctionType_t* get_FunctionType(ASR::symbol_t* x);

ASR::Function_t* get_function(ASR::symbol_t* x);

static inline const ASR::symbol_t *symbol_get_past_external(const ASR::symbol_t *f)
{
    if (f->type == ASR::symbolType::ExternalSymbol) {
        ASR::ExternalSymbol_t *e = ASR::down_cast<ASR::ExternalSymbol_t>(f);
        LCOMPILERS_ASSERT(!ASR::is_a<ASR::ExternalSymbol_t>(*e->m_external));
        return e->m_external;
    } else {
        return f;
    }
}

static inline ASR::ttype_t *type_get_past_pointer(ASR::ttype_t *f)
{
    LCOMPILERS_ASSERT(f != nullptr);
    if (ASR::is_a<ASR::Pointer_t>(*f)) {
        ASR::Pointer_t *e = ASR::down_cast<ASR::Pointer_t>(f);
        LCOMPILERS_ASSERT(!ASR::is_a<ASR::Pointer_t>(*e->m_type));
        return e->m_type;
    } else {
        return f;
    }
}

static inline ASR::ttype_t *type_get_past_allocatable(ASR::ttype_t *f)
{
    if (ASR::is_a<ASR::Allocatable_t>(*f)) {
        ASR::Allocatable_t *e = ASR::down_cast<ASR::Allocatable_t>(f);
        return type_get_past_allocatable(e->m_type);
    } else {
        return f;
    }
}

static inline ASR::expr_t* get_past_array_physical_cast(ASR::expr_t* x) {
    if( !ASR::is_a<ASR::ArrayPhysicalCast_t>(*x) ) {
        return x;
    }
    return get_past_array_physical_cast(ASR::down_cast<ASR::ArrayPhysicalCast_t>(x)->m_arg);
}

// The array whose elements have the length of the elements of `x`: `reshape`
// does not change the length, so it is the source of a (nested) `reshape`.
static inline ASR::expr_t* get_string_length_source(ASR::expr_t* x) {
    ASR::expr_t* array = get_past_array_physical_cast(x);
    if( !ASR::is_a<ASR::ArrayReshape_t>(*array) ) {
        return x;
    }
    return get_string_length_source(
        ASR::down_cast<ASR::ArrayReshape_t>(array)->m_array);
}

// `x` past any ArrayPhysicalCast and StringPhysicalCast, which change only
// how the value is represented.
static inline ASR::expr_t* get_past_physical_casts(ASR::expr_t* x) {
    if( ASR::is_a<ASR::ArrayPhysicalCast_t>(*x) ) {
        return get_past_physical_casts(
            ASR::down_cast<ASR::ArrayPhysicalCast_t>(x)->m_arg);
    }
    if( ASR::is_a<ASR::StringPhysicalCast_t>(*x) ) {
        return get_past_physical_casts(
            ASR::down_cast<ASR::StringPhysicalCast_t>(x)->m_arg);
    }
    return x;
}

static inline ASR::expr_t* get_past_array_broadcast(ASR::expr_t* x) {
    if( !ASR::is_a<ASR::ArrayBroadcast_t>(*x) ) {
        return x;
    }
    return ASR::down_cast<ASR::ArrayBroadcast_t>(x)->m_array;
}

static inline ASR::ttype_t *type_get_past_array(ASR::ttype_t *f)
{
    if (ASR::is_a<ASR::Array_t>(*f)) {
        ASR::Array_t *e = ASR::down_cast<ASR::Array_t>(f);
        LCOMPILERS_ASSERT(!ASR::is_a<ASR::Array_t>(*e->m_type));
        return e->m_type;
    } else {
        return f;
    }
}

static inline ASR::ttype_t* extract_type(ASR::ttype_t *f) {
    return type_get_past_array(
            type_get_past_allocatable(
                type_get_past_pointer(f)));
}

// True when `ArrayConstant_t::m_data` stores an array of `ASR::expr_t*`
// element pointers (rather than raw bytes or `long double` elements).
// Shared by serialization, deserialization, symbol-pointer remapping, and
// reference collectors so they never diverge on which `ArrayConstant` nodes
// hold nested ASR expressions.
static inline bool array_constant_stores_expr_ptrs(ASR::ttype_t *type) {
    if (!type) return false;
    ASR::ttype_t *element_type = extract_type(type);
    return element_type != nullptr &&
        (ASR::is_a<ASR::StructType_t>(*element_type) ||
         ASR::is_a<ASR::CPtr_t>(*element_type));
}

static inline ASR::ttype_t* type_get_past_allocatable_pointer(ASR::ttype_t* f) {
    return type_get_past_allocatable(
        type_get_past_pointer(f)
    );
}

int extract_kind_from_ttype_t(const ASR::ttype_t* type);

// The target-independent kind type parameter values that this implementation
// supports for an intrinsic numeric or logical type, in increasing order:
// integer 1, 2, 4, 8 and 16; logical 1, 2, 4 and 8; real and complex 4, 8 and 16.
// Kind 10 (C_LONG_DOUBLE / x87 extended precision) is target-dependent and
// handled separately via get_supported_real_kinds(). For character, kind 1.
// Other types have none.
static inline const std::vector<int64_t> &supported_kinds(ASR::ttypeType type) {
    static const std::vector<int64_t> integer_kinds = {1, 2, 4, 8, 16};
    static const std::vector<int64_t> logical_kinds = {1, 2, 4, 8};
    static const std::vector<int64_t> real_kinds = {4, 8, 16};
    static const std::vector<int64_t> complex_kinds = {4, 8, 16};
    static const std::vector<int64_t> character_kinds = {1};
    static const std::vector<int64_t> none;
    switch (type) {
        case ASR::ttypeType::Integer: return integer_kinds;
        case ASR::ttypeType::Logical: return logical_kinds;
        case ASR::ttypeType::Real: return real_kinds;
        case ASR::ttypeType::Complex: return complex_kinds;
        case ASR::ttypeType::String: return character_kinds;
        default: return none;
    }
}

static inline bool is_supported_kind(ASR::ttypeType type, int64_t kind) {
    for (int64_t supported : supported_kinds(type)) {
        if (supported == kind) return true;
    }
    return false;
}

// The double that a real(kind) or complex(kind) constant, kind 4 or 8, holds
// for `v`: a real(4) constant holds the real(4) number nearest to `v`.
static inline double round_to_kind_double(double v, int kind) {
    return kind == 4 ? static_cast<double>(static_cast<float>(v)) : v;
}

// The integer `v` rounded once to real(kind), kind 4 or 8. Rounding through
// double would round twice for real(4).
static inline double int64_to_kind_double(int64_t v, int kind) {
    return kind == 4 ? static_cast<double>(static_cast<float>(v))
        : static_cast<double>(v);
}

// Kind-aware RealConstant constructor from a `double`. For kind 4/8 the value
// is rounded to the kind and stored directly, so a result computed in double
// becomes the real(4) value here; for kind=16 the double is widened to
// binary128 and the pointer-encoded payload is produced via
// make_RealConstant_r16. This is the single supported way to build a real
// constant from a host double when the kind may be 4 or 16 (e.g. folded
// intrinsics and intrinsic-generated literals such as 0.0, 1.0, pi).
static inline ASR::expr_t* make_RealConstant_util(Allocator& al,
        const Location& loc, double value, ASR::ttype_t* type) {
    int k = extract_kind_from_ttype_t(type);
    if (k == 16) {
        return make_RealConstant_r16(al, loc, _lfortran_f128_from_double(value), type);
    } else if (k == 10) {
        return make_RealConstant_r10(al, loc, (long double)value, type);
    }
    return ASR::down_cast<ASR::expr_t>(ASR::make_RealConstant_t(al, loc,
        round_to_kind_double(value, k), type));
}

static inline ASR::expr_t* make_IntegerConstant_util(Allocator& al,
        const Location& loc, int64_t v, ASR::ttype_t* type,
        ASR::integerbozType boz = ASR::integerbozType::Decimal) {
    if (extract_kind_from_ttype_t(type) == 16) {
        return make_IntegerConstant_i16(al, loc, lf_i128_from_i64(v), type, boz);
    }
    return ASR::down_cast<ASR::expr_t>(ASR::make_IntegerConstant_t(
        al, loc, v, type, boz));
}

static inline lf_int128 extract_int128_value(const ASR::expr_t* e) {
    const ASR::IntegerConstant_t* c = ASR::down_cast<ASR::IntegerConstant_t>(e);
    if (extract_kind_from_ttype_t(c->m_type) == 16) {
        return int128_constant_get(c);
    }
    if (c->m_intboz_type != ASR::integerbozType::Decimal) {
        return lf_i128_from_u64(static_cast<uint64_t>(c->m_n));
    }
    return lf_i128_from_i64(c->m_n);
}

static inline bool extract_int64_from_constant(const ASR::expr_t* e, int64_t& out) {
    if (!e || !ASR::is_a<ASR::IntegerConstant_t>(*e)) {
        return false;
    }
    const ASR::IntegerConstant_t* c = ASR::down_cast<ASR::IntegerConstant_t>(e);
    if (extract_kind_from_ttype_t(c->m_type) == 16) {
        lf_int128 v = int128_constant_get(c);
        int64_t lo = lf_i128_to_i64(v);
        if (!lf_i128_eq(v, lf_i128_from_i64(lo))) {
            return false;
        }
        out = lo;
        return true;
    }
    out = c->m_n;
    return true;
}

// Value of a RealConstant as a host double, whatever its kind. Lossy for
// kinds 10 and 16, whose `m_r` is a pointer-encoded payload and must never be
// read as a double directly. Use only where a double result is acceptable.
static inline double real_constant_get_double(const ASR::RealConstant_t* c) {
    int k = extract_kind_from_ttype_t(c->m_type);
    if (k == 16) {
        return _lfortran_f128_to_double(real_constant_get_r16(c));
    } else if (k == 10) {
        return static_cast<double>(real_constant_get_r10(c));
    }
    return c->m_r;
}

// Binary128 value of a kind=16 real constant expression.
static inline lf_float128 real_expr_get_r16(const ASR::expr_t* e) {
    return real_constant_get_r16(ASR::down_cast<ASR::RealConstant_t>(e));
}

// --- binary128 bit-level helpers (little-endian IEEE-754 binary128) ---------
static inline int real16_biased_exponent(const lf_float128& v) {
    return ((v.bytes[15] & 0x7f) << 8) | v.bytes[14];
}

static inline bool real16_is_finite(const lf_float128& v) {
    return real16_biased_exponent(v) != 0x7fff;
}

static inline bool real16_is_zero(const lf_float128& v) {
    if (real16_biased_exponent(v) != 0) {
        return false;
    }
    for (int i = 0; i < 14; i++) {
        if (v.bytes[i] != 0) {
            return false;
        }
    }
    return true;
}

// The real(10) value `v` rounded once to real(kind), kind 4 or 8, as the
// double that holds a real(4) or real(8) constant. Rounding through double
// would round twice for real(4).
static inline double real10_to_kind_double(long double v, int kind) {
    return kind == 4 ? static_cast<double>(static_cast<float>(v))
        : static_cast<double>(v);
}

// A RealConstant of the kind of `type` from the real(10) value `v`: exact
// for real(10) and real(16), rounded once for real(8) and real(4).
static inline ASR::expr_t* make_RealConstant_from_r10(Allocator& al,
        const Location& loc, long double v, ASR::ttype_t* type) {
    int kind = extract_kind_from_ttype_t(type);
    if (kind == 10) {
        return make_RealConstant_r10(al, loc, v, type);
    } else if (kind == 16) {
        return make_RealConstant_r16(al, loc, _lfortran_f128_from_long_double(v), type);
    }
    return make_RealConstant_util(al, loc, real10_to_kind_double(v, kind), type);
}

// A RealConstant of the kind of `type` from the real(16) value `v`: exact
// for real(16), rounded to nearest for real(10), and through double for
// real(8) and real(4).
static inline ASR::expr_t* make_RealConstant_from_r16(Allocator& al,
        const Location& loc, lf_float128 v, ASR::ttype_t* type) {
    int kind = extract_kind_from_ttype_t(type);
    if (kind == 16) {
        return make_RealConstant_r16(al, loc, v, type);
    } else if (kind == 10) {
        return make_RealConstant_r10(al, loc, _lfortran_f128_to_long_double(v), type);
    }
    return make_RealConstant_util(al, loc, _lfortran_f128_to_double(v), type);
}

// 2**n as a binary128 value for n in [-16494, 16383] (down to the smallest
// subnormal).
static inline lf_float128 real16_pow2(int n) {
    lf_float128 r;
    std::memset(r.bytes, 0, sizeof(r.bytes));
    if (n >= -16382) {
        int biased = n + 16383;
        r.bytes[15] = static_cast<uint8_t>(biased >> 8);
        r.bytes[14] = static_cast<uint8_t>(biased & 0xff);
    } else {
        int bit = n + 16494;
        r.bytes[bit / 8] = static_cast<uint8_t>(1u << (bit % 8));
    }
    return r;
}

// Split a finite, non-zero binary128 value as `v = f * 2**e` with
// 0.5 <= |f| < 1 (the Fortran model used by EXPONENT and FRACTION).
static inline void real16_frexp(lf_float128 v, lf_float128& f, int& e) {
    int biased = real16_biased_exponent(v);
    int extra = 0;
    if (biased == 0) {
        v = _lfortran_f128_mul(v, real16_pow2(112));
        biased = real16_biased_exponent(v);
        extra = 112;
    }
    e = biased - 16382 - extra;
    f = _lfortran_f128_mul(v, real16_pow2(-(e + extra)));
}

// The adjacent representable binary128 value of a finite `v` in the direction
// of +infinity (`up`) or -infinity.
static inline lf_float128 real16_next(lf_float128 v, bool up) {
    bool negative = (v.bytes[15] & 0x80) != 0;
    bool decrease_magnitude = !real16_is_zero(v) && (up == negative);
    lf_float128 r = v;
    if (real16_is_zero(v)) {
        std::memset(r.bytes, 0, sizeof(r.bytes));
        r.bytes[0] = 1;
        r.bytes[15] = up ? 0 : 0x80;
        return r;
    }
    for (int i = 0; i < 16; i++) {
        if (decrease_magnitude) {
            if (r.bytes[i]-- != 0) break;
        } else {
            if (++r.bytes[i] != 0) break;
        }
    }
    return r;
}

// Round a binary128 value to the nearest integral value, halfway cases away
// from zero (Fortran NINT/ANINT). `a - floor(a)` is exact, so there is no
// double rounding as with `floor(a + 0.5)`.
static inline lf_float128 real16_round_half_away(lf_float128 v) {
    if (!real16_is_finite(v)) {
        return v;
    }
    lf_float128 a = _lfortran_f128_abs(v);
    lf_float128 f = _lfortran_f128_floor(a);
    if (_lfortran_f128_cmp(_lfortran_f128_sub(a, f), _lfortran_f128_from_double(0.5)) >= 0) {
        f = _lfortran_f128_add(f, _lfortran_f128_from_int64(1));
    }
    return _lfortran_f128_signbit(v) ? _lfortran_f128_neg(f) : f;
}

// Exact conversion of an integral real(10) value (host long double) to
// int64_t. Returns false if the value is NaN or outside the int64_t range.
static inline bool real10_integral_to_int64(long double v, int64_t& out) {
    if (!(v >= -0x1p63L && v < 0x1p63L)) {
        return false;
    }
    out = static_cast<int64_t>(v);
    return true;
}

// Whether `v` is in the range of integer(kind) for kind 1, 2, 4 or 8.
static inline bool int64_fits_integer_kind(int64_t v, int kind) {
    if (kind >= 8) {
        return true;
    }
    int64_t bound = int64_t(1) << (8 * kind - 1);
    return v >= -bound && v < bound;
}

// Exact conversion of an integral binary128 value to int64_t. Returns false if
// the value is NaN or outside the int64_t range.
static inline bool real16_integral_to_int64(lf_float128 v, int64_t& out) {
    if (!real16_is_finite(v)) {
        return false;
    }
    lf_float128 a = _lfortran_f128_abs(v);
    if (_lfortran_f128_cmp(a, real16_pow2(63)) >= 0) {
        if (_lfortran_f128_cmp(v, _lfortran_f128_neg(real16_pow2(63))) == 0) {
            out = std::numeric_limits<int64_t>::min();
            return true;
        }
        return false;
    }
    lf_float128 two32 = real16_pow2(32);
    lf_float128 hi = _lfortran_f128_floor(_lfortran_f128_div(a, two32));
    lf_float128 lo = _lfortran_f128_sub(a, _lfortran_f128_mul(hi, two32));
    uint64_t magnitude = (static_cast<uint64_t>(_lfortran_f128_to_double(hi)) << 32)
        | static_cast<uint64_t>(_lfortran_f128_to_double(lo));
    out = _lfortran_f128_signbit(v) ? -static_cast<int64_t>(magnitude)
                             : static_cast<int64_t>(magnitude);
    return true;
}

// Exact remainder `a - trunc(a / b) * b` (C `fmodq`) of two finite binary128
// values with `b` non-zero, computed by binary long division on the
// significands. The result has the sign of `a`.
static inline lf_float128 real16_fmod(const lf_float128& a, const lf_float128& b) {
    struct Wide {
        uint64_t hi, lo;
    };
    auto significand = [](const lf_float128& v, int& exponent) {
        Wide w{0, 0};
        for (int i = 7; i >= 0; i--) {
            w.lo = (w.lo << 8) | v.bytes[i];
            w.hi = (w.hi << 8) | v.bytes[8 + i];
        }
        w.hi &= 0x0000ffffffffffffULL;
        int biased = real16_biased_exponent(v);
        if (biased != 0) {
            w.hi |= 1ULL << 48;
        }
        exponent = (biased == 0 ? 1 : biased) - 16383 - 112;
        return w;
    };
    auto less = [](const Wide& x, const Wide& y) {
        return x.hi < y.hi || (x.hi == y.hi && x.lo < y.lo);
    };
    auto shift_left = [](const Wide& x, int n) {
        Wide r{x.hi, x.lo};
        for (int i = 0; i < n; i++) {
            r.hi = (r.hi << 1) | (r.lo >> 63);
            r.lo <<= 1;
        }
        return r;
    };
    auto bit_length = [](const Wide& x) {
        int n = 0;
        for (uint64_t t = x.hi ? x.hi : x.lo; t; t >>= 1) n++;
        return x.hi ? n + 64 : n;
    };
    int ea, eb;
    Wide ma = significand(a, ea);
    Wide divisor = significand(b, eb);
    int result_exponent = std::min(ea, eb);
    int trailing_zero_bits = 0;
    if (ea >= eb) {
        trailing_zero_bits = ea - eb;
    } else if (bit_length(divisor) + (eb - ea) > 127) {
        divisor = Wide{~0ULL, ~0ULL};
    } else {
        divisor = shift_left(divisor, eb - ea);
    }
    Wide r{0, 0};
    auto step = [&](int bit) {
        r = shift_left(r, 1);
        r.lo |= static_cast<uint64_t>(bit);
        if (!less(r, divisor)) {
            uint64_t borrow = r.lo < divisor.lo;
            r.lo -= divisor.lo;
            r.hi -= divisor.hi + borrow;
        }
    };
    for (int i = 112; i >= 0; i--) {
        int bit = i >= 64 ? static_cast<int>((ma.hi >> (i - 64)) & 1)
                          : static_cast<int>((ma.lo >> i) & 1);
        step(bit);
    }
    for (int i = 0; i < trailing_zero_bits; i++) {
        step(0);
    }
    lf_float128 result;
    std::memset(result.bytes, 0, sizeof(result.bytes));
    if (r.hi != 0 || r.lo != 0) {
        int top = bit_length(r) - 1;
        int biased = top + result_exponent + 16383;
        Wide m = r;
        if (biased >= 1) {
            m = shift_left(m, 112 - top);
            m.hi &= 0x0000ffffffffffffULL;
        } else {
            m = shift_left(m, result_exponent + 16494);
            biased = 0;
        }
        for (int i = 0; i < 8; i++) {
            result.bytes[i] = static_cast<uint8_t>(m.lo >> (8 * i));
            result.bytes[8 + i] = static_cast<uint8_t>(m.hi >> (8 * i));
        }
        result.bytes[14] = static_cast<uint8_t>(biased & 0xff);
        result.bytes[15] = static_cast<uint8_t>(biased >> 8);
    }
    if (_lfortran_f128_signbit(a)) {
        result = _lfortran_f128_neg(result);
    }
    return result;
}

// --- complex(16) value access ------------------------------------------------
//
// The `ComplexConstant_t.m_re` and `m_im` fields follow the `RealConstant_t.m_r`
// convention (see "real(16) value access" above): for kind=4,8 they hold the
// values as doubles, for kind=16 each one is bit-cast from a pointer to 16
// arena-allocated bytes holding a binary128 value. All access goes through the
// helpers below.

// Whether the parts of `c` are binary128 payloads.
static inline bool complex_constant_is_r16(const ASR::ComplexConstant_t* c) {
    return extract_kind_from_ttype_t(c->m_type) == 16;
}

static inline lf_float128 complex_constant_part_r16(double part) {
    lf_float128 v;
    std::memcpy(v.bytes, real_constant_unpack_r16(part), 16);
    return v;
}

// The real part of a ComplexConstant of any kind, rounded to a double for
// kind=16.
static inline double complex_constant_re(const ASR::ComplexConstant_t* c) {
    return complex_constant_is_r16(c) ?
        _lfortran_f128_to_double(complex_constant_part_r16(c->m_re)) : c->m_re;
}

// The imaginary part of a ComplexConstant of any kind, rounded to a double for
// kind=16.
static inline double complex_constant_im(const ASR::ComplexConstant_t* c) {
    return complex_constant_is_r16(c) ?
        _lfortran_f128_to_double(complex_constant_part_r16(c->m_im)) : c->m_im;
}

// The binary128 real part of a kind=16 ComplexConstant.
static inline lf_float128 complex_constant_re_r16(const ASR::ComplexConstant_t* c) {
    LCOMPILERS_ASSERT(complex_constant_is_r16(c));
    return complex_constant_part_r16(c->m_re);
}

// The binary128 imaginary part of a kind=16 ComplexConstant.
static inline lf_float128 complex_constant_im_r16(const ASR::ComplexConstant_t* c) {
    LCOMPILERS_ASSERT(complex_constant_is_r16(c));
    return complex_constant_part_r16(c->m_im);
}

// The real (or, if `imag`, the imaginary) part of `c` as a RealConstant of
// `real_type`. A kind=16 part is exact for real(16) and rounded once for
// real(10) (see make_RealConstant_from_r16).
static inline ASR::expr_t* complex_constant_part_to_real(Allocator& al,
        const Location& loc, const ASR::ComplexConstant_t* c, bool imag,
        ASR::ttype_t* real_type) {
    if (complex_constant_is_r16(c)) {
        return make_RealConstant_from_r16(al, loc,
            imag ? complex_constant_im_r16(c) : complex_constant_re_r16(c), real_type);
    }
    return make_RealConstant_util(al, loc,
        imag ? complex_constant_im(c) : complex_constant_re(c), real_type);
}

// Build a kind=16 ComplexConstant from two binary128 values.
static inline ASR::expr_t* make_ComplexConstant_r16(Allocator& al,
        const Location& loc, lf_float128 re, lf_float128 im, ASR::ttype_t* type) {
    uint8_t* re_bytes = static_cast<uint8_t*>(al.alloc(16));
    uint8_t* im_bytes = static_cast<uint8_t*>(al.alloc(16));
    std::memcpy(re_bytes, re.bytes, 16);
    std::memcpy(im_bytes, im.bytes, 16);
    return ASR::down_cast<ASR::expr_t>(ASR::make_ComplexConstant_t(al, loc,
        real_constant_pack_r16(re_bytes), real_constant_pack_r16(im_bytes), type));
}

// The exact host value type `T` of a real(10) or real(16) constant: `long
// double` for real(10) and `lf_float128` for real(16). `ExtendedReal<T>`
// gives the access and the arithmetic needed to fold the constants of either
// kind exactly, so that both kinds share one implementation of each fold.
template <typename T> struct ExtendedReal;

template <> struct ExtendedReal<long double> {
    static constexpr int kind = 10;
    // The bytes of an array constant element, and those that hold its value
    static constexpr size_t element_size = sizeof(long double);
    static constexpr size_t value_size = real10_value_size;
    static const uint8_t* bytes(const ASR::RealConstant_t* c) {
        return real_constant_get_r10_bytes(c);
    }
    static long double get(const ASR::expr_t* e) {
        return real_constant_get_r10(ASR::down_cast<ASR::RealConstant_t>(e));
    }
    static ASR::expr_t* make(Allocator& al, const Location& loc, long double v,
            ASR::ttype_t* type) {
        return make_RealConstant_r10(al, loc, v, type);
    }
    // A complex(10) constant is a ComplexConstructor, never folded
    static bool get_complex(const ASR::expr_t* /*e*/, long double& /*re*/,
            long double& /*im*/) {
        return false;
    }
    static ASR::expr_t* make_complex(Allocator& /*al*/, const Location& /*loc*/,
            long double /*re*/, long double /*im*/, ASR::ttype_t* /*type*/) {
        return nullptr;
    }
    static long double from_double(double d) { return d; }
    static long double add(long double a, long double b) { return a + b; }
    static long double sub(long double a, long double b) { return a - b; }
    static long double mul(long double a, long double b) { return a * b; }
    static long double neg(long double a) { return -a; }
    static bool isnan(long double a) { return std::isnan(a); }
    static bool eq(long double a, long double b) { return a == b; }
    // Negative, zero or positive as `a` (not a NaN) is less than, equal to or
    // greater than `b` (not a NaN)
    static int cmp(long double a, long double b) { return (a > b) - (a < b); }
};

template <> struct ExtendedReal<lf_float128> {
    static constexpr int kind = 16;
    static constexpr size_t element_size = 16;
    static constexpr size_t value_size = 16;
    static const uint8_t* bytes(const ASR::RealConstant_t* c) {
        return real_constant_get_r16_bytes(c);
    }
    static lf_float128 get(const ASR::expr_t* e) {
        return real_expr_get_r16(e);
    }
    static ASR::expr_t* make(Allocator& al, const Location& loc, lf_float128 v,
            ASR::ttype_t* type) {
        return make_RealConstant_r16(al, loc, v, type);
    }
    // The parts of the complex constant `e`, or false if it is not complex(16)
    static bool get_complex(const ASR::expr_t* e, lf_float128& re, lf_float128& im) {
        const ASR::ComplexConstant_t* c = ASR::down_cast<ASR::ComplexConstant_t>(e);
        if (!complex_constant_is_r16(c)) return false;
        re = complex_constant_re_r16(c);
        im = complex_constant_im_r16(c);
        return true;
    }
    static ASR::expr_t* make_complex(Allocator& al, const Location& loc,
            lf_float128 re, lf_float128 im, ASR::ttype_t* type) {
        return make_ComplexConstant_r16(al, loc, re, im, type);
    }
    static lf_float128 from_double(double d) { return _lfortran_f128_from_double(d); }
    static lf_float128 add(lf_float128 a, lf_float128 b) { return _lfortran_f128_add(a, b); }
    static lf_float128 sub(lf_float128 a, lf_float128 b) { return _lfortran_f128_sub(a, b); }
    static lf_float128 mul(lf_float128 a, lf_float128 b) { return _lfortran_f128_mul(a, b); }
    static lf_float128 neg(lf_float128 a) { return _lfortran_f128_neg(a); }
    static bool isnan(lf_float128 a) { return _lfortran_f128_isnan(a); }
    static bool eq(lf_float128 a, lf_float128 b) { return _lfortran_f128_eq(a, b); }
    static int cmp(lf_float128 a, lf_float128 b) { return _lfortran_f128_cmp(a, b); }
};

// Whether `value` is a kind=16 ComplexConstant; if so, `c` is set to its
// value.
static inline bool extract_complex_r16(ASR::expr_t* value, lf_complex128& c) {
    if (!value || !ASR::is_a<ASR::ComplexConstant_t>(*value)) {
        return false;
    }
    ASR::ComplexConstant_t* cc = ASR::down_cast<ASR::ComplexConstant_t>(value);
    if (!complex_constant_is_r16(cc)) {
        return false;
    }
    c = lf_c128_make(complex_constant_re_r16(cc), complex_constant_im_r16(cc));
    return true;
}

// Build a kind=16 ComplexConstant from a complex(16) value.
static inline ASR::expr_t* make_ComplexConstant_c128(Allocator& al,
        const Location& loc, lf_complex128 c, ASR::ttype_t* type) {
    return make_ComplexConstant_r16(al, loc, c.re, c.im, type);
}

// --- complex(10) value access ------------------------------------------------
//
// A complex(10) constant is not a ComplexConstant, whose parts cannot hold x87
// values, but a ComplexConstructor from two real(10) constants (see
// `expr_value`).

// Whether `value` is a complex(10) constant; if so, `c` is set to its value.
static inline bool extract_complex_r10(ASR::expr_t* value,
        std::complex<long double>& c) {
    if (!value || !ASR::is_a<ASR::ComplexConstructor_t>(*value)) {
        return false;
    }
    ASR::ComplexConstructor_t* cc = ASR::down_cast<ASR::ComplexConstructor_t>(value);
    ASR::expr_t* re = ASR::expr_value0(cc->m_re);
    ASR::expr_t* im = ASR::expr_value0(cc->m_im);
    if (extract_kind_from_ttype_t(cc->m_type) != 10 ||
            !re || !ASR::is_a<ASR::RealConstant_t>(*re) ||
            !im || !ASR::is_a<ASR::RealConstant_t>(*im) ||
            extract_kind_from_ttype_t(ASR::expr_type0(re)) != 10 ||
            extract_kind_from_ttype_t(ASR::expr_type0(im)) != 10) {
        return false;
    }
    c = std::complex<long double>(
        real_constant_get_r10(ASR::down_cast<ASR::RealConstant_t>(re)),
        real_constant_get_r10(ASR::down_cast<ASR::RealConstant_t>(im)));
    return true;
}

// Build the complex(10) constant of `type` with the value `c`.
static inline ASR::expr_t* make_ComplexConstant_r10(Allocator& al,
        const Location& loc, std::complex<long double> c, ASR::ttype_t* type) {
    ASR::ttype_t* real_type = ASR::down_cast<ASR::ttype_t>(
        ASR::make_Real_t(al, loc, 10));
    return ASR::down_cast<ASR::expr_t>(ASR::make_ComplexConstructor_t(al, loc,
        make_RealConstant_r10(al, loc, c.real(), real_type),
        make_RealConstant_r10(al, loc, c.imag(), real_type), type, nullptr));
}

// Kind-aware counterpart of `ASR::make_ComplexConstant_t` taking two doubles:
// for kind=4 the values are rounded to real(4), and for kind=16 they are
// widened to binary128. This is the single supported way to build a complex
// constant from host doubles when the kind may be 4 or 16.
static inline ASR::asr_t* make_ComplexConstant_util(Allocator& al,
        const Location& loc, double re, double im, ASR::ttype_t* type) {
    int kind = extract_kind_from_ttype_t(type);
    if (kind == 16) {
        return &make_ComplexConstant_r16(al, loc, _lfortran_f128_from_double(re),
            _lfortran_f128_from_double(im), type)->base;
    }
    return ASR::make_ComplexConstant_t(al, loc, round_to_kind_double(re, kind),
        round_to_kind_double(im, kind), type);
}

// The type `type` with the kind of its element type replaced by `kind`.
ASR::ttype_t* type_with_kind(Allocator &al, ASR::ttype_t* type, int kind);

ASR::Variable_t* expr_to_variable_or_null(ASR::expr_t* expr);

static inline ASR::Variable_t* EXPR2VAR(const ASR::expr_t *f)
{
    return ASR::down_cast<ASR::Variable_t>(symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(f)->m_v));
}

static inline ASR::Function_t* EXPR2FUN(const ASR::expr_t *f)
{
    return ASR::down_cast<ASR::Function_t>(symbol_get_past_external(
                ASR::down_cast<ASR::Var_t>(f)->m_v));
}

static inline ASR::ttype_t* expr_type(const ASR::expr_t *f)
{
    return ASR::expr_type0(f);
}

static inline ASR::ttype_t* subs_expr_type(std::map<std::string, std::pair<ASR::ttype_t*, ASR::symbol_t*>> subs,
        const ASR::expr_t *expr) {
    ASR::ttype_t *ttype = ASRUtils::expr_type(expr);
    if (ASR::is_a<ASR::TypeParameter_t>(*ttype)) {
        ASR::TypeParameter_t *tparam = ASR::down_cast<ASR::TypeParameter_t>(ttype);
        ttype = subs[tparam->m_param].first;
    }
    return ttype;
}

ASR::ttype_t* symbol_type(const ASR::symbol_t *f);

ASR::expr_t* get_expr_from_sym(Allocator& al, ASR::symbol_t* sym);

static inline bool is_class_type(ASR::ttype_t* type) {
    if (ASR::is_a<ASR::StructType_t>(*type)) {
        ASR::StructType_t* struct_type = ASR::down_cast<ASR::StructType_t>(type);
        return !struct_type->m_is_cstruct;
    }
    return false;
}

std::string symbol_type_name(const ASR::symbol_t &s);

ASR::abiType symbol_abi(const ASR::symbol_t *f);

std::string type_to_str_fortran_expr(const ASR::ttype_t *t, ASR::expr_t* expr);

std::string type_to_str_fortran_symbol(const ASR::ttype_t *t, ASR::symbol_t* sym, bool show_kind = false);

char *symbol_name(const ASR::symbol_t *f);
// Includes contained scopes: whole-routine restrictions must also respect
// regions granting asynchronous/volatile access to the canonical entity.
// Use include_nested=false when checking each scope enclosing a use site.
bool has_scoped_variable_attribute(const ASR::Variable_t &variable,
    const SymbolTable *scope, bool include_nested = true);

std::string symbol_to_str_fortran(const ASR::symbol_t &s, bool add_symbol_access_specifiers);

ASR::ttype_t* get_contained_type(ASR::ttype_t* asr_type, int overload=0);

ASR::array_physical_typeType extract_physical_type(ASR::ttype_t* e);

ASR::abiType expr_abi(ASR::expr_t* e);

char *symbol_name(const ASR::symbol_t *f);

bool get_class_proc_nopass_val(ASR::symbol_t* func_sym);

// Returns the index of the pass argument in the function's formal parameter
// list. Returns 0 when pass_arg is unspecified (default pass = first arg).
size_t get_pass_arg_index(ASR::symbol_t* a_name);

void encode_dimensions(size_t n_dims, std::string& res,
    bool use_underscore_sep=false);

std::string type_to_str_fortran_symbol(const ASR::ttype_t* t,
                                                     ASR::symbol_t* struct_sym,
                                                     bool show_kind);

static inline std::string intrinsic_type_to_str_with_kind(const ASR::ttype_t* t, int kind) {
    return type_to_str_fortran_symbol(t, nullptr) + "_" + std::to_string(kind);
}

std::string type_to_str_fortran_expr(const ASR::ttype_t* t, ASR::expr_t* expr);

// Returns type string with kind specifier for error messages (e.g., "integer(4)", "real(8)")
// Use this ONLY in error message contexts where kind differences need to be shown.
// For symbol names, variable names, and ASR dumps, use type_to_str_fortran_symbol instead.
std::string type_to_str_with_kind(const ASR::ttype_t* t, ASR::expr_t* expr);

std::string type_to_str_with_substitution(ASR::expr_t* expr, const ASR::ttype_t *t,
    std::map<std::string, std::pair<ASR::ttype_t*, ASR::symbol_t*>> subs);

static inline std::string binop_to_str(const ASR::binopType t) {
    switch (t) {
        case (ASR::binopType::Add): { return " + "; }
        case (ASR::binopType::Sub): { return " - "; }
        case (ASR::binopType::Mul): { return "*"; }
        case (ASR::binopType::Div): { return "/"; }
        default : throw LCompilersException("Cannot represent the binary operator as a string");
    }
}

std::string cmpop_to_str(const ASR::cmpopType t);

static inline std::string logicalbinop_to_str_python(const ASR::logicalbinopType t) {
    switch (t) {
        case (ASR::logicalbinopType::And): { return " && "; }
        case (ASR::logicalbinopType::Or): { return " || "; }
        case (ASR::logicalbinopType::Eqv): { return " == "; }
        case (ASR::logicalbinopType::NEqv): { return " != "; }
        default : throw LCompilersException("Cannot represent the boolean operator as a string");
    }
}

// The kinds of real and complex whose constants hold more than a double: a
// real constant of these kinds stores its bytes behind a pointer. A constant
// complex(16) value is a ComplexConstant holding binary128 parts, and a
// constant complex(10) value is a ComplexConstructor from two real(10)
// constants (see `expr_value`).
static inline bool is_wide_float_kind(int kind) {
    return kind == 10 || kind == 16;
}

static inline ASR::expr_t* expr_value(ASR::expr_t *f)
{
    ASR::expr_t* value = ASR::expr_value0(f);
    if (value == nullptr && f->type == ASR::exprType::ComplexConstructor) {
        // A constant complex(10) value is a constructor from two real(10)
        // constants (a ComplexConstant holds no x87 parts), which is its own
        // value.
        ASR::ComplexConstructor_t* c = (ASR::ComplexConstructor_t*)f;
        ASR::expr_t* re = ASR::expr_value0(c->m_re);
        ASR::expr_t* im = ASR::expr_value0(c->m_im);
        if (re && im && re->type == ASR::exprType::RealConstant &&
                im->type == ASR::exprType::RealConstant &&
                extract_kind_from_ttype_t(c->m_type) == 10) {
            return f;
        }
    }
    return value;
}

std::pair<char**, size_t> symbol_dependencies(const ASR::symbol_t *f);

static inline bool is_present_in_current_scope(ASR::ExternalSymbol_t* external_symbol, SymbolTable* current_scope) {
        SymbolTable* scope = external_symbol->m_parent_symtab;
        while (scope != nullptr) {
            if (scope->get_counter() == current_scope->get_counter()) {
                return true;
            }
            scope = scope->parent;
        }
        return false;
    }

// Whether `scope` is `inner` or one of the scopes that enclose it, up to
// `outer`. Between a procedure (`outer`) and a scope of its body (`inner`) are
// its BLOCK and ASSOCIATE scopes: a procedure declared in one of them is not a
// dependency of the procedure.
static inline bool is_scope_between(SymbolTable *scope, SymbolTable *inner,
        SymbolTable *outer) {
    for (SymbolTable *s = inner; s != nullptr; s = s->parent) {
        if (s->get_counter() == scope->get_counter()) {
            return true;
        }
        if (s == outer) {
            break;
        }
    }
    return false;
}

SymbolTable *symbol_parent_symtab(const ASR::symbol_t *f);

// The scope of the procedure, program, module, ... that `scope` belongs to:
// `scope` itself, unless it is the scope of a BLOCK or ASSOCIATE construct,
// which belongs to the procedure, program, ... it is nested in.
SymbolTable *scope_past_constructs(SymbolTable *scope);

// Returns the `symbol`'s symtab, or nullptr if the symbol has no symtab
SymbolTable *symbol_symtab(const ASR::symbol_t *f);

// For a pass that moves the symbol tables of procedures to new procedures:
// `moved_scopes` has the name of the old procedure of each. Updates the paths of
// the ExternalSymbols in `symtab` that lead through them to a derived type that
// the procedure declares, such as `m, [f, loc], s` for its component `s`.
void update_paths_to_moved_scopes(SymbolTable *symtab,
    const std::map<const SymbolTable*, std::string> &moved_scopes);

// Calls `f` with each symbol of `scope` and, recursively, of the scopes of
// the BLOCK and ASSOCIATE constructs in it. The procedures declared by an
// interface block in a BLOCK construct are in the scope of the BLOCK, so a
// pass that transforms the procedures declared in a procedure or program
// has to visit these scopes too.
template <typename F>
static inline void for_each_symbol_in_scope_and_constructs(SymbolTable *scope, const F &f)
{
    for (auto &item : scope->get_scope()) {
        f(item.second);
        if (ASR::is_a<ASR::Block_t>(*item.second) ||
                ASR::is_a<ASR::AssociateBlock_t>(*item.second)) {
            for_each_symbol_in_scope_and_constructs(symbol_symtab(item.second), f);
        }
    }
}

static inline ASR::symbol_t *get_asr_owner(const ASR::symbol_t *sym) {
    const SymbolTable *s = symbol_parent_symtab(sym);
    if( s->asr_owner == nullptr ||
        !ASR::is_a<ASR::symbol_t>(*s->asr_owner) ) {
        return nullptr;
    }
    return ASR::down_cast<ASR::symbol_t>(s->asr_owner);
}

// True if this scope belongs to a procedure of a Template, i.e. a templated
// reference written here is being compiled as part of the template itself
// rather than instantiating it.
//
// Every link in the chain is optional. A scope owned by a Program has the
// TranslationUnit as its parent, which is not a symbol, so the walk stops
// there and the answer is false -- a templated reference in a main program
// instantiates, it is not inside a template.
static inline bool is_owned_by_template(const SymbolTable *scope) {
    if( scope == nullptr || scope->asr_owner == nullptr ||
        !ASR::is_a<ASR::symbol_t>(*scope->asr_owner) ) {
        return false;
    }
    ASR::symbol_t *owner = get_asr_owner(
        ASR::down_cast<ASR::symbol_t>(scope->asr_owner));
    return owner != nullptr && ASR::is_a<ASR::Template_t>(*owner);
}

// True if this scope belongs to a TranslationUnit.
//
// Interactive evaluation chains one TranslationUnit per cell, each scope
// parented to the previous cell's, so a scope chain no longer ends at the only
// TranslationUnit -- it passes through one per cell. Walks that look for "the"
// translation unit therefore have to stop at the nearest one, which is the cell
// currently being compiled. With a single TranslationUnit (ordinary
// compilation) the nearest one is also the root, so nothing changes.
static inline bool is_tu_scope(const SymbolTable *s) {
    return s->asr_owner != nullptr && ASR::is_a<ASR::unit_t>(*s->asr_owner);
}

// Interactive evaluation compiles one TranslationUnit per cell, chained by
// scope, and a cell may redeclare a name an earlier cell already used. Both
// declarations stay live -- code compiled earlier keeps using the old one -- so
// they need distinct symbols. Qualify by the cell a symbol belongs to, the way
// symbols in a module are qualified by the module. The first cell is
// unqualified, so that it and ordinary compilation produce identical symbols.
std::string cell_prefix(const SymbolTable *s);

// Returns the Module_t the symbol is in, or nullptr if not in a module
static inline ASR::Module_t *get_sym_module(const ASR::symbol_t *sym) {
    const SymbolTable *s = symbol_parent_symtab(sym);
    while (s->parent != nullptr && !is_tu_scope(s)) {
        ASR::symbol_t *asr_owner = ASR::down_cast<ASR::symbol_t>(s->asr_owner);
        if (ASR::is_a<ASR::Module_t>(*asr_owner)) {
            return ASR::down_cast<ASR::Module_t>(asr_owner);
        }
        s = s->parent;
    }
    return nullptr;
}

// Whether `sym` is a generic procedure or operator bound to a derived type.
static inline bool is_type_bound_generic(ASR::symbol_t *sym) {
    ASR::asr_t *owner = symbol_parent_symtab(symbol_get_past_external(sym))->asr_owner;
    return owner != nullptr && ASR::is_a<ASR::symbol_t>(*owner)
        && ASR::is_a<ASR::Struct_t>(*ASR::down_cast<ASR::symbol_t>(owner));
}

// The type-bound generic `name` of the derived type of `operand`, which may be
// an array, or of the nearest type that it extends; null if there is none.
ASR::symbol_t* type_bound_generic(ASR::expr_t* operand, const std::string &name);

// Whether `sym` is a symbol of `scope` or of a scope that contains it.
static inline bool is_symbol_of_scope_chain(SymbolTable *scope, ASR::symbol_t *sym) {
    SymbolTable *sym_scope = symbol_parent_symtab(sym);
    for (SymbolTable *s = scope; s != nullptr; s = s->parent) {
        if (s == sym_scope) {
            return true;
        }
    }
    return false;
}

// The symbol through which `scope` calls `proc`, a procedure bound to the
// type-bound operator `generic`. A type and its bindings can be used
// without `use`, so the procedure is imported here, at the call, as
// `<proc>@<generic>`, unless `scope` already has it.
ASR::symbol_t *import_type_bound_specific(Allocator &al, SymbolTable *scope,
    ASR::symbol_t *proc, const std::string &generic);

ASR::symbol_t *get_asr_owner(const ASR::expr_t *expr);

// Returns the Module_t the symbol is in, or nullptr if not in a module
// or no asr_owner yet
ASR::Module_t *get_sym_module0(const ASR::symbol_t *sym);

// Returns true if `name` was produced by the compiler itself (an ASR pass or
// an intrinsic lowering) rather than written by the user. Such names must not
// appear in diagnostics, and symbols carrying them are exempt from checks that
// only make sense for user-written code.
// The spellings in use today are `__libasr_created_*`, `__libasr_created__*`,
// `__libasr__created__var__*`, `__libasr_index_*`, `__libasr_omp_arg_*`,
// `_lcompilers_*` and `__lcompilers*`, so the two families are matched by
// their common prefix. Matching is anchored at the start on purpose: a
// user-written name that merely contains one of these is not generated.
static inline bool is_compiler_generated_name(const std::string &name) {
    return startswith(name, "__libasr")
        || startswith(name, "_lcompilers_")
        || startswith(name, "__lcompilers");
}

// Returns true if the Function is intrinsic, otherwise false
template <typename T>
static inline bool is_intrinsic_procedure(const T *fn) {
    ASR::symbol_t *sym = (ASR::symbol_t*)fn;
    ASR::Module_t *m = get_sym_module0(sym);
    if (m != nullptr) {
        if (startswith(m->m_name, "lfortran_intrinsic")) return true;
    }
    return false;
}

bool is_intrinsic_symbol(const ASR::symbol_t *fn);

// Returns true if the Function is intrinsic, otherwise false
// This version uses the `intrinsic` member of `Module`, so it
// should be used instead of is_intrinsic_procedure
bool is_intrinsic_function2(const ASR::Function_t *fn);

// Returns true if the Function is intrinsic, otherwise false
template <typename T>
static inline bool is_intrinsic_optimization(const T *routine) {
    ASR::symbol_t *sym = (ASR::symbol_t*)routine;
    if( ASR::is_a<ASR::ExternalSymbol_t>(*sym) ) {
        ASR::ExternalSymbol_t* ext_sym = ASR::down_cast<ASR::ExternalSymbol_t>(sym);
        return (std::string(ext_sym->m_module_name).find("lfortran_intrinsic_optimization") != std::string::npos);
    }
    ASR::Module_t *m = get_sym_module0(sym);
    if (m != nullptr) {
        return (std::string(m->m_name).find("lfortran_intrinsic_optimization") != std::string::npos);
    }
    return false;
}

// Returns true if all arguments have a `value`
static inline bool all_args_have_value(const Vec<ASR::expr_t*> &args) {
    for (auto &a : args) {
        ASR::expr_t *v = expr_value(a);
        if (v == nullptr) return false;
    }
    return true;
}

/*

This function determines if a given expression represents a variable according
to the rules of Fortran variable definitions. Here's an illustration of declaration's:

```fortran
    CHARACTER(len=5) x, y(3)
    INTEGER, PARAMETER :: i
    TYPE (EMPLOYEE) e
        INTEGER age
    END TYPE EMPLOYEE
```

then 'x', 'y', 'y(1)', 'y(1:2)', 'e % age' are all variables, while 'i' isn't

TODO: this definitely needs some extensions to include others as "variable"'s
*/
bool is_variable(ASR::expr_t* a_value);

// `p => tgt` in a declaration associates the pointer with a designator — a
// whole variable, an array element or section, or a component — instead of
// giving it a value. `is_static_pointer_association` says which of these a
// backend lays out as static data; the `global_init` pass turns the rest into
// the pointer assignment that runs before any user code observes the pointer.
//
// A named constant is not a valid target, so a `parameter` at the base of the
// designator says no. `=> null()` is a value, not a designator, and is laid
// out statically as before.
bool is_pointer_association_initializer(ASR::expr_t* init);

// Whether `expr` designates a named constant or a subobject of one, such as
// `c(1)%k` or `c(2:3)` for a PARAMETER `c`. Such a designator is a constant,
// not a variable, so it cannot be defined.
bool is_named_constant_designator(ASR::expr_t* expr);

// Returns true if expression can be safely used as an actual argument for
// INTENT(OUT/INOUT) dummy arguments.
bool is_modifiable_actual_argument_expr(ASR::expr_t* a_value);

// What `expr` designates a part or a view of: `s` for `s%list(2)%n`. Any other
// expression is its own base.
ASR::expr_t* get_designator_base(ASR::expr_t* expr);

// Whether `expr` designates a variable, or a part of one, that a dummy argument
// can be associated with: a conversion of its value does not, nor does a named
// constant.
bool is_variable_designator(ASR::expr_t* expr);

// `call_arg_t::m_by_reference` tells whether the dummy argument is the variable
// that the actual argument designates, or has its own copy of its value. All
// the cases are listed in doc/src/asr/asr_nodes/helper_nodes/call_arg.md.

// Whether `value` can be passed by reference to `dummy`, which is null if it is
// not known.
bool can_pass_by_reference(ASR::expr_t* value, const ASR::Variable_t* dummy,
    bool is_elemental);

// Whether argument `i` of a call to `procedure` could be passed by reference,
// but is not, as in `call f((x))`: the caller has to copy the variable. A VALUE
// dummy argument is a copy already, unless `procedure` is elemental and the
// argument is an array, and any other expression is evaluated into a temporary
// anyway.
bool is_variable_passed_by_value(const ASR::call_arg_t* args, size_t i,
    ASR::symbol_t* procedure);

// Completes the arguments of a call to `procedure`: those that cannot be passed
// by reference are passed by value.
void set_by_reference(ASR::call_arg_t* args, size_t n_args, ASR::symbol_t* procedure);

// Updates `arg` after its value, or a part of it, was replaced. `old_base` is
// the `get_designator_base` of the value before that. A value is passed by
// value, and a temporary that now holds the value is passed by reference. This
// does not know the procedure: call `set_by_reference` after it. The visitors
// and replacers that asdl_cpp.py generates do this.
void update_by_reference(ASR::call_arg_t& arg, ASR::expr_t* old_base);

// The generated visitors and replacers use these around the replacement of the
// arguments of a call. Only the arguments that were passed by value before it
// are checked: a pass can change the dummy arguments of `procedure` first and
// its calls later, and in between the two do not match. An element of an array that
// replaced the array is also checked, because a VALUE dummy argument gets a copy.
std::vector<bool> get_by_reference(const ASR::call_arg_t* args, size_t n_args);
void limit_by_reference(ASR::call_arg_t* args, size_t n_args,
    ASR::symbol_t* procedure, const std::vector<bool>& old);

// The arguments of a constructor are the values of its components.
void set_by_value(ASR::call_arg_t* args, size_t n_args);

// Passes `arg` by value, unless `dummy`, which is null if it is not known, needs
// the variable: it is allocatable or a pointer, or the procedure defines it.
void set_by_value(ASR::call_arg_t& arg, const ASR::Variable_t* dummy);

// The arguments of a GpuKernelLaunch: the arrays and derived types that a kernel
// changes are changed on the host, scalars are copied to the device.
bool is_launch_argument_by_reference(ASR::expr_t* value);
void set_launch_by_reference(ASR::call_arg_t* args, size_t n_args);

// These create a call from arguments that need no conversion. Use them instead
// of the functions in `ASR`, which leave `m_by_reference` as it is.
ASR::asr_t* make_FunctionCall_t_from_args(Allocator &al, const Location &loc,
    ASR::symbol_t* name, ASR::symbol_t* original_name, ASR::call_arg_t* args,
    size_t n_args, ASR::ttype_t* type, ASR::expr_t* value, ASR::expr_t* dt);
ASR::asr_t* make_SubroutineCall_t_from_args(Allocator &al, const Location &loc,
    ASR::symbol_t* name, ASR::symbol_t* original_name, ASR::call_arg_t* args,
    size_t n_args, ASR::expr_t* dt, bool strict_bounds_checking);

bool is_value_constant(ASR::expr_t *a_value);

// Whether `value`, given for the component `member` of a structure
// constructor, keeps the constructor a constant expression. An omitted value
// does. An allocatable component is part of a constant only when it is given
// null() (Fortran 2018, 10.1.12): any other value has to be allocated at run
// time. Other components, including a pointer component given null() or a
// procedure as its initialization target, need a constant.
bool is_constant_struct_component_value(ASR::symbol_t* member,
    ASR::expr_t* value);

// A local that is neither saved nor a parameter is initialized on every entry
// to its procedure or BLOCK. A non-constant initializer on such a local is
// how a pass evaluates a specification expression, such as the bound of an
// automatic array, exactly once on entry.
static inline bool is_entry_initialized_local(const ASR::Variable_t &v) {
    return v.m_intent == ASR::intentType::Local &&
        v.m_storage == ASR::storage_typeType::Default &&
        v.m_symbolic_value != nullptr && v.m_value == nullptr &&
        ASR::is_a<ASR::Integer_t>(*v.m_type) &&
        !is_value_constant(v.m_symbolic_value);
}

// The first local of `scope` whose value or descriptor metadata is needed by
// `expr` but is not defined on entry. Inquiries do not need element values.
const ASR::Variable_t* undefined_local_on_entry(ASR::expr_t* expr, SymbolTable* scope);

// Whether `f` is a reference to the intrinsic MAX.
bool is_intrinsic_max(const ASR::IntrinsicElementalFunction_t &f);

// A Variable of HostAssociated storage denotes a variable of the host of its
// procedure, which its symbolic_value designates through the frame dummy
// argument of the procedure.
static inline bool is_host_associated(const ASR::Variable_t &v) {
    return v.m_storage == ASR::storage_typeType::HostAssociated;
}

// Whether `v` has storage of its own, which its scope allocates, initializes,
// finalizes and deallocates. A variable in a common block lives in the
// storage of the block, and a HostAssociated variable denotes the storage of
// a host variable.
static inline bool has_own_storage(const ASR::Variable_t &v) {
    return v.m_common_block == nullptr && !is_host_associated(v);
}

// Whether an internal procedure reaches the host variable `v` through the
// frame of its host (see nested_vars). A variable in a common block lives in
// the static storage of the block, and each thread has its own threadprivate
// variable: internal procedures reference them directly.
static inline bool is_reached_through_host_frame(const ASR::Variable_t &v) {
    return v.m_common_block == nullptr &&
        v.m_storage != ASR::storage_typeType::Threadprivate;
}

static inline bool is_reference(const ASR::ttype_t *t) {
    return t != nullptr && ASR::is_a<ASR::Reference_t>(*t);
}

// The member of `x` when it is a member of Reference type, which `x` then
// designates the referenced variable of; nullptr otherwise.
static inline ASR::Variable_t* get_reference_member(
        const ASR::StructInstanceMember_t &x) {
    ASR::symbol_t *member = symbol_get_past_external(x.m_m);
    if (member == nullptr || !ASR::is_a<ASR::Variable_t>(*member)) {
        return nullptr;
    }
    ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(member);
    return is_reference(v->m_type) ? v : nullptr;
}

// Whether `decl` declares the type of a frame (see nested_vars): a derived
// type with a member of Reference type.
static inline bool is_frame_type(ASR::symbol_t *decl) {
    decl = decl != nullptr ? symbol_get_past_external(decl) : nullptr;
    if (decl == nullptr || !ASR::is_a<ASR::Struct_t>(*decl)) {
        return false;
    }
    for (auto &item: ASR::down_cast<ASR::Struct_t>(decl)->m_symtab->get_scope()) {
        if (ASR::is_a<ASR::Variable_t>(*item.second) && is_reference(
                ASR::down_cast<ASR::Variable_t>(item.second)->m_type)) {
            return true;
        }
    }
    return false;
}

// Whether `decl` is the type of the frame slots of a thunk pool (see
// nested_vars): a derived type whose one member is a pointer to a frame.
static inline bool is_frame_slot_type(ASR::symbol_t *decl) {
    decl = decl != nullptr ? symbol_get_past_external(decl) : nullptr;
    if (decl == nullptr || !ASR::is_a<ASR::Struct_t>(*decl)) {
        return false;
    }
    ASR::Struct_t *s = ASR::down_cast<ASR::Struct_t>(decl);
    if (s->n_members != 1) {
        return false;
    }
    ASR::symbol_t *member = s->m_symtab->get_symbol(s->m_members[0]);
    if (member == nullptr || !ASR::is_a<ASR::Variable_t>(*member)) {
        return false;
    }
    ASR::Variable_t *m = ASR::down_cast<ASR::Variable_t>(member);
    return m->m_type != nullptr && ASR::is_a<ASR::Pointer_t>(*m->m_type) &&
        is_frame_type(m->m_type_declaration);
}

// Whether `v` holds frame slots of a host (see nested_vars), which the
// procedures nested in the host read directly: a saved pointer to a frame,
// or the saved array of the frame slots of the thunk pools.
static inline bool is_frame_slot(const ASR::Variable_t &v) {
    if (v.m_storage != ASR::storage_typeType::Save || v.m_type == nullptr) {
        return false;
    }
    if (ASR::is_a<ASR::Pointer_t>(*v.m_type)) {
        return is_frame_type(v.m_type_declaration);
    }
    return ASR::is_a<ASR::Array_t>(*v.m_type) &&
        is_frame_slot_type(v.m_type_declaration);
}

// Whether `sym` can be a frame entry (see nested_vars), which a FrameAddress
// names: an internal procedure (with a body, declared in a procedure or main
// program) whose last dummy argument is a type(c_ptr) value, through which it
// takes the frame of its host.
static inline bool is_frame_entry(ASR::symbol_t *sym) {
    if (sym == nullptr || !ASR::is_a<ASR::Function_t>(*sym)) {
        return false;
    }
    ASR::Function_t *f = ASR::down_cast<ASR::Function_t>(sym);
    ASR::asr_t *owner = f->m_symtab->parent->asr_owner;
    if (owner == nullptr || !ASR::is_a<ASR::symbol_t>(*owner) ||
            !(ASR::is_a<ASR::Function_t>(*ASR::down_cast<ASR::symbol_t>(owner)) ||
              ASR::is_a<ASR::Program_t>(*ASR::down_cast<ASR::symbol_t>(owner))) ||
            f->n_args == 0 || ASR::down_cast<ASR::FunctionType_t>(
                f->m_function_signature)->m_deftype !=
                    ASR::deftypeType::Implementation ||
            !ASR::is_a<ASR::Var_t>(*f->m_args[f->n_args - 1])) {
        return false;
    }
    ASR::symbol_t *last = ASR::down_cast<ASR::Var_t>(f->m_args[f->n_args - 1])->m_v;
    return ASR::is_a<ASR::Variable_t>(*last) &&
        ASR::down_cast<ASR::Variable_t>(last)->m_value_attr &&
        ASR::is_a<ASR::CPtr_t>(*ASR::down_cast<ASR::Variable_t>(last)->m_type);
}

// The common block in whose storage `v` lives, or nullptr when `v` has
// storage of its own.
static inline ASR::CommonBlock_t* get_common_block(const ASR::Variable_t *v) {
    if (v->m_common_block == nullptr) {
        return nullptr;
    }
    return ASR::down_cast<ASR::CommonBlock_t>(v->m_common_block);
}

// A view of a common block that a translation unit defines gives its
// storage initial values exactly when one of its variables has one.
void update_common_block_role(ASR::CommonBlock_t *block);

static inline bool is_value_constant(ASR::expr_t *a_value, int64_t& const_value) {
    if( a_value == nullptr ) {
        return false;
    }
    if (ASR::is_a<ASR::IntegerConstant_t>(*a_value)) {
        return extract_int64_from_constant(a_value, const_value);
    } else {
        return false;
    }
}

static inline bool is_value_constant(ASR::expr_t *a_value, bool& const_value) {
    if( a_value == nullptr ) {
        return false;
    }
    if (ASR::is_a<ASR::LogicalConstant_t>(*a_value)) {
        ASR::LogicalConstant_t* const_logical = ASR::down_cast<ASR::LogicalConstant_t>(a_value);
        const_value = const_logical->m_value;
    } else {
        return false;
    }
    return true;
}

bool is_value_constant(ASR::expr_t *a_value, double& const_value);

static inline bool is_value_constant(ASR::expr_t *a_value, std::string& const_value) {
    if( a_value == nullptr ) {
        return false;
    }
    if (ASR::is_a<ASR::StringConstant_t>(*a_value)) {
        ASR::StringConstant_t* const_string = ASR::down_cast<ASR::StringConstant_t>(a_value);
        const_value = std::string(const_string->m_s);
    } else {
        return false;
    }
    return true;
}

bool is_value_equal(ASR::expr_t* test_expr, ASR::expr_t* desired_expr);

bool is_value_in_range(ASR::expr_t* start, ASR::expr_t* end, ASR::expr_t* value);

// Returns true if the expression is an array constant of real(16) or complex(16)
// elements
static inline bool is_kind16_array_constant(ASR::expr_t* a_value) {
    if( !a_value || !ASR::is_a<ASR::ArrayConstant_t>(*a_value) ) {
        return false;
    }
    ASR::ttype_t* elem_type = ASRUtils::extract_type(ASRUtils::expr_type(a_value));
    return (ASR::is_a<ASR::Real_t>(*elem_type) || ASR::is_a<ASR::Complex_t>(*elem_type)) &&
        ASRUtils::extract_kind_from_ttype_t(elem_type) == 16;
}

// Returns true if the expression is an array constant of real(10) elements
static inline bool is_real10_array_constant(ASR::expr_t* a_value) {
    if( !a_value || !ASR::is_a<ASR::ArrayConstant_t>(*a_value) ) {
        return false;
    }
    ASR::ttype_t* elem_type = ASRUtils::extract_type(ASRUtils::expr_type(a_value));
    return ASR::is_a<ASR::Real_t>(*elem_type) &&
        ASRUtils::extract_kind_from_ttype_t(elem_type) == 10;
}

// Whether the elements of `type` are real(10), real(16) or complex(16), whose
// constants are not stored as host floating point values of their type (see
// ExtendedReal)
static inline bool is_extended_real_or_complex(ASR::ttype_t* type) {
    ASR::ttype_t* t = ASRUtils::extract_type(type);
    int kind = ASRUtils::extract_kind_from_ttype_t(t);
    return (ASR::is_a<ASR::Real_t>(*t) && (kind == 10 || kind == 16)) ||
        (ASR::is_a<ASR::Complex_t>(*t) && kind == 16);
}

// Returns true if the expression is an array constant of real(10), real(16)
// or complex(16) elements
static inline bool is_extended_array_constant(ASR::expr_t* a_value) {
    return a_value && ASR::is_a<ASR::ArrayConstant_t>(*a_value) &&
        is_extended_real_or_complex(ASRUtils::expr_type(a_value));
}

// Returns true if all arguments are evaluated
// `allow_wide_complex` accepts complex(10) and complex(16) constants, for the
// callers that evaluate them without rounding to a double.
// `allow_extended_arrays` accepts real(10), real(16) and complex(16) array
// constants, for the callers that evaluate such an array element by element.
static inline bool all_args_evaluated(const Vec<ASR::expr_t*> &args, bool ignore_null=false,
        bool allow_wide_complex=false, bool allow_extended_arrays=false) {
    for (auto &a : args) {
        if (ignore_null && !a) continue;
        ASR::expr_t* a_value = ASRUtils::expr_value(a);
        if( !is_value_constant(a_value) ) {
            return false;
        }
        // A complex(10) constant is a ComplexConstructor of two real(10)
        // constants, which would lose precision as a double.
        std::complex<long double> c10;
        if( a_value && ASR::is_a<ASR::ComplexConstructor_t>(*a_value) &&
                !(allow_wide_complex && extract_complex_r10(a_value, c10)) ) {
            return false;
        }
        // Intrinsic folding evaluates complex values as doubles, which would
        // lose precision for complex(16).
        if( !allow_wide_complex && a_value && ASR::is_a<ASR::ComplexConstant_t>(*a_value) &&
                ASRUtils::complex_constant_is_r16(
                    ASR::down_cast<ASR::ComplexConstant_t>(a_value)) ) {
            return false;
        }
        // The array intrinsics read the elements of an array constant as
        // doubles, which would lose precision for real(10), real(16) and
        // complex(16).
        if( !allow_extended_arrays && is_extended_array_constant(a_value) ) {
            return false;
        }
    }
    return true;
}

static inline std::string get_mangled_name(ASR::Module_t* module, std::string symbol_name) {
    std::string module_name = module->m_name;
    if( module_name == symbol_name ) {
        return "__" + std::string(module->m_name) + "_" + symbol_name;
    } else {
        return symbol_name;
    }
}

// Returns true if all arguments are evaluated
// Overload for array
bool all_args_evaluated(const Vec<ASR::array_index_t> &args);

ASR::Variable_t* extract_ExternalSymbol_Variable(ASR::expr_t* a_expr);

bool extract_value(ASR::expr_t* value_expr,
    std::complex<double>& value);

bool extract_string_value(ASR::expr_t* value_expr,
    std::string& value);

template <typename T,
    typename = typename std::enable_if<
        std::is_same<T, std::complex<double>>::value == false &&
        std::is_same<T, std::complex<float>>::value == false>::type>
static inline bool extract_value(ASR::expr_t* value_expr, T& value) { // Returns extraction state.
    if( !is_value_constant(value_expr) ) {
        return false;
    }

    switch( value_expr->type ) {
        case ASR::exprType::IntegerConstant: {
            ASR::IntegerConstant_t* const_int = ASR::down_cast<ASR::IntegerConstant_t>(value_expr);
            if (ASRUtils::extract_kind_from_ttype_t(const_int->m_type) == 16) {
                if constexpr (std::is_integral<T>::value && !std::is_same<T, bool>::value) {
                    int64_t val = 0;
                    if (!extract_int64_from_constant(value_expr, val)) {
                        return false;
                    }
                    if constexpr (sizeof(T) < sizeof(int64_t)) {
                        if (val < static_cast<int64_t>(std::numeric_limits<T>::min()) ||
                            val > static_cast<int64_t>(std::numeric_limits<T>::max())) {
                            return false;
                        }
                    } else if constexpr (std::is_unsigned<T>::value) {
                        if (val < 0) {
                            return false;
                        }
                    }
                    value = static_cast<T>(val);
                    break;
                }
                return false;
            }
            value = (T) const_int->m_n;
            break;
        }
        case ASR::exprType::UnsignedIntegerConstant: {
            ASR::UnsignedIntegerConstant_t* const_int = ASR::down_cast<ASR::UnsignedIntegerConstant_t>(value_expr);
            value = (T) const_int->m_n;
            break;
        }
        case ASR::exprType::RealConstant: {
            ASR::RealConstant_t* const_real = ASR::down_cast<ASR::RealConstant_t>(value_expr);
            // kind=16 (real128) and kind=10 (x86_fp80) cannot be represented in
            // double m_r — m_r is a pointer-encoded payload.
            int r_k = ASRUtils::extract_kind_from_ttype_t(const_real->m_type);
            if (r_k == 16 || r_k == 10) {
                return false;
            }
            if constexpr (std::is_same<T, double>::value){
                value = (T) const_real->m_r;
            }
            break;
        }
        case ASR::exprType::LogicalConstant: {
            ASR::LogicalConstant_t* const_logical = ASR::down_cast<ASR::LogicalConstant_t>(value_expr);
            if constexpr (std::is_same<T, bool>::value){
                value = (T) const_logical->m_value;
            }
            break;
        }
        case ASR::exprType::StringConstant:{
            ASR::StringConstant_t* const_string = ASR::down_cast<ASR::StringConstant_t>(value_expr);
            if constexpr (std::is_same<T, char*>::value){
                value = (T) const_string->m_s;
            }
            break;
        }
        case ASR::exprType::Var: {
            ASR::Variable_t* var = EXPR2VAR(value_expr);
            if (var->m_storage == ASR::storage_typeType::Parameter
                    && !extract_value(var->m_value, value)) {
                return false;
            }
            break;
        }
        case ASR::exprType::Cast : {
            ASR::Cast_t* cast = ASR::down_cast<ASR::Cast_t>(value_expr);
            return extract_value(cast->m_arg, value);
        }
        case ASR::exprType::IntegerUnaryMinus:
        case ASR::exprType::RealUnaryMinus:
        case ASR::exprType::FunctionCall:
        case ASR::exprType::IntegerBinOp:
        case ASR::exprType::StringLen:
        case ASR::exprType::ArrayItem: {
            if (!extract_value(expr_value(value_expr), value)) {
                return false;
            }
            break;
        }
        default:
            return false;
    }
    return true;
}

template <typename T,
    typename = typename std::enable_if<
        std::is_same<T, std::complex<double>>::value == false &&
        std::is_same<T, std::complex<float>>::value == false>::type>
inline void extract_value_(ASR::expr_t* value_expr, T& value) { // Raises error if expr doesn't have value.
    bool extracted = extract_value(value_expr, value);
    if (!extracted) LCompilersException("Expr value can't be extracted");
}

static inline std::string extract_dim_value(ASR::expr_t* dim) {
    int64_t length_dim = 0;
    if( dim == nullptr ||
        !ASRUtils::extract_value(ASRUtils::expr_value(dim), length_dim)) {
        return ":";
    }

    return std::to_string(length_dim);
}

static inline std::int64_t extract_dim_value_int(ASR::expr_t* dim) {
    int64_t length_dim = 0;
    if( dim == nullptr ||
        !ASRUtils::extract_value(ASRUtils::expr_value(dim), length_dim)) {
        return -1;
    }

    return length_dim;
}

std::string type_encode_dims(size_t n_dims, ASR::dimension_t* m_dims );

// A struct or union is named by its declaration: the one of `expr`, or
// `type_declaration` when there is no expression.
std::string get_type_code(const ASR::ttype_t *t, bool use_underscore_sep=false,
    bool encode_dimensions_=true, bool set_dimensional_hint=true, ASR::expr_t* expr = nullptr,
    ASR::symbol_t* type_declaration = nullptr);

static inline std::string get_type_code(ASR::ttype_t** types, size_t n_types,
    bool use_underscore_sep=false, bool encode_dimensions=true) {
    std::string code = "";
    for( size_t i = 0; i < n_types; i++ ) {
        code += get_type_code(types[i], use_underscore_sep, encode_dimensions) + "_";
    }
    return code;
}

std::string type_to_str_python_symbol(const ASR::ttype_t *t, ASR::symbol_t* struct_sym);

static inline std::string type_to_str_python_expr(const ASR::ttype_t *t, ASR::expr_t* expr)
{
    ASR::symbol_t* struct_sym = nullptr;

    if (ASR::is_a<ASR::StructType_t>(*ASRUtils::extract_type(const_cast<ASR::ttype_t*>(t)))) {
        LCOMPILERS_ASSERT_MSG(expr != nullptr, "`expr` should be non-null for `StructType`");
        struct_sym = ASRUtils::get_struct_sym_from_struct_expr(expr);
    }

    return type_to_str_python_symbol(t, struct_sym);
}

std::string binop_to_str_python(const ASR::binopType t);

static inline bool is_immutable(const ASR::ttype_t *type) {
    return ((ASR::is_a<ASR::String_t>(*type) || ASR::is_a<ASR::Tuple_t>(*type)
        || ASR::is_a<ASR::Complex_t>(*type)));
}

// Returns a list of values
Vec<ASR::call_arg_t> get_arg_values(Allocator &al, const Vec<ASR::call_arg_t>& args);

// Converts a vector of call_arg to a vector of expr
// It skips missing call_args
static inline Vec<ASR::expr_t*> call_arg2expr(Allocator &al, const Vec<ASR::call_arg_t>& call_args) {
    Vec<ASR::expr_t*> args;
    args.reserve(al, call_args.size());
    for (auto &a : call_args) {
        if (a.m_value != nullptr) {
            args.push_back(al, a.m_value);
        }
    }
    return args;
}

// Returns the TranslationUnit_t's symbol table by going via parents
static inline SymbolTable *get_tu_symtab(SymbolTable *symtab) {
    SymbolTable *s = symtab;
    while (s->parent != nullptr && !is_tu_scope(s)) {
        s = s->parent;
    }
    LCOMPILERS_ASSERT(ASR::is_a<ASR::unit_t>(*s->asr_owner))
    return s;
}

// Returns the name of scopes in reverse order (local scope first, function second, module last)
Vec<char*> get_scope_names(Allocator &al, const SymbolTable *symtab);

ASR::expr_t* get_constant_zero_with_given_type(Allocator& al, ASR::ttype_t* asr_type);


ASR::expr_t* get_constant_one_with_given_type(Allocator& al, ASR::ttype_t* asr_type);

// A function reference is not a whole array, so its lower bounds are 1.
static inline void set_function_result_lbounds_to_one(Allocator& al,
        ASR::dimension_t* dims, size_t n_dims) {
    for (size_t i = 0; i < n_dims; i++) {
        if (dims[i].m_start && dims[i].m_length) {
            dims[i].m_start = get_constant_one_with_given_type(
                al, expr_type(dims[i].m_start));
        }
    }
}

void mark_modules_as_external(const LCompilers::ASR::TranslationUnit_t &u);

// Returns a string as long as `string_type` with every character equal to
// `fill`, or nullptr when that length is not known at compile time.
ASR::expr_t* get_string_filled_with_char(Allocator& al,
        ASR::ttype_t* string_type, unsigned char fill);

ASR::expr_t* get_minimum_value_with_given_type(Allocator& al, ASR::ttype_t* asr_type);

ASR::expr_t* get_maximum_value_with_given_type(Allocator& al, ASR::ttype_t* asr_type);

// The constant cast `cast_kind` (ComplexToComplex or ComplexToReal) of the
// complex constant `c` to `dest_type`, exact when `c` and `dest_type` are
// both kind=16.
ASR::expr_t* fold_complex_cast(Allocator& al, const Location& loc,
    const ASR::ComplexConstant_t* c, ASR::cast_kindType cast_kind,
    ASR::ttype_t* dest_type);

// The cast `cast_kind` (ComplexToComplex or ComplexToReal) of a complex
// constant `value` from or to complex(10): a ComplexConstant, or a
// ComplexConstructor from two real(10) constants (a complex(10) constant is
// not a ComplexConstant). Returns nullptr if `value` is not such a constant,
// or the conversion is left to run time.
ASR::expr_t* fold_wide_complex_cast(Allocator& al, const Location& loc,
    ASR::expr_t* value, ASR::cast_kindType cast_kind, ASR::ttype_t* dest_type);

// The complex(10) constant `dest_type` with the real part `value`, an
// integer.
ASR::expr_t* make_wide_complex_from_integer(Allocator& al, const Location& loc,
    int64_t value, ASR::ttype_t* dest_type);

// The cast of the real constant `value` to the complex(10) type `dest_type`;
// nullptr if the conversion is left to run time.
ASR::expr_t* make_wide_complex_from_real(Allocator& al, const Location& loc,
    ASR::expr_t* value, ASR::ttype_t* dest_type);

const ASR::intentType intent_local=ASR::intentType::Local; // local variable (not a dummy argument)
const ASR::intentType intent_in   =ASR::intentType::In; // dummy argument, intent(in)
const ASR::intentType intent_out  =ASR::intentType::Out; // dummy argument, intent(out)
const ASR::intentType intent_inout=ASR::intentType::InOut; // dummy argument, intent(inout)
const ASR::intentType intent_return_var=ASR::intentType::ReturnVar; // return variable of a function
const ASR::intentType intent_unspecified=ASR::intentType::Unspecified; // dummy argument, ambiguous intent

// True if `sym` is a dummy argument of the procedure `fn`.
static inline bool is_dummy_argument(const ASR::Function_t &fn, const ASR::symbol_t *sym) {
    for (size_t i = 0; i < fn.n_args; i++) {
        if (ASR::is_a<ASR::Var_t>(*fn.m_args[i]) &&
                ASR::down_cast<ASR::Var_t>(fn.m_args[i])->m_v == sym) {
            return true;
        }
    }
    return false;
}

// True if `fn` is a dummy procedure: a dummy argument of the procedure
// whose scope declares it.
static inline bool is_dummy_procedure(const ASR::Function_t &fn) {
    SymbolTable *scope = fn.m_symtab->parent;
    if (scope == nullptr || scope->asr_owner == nullptr ||
            !ASR::is_a<ASR::symbol_t>(*scope->asr_owner)) {
        return false;
    }
    ASR::symbol_t *owner = ASR::down_cast<ASR::symbol_t>(scope->asr_owner);
    return ASR::is_a<ASR::Function_t>(*owner) &&
        is_dummy_argument(*ASR::down_cast<ASR::Function_t>(owner), &fn.base);
}

static inline bool is_arg_dummy(int intent) {
    return intent == intent_in || intent == intent_out
        || intent == intent_inout || intent == intent_unspecified;
}

static inline bool main_program_present(const ASR::TranslationUnit_t &unit)
{
    for (auto &a : unit.m_symtab->get_scope()) {
        if (ASR::is_a<ASR::Program_t>(*a.second)) return true;
    }
    return false;
}

static inline bool global_function_present(const ASR::TranslationUnit_t &unit)
{
    bool contains_global_function = false;

    for (auto &a : unit.m_symtab->get_scope()) {
        if (ASR::is_a<ASR::Function_t>(*a.second)) {
            contains_global_function = true;
        } else if (ASR::is_a<ASR::Module_t>(*a.second)) {
            // If the ASR contains a module, then the global
            // function is not the only symbol present.
            return false;
        }
    }

    return contains_global_function;
}

// A BLOCK DATA program unit is compiled into an object file of its own: it
// gives the initial values of the common blocks it declares.
static inline bool block_data_present(const ASR::TranslationUnit_t &unit)
{
    for (auto &a : unit.m_symtab->get_scope()) {
        if (ASR::is_a<ASR::BlockData_t>(*a.second)) return true;
    }
    return false;
}

// Accepts dependencies in the form A -> [B, D, ...], B -> [C, D]
// Returns a list of dependencies in the order that they should be built:
// [D, C, B, A]
std::vector<std::string> order_deps(std::map<std::string,
        std::vector<std::string>> const &deps);

std::vector<std::string> determine_module_dependencies(
        const ASR::TranslationUnit_t &unit);

std::vector<std::string> determine_function_definition_order(
         SymbolTable* symtab);

std::vector<std::string> determine_class_procedure_declaration_order(
         SymbolTable* symtab);

std::vector<std::string> determine_variable_declaration_order(
         SymbolTable* symtab);

void extract_module_python(const ASR::TranslationUnit_t &m,
        std::vector<std::pair<std::string, ASR::Module_t*>>& children_modules,
        std::string module_name);

// True if the procedure is declared rather than defined: it has no body, so
// the backend only emits a declaration for it. Includes both a real explicit
// interface and an interface-less external (ImplicitInterface).
static inline bool is_declaration_deftype(ASR::deftypeType deftype) {
    return deftype == ASR::deftypeType::Interface
        || deftype == ASR::deftypeType::ImplicitInterface;
}

// True if `f_type` is the interface of a procedure that is not a module
// procedure: an interface body, an `external` statement or an implicit
// interface of an external or dummy procedure, or an abstract interface.
static inline bool is_external_procedure_interface(
        const ASR::FunctionType_t *f_type) {
    return is_declaration_deftype(f_type->m_deftype)
        && f_type->m_abi != ASR::abiType::Intrinsic
        && !f_type->m_module;
}

// True if `x` has deftype ImplicitInterface: the opaque procedure type of a
// procedure with an implicit interface (e.g. `integer, external :: f`, an
// `external f` dummy or a `procedure()` pointer).
//   * `arg_types` is always empty and means "unknown", not "no arguments".
//   * `return_var_type` is set only when the procedure is explicitly typed.
//   * The type is never changed as uses of the procedure are seen.
// An opaque procedure is never a call target. Every call goes through a
// FunctionPointerCast to an interface built from that call's actuals, and a
// procedure passed to a dummy of a different type is cast to the dummy's type.
static inline bool is_bare_implicit_interface(const ASR::FunctionType_t &x) {
    return x.m_deftype == ASR::deftypeType::ImplicitInterface;
}

static inline bool is_bare_implicit_interface(const ASR::Function_t &x) {
    return is_bare_implicit_interface(
        *ASR::down_cast<ASR::FunctionType_t>(x.m_function_signature));
}

static inline bool is_bare_implicit_interface(ASR::symbol_t *v) {
    if (!v) {
        return false;
    }
    ASR::symbol_t *f2 = symbol_get_past_external(v);
    if (!f2 || !ASR::is_a<ASR::Function_t>(*f2)) {
        return false;
    }
    return is_bare_implicit_interface(*ASR::down_cast<ASR::Function_t>(f2));
}

// True if `x` is an interface body of an abstract interface block. Its name
// has no link name and it is never a call target.
static inline bool is_abstract_interface(const ASR::Function_t &x) {
    return x.m_interface_body != nullptr && x.m_interface_body->m_abstract;
}

// True if `t`, past pointer and allocatable, is the opaque procedure type.
static inline bool is_opaque_procedure_type(ASR::ttype_t *t) {
    if (t == nullptr) {
        return false;
    }
    t = type_get_past_allocatable(type_get_past_pointer(t));
    return ASR::is_a<ASR::FunctionType_t>(*t) && is_bare_implicit_interface(
        *ASR::down_cast<ASR::FunctionType_t>(t));
}

// True if a call whose target is `func` and whose original procedure symbol
// is `orig_sym` invokes a procedure through an implicit interface.
static inline bool is_implicit_interface_call(const ASR::Function_t *func,
        ASR::symbol_t *orig_sym) {
    if (func && is_bare_implicit_interface(*func)) {
        return true;
    }
    if (!orig_sym) {
        return false;
    }
    ASR::symbol_t *orig = symbol_get_past_external(orig_sym);
    if (is_bare_implicit_interface(orig)) {
        return true;
    }
    return ASR::is_a<ASR::Variable_t>(*orig) &&
        is_opaque_procedure_type(symbol_type(orig));
}

// The opaque procedure type, returning `return_type` (null for a procedure
// that is not explicitly typed).
static inline ASR::ttype_t* make_opaque_procedure_type(Allocator &al,
        const Location &loc, ASR::ttype_t *return_type) {
    return ASRUtils::TYPE(ASR::make_FunctionType_t(al, loc, nullptr, 0,
        return_type, ASR::abiType::Source, ASR::deftypeType::ImplicitInterface,
        nullptr, false, false, false, false, false, nullptr, 0, false,
        ASR::exec_spaceType::Host));
}

// Character dummy arguments passed as a data pointer plus a hidden length.
//
// A procedure of type `ft` passes each of its nonallocatable, nonpointer
// character dummies (scalars, and explicit-shape or assumed-size arrays) as a
// pointer to the character data, and the length of the actual (the element
// length for an array) by value in a hidden `integer(8), value, intent(in)`
// dummy. The hidden dummies follow all the other dummies, in the order of the
// character dummies they belong to. This is the convention of gfortran and the
// other Unix Fortran compilers. The `string_length_arguments` pass adds the
// hidden dummies to every such procedure and the lengths to every call, and a
// code generator passes such a dummy as its data pointer alone.
//
// It applies to every procedure without BIND(C), whatever kind (external,
// module, internal, procedure dummy or pointer, interface, implicit
// interface), except for intrinsic procedures, whose arguments are lowered by
// the compiler, and device code.
bool has_hidden_string_lengths(const ASR::FunctionType_t &ft);

// True if dummy `v` of a procedure of type `ft` is passed as a data pointer
// with a hidden length (see has_hidden_string_lengths). Deferred-length
// (allocatable, pointer) dummies, assumed-shape arrays and VALUE dummies are
// passed differently and are not.
bool is_string_dummy_with_hidden_length(
        const ASR::FunctionType_t &ft, const ASR::Variable_t &v);

// True if `x` is a dummy of procedure `fn` passed as a data pointer with a
// hidden length.
bool is_string_dummy_with_hidden_length(
        const ASR::Function_t &fn, ASR::expr_t *x);

// True if dummy `v` of a BIND(C) procedure of type `ft` is an assumed-length
// character scalar (`character(len=*)`, not VALUE), a deferred-length
// allocatable or pointer character scalar (`character(len=:)`) or an
// assumed-length character array of explicit shape or assumed size
// (`character(len=*) :: s(n)`, `s(*)`). Such a dummy corresponds to a C
// descriptor (F2018 18.3.6): a pointer to a CFI_cdesc_t of the dummy's rank
// whose base_addr is the characters (null if unallocated or disassociated),
// elem_len the length in bytes of one element and attribute
// CFI_attribute_other, CFI_attribute_allocatable or CFI_attribute_pointer.
// An array's descriptor describes the dummy: it is contiguous, with lower
// bounds 0 and, if assumed-size, -1 as its last extent. Its characters are
// DescriptorString; the body uses an array as one string descriptor over
// its contiguous characters, like any explicit-shape or assumed-size
// character array dummy.
bool is_bindc_string_dummy_with_descriptor(
        const ASR::FunctionType_t &ft, const ASR::Variable_t &v);

// True if `ft` is a bind(c) function whose result is a scalar interoperable
// derived type (returned by value according to the target C ABI rather than
// through a hidden trailing Fortran output parameter).
static inline bool is_bindc_struct_return_type(const ASR::FunctionType_t* ft) {
    if (ft == nullptr || ft->m_abi != ASR::abiType::BindC ||
            ft->m_return_var_type == nullptr) {
        return false;
    }
    ASR::ttype_t* rt = ft->m_return_var_type;
    return ASR::is_a<ASR::StructType_t>(*rt) &&
        !is_class_type(rt) &&
        ASR::down_cast<ASR::StructType_t>(rt)->m_is_cstruct;
}

static inline bool is_bindc_struct_return_function(const ASR::Function_t* x) {
    if (x == nullptr || x->m_return_var == nullptr) {
        return false;
    }
    return is_bindc_struct_return_type(get_FunctionType(x));
}

// True if a procedure of type `a` can be used where type `b` is expected
// without a FunctionPointerCast: both are opaque or both are explicit, with
// the same arguments, result and abi. Unlike `types_equal`, an opaque type is
// never identical to an explicit zero-argument one.
bool procedure_types_identical(ASR::FunctionType_t *a,
        ASR::FunctionType_t *b);

void update_call_args(Allocator &al, SymbolTable *current_scope, bool implicit_interface);


ASR::Module_t* extract_module(const ASR::TranslationUnit_t &m);

void fix_translation_unit(Allocator &al, ASR::TranslationUnit_t *tu, SymbolTable *symtab, bool run_verify);

ASR::Module_t* load_module(Allocator &al, SymbolTable *symtab,
                            const std::string &module_name,
                            const Location &loc, bool intrinsic,
                            std::set<std::string> &loaded_submodules,
                            LCompilers::PassOptions& pass_options,
                            bool run_verify,
                            const std::function<void (const std::string &, const Location &)> err,
                            LCompilers::LocationManager &lm,
                            bool generate_object_code = false,
                            bool load_submodules = false,
                            bool prefer_runtime_dir = false);

void load_dependent_submodules(Allocator &al, SymbolTable *symtab,
                               ASR::Module_t* mod, const Location &loc,
                               std::set<std::string> &loaded_submodules,
                               LCompilers::PassOptions& pass_options,
                               bool run_verify,
                               const std::function<void (const std::string &, const Location &)> err,
                               LCompilers::LocationManager &lm);

std::vector<std::filesystem::path> get_mod_files_dirs(
    const LCompilers::PassOptions &pass_options);

Result<ASR::TranslationUnit_t*, ErrorMessage> find_and_load_module(Allocator &al, const std::string &msym,
                                                SymbolTable &symtab, bool intrinsic,
                                                LCompilers::PassOptions& pass_options,
                                                LCompilers::LocationManager &lm,
                                                bool prefer_runtime_dir = false,
                                                bool runtime_dir_only = false);

// Whether find_and_load_module finds a modfile of the module `msym`.
bool modfile_exists(const std::string &msym, const LCompilers::PassOptions &pass_options,
                    bool include_runtime_dir = true);

// Whether a modfile of the module `msym` exists in `runtime_library_dir`.
bool runtime_modfile_exists(const std::string &msym, const LCompilers::PassOptions &pass_options);

// Convert an ASR module or submodule name (e.g. "m1@sub") into a linker-safe
// identifier fragment using only [A-Za-z0-9_]. Regular module names stay
// unchanged; ancestor-qualified submodule names encode each component with
// its decimal byte length so submodules cannot collide with regular modules
// or with each other.
inline std::string mangle_module_name(const std::string &name) {
    size_t pos = name.find('@');
    if (pos == std::string::npos) return name;
    std::string anc = name.substr(0, pos);
    std::string sub = name.substr(pos + 1);
    return "__submodule_" + std::to_string(anc.size()) + "_" + anc
        + "_" + std::to_string(sub.size()) + "_" + sub;
}

// Encode an ASR module or submodule name into an injective, linker-safe prefix
// for module-scoped entities:
//   regular module M  -> "__module_<len(M)>_<M>_"
//   submodule A@B     -> "__submodule_<len(A)>_<A>_<len(B)>_<B>_"
// Length-prefixing each component ensures that (module, entity) pairs such as
// ("a", "b_c") and ("a_b", "c") never collide, even with underscores,
// compiler-generated leading underscores, or case-sensitive names.
inline std::string mangle_module_prefix(const std::string &name) {
    size_t pos = name.find('@');
    if (pos == std::string::npos) {
        return "__module_" + std::to_string(name.size()) + "_" + name + "_";
    }
    return mangle_module_name(name) + "_";
}

inline std::string mangle_module_symbol(const std::string &module_name,
        const std::string &symbol_name) {
    return mangle_module_prefix(module_name) + symbol_name;
}

inline bool is_mangled_module_symbol(const std::string &name) {
    return startswith(name, "__module_") || startswith(name, "__submodule_");
}

Result<std::vector<ASR::TranslationUnit_t*>, ErrorMessage> find_and_load_submodules(Allocator &al, const std::string &msym,
                                                            SymbolTable &symtab,
                                                            LCompilers::PassOptions &pass_options,
                                                            LCompilers::LocationManager &lm);

void set_intrinsic(ASR::TranslationUnit_t* trans_unit);

// The variable a designator of a common_association is based on, and where
// the first storage unit it designates lies within that variable,
// independently of the target: `element_index` counts array elements from
// zero in array element order and `character_index` counts characters from
// zero within that element. A designator is the variable itself, an element
// of it with constant subscripts, or a nonempty substring of either with
// constant bounds and stride 1 (an absent start is 1, an absent end the
// length). Returns nullptr for anything else, and for a position outside the
// constant bounds of the variable.
ASR::Variable_t* get_storage_designator_offset(ASR::expr_t *designator,
    int64_t &element_index, int64_t &character_index);

static inline bool is_const(ASR::expr_t *x) {
    if (ASR::is_a<ASR::Var_t>(*x)) {
        ASR::Var_t* v = ASR::down_cast<ASR::Var_t>(x);
        ASR::symbol_t* sym = ASRUtils::symbol_get_past_external(v->m_v);
        if (sym && ASR::is_a<ASR::Variable_t>(*sym)) {
            ASR::Variable_t* var = ASR::down_cast<ASR::Variable_t>(sym);
            return var->m_storage == ASR::storage_typeType::Parameter;
        }
    }
    return false;
}

ASR::expr_t* get_struct_member_value_from_constant(ASR::expr_t* value,
                            ASR::symbol_t* member);

// The compile-time value of `expr`, a named constant or a part of one
// selected by components and constant subscripts. Unlike `expr_value`, this
// also finds the value of a part whose folded value is not attached to it
// because it names a procedure inaccessible where `expr` appears, so that the
// data components of that part can still be folded.
ASR::expr_t* designator_constant_value(Allocator& al, ASR::expr_t* expr);

// Whether the constant `value` of derived type names a procedure, as the
// value of an associated procedure pointer component does. The procedure is
// named by a symbol of the scope that wrote the constant, so the constant
// cannot stand in for its named constant in another scope.
bool struct_constant_names_procedure(ASR::expr_t* value);

// Whether the constant `value` names a procedure through a symbol that
// cannot be named from `scope`, as the value of a procedure pointer
// component of a named constant of another module does. Such a value cannot
// stand in for the constant there; it is read at run time instead.
bool constant_names_procedure_outside(ASR::expr_t* value, SymbolTable* scope);

// The compile-time value `value` of a component of a named constant, for a
// reference to that component from `scope`, with its derived types imported
// there, or null if `constant_names_procedure_outside(value, scope)`.
ASR::expr_t* import_folded_constant_value(Allocator& al,
    ASR::expr_t* value, SymbolTable* scope);

ASR::asr_t* getStructInstanceMember_t(Allocator& al, const Location& loc,
                            ASR::asr_t* v_var, ASR::symbol_t *v,
                            ASR::symbol_t* member, SymbolTable* current_scope);

// F2023 15.5.5.2p4: a reference to a generic identifier that matches none of
// the specifics of `generic`, the entity `name` of the scoping unit that
// declares it, is resolved with the generic `name` of the host of that
// scoping unit, if the host's generic is of the same kind (a generic
// procedure or an operator) and agrees with the reference on being a
// function (`is_function`) or a subroutine. Returns that generic of the
// host, or nullptr. A generic bound to a type has no host.
ASR::symbol_t* host_generic(ASR::symbol_t* generic, const std::string &name,
    bool is_function);

// Whether the rank of an operand of a defined operation agrees with the dummy
// argument: the ranks are equal, unless the function is elemental or the dummy
// is assumed-rank. The extents of explicit-shape dummies are not compared.
bool operand_rank_matches_dummy(ASR::ttype_t* operand_type,
    ASR::ttype_t* dummy_type, bool is_elemental);

// The intrinsic operator `intrinsic_op_name` is looked up in `curr_scope`,
// or is `generic` if given.
bool use_overloaded(ASR::expr_t* left, ASR::expr_t* right,
                    ASR::binopType op, std::string& intrinsic_op_name,
                    SymbolTable* curr_scope, ASR::asr_t*& asr,
                    Allocator &al, const Location& loc,
                    SetChar& current_function_dependencies,
                    SetChar& current_module_dependencies,
                    const std::function<void (const std::string &, const Location &)> err,
                    ASR::symbol_t* generic=nullptr);

// The operator `op_name` is looked up in `curr_scope` (or the type of
// `operand`), or is `generic` if given.
bool use_overloaded_unary_op(ASR::expr_t* operand, const std::string& op_name,
    SymbolTable* curr_scope, ASR::asr_t*& asr, Allocator &al,
    const Location& loc, SetChar& current_function_dependencies,
    SetChar& current_module_dependencies,
    const std::function<void (const std::string &, const Location &)> err,
    ASR::symbol_t* generic=nullptr);

bool is_op_overloaded(ASR::binopType op, std::string& intrinsic_op_name,
                      SymbolTable* curr_scope, ASR::Struct_t* left_struct=nullptr);

bool use_overloaded(ASR::expr_t* left, ASR::expr_t* right,
                    ASR::cmpopType op, std::string& intrinsic_op_name,
                    SymbolTable* curr_scope, ASR::asr_t*& asr,
                    Allocator &al, const Location& loc,
                    SetChar& current_function_dependencies,
                    SetChar& current_module_dependencies,
                    const std::function<void (const std::string &, const Location &)> err,
                    ASR::symbol_t* generic=nullptr);

bool is_op_overloaded(ASR::cmpopType op, std::string& intrinsic_op_name,
                      SymbolTable* curr_scope, ASR::Struct_t *left_struct);

bool use_overloaded(ASR::expr_t* left, ASR::expr_t* right,
                    ASR::logicalbinopType op, std::string& intrinsic_op_name,
                    SymbolTable* curr_scope, ASR::asr_t*& asr,
                    Allocator &al, const Location& loc,
                    SetChar& current_function_dependencies,
                    SetChar& current_module_dependencies,
                    const std::function<void (const std::string &, const Location &)> err,
                    ASR::symbol_t* generic=nullptr);

bool is_op_overloaded(ASR::logicalbinopType op, std::string& intrinsic_op_name,
                      SymbolTable* curr_scope, ASR::Struct_t* left_struct=nullptr);

// The defined assignment is looked up in `curr_scope`, or is `generic` if
// given.
bool use_overloaded_assignment(ASR::expr_t* target, ASR::expr_t* value,
                               SymbolTable* curr_scope, ASR::asr_t*& asr,
                               Allocator &al, const Location& loc,
                               SetChar& current_function_dependencies,
                               SetChar& /*current_module_dependencies*/,
                               const std::function<void (const std::string &, const Location &)> err,
                               ASR::symbol_t* generic=nullptr);

bool use_overloaded_file_read_write(std::string &read_write, Vec<ASR::expr_t*> args,
                               SymbolTable* curr_scope, ASR::asr_t*& asr,
                               Allocator &al, const Location& loc,
                               SetChar& current_function_dependencies,
                               SetChar& /*current_module_dependencies*/,
                               const std::function<void (const std::string &, const Location &)> err);

// The specific procedure of the defined input/output generic `read_write`
// (such as "~write_formatted") that `item` is transferred with, imported into
// `curr_scope` with the dependencies a call needs: the symbol a
// SubroutineCall names, or nullptr if there is none. `a_original_name`
// receives the call's original name, and `expr_dt` the item for a type-bound
// procedure (the call's `m_dt`), or nullptr. With `elementwise`, `item` may be
// an array whose elements are transferred one by one.
ASR::symbol_t* resolve_defined_io_procedure(std::string &read_write, ASR::expr_t* item,
                               SymbolTable* curr_scope, Allocator &al, const Location& loc,
                               SetChar& current_function_dependencies,
                               SetChar& current_module_dependencies,
                               const std::function<void (const std::string &, const Location &)> err,
                               ASR::symbol_t*& a_original_name, ASR::expr_t*& expr_dt,
                               bool elementwise=false);

void set_intrinsic(ASR::symbol_t* sym);

static inline bool is_pointer(ASR::ttype_t *x) {
    return ASR::is_a<ASR::Pointer_t>(*x);
}

static inline bool is_integer(ASR::ttype_t &x) {
    // return ASR::is_a<ASR::Integer_t>(
    //     *type_get_past_const(
    //         type_get_past_array(
    //         type_get_past_allocatable(
    //             type_get_past_pointer(
    //                 type_get_past_const(&x))))));
    return ASR::is_a<ASR::Integer_t>(
        *type_get_past_array(
            type_get_past_allocatable(
                type_get_past_pointer(&x))));
}

static inline bool is_unsigned_integer(ASR::ttype_t &x) {
    return ASR::is_a<ASR::UnsignedInteger_t>(
        *type_get_past_array(
            type_get_past_allocatable(
                type_get_past_pointer(&x))));
}

static inline bool is_real(ASR::ttype_t &x) {
    // return ASR::is_a<ASR::Real_t>(
    //     *type_get_past_const(
    //         type_get_past_array(
    //             type_get_past_allocatable(
    //                 type_get_past_pointer(&x)))));
    return ASR::is_a<ASR::Real_t>(
        *type_get_past_array(
            type_get_past_allocatable(
                type_get_past_pointer(&x))));
}

static inline bool is_character(ASR::ttype_t &x) {
    return ASR::is_a<ASR::String_t>(
        *type_get_past_array(
            type_get_past_allocatable(
                type_get_past_pointer(&x))));
}

// The Fortran characters of a compile time string value: one entry per
// character. A kind 1 value stores one byte per character (and may contain
// embedded NUL bytes, so its length comes from its String_t type), while a
// kind > 1 value stores UTF-8 in `StringConstant::m_s`, so one entry can span
// several bytes.
std::vector<std::string> string_value_characters(
        const ASR::StringConstant_t* s);

// The Unicode code point of the first character of a compile time string
// value, i.e. the result of ICHAR/IACHAR applied to it. A kind 1 value yields
// the byte, a kind > 1 value the code point its UTF-8 encodes.
static inline int64_t string_first_code_point(ASR::StringConstant_t* s) {
    int64_t kind = extract_kind_from_ttype_t(s->m_type);
    if (s->m_s[0] == '\0') return 0;
    if (kind == 1) return (int64_t)(unsigned char)s->m_s[0];
    std::vector<uint32_t> code_points = utf8_decode(std::string(s->m_s));
    LCOMPILERS_ASSERT(code_points.size() >= 1);
    return (int64_t)code_points[0];
}

// The character kinds the compiler supports: 1 (one byte per character,
// ASCII / the default kind) and 4 (four bytes per character, ISO 10646 /
// UCS-4). This matches GFortran; LLVM Flang additionally supports 2 (UCS-2).
static inline bool is_supported_character_kind(int64_t kind) {
    return kind == 1 || kind == 4;
}

static inline bool is_complex(ASR::ttype_t &x) {
    return ASR::is_a<ASR::Complex_t>(
        *type_get_past_array(
            type_get_past_allocatable(
                type_get_past_pointer(&x))));
}

template <int32_t kind>
static inline bool is_complex(ASR::ttype_t &x) {
    return is_complex(x) && ASRUtils::extract_kind_from_ttype_t(&x) == kind;
}


static inline bool is_logical(ASR::ttype_t &x) {
    return ASR::is_a<ASR::Logical_t>(
        *type_get_past_array(
            type_get_past_allocatable(
                type_get_past_pointer(&x))));
}

static inline bool is_struct(ASR::ttype_t& x) {
    return ASR::is_a<ASR::StructType_t>(*extract_type(&x)) && !ASRUtils::is_class_type(extract_type(&x));
}

// Checking if the ttype 't' is a type parameter
bool is_type_parameter(ASR::ttype_t &x);

// Checking if the symbol 'x' is a virtual function defined inside a requirement
static inline bool is_requirement_function(ASR::symbol_t *x) {
    ASR::symbol_t* x2 = symbol_get_past_external(x);
    switch (x2->type) {
        case ASR::symbolType::Function: {
            ASR::Function_t *func_sym = ASR::down_cast<ASR::Function_t>(x2);
            return ASRUtils::get_FunctionType(func_sym)->m_is_restriction;
        }
        default: return false;
    }
}

// Checking if the symbol 'x' is a generic function defined inside a template
bool is_generic_function(ASR::symbol_t *x);

// Checking if the string `arg_name` corresponds to one of the arguments of the template `x`
bool is_template_arg(ASR::symbol_t *x, std::string arg_name);

int get_body_size(ASR::symbol_t* s);

size_t extract_dimensions_from_ttype(ASR::ttype_t *x,
                                         ASR::dimension_t*& m_dims);

bool is_fixed_size_array(ASR::dimension_t* m_dims, size_t n_dims);

inline bool is_stringToArray_cast(ASR::expr_t* const expr){
    LCOMPILERS_ASSERT(expr)
    return  ASR::is_a<ASR::Cast_t>(*expr)
            && ASR::down_cast<ASR::Cast_t>(expr)->m_kind == ASR::StringToArray;
}

static inline bool is_fixed_size_array(ASR::ttype_t* type) {
    ASR::dimension_t* m_dims = nullptr;
    size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, m_dims);
    return ASRUtils::is_fixed_size_array(m_dims, n_dims);
}

// True when a local (non-allocatable, non-pointer) array temporary of type `t`
// can safely use FixedSizeArray physical representation (compile-time constant
// lower bounds and positive extents, non-character, non-class, non-SIMD).
static inline bool can_be_fixed_size_local_array(ASR::ttype_t* t) {
    if (!t || !ASR::is_a<ASR::Array_t>(*t)) {
        return false;
    }
    ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(t);
    if (arr->m_physical_type == ASR::array_physical_typeType::FixedSizeArray ||
        arr->m_physical_type == ASR::array_physical_typeType::SIMDArray ||
        arr->m_physical_type == ASR::array_physical_typeType::AssumedRankArray ||
        arr->m_physical_type == ASR::array_physical_typeType::UnboundedPointerArray) {
        return false;
    }
    if (ASRUtils::is_character(*arr->m_type) || ASRUtils::is_class_type(arr->m_type)) {
        return false;
    }
    if (arr->n_dims == 0) {
        return false;
    }
    for (size_t i = 0; i < arr->n_dims; i++) {
        int64_t val = 0;
        if (!arr->m_dims[i].m_start ||
            !ASRUtils::extract_value(ASRUtils::expr_value(arr->m_dims[i].m_start), val)) {
            return false;
        }
        if (!arr->m_dims[i].m_length ||
            !ASRUtils::extract_value(ASRUtils::expr_value(arr->m_dims[i].m_length), val) ||
            val <= 0) {
            return false;
        }
    }
    return true;
}

int64_t get_fixed_size_of_array(ASR::dimension_t* m_dims, size_t n_dims);

int64_t get_fixed_size_of_ArraySection(ASR::ArraySection_t* x);

static inline int64_t get_fixed_size_of_array(ASR::ttype_t* type) {
    ASR::dimension_t* m_dims = nullptr;
    size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, m_dims);
    return ASRUtils::get_fixed_size_of_array(m_dims, n_dims);
}

std::pair<int64_t, int64_t> compute_type_size_align(ASR::ttype_t* type);

// Size and alignment a component contributes to its enclosing derived type.
// A pointer or allocatable component is stored as a pointer, whatever it
// points at; every other component contributes its own layout.
static inline std::pair<int64_t, int64_t> compute_struct_member_size_align(
        ASR::ttype_t* member_type) {
    if (ASR::is_a<ASR::Pointer_t>(*member_type) ||
        ASR::is_a<ASR::Allocatable_t>(*member_type)) {
        ASR::ttype_t* inner = type_get_past_allocatable_pointer(member_type);
        if (ASR::is_a<ASR::Array_t>(*inner)) {
            ASR::Array_t* arr = ASR::down_cast<ASR::Array_t>(inner);
            if (arr->m_physical_type == ASR::array_physical_typeType::DescriptorArray) {
                int64_t n_dims = arr->n_dims > 0 ? static_cast<int64_t>(arr->n_dims) : 15;
                // Inline CFI-compatible descriptor: 40-byte header + 24 bytes per dimension.
                return {40 + 24 * n_dims, 8};
            }
        }
        return {8, 8};
    }
    return compute_type_size_align(member_type);
}

// Compute the byte size and alignment of an ASR type, matching the
// LLVM struct layout rules used by LFortran's codegen on LP64 targets.
// Returns {size_bytes, align_bytes}. Returns {-1, -1} on failure.
// A derived type is laid out from its StructType alone, which omits inherited
// components and does not say whether character components are stored
// inline, so this assumes they are; use compute_struct_type_size_align or
// get_expr_element_byte_size for the layout the backend generates.
std::pair<int64_t, int64_t> compute_type_size_align(ASR::ttype_t* type);

    // Compute the LLVM layout for a declared derived type. StructType_t carries
    // only its component types, while Struct_t also records an inherited parent
    // that LLVM lowers as the first, inlined field.
    std::pair<int64_t, int64_t>
    compute_struct_type_size_align(ASR::Struct_t* struct_type);

    // Byte size of the declared derived type of a struct expression, or -1
    // when it cannot be resolved. An ASR::StructType_t lists only the
    // components a type declares itself, so for an extended type it omits
    // the inherited ones; those are reachable only through the
    // ASR::Struct_t symbol, whose m_parent the backends inline as the first
    // field of the layout. Resolving the symbol therefore gives the size the
    // generated code actually allocates.
    int64_t get_struct_expr_byte_size(ASR::expr_t* expr);

int64_t get_type_byte_size(ASR::ttype_t* type);

// Byte size of one element of `expr` (of `expr` itself for a scalar), or -1
// when it is not known at compile time. A derived type is laid out from its
// declared type symbol (see get_struct_expr_byte_size): its type alone does
// not say whether its character components are stored inline.
int64_t get_expr_element_byte_size(ASR::expr_t* expr);

inline int extract_n_dims_from_ttype(ASR::ttype_t *x) {
    ASR::dimension_t* m_dims_temp = nullptr;
    return checked_integer_cast<int>(extract_dimensions_from_ttype(x, m_dims_temp));
}

static inline bool is_dimension_empty(ASR::dimension_t& dim) {
    return ((dim.m_length == nullptr) ||
            (dim.m_start == nullptr));
}

static inline bool is_dimension_empty(ASR::dimension_t* dims, size_t n) {
    for( size_t i = 0; i < n; i++ ) {
        if( is_dimension_empty(dims[i]) || (dims[i].m_length != nullptr && dims[i].m_start == nullptr) ||
            (dims[i].m_length == nullptr && dims[i].m_start != nullptr) ) {
            return true;
        }
    }
    return false;
}

static inline bool is_dimension_empty(ASR::ttype_t* type) {
    ASR::dimension_t* dims = nullptr;
    size_t n = ASRUtils::extract_dimensions_from_ttype(type, dims);
    return is_dimension_empty(dims, n);
}

static inline bool is_only_upper_bound_empty(ASR::dimension_t& dim) {
    return (dim.m_start != nullptr && dim.m_length == nullptr);
}

inline bool is_assumed_rank_array(ASR::ttype_t* x) {
    x = type_get_past_allocatable(type_get_past_pointer(x));
    if (!ASR::is_a<ASR::Array_t>(*x)) {
        return false;
    }
    ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(x);
    return array_t->m_physical_type == ASR::array_physical_typeType::AssumedRankArray;
}

// Whether `x` is the type of an assumed-size array `a(..., *)`, whose last
// extent is not known. Such an array is an UnboundedPointerArray, except for
// a dummy of a bind(c) procedure: that is a PointerArray whose last
// dimension alone has no length.
inline bool is_assumed_size_array(ASR::ttype_t* x) {
    x = type_get_past_allocatable(type_get_past_pointer(x));
    if (!ASR::is_a<ASR::Array_t>(*x)) {
        return false;
    }
    ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(x);
    if (array_t->m_physical_type ==
            ASR::array_physical_typeType::UnboundedPointerArray) {
        return true;
    }
    if (array_t->m_physical_type != ASR::array_physical_typeType::PointerArray ||
            array_t->n_dims == 0 ||
            array_t->m_dims[array_t->n_dims - 1].m_length != nullptr) {
        return false;
    }
    for (size_t i = 0; i + 1 < array_t->n_dims; i++) {
        if (array_t->m_dims[i].m_length == nullptr) {
            return false;
        }
    }
    return true;
}

// Whether an array type declares an explicit extent for at least one
// dimension. That is true for an explicit-shape dummy and for an assumed-size
// dummy that still declares all but its last extent (`a(n, *)`), for which an
// actual argument is associated by element sequence (F2023 15.5.2.12) rather
// than by shape. A deferred-shape (assumed-shape) dummy, and an assumed-size
// dummy that declares no extent at all (`a(*)`), declare none and return
// false.
//
// Call_t_body takes the ArrayPhysicalCast target of an array argument from the
// formal parameter's dimensions, with the call's arguments substituted, and
// pass_array_by_data keeps it deferred when it replaces an assumed-shape dummy
// by a data pointer. When the formal extent's symbols are visible from the
// caller and the actual argument is not a pointer, the predicate on such a
// target therefore answers for the dummy argument, not for the actual
// argument. Pre-existing Call_t_body fallbacks keep the actual argument's
// extents instead: a pointer actual, an extent whose symbols the caller cannot
// see, and a deferred extent on a descriptor cast. The predicate there answers
// for the actual argument. Codegen then compares the actual with itself when
// the extent's symbols were hidden, and emits no check when the pointer target
// stays deferred (the predicate is false) or when the target is a descriptor
// cast, which is not a checked cast form.
inline bool has_explicit_dimension_bounds(ASR::ttype_t* x) {
    x = type_get_past_allocatable(type_get_past_pointer(x));
    if (!ASR::is_a<ASR::Array_t>(*x)) {
        return false;
    }
    ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(x);
    for (size_t i = 0; i < array_t->n_dims; i++) {
        if (array_t->m_dims[i].m_length != nullptr) {
            return true;
        }
    }
    return false;
}

// Whether at least one extent is deferred, e.g. the last one of an assumed-size
// dummy `a(n, *)`. Such a dummy has exactly the actual argument's element
// count (F2023 15.5.2.12p6), so its explicit extents are a lower bound only for
// a nonempty actual argument: a zero-element actual gives a zero-size dummy.
inline bool has_deferred_dimension_bound(ASR::ttype_t* x) {
    x = type_get_past_allocatable(type_get_past_pointer(x));
    if (!ASR::is_a<ASR::Array_t>(*x)) {
        return false;
    }
    ASR::Array_t* array_t = ASR::down_cast<ASR::Array_t>(x);
    for (size_t i = 0; i < array_t->n_dims; i++) {
        if (array_t->m_dims[i].m_length == nullptr) {
            return true;
        }
    }
    return false;
}

inline bool is_array_t(ASR::ttype_t* const x){
    return ASR::is_a<ASR::Array_t>(*type_get_past_allocatable_pointer(x));
}

inline bool is_array_t(ASR::expr_t* const x){
    return ASR::is_a<ASR::Array_t>(*type_get_past_allocatable_pointer(expr_type(x)));
}

// Check through number of dims.
inline bool is_array(ASR::ttype_t *x) {
    ASR::dimension_t* dims = nullptr;
    return extract_dimensions_from_ttype(x, dims) > 0 || is_assumed_rank_array(x);
}

class ExprDependentOnlyOnArguments: public ASR::BaseWalkVisitor<ExprDependentOnlyOnArguments> {

    public:

        bool is_dependent_only_on_argument;
        bool only_intent_in_args;
        // A deferred-shape component of an argument has an extent only a
        // runtime descriptor knows. Set this where that extent is readable
        // where the expression is used, such as GPU device code, whose
        // arrays carry their extents as arguments.
        bool allow_deferred_shape_members;

        ExprDependentOnlyOnArguments():
            is_dependent_only_on_argument(false),
            only_intent_in_args(false),
            allow_deferred_shape_members(false)
        {}

        void visit_Var(const ASR::Var_t& x) {
            if( ASR::is_a<ASR::Variable_t>(*x.m_v) ) {
                ASR::Variable_t* x_m_v = ASR::down_cast<ASR::Variable_t>(x.m_v);
                if ( ASRUtils::is_array(x_m_v->m_type) && !only_intent_in_args ) {
                    is_dependent_only_on_argument = is_dependent_only_on_argument && ASRUtils::is_arg_dummy(x_m_v->m_intent);
                } else {
                    is_dependent_only_on_argument = is_dependent_only_on_argument && (x_m_v->m_intent == ASR::intentType::In);
                }
            } else {
                is_dependent_only_on_argument = false;
            }
        }

        void visit_StructInstanceMember(const ASR::StructInstanceMember_t &x) {
            ASR::BaseWalkVisitor<ExprDependentOnlyOnArguments>::visit_StructInstanceMember(x);
            if (!allow_deferred_shape_members &&
                ASRUtils::is_array(ASRUtils::symbol_type(x.m_m)) &&
                !ASRUtils::is_fixed_size_array(ASRUtils::symbol_type(x.m_m)) ) {
                is_dependent_only_on_argument = false;
            }
        }

        // Function calls returning non-primitive types (allocatable strings,
        // arrays, structs, etc.) will be converted to subroutine calls by
        // subroutine_from_function, replacing the call expression with a
        // local return-slot variable. After that transformation the dimension
        // no longer depends only on function arguments, so treat it as such.
        bool returns_non_primitive_type(ASR::ttype_t* t);

        void visit_IntrinsicElementalFunction(const ASR::IntrinsicElementalFunction_t& x) {
            if (returns_non_primitive_type(x.m_type)) {
                is_dependent_only_on_argument = false;
            } else {
                ASR::BaseWalkVisitor<ExprDependentOnlyOnArguments>::visit_IntrinsicElementalFunction(x);
            }
        }

        void visit_FunctionCall(const ASR::FunctionCall_t& x) {
            if (returns_non_primitive_type(x.m_type)) {
                is_dependent_only_on_argument = false;
            } else {
                ASR::BaseWalkVisitor<ExprDependentOnlyOnArguments>::visit_FunctionCall(x);
            }
        }
};

class ExprReferencesSymbolVisitor:
    public ASR::BaseWalkVisitor<ExprReferencesSymbolVisitor> {
public:
    ASR::symbol_t* target_sym;
    bool found;

    ExprReferencesSymbolVisitor(ASR::symbol_t* sym) :
        target_sym(symbol_get_past_external(sym)), found(false) {}

    void visit_Var(const ASR::Var_t& x) {
        if (symbol_get_past_external(x.m_v) == target_sym) {
            found = true;
        }
    }
};

static inline bool expr_references_symbol(ASR::expr_t* expr, ASR::symbol_t* sym) {
    if (!expr) return false;
    ExprReferencesSymbolVisitor visitor(sym);
    visitor.visit_expr(*expr);
    return visitor.found;
}

// Output implied-do loops whose bounds are all integer literals are expanded
// at compile time in full. Bounds that are only folded constants (a named
// constant, `size()` of a fixed size array) are often large, and every
// iteration costs compile time and code size, so such loops are expanded
// only up to this many iterations in total, nested loops included; the
// `implied_do_loops` pass keeps the run-time loop for larger ones.
constexpr uint64_t implied_do_loop_folded_bounds_expansion_limit = 256;

// The largest number of values into which an output implied-do loop with
// values of two or more different derived types is expanded at compile
// time. All expanded values are passed to one runtime call, each struct
// value through its own temporary, so compile time grows faster than
// linearly with their number: 1000 values compile in about half a second,
// 4000 in about 10 seconds and 8000 in over a minute. Real output lists are
// far shorter.
constexpr uint64_t implied_do_loop_expansion_limit = 1000;

// What keeps an output implied-do loop from being expanded at compile time
// into the list of its values.
enum class ImpliedDoExpansionBlocker {
    None,
    // The start, end or step of the loop or of a nested loop has no constant
    // value once the variables of the enclosing loops are replaced by theirs.
    RunTimeBounds,
    // A nested loop has the variable of an enclosing loop as its variable
    // (not conforming, but accepted).
    ReusedVariable,
    // The bounds are not all integer literals and the loop has more than
    // `implied_do_loop_folded_bounds_expansion_limit` iterations, those of
    // its nested loops included.
    TooManyIterations,
    // The loop has values of two or more different derived types and more
    // than `implied_do_loop_expansion_limit` values, those of its nested
    // loops included.
    TooManyValues,
};

struct ImpliedDoExpansion {
    ImpliedDoExpansionBlocker blocker;
    // The bound, step or nested loop that blocks the expansion, if any.
    ASR::expr_t* culprit;
};

// Expands the output implied-do loop `idl` at compile time: appends its
// values for each iteration to `result`, with the variables of the loops
// replaced by their values, and returns `ImpliedDoExpansionBlocker::None`.
// Otherwise returns what keeps it from being expanded, and `result` is
// incomplete. The `implied_do_loops` pass expands loops with values of
// different types this way; the semantic checks use it to reject the loops
// over derived types that cannot be expanded. The expansion stops with
// `TooManyValues` once it would exceed `max_values`.
ImpliedDoExpansion expand_implied_do_loop(Allocator &al,
    ASR::ImpliedDoLoop_t* idl, Vec<ASR::expr_t*> &result,
    uint64_t max_values = std::numeric_limits<uint64_t>::max());

// Whether the values of the formatted output implied-do loop `idl`, which have
// different types, can be stored in an array of a derived type (see
// `stored_io_items` in the `implied_do_loops` pass).
bool can_store_io_items(ASR::ImpliedDoLoop_t* idl);

// Returns a copy of `expr`, a value of an implied-do loop with the variable
// `var`, with every reference to `var` replaced by `value`, e.g. the value
// of the variable in one iteration of the loop.
ASR::expr_t* substitute_implied_do_loop_var(Allocator &al, ASR::expr_t* expr,
    ASR::symbol_t* var, ASR::expr_t* value);

// Whether an implied-do loop of the input/output list `values` contains
// another one.
static inline bool has_nested_implied_do_loop(ASR::expr_t** values, size_t n_values) {
    for (size_t i = 0; i < n_values; i++) {
        if (!ASR::is_a<ASR::ImpliedDoLoop_t>(*values[i])) continue;
        ASR::ImpliedDoLoop_t* idl = ASR::down_cast<ASR::ImpliedDoLoop_t>(values[i]);
        for (size_t j = 0; j < idl->n_values; j++) {
            if (ASR::is_a<ASR::ImpliedDoLoop_t>(*idl->m_values[j])) return true;
        }
    }
    return false;
}

// How many loops of the perfect loop nest `loops`, from the outermost one,
// form a rectangular iteration space: the bounds of each of them read none
// of the indices of the loops around it in the nest. A collapsed iteration
// space is described by bounds evaluated before any iteration runs, so a
// loop whose bounds depend on an enclosing index (a non-rectangular nest,
// e.g. `do j = 1, n; do i = j, n`) cannot be part of it.
size_t rectangular_loop_nest_depth(
        const std::vector<ASR::DoLoop_t*> &loops);

// This replacer is used for replacing FunctionParam in expressions by the arguments which are passed in.
// To be used when creating FunctionCall or SubroutineCall.
class ReplaceFunctionParamWithArg: public ASR::BaseExprReplacer<ReplaceFunctionParamWithArg> {
    private:
    Allocator& al;
    ASR::call_arg_t* m_args;
    // Only read by an assert, which is compiled out of a release build.
    [[maybe_unused]] size_t n_args;
    std::vector<std::pair<ASR::expr_t**, ASR::expr_t*>> replacements;
    // `by_reference` of the arguments before the replacements
    std::vector<std::pair<ASR::call_arg_t*, bool>> replaced_flags;

    public:
    ReplaceFunctionParamWithArg(Allocator& al_, ASR::call_arg_t* m_args_, size_t n_args_) :
        al(al_), m_args(m_args_), n_args(n_args_) {}

    void replace_FunctionCall(ASR::FunctionCall_t *x) {
        for (size_t i = 0; i < x->n_args; i++) {
            replaced_flags.push_back({&x->m_args[i], x->m_args[i].m_by_reference});
        }
        ASR::BaseExprReplacer<ReplaceFunctionParamWithArg>::replace_FunctionCall(x);
    }

    void replace_FunctionParam(ASR::FunctionParam_t *x) {
        if (current_expr) {
            size_t n = x->m_param_number;
            LCOMPILERS_ASSERT_MSG(n < n_args,"FunctionParam param number not in range.");
            
            replacements.push_back({current_expr, *current_expr});
            *current_expr = m_args[n].m_value;
        }
    }

    // An assumed-rank dummy `x(..)` may be associated with a scalar actual,
    // an object of rank zero with one element: `s`, `m(1, 1)`, `g(s)` or
    // `sum(m)`. A `size(x)` in a bound or a length then becomes the size of
    // that scalar, 1. There is no valid `dim` for rank zero, so
    // `size(x, dim)` is not conforming then; it gets the same value instead
    // of an ArraySize of a scalar.
    void replace_ArraySize(ASR::ArraySize_t *x) {
        ASR::BaseExprReplacer<ReplaceFunctionParamWithArg>::replace_ArraySize(x);
        if (current_expr && !ASRUtils::is_array(ASRUtils::expr_type(x->m_v))) {
            replacements.push_back({current_expr, *current_expr});
            *current_expr = ASRUtils::make_IntegerConstant_util(
                al, x->base.base.loc, 1, x->m_type);
        }
    }

    // A cast of a dummy argument converts from the dummy's physical type.
    // The actual argument that replaces it may have a different physical type
    // (for example a FixedSizeArray or DescriptorArray passed to an
    // explicit-shape PointerArray dummy), so rebuild the cast accordingly.
    void replace_ArrayPhysicalCast(ASR::ArrayPhysicalCast_t *x);

    ASR::expr_t* replace_FunctionParam_with_arg(ASR::expr_t* t);

    // The type `t` with each FunctionParam in its lengths and bounds
    // replaced by the corresponding argument.
    ASR::ttype_t* replace_type(ASR::ttype_t* t);
};

// Returns true if `expr` contains an ArrayItem indexing a PointerArray or
// UnboundedPointerArray whose type lacks the dimensions needed to compute the
// element address in the caller.
bool has_unbounded_pointer_array_item(ASR::expr_t* expr);

bool is_dimension_dependent_only_on_arguments(ASR::dimension_t* m_dims, size_t n_dims, bool only_intent_in_args=false,
    bool allow_deferred_shape_members=false);

static inline bool is_dimension_dependent_only_on_arguments(ASR::ttype_t* type, bool only_intent_in_args=false) {
    ASR::dimension_t* m_dims;
    size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, m_dims);
    return is_dimension_dependent_only_on_arguments(m_dims, n_dims, only_intent_in_args);
}

bool is_binop_expr(ASR::expr_t* x);

bool is_unaryop_expr(ASR::expr_t* x);

ASR::expr_t* extract_member_from_unaryop(ASR::expr_t* x);

ASR::expr_t* extract_member_from_binop(ASR::expr_t* x, int8_t member);

size_t get_constant_ArrayConstant_size(ASR::ArrayConstant_t* x);

ASR::expr_t* get_compile_time_array_size(Allocator& al, ASR::ttype_t* array_type);
ASR::expr_t* get_expr_size_expr(ASR::expr_t* x, bool inside_binop = false);
ASR::expr_t* get_ArrayConstant_size(Allocator& al, ASR::ArrayConstant_t* x);

// Where the size of an array constructor can be computed with statements:
// they are appended to `body`, and the variables they need are added to
// `scope`. The number of elements of an implied-do loop whose values have
// sizes that depend on its variable, as in [((j, j = i, n), i = 1, m)], is
// the sum of those sizes over the values of the variable, which only a loop
// can compute in general.
//
// A null `body` stands for a place that cannot hold statements, such as the
// dimensions of an array type. Such a sum is then the closed form
// n * (f(first) + f(last)) / 2 of the n sizes f(var), which is exact if
// f(var) is linear in the variable and never negative, and at least the
// sum if f(var) is convex in it.
struct ArraySizeStatements {
    Vec<ASR::stmt_t*>* body;
    SymbolTable* scope;
};

// The number of elements of `implied_doloop`. Without `stmts`, nullptr if it
// can only be computed with statements. With `clamp`, every trip count is
// taken as max(0, trip count), as the sizes summed by a loop must be.
ASR::expr_t* get_ImpliedDoLoop_size(Allocator& al, ASR::ImpliedDoLoop_t* implied_doloop,
    ArraySizeStatements* stmts = nullptr, bool clamp = false);

// Appends to `stmts`
//     count = 0
//     do var = start, end, step
//         count = count + iteration_size
//     end do
// for the implied-do loop `idl` and returns `count`, a new variable of type
// `count_type`. `iteration_size` gives the number of elements of one
// iteration, in `count_type`, and may append statements to the loop body it
// is given.
ASR::expr_t* count_ImpliedDoLoop_elements(Allocator& al,
    ASR::ImpliedDoLoop_t* idl, ASR::ttype_t* count_type,
    ArraySizeStatements& stmts,
    const std::function<ASR::expr_t*(ArraySizeStatements&)>& iteration_size);

// The extent (end - start)/step + 1 of a section triplet, in the type
// `size_type`. With `clamp`, the number of its elements,
// max(0, (end - start + step)/step), which is zero for an empty triplet.
ASR::expr_t* get_triplet_extent(Allocator& al, const Location& loc,
    ASR::expr_t* start, ASR::expr_t* end, ASR::expr_t* step,
    ASR::ttype_t* size_type, bool clamp = false);

// The number of elements of `x`; `stmts` and `clamp` as for
// get_ImpliedDoLoop_size.
ASR::expr_t* get_ArrayConstructor_size(Allocator& al, ASR::ArrayConstructor_t* x,
    ArraySizeStatements* stmts = nullptr, bool clamp = false);

ASR::asr_t* make_Assignment_t_util(Allocator &al, const Location &a_loc,
    ASR::expr_t* a_target, ASR::expr_t* a_value,
    ASR::stmt_t* a_overloaded, bool a_realloc_lhs, bool a_move,
    bool a_new_target = false, bool a_new_allocation = false);

// Return `head` in the normalized form required of every counted DO-loop
// head (`DoLoop`, each head of `DoConcurrentLoop` and `ForAllSingle`):
// `m_start`, `m_end` and `m_increment` have exactly the type of the DO
// variable `m_v` (explicit `Cast` nodes are inserted where needed) and a
// missing `m_increment` becomes 1 (located at `loc`). A DO-forever head (all
// four fields absent) is returned unchanged. A counted head must have a DO
// variable.
ASR::do_loop_head_t normalize_do_loop_head(Allocator &al,
    const Location &loc, const ASR::do_loop_head_t &head);

// Whether `head` is in the normalized form (see `normalize_do_loop_head`).
// On failure, `reason` describes the first violation.
bool is_normalized_do_loop_head(const ASR::do_loop_head_t &head,
    std::string &reason);

// `make_DoLoop_t` with a normalized head. Use it (or `ASRBuilder::DoLoop`)
// instead of `ASR::make_DoLoop_t` whenever a loop is created.
ASR::asr_t* make_DoLoop_t_util(Allocator &al, const Location &a_loc,
    char* a_name, const ASR::do_loop_head_t &a_head,
    ASR::stmt_t** a_body, size_t n_body,
    ASR::stmt_t** a_orelse, size_t n_orelse);

// `make_DoConcurrentLoop_t` with every head normalized in place.
ASR::asr_t* make_DoConcurrentLoop_t_util(Allocator &al, const Location &a_loc,
    ASR::do_loop_head_t* a_head, size_t n_head,
    ASR::expr_t** a_shared, size_t n_shared,
    ASR::expr_t** a_local, size_t n_local,
    ASR::reduction_expr_t* a_reduction, size_t n_reduction,
    ASR::stmt_t** a_body, size_t n_body);

// `make_ForAllSingle_t` with a normalized head.
ASR::asr_t* make_ForAllSingle_t_util(Allocator &al, const Location &a_loc,
    const ASR::do_loop_head_t &a_head, ASR::stmt_t* a_assign_stmt);

ASR::asr_t* make_ArraySize_t_util(
    Allocator &al, const Location &a_loc, ASR::expr_t* a_v,
    ASR::expr_t* a_dim, ASR::ttype_t* a_type, ASR::expr_t* a_value,
    bool for_type=true);

ASR::symbol_t* import_struct_type(Allocator& al,
    ASR::symbol_t* struct_sym, SymbolTable* scope);

// Whether `sym` can be named from `scope` without importing it first.
static inline bool is_visible_from(ASR::symbol_t* sym, SymbolTable* scope) {
    if (sym == nullptr) return true;
    SymbolTable* owner = symbol_parent_symtab(sym);
    for (SymbolTable* s = scope; s != nullptr; s = s->parent) {
        if (s == owner) return true;
    }
    return false;
}

// Whether `sym` is what its name stands for in `scope`, so that a lookup by
// name, as passes do, finds it.
static inline bool is_named_from(ASR::symbol_t* sym, SymbolTable* scope) {
    return scope->resolve_symbol(symbol_name(sym)) == sym;
}

// Returns a symbol that names the definition of `sym` from `scope`: `sym` or
// its definition when named from there, an existing import of the definition,
// or a new ExternalSymbol added to `scope` under a name that is free at this
// point and starts with `name_prefix` and ends with `name_suffix`. Returns
// `sym` unchanged when it cannot be imported because no module or derived
// type owns its definition.
ASR::symbol_t* import_symbol(Allocator &al, ASR::symbol_t* sym,
        SymbolTable* scope, ASR::accessType access=ASR::accessType::Private,
        const std::string &name_prefix="", const std::string &name_suffix="");

ASR::symbol_t* import_struct_instance_member(Allocator& al,
                                                           ASR::symbol_t* struct_member,
                                                           SymbolTable* scope);

// The argument and result types of a procedure type can reference module
// symbols named only where its interface is declared, for example the getter
// of a use-associated explicit-shape bound. Imports them into `scope` (with
// `do_import`) or only records whether there are any.
class ProcedureTypeImporter: public ASR::BaseExprReplacer<ProcedureTypeImporter> {
    Allocator &al;
    SymbolTable* scope;
    bool do_import;

    // The import is made under a `1_`-prefixed name no user code can spell:
    // a name the user can spell could be taken by a later declaration or
    // capture a later implicit reference in the same scope.
    ASR::symbol_t* named(ASR::symbol_t* sym) {
        if (is_named_from(sym, scope)) return sym;
        needed = true;
        if (!do_import) return sym;
        ASR::symbol_t* def = symbol_get_past_external(sym);
        ASR::symbol_t* owner = def ? get_asr_owner(def) : nullptr;
        if (owner && ASR::is_a<ASR::Struct_t>(*owner)) {
            if (ASR::symbol_t* imported = import_struct_instance_member(al, sym, scope)) {
                return imported;
            }
        }
        return import_symbol(al, sym, scope, ASR::accessType::Private, "1_");
    }

public:
    bool needed = false;

    ProcedureTypeImporter(Allocator &al_, SymbolTable* scope_, bool do_import_)
        : al(al_), scope(scope_), do_import(do_import_) {}

    void replace_FunctionCall(ASR::FunctionCall_t* x) {
        ASR::BaseExprReplacer<ProcedureTypeImporter>::replace_FunctionCall(x);
        x->m_name = named(x->m_name);
        if (x->m_original_name) x->m_original_name = named(x->m_original_name);
    }

    void replace_Var(ASR::Var_t* x) {
        x->m_v = named(x->m_v);
    }

    void replace_StructInstanceMember(ASR::StructInstanceMember_t* x) {
        ASR::BaseExprReplacer<ProcedureTypeImporter>::replace_StructInstanceMember(x);
        x->m_m = named(x->m_m);
    }

    // The member types of a derived type belong to its Struct.
    void replace_StructType(ASR::StructType_t* /*x*/) {}
};

// Returns `type` if it is not a procedure type or references only symbols
// named from `scope`, otherwise a copy that references them through imports.
ASR::ttype_t* import_procedure_type(Allocator &al,
        ASR::ttype_t* type, SymbolTable* scope);

// A variable's type declaration has to be visible from the variable's own
// scope, the same way its name is. A producer that carries a type over from
// somewhere else -- the frontend declaring an entity of a type it imported,
// or a pass building a temporary from an existing expression -- would
// otherwise leave the variable naming a type nothing in its scope can reach.
// Import it here, once, rather than at every one of those producers.
ASR::symbol_t* import_type_declaration(Allocator &al,
        ASR::symbol_t* type_declaration, SymbolTable* scope);

// `type` with an unspecified CPtr made a c_ptr or c_funptr, as named by
// `type_declaration`.
ASR::ttype_t* set_cptr_type_declaration(Allocator& al, ASR::ttype_t* type,
        ASR::symbol_t* type_declaration);

ASR::asr_t* make_Variable_t_util(Allocator &al, const Location &a_loc,
    SymbolTable* a_parent_symtab, char* a_name, char** a_dependencies, size_t n_dependencies,
    ASR::intentType a_intent, ASR::expr_t* a_symbolic_value, ASR::expr_t* a_value, ASR::storage_typeType a_storage,
    ASR::ttype_t* a_type, ASR::symbol_t* a_type_declaration, ASR::abiType a_abi, ASR::accessType a_access, ASR::presenceType a_presence,
    bool a_value_attr, bool a_target_attr = false, bool a_contiguous_attr = false,
    char* a_bindc_name=nullptr, bool a_is_volatile = false, bool a_is_asynchronous = false,
    bool a_is_protected = false,
    ASR::pass_attrType a_pass_attr = ASR::pass_attrType::NotMethod, char* a_self_argument = nullptr,
    ASR::codimension_t* a_codims = nullptr, size_t n_codims = 0,
    ASR::symbol_t* a_common_block = nullptr,
    ASR::ignore_tkr_t* a_ignore_tkr = nullptr
);

static inline bool has_ignore_tkr(const ASR::Variable_t* v) {
    return v != nullptr && v->m_ignore_tkr != nullptr;
}

static inline bool ignore_tkr_type(const ASR::Variable_t* v) {
    return v != nullptr && v->m_ignore_tkr != nullptr && v->m_ignore_tkr->m_type;
}

static inline bool ignore_tkr_kind(const ASR::Variable_t* v) {
    return v != nullptr && v->m_ignore_tkr != nullptr && v->m_ignore_tkr->m_kind;
}

static inline bool ignore_tkr_rank(const ASR::Variable_t* v) {
    return v != nullptr && v->m_ignore_tkr != nullptr && v->m_ignore_tkr->m_rank;
}

static inline bool ignore_tkr_device(const ASR::Variable_t* v) {
    return v != nullptr && v->m_ignore_tkr != nullptr && v->m_ignore_tkr->m_device;
}

static inline bool ignore_tkr_contiguous(const ASR::Variable_t* v) {
    return v != nullptr && v->m_ignore_tkr != nullptr && v->m_ignore_tkr->m_contiguous;
}

static inline ASR::ignore_tkr_t* make_ignore_tkr(Allocator &al,
        const Location &loc, bool type, bool kind, bool rank,
        bool device, bool contiguous) {
    ASR::ignore_tkr_t* r = al.make_new<ASR::ignore_tkr_t>();
    r->loc = loc;
    r->m_type = type;
    r->m_kind = kind;
    r->m_rank = rank;
    r->m_device = device;
    r->m_contiguous = contiguous;
    return r;
}

static inline ASR::ignore_tkr_t* duplicate_ignore_tkr(Allocator &al,
        const ASR::ignore_tkr_t* src) {
    if (src == nullptr) return nullptr;
    return make_ignore_tkr(al, src->loc, src->m_type, src->m_kind, src->m_rank,
        src->m_device, src->m_contiguous);
}

static inline ASR::expr_t* get_past_buffer_cast(ASR::expr_t* expr) {
    while (expr != nullptr && ASR::is_a<ASR::BufferCast_t>(*expr)) {
        expr = ASR::down_cast<ASR::BufferCast_t>(expr)->m_arg;
    }
    return expr;
}

static inline bool is_descriptor_dummy_for_ignore_tkr(const ASR::Variable_t* v) {
    if (v == nullptr) return false;
    ASR::ttype_t* t = type_get_past_allocatable_pointer(v->m_type);
    if (!ASR::is_a<ASR::Array_t>(*t)) return false;
    ASR::array_physical_typeType pt = ASR::down_cast<ASR::Array_t>(t)->m_physical_type;
    return pt == ASR::array_physical_typeType::DescriptorArray ||
           pt == ASR::array_physical_typeType::AssumedRankArray;
}

ASR::ttype_t* make_Array_t_util(Allocator& al, const Location& loc,
    ASR::ttype_t* type, ASR::dimension_t* m_dims, size_t n_dims,
    ASR::abiType abi=ASR::abiType::Source, bool is_argument=false,
    ASR::array_physical_typeType physical_type=ASR::array_physical_typeType::DescriptorArray,
    bool override_physical_type=false, bool is_dimension_star=false, bool for_type=true,
    ASR::memory_spaceType memory_space=ASR::memory_spaceType::Global);

ASR::ttype_t* make_StructType_t_util(Allocator& al,
                                                 Location loc,
                                                 ASR::symbol_t* derived_type_sym,
                                                 bool is_cstruct);

static inline ASR::Struct_t* get_struct_parent(ASR::Struct_t* s) {
    if (!s->m_parent) return nullptr;
    ASR::symbol_t* p = symbol_get_past_external(s->m_parent);
    return ASR::is_a<ASR::Struct_t>(*p) ? ASR::down_cast<ASR::Struct_t>(p) : nullptr;
}

// The type `s` was declared as, before its kind type parameters were given
// values: the template a kind specialization was made from, or `s` itself.
static inline ASR::Struct_t* get_kind_template(ASR::Struct_t* s) {
    if (!s->m_kind_template) return s;
    ASR::symbol_t* t = symbol_get_past_external(s->m_kind_template);
    return ASR::is_a<ASR::Struct_t>(*t) ? ASR::down_cast<ASR::Struct_t>(t) : s;
}

// Whether `a` and `b` are the same type when kind type parameters are not
// considered, as by SAME_TYPE_AS (16.9.183).
static inline bool same_type_ignoring_kinds(ASR::Struct_t* a, ASR::Struct_t* b) {
    return a == b || get_kind_template(a) == get_kind_template(b);
}

// Whether `a` is an extension of `mold` (or of the same type) when kind type
// parameters are not considered, as by EXTENDS_TYPE_OF (16.9.80).
static inline bool extends_type_ignoring_kinds(ASR::Struct_t* a, ASR::Struct_t* mold) {
    for (ASR::Struct_t* t = a; t; t = get_struct_parent(t)) {
        if (same_type_ignoring_kinds(t, mold)) return true;
    }
    return false;
}

// The type of an instance of the derived type `struct_sym`, which is not
// polymorphic (`asr.verify.struct.signature_is_instance_type`).
static inline ASR::ttype_t* get_struct_signature(ASR::symbol_t* struct_sym) {
    return ASR::down_cast<ASR::Struct_t>(
        symbol_get_past_external(struct_sym))->m_struct_signature;
}

// A `class(t)` declaration of a deferred type argument (C706 of the Fortran 2028
// working draft J3/26-007r1) is recorded as an ASR::TypeParameter_t whose
// `is_class` is set. Substituting such a type parameter with a derived type has
// to yield the polymorphic ASR::StructType_t that `class(x)` yields for a
// concrete type `x`; otherwise the instantiated entity would be a
// non-polymorphic variable of a possibly abstract type. `subs` is the
// substituted type and `subs_sym` the derived type symbol it names; both are
// returned unchanged when the type parameter was not used in a CLASS
// declaration or when the substituted type is not of derived type.
ASR::ttype_t* substitute_class_type_parameter(Allocator& al,
                                                 ASR::TypeParameter_t* param,
                                                 ASR::ttype_t* subs,
                                                 ASR::symbol_t* subs_sym);

// Sets the dimension member of `ttype_t`. Returns `true` if dimensions set.
// Returns `false` if the `ttype_t` does not have a dimension member.
bool ttype_set_dimensions(ASR::ttype_t** x,
            ASR::dimension_t *m_dims, int64_t n_dims,
            Allocator& al, ASR::abiType abi=ASR::abiType::Source,
            bool is_argument=false, bool is_dimension_star=false);

bool is_aggregate_type(ASR::ttype_t* asr_type);

ASR::dimension_t* duplicate_dimensions(Allocator& al, ASR::dimension_t* m_dims, size_t n_dims);

// A copy of `m_dims` with every lower bound 1 and the same lengths, for an
// array that is not a whole array, such as `z%re` or `pts%x`.
Vec<ASR::dimension_t> make_dimensions_with_lower_bounds_one(Allocator& al,
        const Location &loc, ASR::dimension_t* m_dims, int n_dims);

ASR::ttype_t* duplicate_type(Allocator& al, const ASR::ttype_t* t,
    Vec<ASR::dimension_t>* dims=nullptr,
    ASR::array_physical_typeType physical_type=ASR::array_physical_typeType::DescriptorArray,
    bool override_physical_type=false);

// A copy of the array `dims`, not of the expressions in it, for a node that
// takes the dimensions of a type: the array of a type may be shared, and a
// pass may replace the bounds of the node.
static inline ASR::dimension_t* dimensions_copy(Allocator& al,
        const ASR::dimension_t* dims, size_t n_dims) {
    if (dims == nullptr) return nullptr;
    ASR::dimension_t* copy = al.allocate<ASR::dimension_t>(n_dims);
    std::copy(dims, dims + n_dims, copy);
    return copy;
}

// The type `t` in which the outermost node of type `T`, looking through
// Pointer, Allocatable and Array, is replaced by a copy that `change`
// modifies. Types are shared, so this is how a field of one is set.
template <typename T, typename F>
ASR::ttype_t* with_changed(Allocator &al, ASR::ttype_t *t, F change) {
    if (ASR::is_a<T>(*t)) {
        T *c = ASR::down_cast<T>(ASR::ttype_mutable_copy(al, t));
        change(*c);
        return ASR::intern_ttype_node(al, &c->base);
    }
    const Location &loc = t->base.loc;
    switch (t->type) {
        case ASR::ttypeType::Pointer:
            return ASRUtils::TYPE(ASR::make_Pointer_t(al, loc, with_changed<T>(al,
                ASR::down_cast<ASR::Pointer_t>(t)->m_type, change)));
        case ASR::ttypeType::Allocatable:
            return ASRUtils::TYPE(ASR::make_Allocatable_t(al, loc, with_changed<T>(al,
                ASR::down_cast<ASR::Allocatable_t>(t)->m_type, change)));
        case ASR::ttypeType::Array: {
            ASR::Array_t *a = ASR::down_cast<ASR::Array_t>(t);
            // The new type may not be interned, and then it must not share
            // the dimensions array of the interned `t`.
            return ASRUtils::TYPE(ASR::make_Array_t(al, loc,
                with_changed<T>(al, a->m_type, change),
                dimensions_copy(al, a->m_dims, a->n_dims), a->n_dims,
                a->m_physical_type, a->m_memory_space));
        }
        default:
            throw LCompilersException("with_changed: the type has no such node");
    }
}

// Like duplicate_type(), but no node of the copy is interned, so the caller
// may set its fields. The copy is never shared with another type.
ASR::ttype_t* duplicate_type_mutable(Allocator& al, const ASR::ttype_t* t,
    Vec<ASR::dimension_t>* dims=nullptr,
    ASR::array_physical_typeType physical_type=ASR::array_physical_typeType::DescriptorArray,
    bool override_physical_type=false);

// Gives `v` a copy of its type that no other type shares, for code that
// then changes the type in place, and returns it.
static inline ASR::ttype_t* own_type(Allocator& al, ASR::Variable_t* v) {
    v->m_type = duplicate_type_mutable(al, v->m_type);
    return v->m_type;
}


/*
    -- This class is responsible of replacing FuncParam in Function's type
        into the actual argument passed in the FunctionCall. --
    -------------------------------------------------------------------------
    * - It duplicates the FunctionReturn type; No need to duplicate it yourself.
    * - Only used through static `replace` to prevent further usages.
    * - If used frequently, You can create a static instance in `replace` and reuse it instaed.
    --------------------------------------------------------------------------
    * EXAMPLE - Length Of String Type:
    
    (String ( FunctionParam 0 (Integer 4) ) ExpressionLength DescriptorString )
        |
        INTO
        |
        V
    (String ( var 1 arg )                   ExpressionLength DescriptorString )
*/
class FuncParamToArgReplacer : public ASR::BaseExprReplacer<FuncParamToArgReplacer> {
    private :
    ASR::FunctionCall_t* f_call_;
    Allocator &al_;
    FuncParamToArgReplacer(Allocator& al, ASR::FunctionCall_t* f_call): f_call_(f_call), al_(al) {}
    void replace_(){
        /* 
            Duplicate, As we assume passed type is Function's node;
            If not duplicated, Changes will reflect on original node.
        */
        ASR::ttype_t* const f_call_t_dup = ASRUtils::duplicate_type(al_, f_call_->m_type);
        f_call_->m_type = f_call_t_dup;
        replace_ttype(f_call_->m_type);

    }
    public : 
    void replace_FunctionParam(ASR::FunctionParam_t* x){
        /* Replace FuncParam With Correspondent Arg */
        LCOMPILERS_ASSERT(x->m_param_number < (int64_t)f_call_->n_args)
        *current_expr = f_call_->m_args[x->m_param_number].m_value;
    }

    inline static void replace(Allocator& al, ASR::FunctionCall_t* f_call){
        auto instance = FuncParamToArgReplacer(al, f_call);
        instance.replace_();
    }
};
void set_absent_optional_arguments_to_null(
    Vec<ASR::call_arg_t>& args, ASR::Function_t* func, Allocator& al,
    ASR::expr_t* dt=nullptr, bool nopass = false, size_t pass_index = 0);

// Check if the passed ttype node is character type node of
// physical type `DescriptorString`.
static inline bool is_descriptorString(ASR::ttype_t* t){
    return is_character(*t) &&
        ASR::down_cast<ASR::String_t>(
        extract_type(t))->m_physical_type == ASR::string_physical_typeType::DescriptorString;
}

static inline bool is_deferredLength_string(ASR::ttype_t* t){
    ASR::ttype_t* type = ASRUtils::extract_type(t);
    if(ASR::is_a<ASR::String_t>(*type)){
        return ASR::down_cast<ASR::String_t>(type)->m_len_kind == ASR::DeferredLength;
    }
    return false;
}

bool is_allocatable_descriptor_string(ASR::ttype_t* t);

static inline ASR::String_t* get_string_type(ASR::ttype_t* s){
    LCOMPILERS_ASSERT(is_character(*s))
    return ASR::down_cast<ASR::String_t>(ASRUtils::extract_type(s));
}

static inline ASR::String_t* get_string_type(ASR::expr_t* s){
    LCOMPILERS_ASSERT(is_character(*expr_type(s)))
    return ASR::down_cast<ASR::String_t>(extract_type(expr_type(s)));
}

/*
    A character member of a bind(C) or SEQUENCE struct is laid out inline in
    the struct (a flat byte blob at a fixed offset) instead of behind a string
    descriptor, so that the struct matches the C/Fortran storage layout.
    Pointer and allocatable members keep their descriptor.
*/
static inline bool is_inline_character_struct_member(
        ASR::Struct_t* struct_type, ASR::ttype_t* member_type) {
    return (struct_type->m_abi == ASR::abiType::BindC
            || struct_type->m_is_sequence)
        && !ASR::is_a<ASR::Pointer_t>(*member_type)
        && !ASR::is_a<ASR::Allocatable_t>(*member_type)
        && ASR::is_a<ASR::String_t>(*type_get_past_array(member_type));
}

/*
    Total number of bytes a character member stored inline occupies in the
    struct: the element length times the kind times the number of elements
    (1 for a scalar member).
*/
int64_t inline_character_storage_size(ASR::ttype_t* member_type);

// Same as above, for an expression that may be a struct member access.
bool is_inline_character_struct_member(ASR::expr_t* expr);

/*
    Checks if type is a string.
    If array of strings, Returns false.
*/
static inline bool is_string_only(ASR::ttype_t* type){
    return ASR::is_a<ASR::String_t>(*type_get_past_allocatable_pointer(type));
}

/*
    Check if type is an array of strings
*/
static inline bool is_array_of_strings(ASR::ttype_t* type){
    return is_array(type) &&
           ASR::is_a<ASR::String_t>(*extract_type(type));
}

// Whether `t` is an assumed-size array of strings, represented by the
// descriptor of its data and its length (which has an address like a
// variable, see nested_vars)
static inline bool is_assumed_size_string_array(ASR::ttype_t *t) {
    return is_array(t) && extract_physical_type(t) ==
            ASR::array_physical_typeType::UnboundedPointerArray &&
        is_character(*extract_type(t)) &&
        get_string_type(t)->m_physical_type == ASR::DescriptorString;
}

/*
 * Makes sure to cast the string to the required physical type.
 * If the string is already of the required physical type, it returns the same string
 * PointerString -> Needs to have information about the length of the string
*/
ASR::expr_t* create_string_physical_cast(Allocator& al, ASR::expr_t* string,
        ASR::string_physical_typeType to, bool make_allocatable = false);
static inline bool is_character_phsyical_types_matched(ASR::ttype_t* x, ASR::ttype_t* y){
    LCOMPILERS_ASSERT(ASR::is_a<ASR::String_t>(*x) && ASR::is_a<ASR::String_t>(*y));
    ASR::String_t* x_str = ASR::down_cast<ASR::String_t>(x);
    ASR::String_t* y_str = ASR::down_cast<ASR::String_t>(y);
    return x_str->m_physical_type == y_str->m_physical_type;
}


ASR::ttype_t* duplicate_type_with_empty_dims(Allocator& al, ASR::ttype_t* t,
    ASR::array_physical_typeType physical_type=ASR::array_physical_typeType::DescriptorArray,
    bool override_physical_type=false);

ASR::ttype_t* duplicate_type_without_dims(Allocator& al, const ASR::ttype_t* t, const Location& loc);

inline bool is_array_physically_descriptor(ASR::ttype_t* t){
    LCOMPILERS_ASSERT(t)
    ASR::ttype_t* const t_past = ASRUtils::type_get_past_allocatable_pointer(t);
    LCOMPILERS_ASSERT(ASRUtils::is_array_t(t_past))
    return ASRUtils::extract_physical_type(t_past) == ASR::DescriptorArray
        || ASRUtils::extract_physical_type(t_past) == ASR::AssumedRankArray;
}

static inline ASR::asr_t* make_Allocatable_t_util(Allocator& al, const Location& loc, ASR::ttype_t* type) {
    if (is_assumed_rank_array(type)) {
        return ASR::make_Allocatable_t(al, loc, type);
    }
    return ASR::make_Allocatable_t(
        al, loc, duplicate_type_with_empty_dims(al, type));
}

inline std::string remove_trailing_white_spaces(std::string str) {
    size_t end = str.size();
    while (end > 0 && str[end - 1] == ' ') {
        end--;
    }
    return str.substr(0, end);
}

bool is_same_type_pointer(ASR::ttype_t* source, ASR::ttype_t* dest);

int extract_kind_str(char* m_n, char *&kind_str, int default_kind = 4,
        int double_kind = 8);

// True if `v` is a deferred constant, i.e. a named constant that is a
// deferred argument of a template, templated procedure or requirement. The
// symbol owning the scope that declares it is only created once its
// specification part has been visited, so it cannot be looked up while the
// template is being defined. A deferred argument is declared like a dummy
// argument of that scoping unit, though, which a named constant otherwise
// cannot be.
static inline bool is_deferred_constant(const ASR::Variable_t* v) {
    return v->m_storage == ASR::storage_typeType::Parameter
        && v->m_intent == ASR::intentType::Unspecified
        && v->m_value == nullptr && v->m_symbolic_value == nullptr;
}

// True if the named constant `v` has no value because its initializer uses a
// deferred constant, directly or through other such named constants.
bool depends_on_deferred_constant(const ASR::Variable_t* v);

// A deferred constant, or a named constant initialized with one, has no value
// until its template is instantiated, and a symbolic kind is not supported
// yet. With --continue-compilation, a named constant whose initializer is
// invalid has no value either.
template <typename SemanticAbort>
[[noreturn]] inline void report_valueless_kind_parameter(
        const ASR::Variable_t* kind_variable, const Location& loc,
        diag::Diagnostics &diag) {
    std::string name = kind_variable->m_name;
    std::string message;
    std::string label = "`" + name + "` has no value until the template is instantiated";
    if (is_deferred_constant(kind_variable)) {
        message = "using a deferred constant as a kind parameter is not supported yet";
    } else if (depends_on_deferred_constant(kind_variable)) {
        message = "using a named constant that depends on a deferred constant "
            "as a kind parameter is not supported yet";
    } else {
        message = "the kind parameter `" + name + "` is not a constant expression";
        label = "";
    }
    diag.add(diag::Diagnostic(message,
        diag::Level::Error, diag::Stage::Semantic, {
            diag::Label(label, {loc})}));
    throw SemanticAbort();
}

// Kind and length values are stored as int64_t in ASR, but are used as int.
template <typename SemanticAbort>
inline int constant_value_to_int(int64_t value, const std::string &what,
        const Location& loc, diag::Diagnostics &diag) {
    if (!integer_fits<int>(value)) {
        diag.add(diag::Diagnostic(
            what + " " + std::to_string(value) + " is out of range for integer(4)",
            diag::Level::Error, diag::Stage::Semantic, {
                diag::Label("", {loc})}));
        throw SemanticAbort();
    }
    return static_cast<int>(value);
}

// this function only extract's the 'kind' and raises an error when it's of
// inappropriate type (e.g. float), but doesn't ensure 'kind' is appropriate
// for whose kind it is
template <typename SemanticAbort>
inline int extract_kind(ASR::expr_t* kind_expr, const Location& loc, diag::Diagnostics &diag) {
    switch( kind_expr->type ) {
        case ASR::exprType::Var: {
            ASR::Var_t* kind_var = ASR::down_cast<ASR::Var_t>(kind_expr);
            ASR::Variable_t* kind_variable = ASR::down_cast<ASR::Variable_t>(
                    symbol_get_past_external(kind_var->m_v));
            bool is_parent_enum = false;
            if (kind_variable->m_parent_symtab->asr_owner != nullptr &&
                    ASR::is_a<ASR::symbol_t>(*kind_variable->m_parent_symtab->asr_owner)) {
                ASR::symbol_t *s = ASR::down_cast<ASR::symbol_t>(
                    kind_variable->m_parent_symtab->asr_owner);
                is_parent_enum = ASR::is_a<ASR::Enum_t>(*s);
            }
            if( is_parent_enum ) {
                return ASRUtils::extract_kind_from_ttype_t(kind_variable->m_type);
            } else if( kind_variable->m_storage == ASR::storage_typeType::Parameter ) {
                if( kind_variable->m_type->type == ASR::ttypeType::Integer ) {
                    if( kind_variable->m_value == nullptr ) {
                        report_valueless_kind_parameter<SemanticAbort>(
                            kind_variable, loc, diag);
                    }
                    int64_t kv = 0;
                    if (!extract_int64_from_constant(kind_variable->m_value, kv)) {
                        diag.add(diag::Diagnostic(
                            "kind value is out of range for an integer kind parameter",
                            diag::Level::Error, diag::Stage::Semantic, {
                                diag::Label("", {loc})}));
                        throw SemanticAbort();
                    }
                    return constant_value_to_int<SemanticAbort>(
                        kv, "kind value", loc, diag);
                } else {
                    diag.add(diag::Diagnostic(
                        "Integer variable required. " + std::string(kind_variable->m_name) +
                                    " is not an Integer variable.",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {loc})}));
                    throw SemanticAbort();
                }
            } else {
                diag.add(diag::Diagnostic(
                    "Parameter '" + std::string(kind_variable->m_name) +
                    "' is a variable, which does not reduce to a constant expression",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {loc})}));
                throw SemanticAbort();
            }
        }
        case ASR::exprType::IntrinsicElementalFunction: {
            ASR::IntrinsicElementalFunction_t* kind_isf =
                ASR::down_cast<ASR::IntrinsicElementalFunction_t>(kind_expr);
            if ( kind_isf->m_value &&
                    ASR::is_a<ASR::IntegerConstant_t>(*kind_isf->m_value) ) {
                int64_t kv = 0;
                if (!extract_int64_from_constant(kind_isf->m_value, kv)) {
                    diag.add(diag::Diagnostic(
                        "kind value is out of range for an integer kind parameter",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {loc})}));
                    throw SemanticAbort();
                }
                return constant_value_to_int<SemanticAbort>(
                    kv, "kind value", loc, diag);
            } else {
                diag.add(diag::Diagnostic(
                    "Only Integer literals or expressions which "
                    "reduce to constant Integer are accepted as kind parameters",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {loc})}));
                throw SemanticAbort();
            }
            break;
        }
        case ASR::exprType::TypeInquiry: {
            ASR::TypeInquiry_t* kind_ti =
                ASR::down_cast<ASR::TypeInquiry_t>(kind_expr);
            if (kind_ti->m_value) {
                int64_t kv = 0;
                if (!extract_int64_from_constant(kind_ti->m_value, kv)) {
                    diag.add(diag::Diagnostic(
                        "kind value is out of range for an integer kind parameter",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {loc})}));
                    throw SemanticAbort();
                }
                return constant_value_to_int<SemanticAbort>(
                    kv, "kind value", loc, diag);
            } else {
                diag.add(diag::Diagnostic(
                    "Only Integer literals or expressions which "
                    "reduce to constant Integer are accepted as kind parameters",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {loc})}));
                throw SemanticAbort();
            }
            break;
        }
        // allow an element of a named constant array (e.g. 'real_kinds(3)')
        case ASR::exprType::ArrayItem: {
            ASR::expr_t* kind_value = ASR::down_cast<ASR::ArrayItem_t>(
                kind_expr)->m_value;
            if (kind_value &&
                    ASR::is_a<ASR::IntegerConstant_t>(*kind_value)) {
                return constant_value_to_int<SemanticAbort>(
                    ASR::down_cast<ASR::IntegerConstant_t>(kind_value)->m_n,
                    "kind value", loc, diag);
            } else {
                diag.add(diag::Diagnostic(
                    "Only Integer literals or expressions which "
                    "reduce to constant Integer are accepted as kind parameters",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {loc})}));
                throw SemanticAbort();
            }
        }
        case ASR::exprType::BitCast: {
            ASR::BitCast_t* kind_bc = ASR::down_cast<ASR::BitCast_t>(kind_expr);
            if (kind_bc->m_value) {
                int64_t kv = 0;
                if (!extract_int64_from_constant(kind_bc->m_value, kv)) {
                    diag.add(diag::Diagnostic(
                        "kind value is out of range for an integer kind parameter",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {loc})}));
                    throw SemanticAbort();
                }
                return constant_value_to_int<SemanticAbort>(
                    kv, "kind value", loc, diag);
            } else {
                diag.add(diag::Diagnostic(
                    "Only Integer literals or expressions which "
                    "reduce to constant Integer are accepted as kind parameters",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {loc})}));
                throw SemanticAbort();
            }
            break;
        }
        // allow integer binary operator kinds (e.g. '1 + 7')
        case ASR::exprType::IntegerBinOp:
        // allow integer kinds (e.g. 4, 8 etc.)
        case ASR::exprType::IntegerConstant: {
            int64_t kv = -1;
            ASR::expr_t* eval_expr = ASRUtils::expr_value(kind_expr);
            if (eval_expr && extract_int64_from_constant(eval_expr, kv)) {
                return constant_value_to_int<SemanticAbort>(
                    kv, "kind value", loc, diag);
            }
            int a_kind = -1;
            if (!ASRUtils::extract_value(kind_expr, a_kind)) {
                // we still need to ensure that values are constant
                // e.g. "integer :: a = 4; real(1*a) :: x" is an invalid kind,
                // as 'a' isn't a constant.
                // ToDo: we should raise a better error, by "locating" just
                // 'a' as well, instead of the whole '1*a'
                diag.add(diag::Diagnostic(
                    "Only Integer literals or expressions which "
                    "reduce to constant Integer are accepted as kind parameters",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {loc})}));
                throw SemanticAbort();
            }
            return a_kind;
        }
        // make sure not to allow kind having "RealConstant" (e.g. 4.0),
        // and everything else
        default: {
            diag.add(diag::Diagnostic(
                "Only Integer literals or expressions which "
                "reduce to constant Integer are accepted as kind parameters",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {loc})}));
            throw SemanticAbort();
        }
    }
}

template <typename SemanticAbort>
inline int extract_len(ASR::expr_t* len_expr, const Location& loc, diag::Diagnostics &diag) {
    int a_len = -1;
    switch( len_expr->type ) {
        case ASR::exprType::IntegerConstant: {
            int64_t lv = 0;
            if (!extract_int64_from_constant(len_expr, lv)) {
                diag.add(diag::Diagnostic(
                    "character length is out of range",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("", {loc})}));
                throw SemanticAbort();
            }
            a_len = constant_value_to_int<SemanticAbort>(
                lv, "character length", loc, diag);
            break;
        }
        case ASR::exprType::Var: {
            ASR::Var_t* len_var =
                ASR::down_cast<ASR::Var_t>(len_expr);
            ASR::Variable_t* len_variable =
                ASR::down_cast<ASR::Variable_t>(
                    symbol_get_past_external(len_var->m_v));
            if( len_variable->m_storage == ASR::storage_typeType::Parameter ) {
                if( len_variable->m_type->type == ASR::ttypeType::Integer ) {
                    LCOMPILERS_ASSERT( len_variable->m_value != nullptr );
                    int64_t lv = 0;
                    if (!extract_int64_from_constant(len_variable->m_value, lv)) {
                        diag.add(diag::Diagnostic(
                            "character length is out of range",
                            diag::Level::Error, diag::Stage::Semantic, {
                                diag::Label("", {loc})}));
                        throw SemanticAbort();
                    }
                    a_len = constant_value_to_int<SemanticAbort>(
                        lv, "character length", loc, diag);
                } else {
                    diag.add(diag::Diagnostic(
                        "Integer variable required. " + std::string(len_variable->m_name) +
                        " is not an Integer variable",
                        diag::Level::Error, diag::Stage::Semantic, {
                            diag::Label("", {loc})}));
                    throw SemanticAbort();
                }
            }
            break;
        }
        default: {}
    }
    return a_len;
}

inline bool is_parent(SymbolTable* a, SymbolTable* b) {
    SymbolTable* current_parent = b->parent;
    while( current_parent ) {
        if( current_parent == a ) {
            return true;
        }
        current_parent = current_parent->parent;
    }
    return false;
}

// Enumerate the allocatable array components of `st`, including the ones it
// inherits from the types it extends.  Components declared by an ancestor are
// listed before the type's own, matching the order in which the type layers
// are laid out.  `visited` guards against a malformed cyclic parent chain.
void collect_allocatable_array_members(ASR::Struct_t* st,
        std::vector<std::pair<std::string, ASR::Variable_t*>>& members,
        std::set<ASR::Struct_t*>& visited);

inline std::vector<std::pair<std::string, ASR::Variable_t*>>
collect_allocatable_array_members(ASR::Struct_t* st) {
    std::vector<std::pair<std::string, ASR::Variable_t*>> members;
    std::set<ASR::Struct_t*> visited;
    collect_allocatable_array_members(st, members, visited);
    return members;
}

bool is_parent(ASR::Struct_t* a, ASR::Struct_t* b);
/**
 * Check if two derived type definitions specify the same type: they are the
 * same definition, or (F2018 7.5.2.4) different definitions with the same
 * name that both have the SEQUENCE attribute or both have the BIND attribute
 * and whose components agree.
 */
inline bool is_same_derived_type(ASR::Struct_t* a, ASR::Struct_t* b) {
    if (a == b) {
        return true;
    }

    if (std::string(a->m_name) == std::string(b->m_name)) {
        if ((a->m_abi == ASR::abiType::BindC && b->m_abi == ASR::abiType::BindC) ||
            (a->m_is_sequence && b->m_is_sequence)) {
            return types_equal(a->m_struct_signature, b->m_struct_signature, nullptr, nullptr, false);
        }
    }

    return false;
}

/**
 * Check if two derived types are :
 * 1) the same, or
 * 2) one is parent of another, or
 * 3) both are unlimited polymorphic types
 */
inline bool is_derived_type_similar(ASR::Struct_t* a, ASR::Struct_t* b) {
    return is_same_derived_type(a, b) || is_parent(a, b) || is_parent(b, a) ||
        (is_unlimited_polymorphic_type(a) && is_unlimited_polymorphic_type(b));
}

// Can we pass this ARGUMENT of this derivedtype --> to this PARAMETER of this derivedtype?
inline bool can_pass_derviedtype_arg_to_parameter(ASR::Struct_t* arg, ASR::Struct_t* param) {
    return arg == param || is_parent(param, arg) || is_unlimited_polymorphic_type(param);
}

// Helper: check if IntegerBinOp is identity (x+0, 0+x, x-0)
// Returns the non-identity operand if so, nullptr otherwise
// Note: deliberately excludes x*1 to match GFortran behavior
ASR::expr_t* get_identity_operand(ASR::IntegerBinOp_t* binop);

// Compares two expressions for structural equality
// Handles: Var (by symbol), IntegerBinOp (recursive), constants
// Returns true for unknown types to avoid false negatives
bool expr_equal(ASR::expr_t* x, ASR::expr_t* y);

// Compares two dimension expressions for equality.
// Optionally allows skipping determination in certain cases.
bool dimension_expr_equal(
    ASR::expr_t* dim_a,
    ASR::expr_t* dim_b
);

inline bool dimensions_compatible(ASR::dimension_t* dims_a, size_t n_dims_a,
    ASR::dimension_t* dims_b, size_t n_dims_b,
    bool check_n_dims= true){

    if (check_n_dims && (n_dims_a != n_dims_b)) {
        return false;
    }
    int64_t total_a = get_fixed_size_of_array(dims_a,n_dims_a);
    int64_t total_b = get_fixed_size_of_array(dims_b,n_dims_b);
    // -1 means found dimension with no value at compile time, then return true anyway.
    return (total_a == -1) || (total_b == -1) || (total_a >= total_b);
}

bool cptr_type_declarations_match(ASR::ttype_t* left_type,
        ASR::ttype_t* right_type, ASR::expr_t* left_expr,
        ASR::expr_t* right_expr);

// Compares two ASR types for structural equality.
//
// Parameters:
//   a, b: The types to compare (required, but nullptr is allowed for both).
//   a_expr, b_expr: Optional expressions providing context for resolving symbol
//       references in complex types (StructType, UnionType, FunctionType).
//       - Non-null: Uses the expression to look up actual struct/union/function
//         symbols via get_struct_sym_from_struct_expr(), etc. Required when the
//         type nodes alone do not uniquely identify the declaration (e.g., two
//         StructType_t nodes referencing different struct declarations).
//       - Null: Falls back to structural comparison of the types fields directly
//         (compares m_is_unlimited_polymorphic, member types, etc.). Use null
//         when expression context is unavailable, such as in utility functions
//         like make_ArrayPhysicalCast_t_util() that operate on types alone.
//   check_for_dimensions: If true, also compare array dimensions.
//
// Returns true if the types are structurally equal.
bool types_equal(ASR::ttype_t *a, ASR::ttype_t *b, ASR::expr_t* a_expr, ASR::expr_t* b_expr,
    bool check_for_dimensions);

bool types_equal_with_substitution(ASR::ttype_t *a, ASR::ttype_t *b,
    std::map<std::string, std::pair<ASR::ttype_t*, ASR::symbol_t*>> subs, ASR::expr_t* a_expr, ASR::expr_t* b_expr,
    bool check_for_dimensions=false);

bool check_equal_type(ASR::ttype_t* x, ASR::ttype_t* y, ASR::expr_t* x_expr, ASR::expr_t* y_expr, bool check_for_dimensions);

bool check_class_assignment_compatibility(ASR::expr_t* target, ASR::expr_t* value);

bool check_class_assignment_compatibility(ASR::symbol_t* target, ASR::symbol_t* value);

// Check if the passed argument can be assigned to the parameter of a class type
inline bool can_pass_class_argument(ASR::expr_t* param_expr, ASR::expr_t* passed_arg) {
    if (is_unlimited_polymorphic_type(ASRUtils::expr_type(param_expr))) {
        return true;
    }
    return check_class_assignment_compatibility(param_expr, passed_arg);
}

// An unlimited polymorphic value is type compatible only with an unlimited
// polymorphic variable or dummy argument, although `types_equal` accepts it
// on either side.
inline bool is_unlimited_polymorphic_to_specific_type(ASR::ttype_t* variable_type,
        ASR::ttype_t* value_type) {
    return is_unlimited_polymorphic_type(value_type) &&
        !is_unlimited_polymorphic_type(variable_type) &&
        !is_type_parameter(*type_get_past_allocatable_pointer(variable_type));
}

// Check whether `actual_type` is type- and kind-compatible with `formal_type`
// under the dummy argument's `ignore_tkr` exclusions `tkr`. Rank matching is
// validated separately by callers (and relaxed only when `tkr.m_rank` is true).
static inline bool check_ignore_tkr_type_match(
        ASR::ttype_t* actual_type, ASR::ttype_t* formal_type,
        const ASR::ignore_tkr_t& tkr,
        ASR::expr_t* actual_expr = nullptr,
        ASR::expr_t* formal_expr = nullptr) {
    ASR::ttype_t* actual_elem = extract_type(actual_type);
    ASR::ttype_t* formal_elem = extract_type(formal_type);
    if (actual_elem == nullptr || formal_elem == nullptr) {
        return false;
    }
    if (ASR::is_a<ASR::FunctionType_t>(*actual_elem) ||
            ASR::is_a<ASR::FunctionType_t>(*formal_elem)) {
        return false;
    }
    auto is_kinded_intrinsic = [](ASR::ttype_t* t) {
        return ASR::is_a<ASR::Integer_t>(*t) ||
               ASR::is_a<ASR::UnsignedInteger_t>(*t) ||
               ASR::is_a<ASR::Real_t>(*t) ||
               ASR::is_a<ASR::Complex_t>(*t) ||
               ASR::is_a<ASR::Logical_t>(*t) ||
               ASR::is_a<ASR::String_t>(*t);
    };
    if (tkr.m_type) {
        if (!tkr.m_kind && actual_elem->type == formal_elem->type &&
                is_kinded_intrinsic(actual_elem)) {
            return extract_kind_from_ttype_t(actual_elem) ==
                   extract_kind_from_ttype_t(formal_elem);
        }
        return true;
    }
    if (is_unlimited_polymorphic_to_specific_type(formal_elem, actual_elem)) {
        return false;
    }
    if (is_unlimited_polymorphic_type(formal_elem)) {
        return true;
    }
    if (tkr.m_kind && actual_elem->type == formal_elem->type &&
            is_kinded_intrinsic(actual_elem)) {
        return true;
    }
    if (ASR::is_a<ASR::StructType_t>(*formal_elem) &&
            ASR::is_a<ASR::StructType_t>(*actual_elem) &&
            actual_expr != nullptr && formal_expr != nullptr) {
        ASR::symbol_t* s1 = get_struct_sym_from_struct_expr(actual_expr);
        ASR::symbol_t* s2 = get_struct_sym_from_struct_expr(formal_expr);
        if (s1 != nullptr && s2 != nullptr) {
            s1 = symbol_get_past_external(s1);
            s2 = symbol_get_past_external(s2);
            if (is_class_type(formal_elem)) {
                return check_class_assignment_compatibility(s2, s1);
            }
            return s1 == s2;
        }
    }
    return check_equal_type(actual_elem, formal_elem, actual_expr, formal_expr);
}

bool is_elemental(ASR::symbol_t* x);


// A data dummy the caller will later treat as an implicit-interface
// procedure. Null leaves argument matching unchanged.
using pending_implicit_dummy_fn = std::function<bool(const ASR::Variable_t*)>;

bool select_func_subrout(const ASR::symbol_t* proc, const Vec<ASR::call_arg_t>& args,
    Location& loc, const std::function<void (const std::string &, const Location &)> err,
    const pending_implicit_dummy_fn* pending_dummy = nullptr);

// Matches the type-bound specific procedure `method` (a StructMethodDeclaration)
// against `args`, whose first element is the passed-object (the `dt` of the
// call). The passed-object is dropped for a `nopass` binding and otherwise
// moved to the position of the binding's passed-object dummy argument.
bool select_type_bound_proc(ASR::symbol_t* method, const Vec<ASR::call_arg_t>& args,
    Location& loc, const std::function<void (const std::string &, const Location &)> err,
    const pending_implicit_dummy_fn* pending_dummy = nullptr);

template <typename T>
int select_generic_procedure(const Vec<ASR::call_arg_t> &args,
    const T &p, Location loc,
    const std::function<void (const std::string &, const Location &)> err,
    bool raise_error=true, bool is_dt_present=false,
    const pending_implicit_dummy_fn* pending_dummy = nullptr) {
    // When `is_dt_present` is true, `args[0]` is the passed-object (the `dt`
    // of a type-bound procedure call), which is matched against the
    // passed-object dummy argument of each specific procedure.
    auto matches = [&](ASR::symbol_t* proc_sym) -> bool {
        // A specific may be a binding of another module, imported as an
        // ExternalSymbol (the kept private specific of an inherited generic).
        proc_sym = symbol_get_past_external(proc_sym);
        if( ASR::is_a<ASR::StructMethodDeclaration_t>(*proc_sym) ) {
            if( is_dt_present ) {
                return select_type_bound_proc(proc_sym, args, loc, err, pending_dummy);
            }
            ASR::StructMethodDeclaration_t *clss_fn
                = ASR::down_cast<ASR::StructMethodDeclaration_t>(proc_sym);
            const ASR::symbol_t *proc = ASRUtils::symbol_get_past_external(clss_fn->m_proc);
            return select_func_subrout(proc, args, loc, err, pending_dummy);
        } else {
            return select_func_subrout(proc_sym, args, loc, err, pending_dummy);
        }
    };
    // Non-elemental specifics win over elemental ones. The first matching
    // specific in that pass is selected. An INTENT(IN) pointer dummy and an
    // allocatable dummy are not distinguishable (F2018 15.4.3.4.5), so a
    // generic that identifies both is rejected when it is declared.
    auto select_pass = [&](bool want_elemental) -> int {
        for (size_t i = 0; i < p.n_procs; i++) {
            if (is_elemental(p.m_procs[i]) != want_elemental) {
                continue;
            }
            if (matches(p.m_procs[i])) {
                return checked_integer_cast<int>(i);
            }
        }
        return -1;
    };
    int selected = select_pass(false);
    if (selected < 0) {
        selected = select_pass(true);
    }
    if (selected >= 0) {
        return selected;
    }
    if( raise_error ) {
        err("Arguments do not match for any generic procedure, " + std::string(p.m_name), loc);
    }
    return -1;
}

ASR::asr_t* symbol_resolve_external_generic_procedure_without_eval(
            const Location &loc,
            ASR::symbol_t *v, Vec<ASR::call_arg_t>& args,
            SymbolTable* current_scope, Allocator& al,
            const std::function<void (const std::string &, const Location &)> err);

static inline ASR::storage_typeType symbol_StorageType(const ASR::symbol_t* s){
    switch( s->type ) {
        case ASR::symbolType::Variable: {
            return ASR::down_cast<ASR::Variable_t>(s)->m_storage;
        }
        default: {
            throw LCompilersException("Cannot return storage type of, " +
                                    std::to_string(s->type) + " symbol.");
        }
    }
}

static inline ASR::intentType symbol_intent(const ASR::symbol_t *f)
{
    switch( f->type ) {
        case ASR::symbolType::Variable: {
            return ASR::down_cast<ASR::Variable_t>(f)->m_intent;
        }
        default: {
            throw LCompilersException("Cannot return intent of, " +
                                    std::to_string(f->type) + " symbol.");
        }
    }
    return ASR::intentType::Unspecified;
}

static inline ASR::intentType expr_intent(ASR::expr_t* expr) {
    switch( expr->type ) {
        case ASR::exprType::Var: {
            return ASRUtils::symbol_intent(ASR::down_cast<ASR::Var_t>(expr)->m_v);
        }
        default: {
            throw LCompilersException("Cannot extract intent of ASR::exprType::" +
                ASRUtils::type_to_str_python_expr(ASRUtils::expr_type(expr), expr));
        }
    }
    return ASR::intentType::Unspecified;
}

static inline bool is_data_only_array(ASR::ttype_t* type, ASR::abiType abi) {
    ASR::dimension_t* m_dims = nullptr;
    size_t n_dims = ASRUtils::extract_dimensions_from_ttype(type, m_dims);
    if( n_dims == 0 ) {
        return false;
    }
    return (abi == ASR::abiType::BindC || !ASRUtils::is_dimension_empty(m_dims, n_dims));
}

void insert_module_dependency(ASR::symbol_t* a,
    Allocator& al, SetChar& module_dependencies);

ASR::ttype_t* get_type_parameter(ASR::ttype_t* t);

// If the derived type of the component that the ExternalSymbol `e` refers to
// is defined in a module, directly or in a procedure or block of it, names
// that module in `e` and the path from it to the type (e.g. `[run, t]`) in its
// scope names, so that deserialization does not resolve the type by a name
// that something else may stand for in `e`'s scope, e.g. a module of the same
// name or a dummy argument. Returns false, leaving `e` unchanged, if there is
// no such module, or if an enclosing procedure is still being declared and so
// has no symbol yet.
bool set_struct_member_owner_path(Allocator& al,
        ASR::ExternalSymbol_t* e);

// An ExternalSymbol `name` in `scope` for the component `struct_member`,
// naming its type by a path from a module (set_struct_member_owner_path), or
// otherwise by `struct_local_name`, the type's name in `scope`.
ASR::symbol_t* make_struct_member_external_symbol(Allocator& al,
        const Location& loc, SymbolTable* scope, const std::string& name,
        ASR::symbol_t* struct_member, const std::string& struct_local_name,
        ASR::accessType access);

ASR::symbol_t* import_struct_instance_member(Allocator& al,
                                                           ASR::symbol_t* struct_member,
                                                           SymbolTable* scope);

ASR::symbol_t* import_enum_member(Allocator& al, ASR::symbol_t* v,
    SymbolTable* scope);

// Import a Struct type from an external module into the target scope.
// Returns the ExternalSymbol for the Struct, or the original symbol if local.
ASR::symbol_t* import_struct_type(Allocator& al, ASR::symbol_t* struct_sym,
    SymbolTable* scope);

// Recursively process a default initialization expression and externalize
// any Struct references that are from external modules.
ASR::expr_t* externalize_struct_refs_in_init(Allocator& al,
    ASR::expr_t* init_expr, SymbolTable* scope);

class ReplaceArgVisitor: public ASR::BaseExprReplacer<ReplaceArgVisitor> {

    private:

    Allocator& al;

    SymbolTable* current_scope;

    ASR::Function_t* orig_func;

    Vec<ASR::call_arg_t>& orig_args;

    SetChar& current_function_dependencies;
    SetChar& current_module_dependencies;

    public:

    ReplaceArgVisitor(Allocator& al_, SymbolTable* current_scope_,
                      ASR::Function_t* orig_func_, Vec<ASR::call_arg_t>& orig_args_,
                      SetChar& current_function_dependencies_, SetChar& current_module_dependencies_) :
        al(al_), current_scope(current_scope_), orig_func(orig_func_),
        orig_args(orig_args_), current_function_dependencies(current_function_dependencies_),
        current_module_dependencies(current_module_dependencies_)
    {}

    void replace_FunctionCall(ASR::FunctionCall_t* x);

    void replace_Var(ASR::Var_t* x);

    void replace_StructInstanceMember(ASR::StructInstanceMember_t* x) {
        ASR::BaseExprReplacer<ReplaceArgVisitor>::replace_StructInstanceMember(x);

        ASR::symbol_t* m_m = x->m_m;
        SymbolTable* m_m_scope = ASRUtils::symbol_parent_symtab(m_m);
        if (m_m_scope->get_counter() != current_scope->get_counter()) {
            ASR::symbol_t* imported = import_struct_instance_member(al, m_m, current_scope);
            if (imported) {
                x->m_m = imported;
            }
        }
    }

    void replace_ArraySize(ASR::ArraySize_t* x) {
        ASR::BaseExprReplacer<ReplaceArgVisitor>::replace_ArraySize(x);
        if( !ASRUtils::is_array(ASRUtils::expr_type(x->m_v)) ) {
            // The size of a scalar associated with an assumed-rank dummy,
            // as in ReplaceFunctionParamWithArg::replace_ArraySize.
            *current_expr = ASRUtils::make_IntegerConstant_util(
                al, x->base.base.loc, 1, x->m_type);
        } else if( ASR::is_a<ASR::ArraySection_t>(*x->m_v) ) {
            *current_expr = ASRUtils::EXPR(ASRUtils::make_ArraySize_t_util(
                al, x->base.base.loc, x->m_v, x->m_dim, x->m_type, x->m_value, true));
        }
    }

    void replace_ArrayPhysicalCast(ASR::ArrayPhysicalCast_t* x);

};

// Finds the argument index that is equal to `v`, otherwise -1.
inline int64_t lookup_var_index(ASR::expr_t **args, size_t n_args, ASR::Var_t *v) {
    ASR::symbol_t *s = v->m_v;
    for (size_t i = 0; i < n_args; i++) {
        if (ASR::down_cast<ASR::Var_t>(args[i])->m_v == s) {
            return i;
        }
    }
    return -1;
}


class ExprStmtWithScopeDuplicator: public ASR::BaseExprStmtDuplicator<ExprStmtWithScopeDuplicator>
{
    public:
    SymbolTable* current_scope;
    bool use_resolve_symbol = false;
    // The scope of the block that `current_scope` is a copy of
    SymbolTable* original_scope = nullptr;
    ExprStmtWithScopeDuplicator(Allocator &al, SymbolTable* current_scope): BaseExprStmtDuplicator(al), current_scope(current_scope) {}

    // The scope to look up the name of `symbol` from. The copied blocks whose
    // originals lie between the reference and the declaration of `symbol` are
    // skipped: they can declare another symbol of the same name, such as the
    // associate name in the block `x => x` of a SELECT TYPE (x) construct.
    SymbolTable* lookup_scope(ASR::symbol_t* symbol) {
        auto is_block = [](SymbolTable* scope) {
            if (scope == nullptr || scope->asr_owner == nullptr ||
                    !ASR::is_a<ASR::symbol_t>(*scope->asr_owner)) {
                return false;
            }
            ASR::symbol_t* owner = ASR::down_cast<ASR::symbol_t>(scope->asr_owner);
            return ASR::is_a<ASR::Block_t>(*owner) ||
                ASR::is_a<ASR::AssociateBlock_t>(*owner);
        };
        SymbolTable* declared_in = ASRUtils::symbol_parent_symtab(symbol);
        SymbolTable* copy = current_scope;
        for (SymbolTable* scope = original_scope;
                scope != declared_in && is_block(scope) && is_block(copy);
                scope = scope->parent) {
            copy = copy->parent;
        }
        return copy;
    }

    ASR::asr_t* duplicate_Var(ASR::Var_t* x) {
        std::string name = ASRUtils::symbol_name(x->m_v);
        ASR::symbol_t* m_v = use_resolve_symbol
            ? lookup_scope(x->m_v)->resolve_symbol(name)
            : current_scope->get_symbol(name);
        if (m_v == nullptr) {
            return ASR::make_Var_t(al, x->base.base.loc, x->m_v);
        }
        return ASR::make_Var_t(al, x->base.base.loc, m_v);
    }

    ASR::asr_t* duplicate_FunctionPointerCast(ASR::FunctionPointerCast_t* x);

    ASR::asr_t* duplicate_AssociateBlockCall(ASR::AssociateBlockCall_t* x) {
        std::string name = ASRUtils::symbol_name(x->m_m);
        ASR::symbol_t* m_m = current_scope->get_symbol(name);
        if (m_m == nullptr) m_m = x->m_m;
        return ASR::make_AssociateBlockCall_t(al, x->base.base.loc, m_m);
    }

    ASR::asr_t* duplicate_BlockCall(ASR::BlockCall_t* x) {
        std::string name = ASRUtils::symbol_name(x->m_m);
        ASR::symbol_t* m_m = current_scope->get_symbol(name);
        if (m_m == nullptr) m_m = x->m_m;
        return ASR::make_BlockCall_t(al, x->base.base.loc, x->m_label, m_m);
    }

    ASR::asr_t* duplicate_StructInstanceMember(ASR::StructInstanceMember_t* x);

    ASR::asr_t* duplicate_FunctionCall(ASR::FunctionCall_t* x);

    ASR::asr_t* duplicate_SubroutineCall(ASR::SubroutineCall_t* x);

};


class ReplaceWithFunctionParamVisitor: public ASR::BaseExprReplacer<ReplaceWithFunctionParamVisitor> {

    private:

    Allocator& al;

    ASR::expr_t** m_args;

    size_t n_args;

    SymbolTable* current_scope;

    public:

    ReplaceWithFunctionParamVisitor(Allocator& al_, ASR::expr_t** m_args_, size_t n_args_) :
        al(al_), m_args(m_args_), n_args(n_args_), current_scope(nullptr) {}

    void replace_Var(ASR::Var_t* x);

    // A derived type's component tree is the type definition, not this
    // procedure. Walking it would rewrite that shared node and copy it.
    void replace_StructType(ASR::StructType_t* /*x*/) {}

    ASR::ttype_t* replace_args_with_FunctionParam(ASR::ttype_t* t, SymbolTable* current_scope);

};

ASR::asr_t* make_FunctionType_t_util(Allocator &al,
    const Location &a_loc, ASR::expr_t** a_args, size_t n_args,
    ASR::expr_t* a_return_var, ASR::abiType a_abi, ASR::deftypeType a_deftype,
    char* a_bindc_name, bool a_elemental, bool a_pure, bool a_module, bool a_inline,
    bool a_static,
    ASR::symbol_t** a_restrictions, size_t n_restrictions, bool a_is_restriction, SymbolTable* current_scope,
    ASR::exec_spaceType a_exec_space=ASR::exec_spaceType::Host);

inline ASR::asr_t* make_FunctionType_t_util(Allocator &al, const Location &a_loc,
    ASR::expr_t** a_args, size_t n_args, ASR::expr_t* a_return_var, ASR::FunctionType_t* ft, SymbolTable* current_scope) {
    return ASRUtils::make_FunctionType_t_util(al, a_loc, a_args, n_args, a_return_var,
        ft->m_abi, ft->m_deftype, ft->m_bindc_name, ft->m_elemental,
        ft->m_pure, ft->m_module, ft->m_inline, ft->m_static,
        ft->m_restrictions,
        ft->n_restrictions, ft->m_is_restriction, current_scope, ft->m_exec_space);
}

ASR::asr_t* make_Function_t_util(Allocator& al, const Location& loc,
    SymbolTable* m_symtab, char* m_name, char** m_dependencies, size_t n_dependencies,
    ASR::expr_t** a_args, size_t n_args, ASR::stmt_t** m_body, size_t n_body,
    ASR::expr_t* m_return_var, ASR::abiType m_abi, ASR::accessType m_access,
    ASR::deftypeType m_deftype, char* m_bindc_name, bool m_elemental, bool m_pure,
    bool m_module, bool m_inline, bool m_static,
    ASR::symbol_t** m_restrictions, size_t n_restrictions, bool m_is_restriction,
    bool m_deterministic, bool m_side_effect_free, char *m_c_header=nullptr, Location* m_start_name = nullptr,
    Location* m_end_name = nullptr,
    ASR::exec_spaceType m_exec_space = ASR::exec_spaceType::Host);


class SymbolDuplicator {

    private:

    Allocator& al;

    public:

    SymbolDuplicator(Allocator& al_):
    al(al_) {

    }

    void duplicate_SymbolTable(SymbolTable* symbol_table,
        SymbolTable* destination_symtab);

    // The type and the values of a copied variable may refer to other
    // variables of the same scope, e.g. `a(n)` or `character(len=len(s))`.
    // When such a variable is copied before the variables it refers to,
    // those references still point into the original scope, so copy them
    // again once every variable of the scope exists.
    void remap_local_references(
            const std::vector<std::pair<ASR::Variable_t*, ASR::Variable_t*>> &variables,
            SymbolTable* destination_symtab);

    void duplicate_symbol(ASR::symbol_t* symbol,
        SymbolTable* destination_symtab);

    // A copied Variable has storage of its own: when it was in a common
    // block, the copy of that block puts it back in, see
    // duplicate_CommonBlock.
    ASR::symbol_t* duplicate_Variable(ASR::Variable_t* variable,
        SymbolTable* destination_symtab);

    template <class Duplicator>
    ASR::symbol_t* duplicate_Variable(ASR::Variable_t* variable,
        SymbolTable* destination_symtab, Duplicator &node_duplicator) {
        node_duplicator.success = true;
        ASR::expr_t* m_symbolic_value = node_duplicator.duplicate_expr(variable->m_symbolic_value);
        if( !node_duplicator.success ) {
            return nullptr;
        }
        node_duplicator.success = true;
        ASR::expr_t* m_value = node_duplicator.duplicate_expr(variable->m_value);
        if( !node_duplicator.success ) {
            return nullptr;
        }
        node_duplicator.success = true;
        ASR::ttype_t* m_type = node_duplicator.duplicate_ttype(variable->m_type);
        if( !node_duplicator.success ) {
            return nullptr;
        }
        Vec<ASR::codimension_t> codims;
        codims.reserve(al, variable->n_codims);
        for (size_t i = 0; i < variable->n_codims; i++) {
            ASR::codimension_t codim = variable->m_codims[i];
            codim.m_start = node_duplicator.duplicate_expr(codim.m_start);
            codim.m_end = node_duplicator.duplicate_expr(codim.m_end);
            if (!node_duplicator.success) return nullptr;
            codims.push_back(al, codim);
        }
        return ASR::down_cast<ASR::symbol_t>(
            ASRUtils::make_Variable_t_util(al, variable->base.base.loc, destination_symtab,
                variable->m_name, variable->m_dependencies, variable->n_dependencies,
                variable->m_intent, m_symbolic_value, m_value, variable->m_storage,
                m_type, variable->m_type_declaration, variable->m_abi, variable->m_access,
                variable->m_presence, variable->m_value_attr, variable->m_target_attr,
                variable->m_contiguous_attr, variable->m_bindc_name, variable->m_is_volatile,
                variable->m_is_asynchronous, variable->m_is_protected, variable->m_pass_attr, variable->m_self_argument,
                codims.p, codims.size(), nullptr,
                ASRUtils::duplicate_ignore_tkr(al, variable->m_ignore_tkr)
            ));
    }

    ASR::symbol_t* duplicate_ExternalSymbol(ASR::ExternalSymbol_t* external_symbol,
        SymbolTable* destination_symtab) {
            return ASR::down_cast<ASR::symbol_t>(ASR::make_ExternalSymbol_t(
                al, external_symbol->base.base.loc, destination_symtab,
                external_symbol->m_name, external_symbol->m_external,
                external_symbol->m_module_name, external_symbol->m_scope_names,
                external_symbol->n_scope_names, external_symbol->m_original_name,
                external_symbol->m_access));
    }

    ASR::symbol_t* duplicate_AssociateBlock(ASR::AssociateBlock_t* associate_block,
        SymbolTable* destination_symtab);

    // Re-duplicate the statements of a Block/AssociateBlock body inside
    // the new scope `new_symtab`, a copy of `orig_symtab`, resolving every
    // symbol reference through the new scope chain. Returns false (leaving
    // `new_body` unusable) if any statement could not be duplicated.
    bool reduplicate_body_in_scope(SymbolTable *new_symtab,
            SymbolTable *orig_symtab,
            ASR::stmt_t **orig_body, size_t orig_n_body,
            Vec<ASR::stmt_t*> &new_body);

    class DeclarationSymbolRemapper:
            public ASR::BaseWalkVisitor<DeclarationSymbolRemapper> {
        const std::vector<std::pair<SymbolTable*, SymbolTable*>> &copied_scopes;

    public:
        DeclarationSymbolRemapper(
                const std::vector<std::pair<SymbolTable*, SymbolTable*>> &scopes):
            copied_scopes(scopes) {}

        ASR::symbol_t *remap(ASR::symbol_t *symbol) {
            if (!symbol) return nullptr;
            SymbolTable *owner = ASRUtils::symbol_parent_symtab(symbol);
            for (const auto &scopes : copied_scopes) {
                if (owner != scopes.first) continue;
                ASR::symbol_t *copy = scopes.second->get_symbol(
                    ASRUtils::symbol_name(symbol));
                return copy && copy->type == symbol->type ? copy : symbol;
            }
            return symbol;
        }

        void visit_Var(const ASR::Var_t &x) {
            const_cast<ASR::Var_t&>(x).m_v = remap(x.m_v);
        }

        void visit_FunctionCall(const ASR::FunctionCall_t &x) {
            ASR::BaseWalkVisitor<DeclarationSymbolRemapper>::visit_FunctionCall(x);
            auto &call = const_cast<ASR::FunctionCall_t&>(x);
            call.m_name = remap(call.m_name);
            call.m_original_name = remap(call.m_original_name);
        }

        void visit_StructInstanceMember(const ASR::StructInstanceMember_t &x) {
            ASR::BaseWalkVisitor<DeclarationSymbolRemapper>::visit_StructInstanceMember(x);
            const_cast<ASR::StructInstanceMember_t&>(x).m_m = remap(x.m_m);
        }

        void visit_FunctionPointerCast(const ASR::FunctionPointerCast_t &x) {
            ASR::BaseWalkVisitor<DeclarationSymbolRemapper>::visit_FunctionPointerCast(x);
            const_cast<ASR::FunctionPointerCast_t&>(x).m_to = remap(x.m_to);
        }

        void visit_ScopedVariableAttribute(const ASR::ScopedVariableAttribute_t &x) {
            const_cast<ASR::ScopedVariableAttribute_t&>(x).m_variable =
                remap(x.m_variable);
        }

        void visit_GenericProcedure(const ASR::GenericProcedure_t &x) {
            for (size_t i = 0; i < x.n_procs; i++) {
                x.m_procs[i] = remap(x.m_procs[i]);
            }
        }

        void visit_CustomOperator(const ASR::CustomOperator_t &x) {
            for (size_t i = 0; i < x.n_procs; i++) {
                x.m_procs[i] = remap(x.m_procs[i]);
            }
        }

        void visit_StructMethodDeclaration(const ASR::StructMethodDeclaration_t &x) {
            const_cast<ASR::StructMethodDeclaration_t&>(x).m_proc =
                remap(x.m_proc);
        }
    };

    // The second copying phase remaps only declarations from copied scopes.
    // Host-associated symbols and members of uncopied nominal types retain
    // their identities, even when a local declaration has the same name.
    void fixup_local_declarations(SymbolTable *new_scope,
            SymbolTable *orig_scope) {
        std::vector<std::pair<SymbolTable*, SymbolTable*>> copied_scopes;
        fixup_declarations_in_scope(new_scope, orig_scope, copied_scopes);
    }

    void fixup_declarations_in_scope(SymbolTable *new_scope,
            SymbolTable *orig_scope,
            std::vector<std::pair<SymbolTable*, SymbolTable*>> &copied_scopes);

    // Recursively re-duplicate AssociateBlock and Block bodies with
    // scope awareness. duplicate_AssociateBlock and duplicate_Block use
    // a non-scoped duplicator, so Var references in the body still
    // point to original symbols. This walks through all AssociateBlocks
    // and Blocks (including nested ones) and re-duplicates from the
    // original bodies using a scoped duplicator that resolves symbols
    // through the new scope chain.
    void fixup_nested_block_bodies(SymbolTable *new_scope,
            SymbolTable *orig_scope);

    ASR::symbol_t* duplicate_Function(ASR::Function_t* function,
        SymbolTable* destination_symtab);

    ASR::symbol_t* duplicate_Module(ASR::Module_t* module_t,
        SymbolTable* destination_symtab);

    // A Requirement and a Template are a scope plus the deferred argument names
    // and the requirements they pull in. The names and the require_instantiation
    // nodes hold identifiers only, no symbols, so they are carried over as they
    // are -- the same way duplicate_Module carries m_dependencies.
    ASR::symbol_t* duplicate_Requirement(ASR::Requirement_t* requirement_t,
        SymbolTable* destination_symtab);

    ASR::symbol_t* duplicate_Template(ASR::Template_t* template_t,
        SymbolTable* destination_symtab);

    ASR::symbol_t* duplicate_Block(ASR::Block_t* block_t,
        SymbolTable* destination_symtab);

    ASR::symbol_t* duplicate_Struct(ASR::Struct_t* struct_type_t,
        SymbolTable* destination_symtab);

    // An Enum and a Union are a scope of member variables plus their names;
    // the copy gets copies of the members, everything else is carried over.
    ASR::symbol_t* duplicate_Enum(ASR::Enum_t* enum_t,
        SymbolTable* destination_symtab);

    ASR::symbol_t* duplicate_Union(ASR::Union_t* union_t,
        SymbolTable* destination_symtab);
    ASR::symbol_t* duplicate_GenericProcedure(ASR::GenericProcedure_t* genericProcedure, SymbolTable* destination_symtab){
        Vec<ASR::symbol_t*> procs;
        procs.from_pointer_n_copy(al, genericProcedure->m_procs, genericProcedure->n_procs);
        return ASR::down_cast<ASR::symbol_t>(ASR::make_GenericProcedure_t(
            al, genericProcedure->base.base.loc, destination_symtab,
            genericProcedure->m_name, procs.p,
            procs.size(), genericProcedure->m_access));
    }

    ASR::symbol_t* duplicate_CustomOperator(ASR::CustomOperator_t* customOperator,
        SymbolTable* destination_symtab) {
        Vec<ASR::symbol_t*> procs;
        procs.from_pointer_n_copy(al, customOperator->m_procs, customOperator->n_procs);
        return ASR::down_cast<ASR::symbol_t>(ASR::make_CustomOperator_t(
            al, customOperator->base.base.loc, destination_symtab,
            customOperator->m_name, procs.p,
            procs.size(), customOperator->m_access));
    }

    ASR::symbol_t* duplicate_StructMethodDeclaration(
        ASR::StructMethodDeclaration_t* structMethod,
        SymbolTable* destination_symtab);

    ASR::symbol_t* duplicate_Namelist(ASR::Namelist_t* namelist,
        SymbolTable* destination_symtab);

    // The copy of a common block view is the view of the copies of its
    // variables, which are copied first where they are not yet, and which
    // the copy puts into the block.
    ASR::symbol_t* duplicate_CommonBlock(ASR::CommonBlock_t* common_block,
        SymbolTable* destination_symtab);

};

// This replacer is for checking if symbols in the input expression are accessible from current_scope.
// If they are accessible as external symbols then replace them by the corresponding ExternalSymbol.
// If atleast one symbol is not accessible then result is false.
class CheckSymbolReplacer: public ASR::BaseExprReplacer<CheckSymbolReplacer> {
    private:

    Allocator &al;
    bool result;
    SymbolTable* current_scope;
    SetChar& current_function_dependencies;

    public:
    CheckSymbolReplacer(Allocator &al_, SymbolTable* current_scope_, SetChar& current_function_dependencies_) :
        al(al_), result(true), current_scope(current_scope_), current_function_dependencies(current_function_dependencies_) {}

    ASR::symbol_t* handle_symbol(ASR::symbol_t* x);

    // A Var is not a call, so it adds no function dependency (only call
    // targets do, as in asr_verify), e.g. the struct in a Cast's m_dest.
    void replace_Var(ASR::Var_t *x) {
        x->m_v = handle_symbol(x->m_v);
    }

    void replace_FunctionCall(ASR::FunctionCall_t* x) {
        x->m_name = handle_symbol(x->m_name);
        ADD_ASR_DEPENDENCIES(current_scope, x->m_name, current_function_dependencies);
        if (x->m_original_name) {
            x->m_original_name = handle_symbol(x->m_original_name);
        }
    }

    void replace_StructInstanceMember(ASR::StructInstanceMember_t* x);

    bool check_and_update_symbols(ASR::expr_t* t) {
        if (t) {
            ASR::expr_t** current_copy = current_expr;
            current_expr = &t;
            replace_expr(t);
            current_expr = current_copy;
            return result;
        }
        return false;
    }
};

class ReplaceReturnWithGotoVisitor: public ASR::BaseStmtReplacer<ReplaceReturnWithGotoVisitor> {

    private:

    Allocator& al;

    uint64_t goto_label;

    public:

    ReplaceReturnWithGotoVisitor(Allocator& al_, uint64_t goto_label_) :
        al(al_), goto_label(goto_label_)
    {}

    void set_goto_label(uint64_t label) {
        goto_label = label;
    }

    void replace_Return(ASR::Return_t* x) {
        *current_stmt = ASRUtils::STMT(ASR::make_GoTo_t(al, x->base.base.loc, goto_label,
                            s2c(al, "__" + std::to_string(goto_label))));
        has_replacement_happened = true;
    }

};

static inline bool present(Vec<ASR::symbol_t*> &v, const ASR::symbol_t* name) {
    for (auto &a : v) {
        if (a == name) {
            return true;
        }
    }
    return false;
}

// Singleton LabelGenerator so that it generates
// unique labels for different statements, from
// wherever it is called (be it ASR passes, be it
// AST to ASR transition, etc).
class LabelGenerator {
    private:

        static LabelGenerator *label_generator;
        uint64_t unique_label;
        std::map<ASR::asr_t*, uint64_t> node2label;

        // Private constructor so that more than
        // one object cannot be created by calling the
        // constructor.
        LabelGenerator() {
            unique_label = 0;
        }

    public:

        static LabelGenerator *get_instance() {
            if (!label_generator) {
                label_generator = new LabelGenerator;
            }
            return label_generator;
        }

        int get_unique_label() {
            unique_label += 1;
            return checked_integer_cast<int>(unique_label);
        }

        void add_node_with_unique_label(ASR::asr_t* node, uint64_t label) {
            LCOMPILERS_ASSERT( node2label.find(node) == node2label.end() );
            node2label[node] = label;
        }

        bool verify(ASR::asr_t* node) {
            return node2label.find(node) != node2label.end();
        }
};

ASR::asr_t* make_Cast_t_value(Allocator &al, const Location &a_loc,
        ASR::expr_t* a_arg, ASR::cast_kindType a_kind, ASR::ttype_t* a_type);

// Compile-time evaluation of operations on scalar constants, shared by the
// frontends and by the passes that create new constant expressions, such as
// the instantiation of a template. Each returns nullptr when the operands are
// not constants of a kind it can evaluate.

// Evaluates `left op right` for IntegerConstant, RealConstant (of every kind)
// and ComplexConstant operands, giving a constant of `dest_type`. An integer
// division by zero sets `division_by_zero` and returns nullptr: the caller
// reports it.
ASR::expr_t* fold_binop_constants(Allocator &al, ASR::expr_t* left,
        ASR::expr_t* right, ASR::binopType op, const Location& loc,
        ASR::ttype_t* dest_type, bool &division_by_zero);

// Evaluates the comparison `left op right` of two IntegerConstant, two
// RealConstant or two LogicalConstant operands, giving a LogicalConstant of
// `logical_type`.
ASR::expr_t* fold_compare_constants(Allocator &al, ASR::expr_t* left,
        ASR::expr_t* right, ASR::cmpopType op, const Location& loc,
        ASR::ttype_t* logical_type);

// Evaluates the logical operation `left op right`; returns false for an
// operation it does not evaluate (`Xor`).
bool fold_logical_binop(ASR::logicalbinopType op, bool left, bool right,
        bool &result);

// True if `e` reads a named constant that has no compile-time value, such as
// a deferred constant of a template, or a named constant of a template
// initialized with an expression of one.
bool reads_valueless_parameter(ASR::expr_t* e);

// True if `e` reads the value of a variable that is not a named constant, so
// that it is not a constant expression even once every named constant has a
// value. Inquiries about a variable, e.g. `size(a)`, do not read its value.
bool reads_variable_value(ASR::expr_t* e);

// Casts the integer `a` or `b`, whichever has the smaller kind, to the kind of the other.
void cast_to_wider_kind(Allocator& al, ASR::expr_t*& a, ASR::expr_t*& b);

ASR::expr_t* compute_length_from_start_end(Allocator& al, ASR::expr_t* start, ASR::expr_t* end);

// Number of elements of the section `start:end:step`, that is
// `(end - start + step)/step`, which is 0 for an empty section. Writing it as
// `(end - start)/step + 1` instead gives 1 for a section like `2:1:2`, because
// integer division truncates towards zero. The result is folded when all three
// are known at compile time. A unit step is handled by
// `compute_length_from_start_end`, which simplifies more aggressively.
ASR::expr_t* compute_length_from_start_end_step(Allocator& al,
        ASR::expr_t* start, ASR::expr_t* end, ASR::expr_t* step);

bool is_pass_array_by_data_possible(ASR::Function_t* x, std::vector<size_t>& v);

template <typename SemanticAbort>
static inline ASR::expr_t* get_bound(ASR::expr_t* arr_expr, int dim,
                                     std::string bound, Allocator& al, diag::Diagnostics &diag, int index_kind = 4) {
    ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, arr_expr->base.loc, index_kind));
    // Only the bound takes the index kind; `dim` stays a default integer,
    // as in lbound(a, 1, kind=8).
    ASR::expr_t* dim_expr = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, arr_expr->base.loc,
        dim, ASRUtils::TYPE(ASR::make_Integer_t(al, arr_expr->base.loc, 4))));
    ASR::arrayboundType bound_type = ASR::arrayboundType::LBound;
    if( bound == "ubound" ) {
        bound_type = ASR::arrayboundType::UBound;
    }
    ASR::expr_t* bound_value = nullptr;
    ASR::dimension_t* arr_dims = nullptr;
    int arr_n_dims = checked_integer_cast<int>(ASRUtils::extract_dimensions_from_ttype(
        ASRUtils::expr_type(arr_expr), arr_dims));
    if( dim > arr_n_dims || dim < 1) {
        if ( ASR::is_a<ASR::Var_t>(*arr_expr )) {
            ASR::Var_t* non_array_var = ASR::down_cast<ASR::Var_t>(arr_expr);
            ASR::Variable_t* non_array_variable = ASR::down_cast<ASR::Variable_t>(
                symbol_get_past_external(non_array_var->m_v));
            std::string msg;
            if (arr_n_dims == 0) {
                msg = "Variable " + std::string(non_array_variable->m_name) +
                            " is not an array so it cannot be indexed.";
            } else {
                msg = "Variable " + std::string(non_array_variable->m_name) +
                            " does not have enough dimensions.";
            }
            diag.add(diag::Diagnostic(
                msg, diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {arr_expr->base.loc})}));
            throw SemanticAbort();
        } else if ( ASR::is_a<ASR::StructInstanceMember_t>(*arr_expr )) {
            ASR::StructInstanceMember_t* non_array_struct_inst_mem = ASR::down_cast<ASR::StructInstanceMember_t>(arr_expr);
            ASR::Variable_t* non_array_variable = ASR::down_cast<ASR::Variable_t>(
                symbol_get_past_external(non_array_struct_inst_mem->m_m));
            std::string msg;
            if (arr_n_dims == 0) {
                msg = "Type member " + std::string(non_array_variable->m_name) +
                            " is not an array so it cannot be indexed.";
            } else {
                msg = "Type member " + std::string(non_array_variable->m_name) +
                            " does not have enough dimensions.";
            }
            diag.add(diag::Diagnostic(
                msg, diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {arr_expr->base.loc})}));
            throw SemanticAbort();
        } else {
            diag.add(diag::Diagnostic(
                "Expression cannot be indexed",
                diag::Level::Error, diag::Stage::Semantic, {
                    diag::Label("", {arr_expr->base.loc})}));
            throw SemanticAbort();
        }
    }
    dim = dim - 1;
    if( arr_dims[dim].m_start && arr_dims[dim].m_length ) {
        ASR::expr_t* arr_start = ASRUtils::expr_value(arr_dims[dim].m_start);
        ASR::expr_t* arr_length = ASRUtils::expr_value(arr_dims[dim].m_length);
        if( bound_type == ASR::arrayboundType::LBound &&
            ASRUtils::is_value_constant(arr_start) ) {
            int64_t const_lbound = -1;
            if( !ASRUtils::extract_value(arr_start, const_lbound) ) {
                LCOMPILERS_ASSERT(false);
            }
            bound_value = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                            al, arr_expr->base.loc, const_lbound, int_type));
        } else if( bound_type == ASR::arrayboundType::UBound &&
            ASRUtils::is_value_constant(arr_start) &&
            ASRUtils::is_value_constant(arr_length) ) {
            int64_t const_lbound = -1;
            if( !ASRUtils::extract_value(arr_start, const_lbound) ) {
                LCOMPILERS_ASSERT(false);
            }
            int64_t const_length = -1;
            if( !ASRUtils::extract_value(arr_length, const_length) ) {
                LCOMPILERS_ASSERT(false);
            }
            bound_value = ASRUtils::EXPR(ASR::make_IntegerConstant_t(
                            al, arr_expr->base.loc,
                            const_lbound + const_length - 1, int_type));
        }
    }
    return ASRUtils::EXPR(ASR::make_ArrayBound_t(al, arr_expr->base.loc, arr_expr, dim_expr,
                int_type, bound_type, bound_value));
}

static inline ASR::expr_t* get_size(ASR::expr_t* arr_expr, int dim,
                                    Allocator& al) {
    ASR::ttype_t* int32_type = ASRUtils::TYPE(ASR::make_Integer_t(al, arr_expr->base.loc, 4));
    ASR::expr_t* dim_expr = ASRUtils::EXPR(ASR::make_IntegerConstant_t(al, arr_expr->base.loc, dim, int32_type));
    return ASRUtils::EXPR(ASRUtils::make_ArraySize_t_util(al, arr_expr->base.loc, arr_expr, dim_expr,
                                                int32_type, nullptr));
}

static inline ASR::expr_t* get_size(ASR::expr_t* arr_expr, Allocator& al,
        bool for_type=true, int kind=4) {
    ASR::ttype_t* int_type = ASRUtils::TYPE(ASR::make_Integer_t(al, arr_expr->base.loc, kind));
    return ASRUtils::EXPR(ASRUtils::make_ArraySize_t_util(al, arr_expr->base.loc, arr_expr, nullptr, int_type, nullptr, for_type));
}

ASR::ttype_t* get_union_type(Allocator &al, const Location &loc, ASR::symbol_t* union_sym);

static inline ASR::Enum_t* get_Enum_from_symbol(ASR::symbol_t* s) {
    ASR::Variable_t* s_var = ASR::down_cast<ASR::Variable_t>(s);
    if( ASR::is_a<ASR::EnumType_t>(*s_var->m_type) ) {
        ASR::EnumType_t* enum_ = ASR::down_cast<ASR::EnumType_t>(s_var->m_type);
        return ASR::down_cast<ASR::Enum_t>(enum_->m_enum_type);
    }
    ASR::symbol_t* enum_type_cand = ASR::down_cast<ASR::symbol_t>(s_var->m_parent_symtab->asr_owner);
    LCOMPILERS_ASSERT(ASR::is_a<ASR::Enum_t>(*enum_type_cand));
    return ASR::down_cast<ASR::Enum_t>(enum_type_cand);
}

static inline bool is_unlimited_polymorphic_type(ASR::Struct_t* st) {
    if (st->m_struct_signature == nullptr) return false;
    return ASR::down_cast<ASR::StructType_t>(
        st->m_struct_signature)->m_is_unlimited_polymorphic;
}

static inline bool is_unlimited_polymorphic_type(ASR::symbol_t* sym)
{
    sym = ASRUtils::symbol_get_past_external(sym);
    if (!ASR::is_a<ASR::Struct_t>(*sym)) return false;
    return is_unlimited_polymorphic_type(
        ASR::down_cast<ASR::Struct_t>(sym));
}

inline bool is_unlimited_polymorphic_type(ASR::ttype_t* const t){
    if(!ASR::is_a<ASR::StructType_t>(*extract_type(t))) return false;

    return ASR::down_cast<ASR::StructType_t>(extract_type(t))->m_is_unlimited_polymorphic;
}

static inline bool is_unlimited_polymorphic_type(ASR::expr_t* expr)
{
    return is_unlimited_polymorphic_type(ASRUtils::expr_type(expr));
}

// A `type(*)` dummy argument is represented by the internal `~assumed_type`
// struct. It is opaque: it carries no dynamic type, and it is associated with
// an actual argument exactly like a nonpolymorphic dummy of the actual's type
// (F2018 8.5.2). Only its address is meaningful, so c_loc of the dummy is the
// address of the actual argument (F2023 18.2.3.7).
static inline bool is_assumed_type_dummy(const ASR::Variable_t* v)
{
    if (v == nullptr || v->m_type_declaration == nullptr) {
        return false;
    }
    ASR::symbol_t* sym = symbol_get_past_external(v->m_type_declaration);
    return ASR::is_a<ASR::Struct_t>(*sym) &&
        std::string(symbol_name(sym)) == "~assumed_type";
}

// Whether `expr` designates a `type(*)` dummy argument, possibly behind an
// array physical cast (e.g. an assumed-shape or assumed-size `type(*)` dummy
// passed on to an assumed-rank dummy).
static inline bool is_assumed_type_dummy(ASR::expr_t* expr)
{
    expr = get_past_array_physical_cast(expr);
    if (!ASR::is_a<ASR::Var_t>(*expr)) {
        return false;
    }
    ASR::symbol_t* sym = symbol_get_past_external(
        ASR::down_cast<ASR::Var_t>(expr)->m_v);
    return ASR::is_a<ASR::Variable_t>(*sym) &&
        is_assumed_type_dummy(ASR::down_cast<ASR::Variable_t>(sym));
}
/// Check if type is a class + not unlimited-polymorphic one
inline bool non_unlimited_polymorphic_class(ASR::ttype_t* const t){
    return is_class_type(extract_type(t)) && !is_unlimited_polymorphic_type(t);
}

/// Whether the entity `expr` is polymorphic, i.e. declared with CLASS, either
/// CLASS(t) or CLASS(*). A TYPE(*) assumed-type entity shares the unlimited
/// polymorphic StructType representation but is not polymorphic (its
/// declaration symbol is `~assumed_type`), so it is not reported here.
/// C_LOC's X argument (F2023 18.2.3.7) and C_F_POINTER's FPTR argument
/// (F2023 18.2.3.3) are required to be nonpolymorphic.
static inline bool is_polymorphic_entity(ASR::expr_t* const expr) {
    ASR::ttype_t* type = extract_type(expr_type(expr));
    if (ASR::is_a<ASR::TypeParameter_t>(*type)) {
        return ASR::down_cast<ASR::TypeParameter_t>(type)->m_is_class;
    }
    if (!is_class_type(type)) {
        return false;
    }
    if (!is_unlimited_polymorphic_type(type)) {
        return true;
    }
    ASR::symbol_t* struct_sym =
        get_struct_sym_from_struct_expr(expr);
    if (struct_sym == nullptr) {
        return true;
    }
    struct_sym = symbol_get_past_external(struct_sym);
    return std::string(symbol_name(struct_sym)) != "~assumed_type";
}

void set_enum_value_type(ASR::enumtypeType &enum_value_type,
        SymbolTable *scope);

class CollectIdentifiersFromASRExpression: public ASR::BaseWalkVisitor<CollectIdentifiersFromASRExpression> {
private:

        Allocator& al;
        SetChar& identifiers;
        std::string current_name;

public:

// Constructors
        CollectIdentifiersFromASRExpression(Allocator& al_, SetChar& identifiers_, std::string current_name_ = "") :
        al(al_), identifiers(identifiers_), current_name(current_name_)
        {}

// Visitors
        void visit_Var(const ASR::Var_t& x) {
            if (ASRUtils::symbol_name(x.m_v) != this->current_name) {
                identifiers.push_back(al, ASRUtils::symbol_name(x.m_v));
            }
        }
        void visit_FunctionCall(const ASR::FunctionCall_t &x){
            identifiers.push_back(al, ASRUtils::symbol_name(x.m_name));
            ASR::BaseWalkVisitor<CollectIdentifiersFromASRExpression>::visit_FunctionCall(x);
        }
};

void collect_variable_dependencies(Allocator& al, SetChar& deps_vec,
    ASR::ttype_t* type=nullptr, ASR::expr_t* init_expr=nullptr,
    ASR::expr_t* value=nullptr, std::string current_name="");

int KMP_string_match(std::string &s_var, std::string &sub);

int KMP_string_match_count(std::string &s_var, std::string &sub);

static inline void visit_expr_list(Allocator &al, Vec<ASR::call_arg_t>& exprs,
        Vec<ASR::expr_t*>& exprs_vec) {
    LCOMPILERS_ASSERT(exprs_vec.reserve_called);
    for( size_t i = 0; i < exprs.n; i++ ) {
        exprs_vec.push_back(al, exprs[i].m_value);
    }
}

static inline void visit_expr_list(Allocator &al, Vec<ASR::expr_t *> exprs,
        Vec<ASR::call_arg_t>& exprs_vec) {
    LCOMPILERS_ASSERT(exprs_vec.reserve_called);
    for( size_t i = 0; i < exprs.n; i++ ) {
        ASR::call_arg_t arg;
        arg.loc = exprs[i]->base.loc;
        arg.m_value = exprs[i];
        exprs_vec.push_back(al, arg);
    }
}

class VerifyAbort {};

static inline void require_impl(bool cond, const std::string &error_code,
    const std::string &error_msg, const Location &loc,
    diag::Diagnostics &diagnostics) {
    if (!cond) {
        diagnostics.message_label(error_msg,
            {loc}, "failed here",
            diag::Level::Error, diag::Stage::ASRVerify, error_code);
        throw VerifyAbort();
    }
}

static inline void require_impl(bool cond, const std::string &error_msg,
    const Location &loc, diag::Diagnostics &diagnostics) {
    require_impl(cond, "", error_msg, loc, diagnostics);
}

ASR::dimension_t* duplicate_dimensions(Allocator& al, ASR::dimension_t* m_dims, size_t n_dims);

static inline bool is_allocatable(ASR::expr_t* expr) {
    return ASR::is_a<ASR::Allocatable_t>(*ASRUtils::expr_type(expr));
}

static inline bool is_allocatable(ASR::ttype_t* type) {
    return ASR::is_a<ASR::Allocatable_t>(*type);
}

static inline bool is_allocatable_or_pointer(ASR::ttype_t* type) {
    return is_allocatable(type) || is_pointer(type);
}

// Whether `to` is type compatible with `from` (F2018 7.3.2.3) and has the
// same kind type parameters, as MOVE_ALLOC requires (F2018 16.9.137). The
// requirement that `to` be polymorphic if `from` is is not checked here.
bool is_move_alloc_type_compatible(ASR::expr_t* from,
        ASR::expr_t* to);

// Whether an Assignment with move_allocation can transfer the allocation of
// `value` to `target`: both are allocatable descriptor arrays, or both are
// allocatable noncharacter scalars and `target` is type compatible with
// `value` (F2018 16.9.137), so that the object keeps its representation.
bool is_move_allocation_pair(ASR::expr_t* target,
        ASR::expr_t* value);

// Reports whether a value of the derived type `st` has a constant byte
// representation, i.e. whether every one of its components is stored inline
// in the type. An allocatable or a pointer component holds an array
// descriptor or a pointer to memory owned elsewhere, and a polymorphic
// component carries its dynamic type at run time, so a value of a type with
// such a component has no byte representation to store. The inherited parent
// and the type of every derived type component are checked as well.
// `visited` guards against a cyclic parent or component chain.
bool is_byte_representable_struct(ASR::Struct_t* st,
        std::set<ASR::Struct_t*>& visited);

inline bool is_byte_representable_struct(ASR::symbol_t* struct_sym) {
    ASR::symbol_t* sym = struct_sym ? symbol_get_past_external(struct_sym) : nullptr;
    if( !sym || !ASR::is_a<ASR::Struct_t>(*sym) ) {
        return false;
    }
    std::set<ASR::Struct_t*> visited;
    return is_byte_representable_struct(
        ASR::down_cast<ASR::Struct_t>(sym), visited);
}

static inline bool is_coarray(ASR::symbol_t* s) {
    s = symbol_get_past_external(s);
    if (ASR::is_a<ASR::Variable_t>(*s)) {
        ASR::Variable_t* v = ASR::down_cast<ASR::Variable_t>(s);
        return v->n_codims > 0;
    }
    return false;
}

static inline int64_t symbol_corank(ASR::symbol_t* s) {
    s = symbol_get_past_external(s);
    if (ASR::is_a<ASR::Variable_t>(*s)) {
        return ASR::down_cast<ASR::Variable_t>(s)->n_codims;
    }
    return 0;
}

int64_t expr_corank(const ASR::expr_t* expr);

void import_struct_t(Allocator& al,
    const Location& loc, ASR::ttype_t*& var_type,
    ASR::intentType intent, SymbolTable* current_scope, ASR::expr_t* var);

ASR::symbol_t* import_struct_sym_as_external(Allocator& al,
    ASR::expr_t* v_expr, SymbolTable* current_scope);

ASR::asr_t* make_ArrayPhysicalCast_t_util(Allocator &al, const Location &a_loc,
    ASR::expr_t* a_arg, ASR::array_physical_typeType a_old, ASR::array_physical_typeType a_new,
    ASR::ttype_t* a_type, ASR::expr_t* a_value);

// inline void flatten_ArrayConstant(Allocator& al, void* data, size_t n_args, Vec<ASR::expr_t*> &new_args) {
//     for (size_t i = 0; i < n_args; i++) {
//         if (ASR::is_a<ASR::ArrayConstant_t>(*a_args[i])) {
//             ASR::ArrayConstant_t* a_arg = ASR::down_cast<ASR::ArrayConstant_t>(a_args[i]);
//             flatten_ArrayConstant(al, a_arg->m_args, a_arg->n_args, new_args);
//         } else if (ASR::is_a<ASR::ArrayConstant_t>(*ASRUtils::expr_value(a_args[i]))) {
//             ASR::ArrayConstant_t* a_arg = ASR::down_cast<ASR::ArrayConstant_t>(ASRUtils::expr_value(a_args[i]));
//             flatten_ArrayConstant(al, a_arg->m_args, a_arg->n_args, new_args);
//         } else {
//             new_args.push_back(al, ASRUtils::expr_value(a_args[i]));
//         }
//     }
// }

// Assigns "x->m_data[i] = value", casting the internal data pointer correctly using the type of "value"
void set_ArrayConstant_value(ASR::ArrayConstant_t* x, ASR::expr_t* value, int64_t i);

template <typename T>
inline std::string to_string_with_precision(const T a_value, const int n) {
    std::ostringstream out;
    out.precision(n);
    out << std::scientific << a_value;
    return std::move(out).str();
}

std::string fetch_ArrayConstant_value(void *data, ASR::ttype_t* type, int64_t i);

inline std::string fetch_ArrayConstant_value(ASR::ArrayConstant_t* x, int64_t i) {
    ASR::ttype_t* type = ASRUtils::type_get_past_array(ASRUtils::type_get_past_allocatable(x->m_type));
    return fetch_ArrayConstant_value(x->m_data, type, i);
}

inline std::string fetch_ArrayConstant_value(ASR::ArrayConstant_t &x, int64_t i) {
    ASR::ttype_t* type = ASRUtils::type_get_past_array(ASRUtils::type_get_past_allocatable(x.m_type));
    return fetch_ArrayConstant_value(x.m_data, type, i);
}

inline std::string fetch_ArrayConstant_value(const ASR::ArrayConstant_t &x, int64_t i) {
    ASR::ttype_t* type = ASRUtils::type_get_past_array(ASRUtils::type_get_past_allocatable(x.m_type));
    return fetch_ArrayConstant_value(x.m_data, type, i);
}

// Whether an ArrayConstant can hold elements of `type`, i.e. whether
// `fetch_ArrayConstant_value_helper` supports it
inline bool is_array_constant_element_type(ASR::ttype_t* type) {
    int kind = ASRUtils::extract_kind_from_ttype_t(type);
    switch (type->type) {
        case ASR::ttypeType::Integer:
            return kind == 1 || kind == 2 || kind == 4 || kind == 8 || kind == 16;
        case ASR::ttypeType::UnsignedInteger:
            return kind == 1 || kind == 2 || kind == 4 || kind == 8;
        case ASR::ttypeType::Real:
            return kind == 4 || kind == 8 || kind == 10 || kind == 16;
        case ASR::ttypeType::Complex:
            return kind == 4 || kind == 8 || kind == 16;
        case ASR::ttypeType::Logical:
        case ASR::ttypeType::String:
        case ASR::ttypeType::StructType:
        case ASR::ttypeType::CPtr:
            return true;
        default:
            return false;
    }
}

ASR::expr_t* fetch_ArrayConstant_value_helper(Allocator &al, const Location& loc, void *data, ASR::ttype_t* type, int64_t i);

inline ASR::expr_t* fetch_ArrayConstant_value(Allocator &al, ASR::ArrayConstant_t* x, int64_t i) {
    ASR::ttype_t* type = ASRUtils::type_get_past_array(ASRUtils::type_get_past_allocatable(x->m_type));
    return fetch_ArrayConstant_value_helper(al, x->base.base.loc, x->m_data, type, i);
}

inline ASR::expr_t* fetch_ArrayConstant_value(Allocator &al, ASR::ArrayConstant_t &x, int64_t i) {
    ASR::ttype_t* type = ASRUtils::type_get_past_array(ASRUtils::type_get_past_allocatable(x.m_type));
    return fetch_ArrayConstant_value_helper(al, x.base.base.loc, x.m_data, type, i);
}

inline ASR::expr_t* fetch_ArrayConstant_value(Allocator &al, const ASR::ArrayConstant_t &x, int64_t i) {
    ASR::ttype_t* type = ASRUtils::type_get_past_array(ASRUtils::type_get_past_allocatable(x.m_type));
    return fetch_ArrayConstant_value_helper(al, x.base.base.loc, x.m_data, type, i);
}

// The compile-time value of the element `array(indices)`, or nullptr unless
// `array` has a constant value and every index is a constant subscript
// within its bounds.
ASR::expr_t* fold_ArrayItem_value(Allocator &al, ASR::expr_t* array,
        ASR::array_index_t* indices, size_t n_indices);

template<typename T>
T* set_data_int(T* data, ASR::expr_t** a_args, size_t n_args) {
    for (size_t i = 0; i < n_args; i++) {
        data[i] = checked_bit_pattern_cast<T>(
            lf_i128_to_i64(extract_int128_value(ASRUtils::expr_value(a_args[i]))));
    }
    return data;
}

template<typename T>
T* set_data_uint(T* data, ASR::expr_t** a_args, size_t n_args) {
    for (size_t i = 0; i < n_args; i++) {
        data[i] = checked_bit_pattern_cast<T>(
            ASR::down_cast<ASR::UnsignedIntegerConstant_t>(ASRUtils::expr_value(a_args[i]))->m_n);
    }
    return data;
}

template<typename T>
T* set_data_real(T* data, ASR::expr_t** a_args, size_t n_args) {
    for (size_t i = 0; i < n_args; i++) {
        data[i] = static_cast<T>(
            ASR::down_cast<ASR::RealConstant_t>(ASRUtils::expr_value(a_args[i]))->m_r);
    }
    return data;
}

inline lf_float128 load_float128(const uint8_t* bytes) {
    lf_float128 v;
    std::memcpy(v.bytes, bytes, 16);
    return v;
}

// The host `long double` value of a real(10) array constant element
inline long double load_long_double(const uint8_t* bytes) {
    long double v;
    std::memcpy(&v, bytes, sizeof(long double));
    return v;
}

inline std::string float128_to_string(const uint8_t* bytes) {
    char buf[64];
    _lfortran_f128_to_str(buf, load_float128(bytes));
    return buf;
}

// Stores the value of the real(10) or real(16) constant `c` (see
// ExtendedReal) in the array constant element at `element`. The padding bytes
// of a real(10) element are zeroed, so the data is deterministic.
template <typename T>
inline void set_extended_real_element(uint8_t* element, const ASR::RealConstant_t* c) {
    using R = ExtendedReal<T>;
    // A constant of another kind holds no pointer to the value's bytes
    LCOMPILERS_ASSERT(extract_kind_from_ttype_t(c->m_type) == R::kind);
    std::memset(element, 0, R::element_size);
    std::memcpy(element, R::bytes(c), R::value_size);
}

// The data of a real(10) or real(16) array constant: the payload of each
// element (see make_RealConstant_r10 and make_RealConstant_r16),
// ExtendedReal<T>::element_size bytes per element.
template <typename T>
inline void* set_data_extended_real(ASR::expr_t** a_args, size_t n_args) {
    constexpr size_t element_size = ExtendedReal<T>::element_size;
    uint8_t* data = new uint8_t[element_size*n_args];
    for (size_t i = 0; i < n_args; i++) {
        set_extended_real_element<T>(data + element_size*i,
            ASR::down_cast<ASR::RealConstant_t>(ASRUtils::expr_value(a_args[i])));
    }
    return data;
}

// The data of a complex(16) array constant: the binary128 real and imaginary
// parts of each element, 32 bytes per element.
inline void* set_data_complex16(uint8_t* data, ASR::expr_t** a_args, size_t n_args) {
    for (size_t i = 0; i < n_args; i++) {
        ASR::ComplexConstant_t* c = ASR::down_cast<ASR::ComplexConstant_t>(
            ASRUtils::expr_value(a_args[i]));
        std::memcpy(data + 32*i, complex_constant_re_r16(c).bytes, 16);
        std::memcpy(data + 32*i + 16, complex_constant_im_r16(c).bytes, 16);
    }
    return data;
}

template<typename T>
T* set_data_complex(T* data, ASR::expr_t** a_args, size_t n_args) {
    for (size_t i = 0; i < n_args; i++) {
        data[2*i] = static_cast<T>(
            ASRUtils::complex_constant_re(ASR::down_cast<ASR::ComplexConstant_t>(ASRUtils::expr_value(a_args[i]))));
        data[2*i + 1] = static_cast<T>(
            ASRUtils::complex_constant_im(ASR::down_cast<ASR::ComplexConstant_t>(ASRUtils::expr_value(a_args[i]))));
    }
    return data;
}

// The storage of `len` characters of kind `kind` with the value `s`, padded
// with blanks or truncated: one byte for each character of default kind, and
// the code point in `kind` bytes for another kind.
std::string string_constant_storage(const ASR::StringConstant_t* s,
    int64_t len, int kind);

// Pads `storage` with blanks, or truncates it, to `len` characters of kind
// `kind`.
void resize_character_storage(std::string &storage, int64_t len, int kind);

// The data of an ArrayConstant. The characters of a string are stored as by
// `string_constant_storage`.
void* set_ArrayConstant_data(ASR::expr_t** a_args, size_t n_args, ASR::ttype_t* a_type);

int64_t get_ArrayConstant_data_size(size_t n_args, ASR::ttype_t* a_type);

inline int64_t get_ArrayConstant_data_size(ASR::ttype_t* array_type) {
    int64_t array_size = ASRUtils::get_fixed_size_of_array(array_type);
    LCOMPILERS_ASSERT(array_size >= 0);
    return get_ArrayConstant_data_size(
        array_size, ASRUtils::type_get_past_array(array_type));
}

inline ASR::asr_t* make_ArrayConstant_t_util(Allocator &al,
        const Location &loc, void *data, ASR::ttype_t* array_type,
        ASR::arraystorageType storage_format) {
    int64_t n_data = get_ArrayConstant_data_size(array_type);
    LCOMPILERS_ASSERT(n_data == 0 || data != nullptr);
    return ASR::make_ArrayConstant_t(
        al, loc, n_data, data, array_type, storage_format);
}

// Converts a string constant to the character kind `kind`; its length does not
// change. Returns nullptr if the constant cannot be converted.
ASR::expr_t* convert_string_constant_kind(Allocator& al, const Location& loc,
    ASR::StringConstant_t* s, int kind);

// pad (with ' ') or trim character string 'value'
ASR::expr_t* adjust_character_length(ASR::expr_t* value, int64_t lhs_len, int64_t rhs_len, const Location& loc, Allocator& al);

ASR::expr_t* adjust_array_character_length(ASR::expr_t* value, int64_t lhs_len, int64_t rhs_len, Allocator& al);

// Returns the character constant `value` (a scalar or an array) with its
// length set to `len`, blank padded or truncated, as for
// `character(len=3) :: c = "hi"`. Returns nullptr if the length is
// already `len` or is not constant.
ASR::expr_t* conform_character_constant_length(ASR::expr_t* value,
        int64_t len, const Location& loc, Allocator& al);

void flatten_ArrayConstant_data(Allocator &al, Vec<ASR::expr_t*> &data, ASR::expr_t** a_args, size_t n_args, ASR::ttype_t* a_type, int &curr_idx, ASR::ArrayConstant_t* x = nullptr);

ASR::asr_t* make_ArrayConstructor_t_util(Allocator &al, const Location &a_loc,
    ASR::expr_t** a_args, size_t n_args, ASR::ttype_t* a_type, ASR::arraystorageType a_storage_format,
    ASR::expr_t* a_struct_var=nullptr);

// Returns the array constant of the fixed size type `array_type` whose every
// element is the scalar constant `value`, as for `real :: x(3) = 5.0`, or
// nullptr if `array_type` does not have a fixed size or the elements do not
// fold.
ASR::expr_t* broadcast_scalar_constant_to_array(Allocator& al,
        const Location& loc, ASR::expr_t* value, ASR::ttype_t* array_type);

void make_ArrayBroadcast_t_util(Allocator& al, const Location& loc,
    ASR::expr_t*& expr1, ASR::expr_t*& expr2);

// Wraps argument in stringformat if it's not a single argument of type Character.
ASR::asr_t* make_print_t_util(Allocator& al, const Location& loc,
    ASR::expr_t** a_args, size_t n_args);

// Whether passing the intent(in) dummy `actual` to `formal` is forbidden
// because `formal` has a modifying intent. The intent of a pointer dummy
// restricts only its association, not its target (Fortran 2023 8.5.10), so
// a pointer intent(in) dummy may be passed to a non-pointer dummy of any
// intent: that dummy becomes argument associated with the target.
inline bool is_intent_in_passed_to_modifying_dummy(ASR::Variable_t* actual,
        ASR::Variable_t* formal) {
    if (actual->m_intent != ASR::intentType::In) {
        return false;
    }
    if (formal->m_intent != ASR::intentType::Out &&
            formal->m_intent != ASR::intentType::InOut) {
        return false;
    }
    return !ASRUtils::is_pointer(actual->m_type) ||
        ASRUtils::is_pointer(formal->m_type);
}

template <typename SemanticAbort>
inline void check_simple_intent_mismatch(diag::Diagnostics &diag, ASR::Function_t* f, const Vec<ASR::call_arg_t>& args) {
    for (size_t i = 0; i < args.size(); i++) {
        ASR::expr_t* passed_arg_expr = args[i].m_value;

        // An argument with no value is a dummy argument that is not present.
        // `.nil.`, the consequent of a conditional argument that leaves it
        // absent, is the only way to write one (15.5.2.3), and C1540 allows
        // it only when the dummy argument is optional.
        if (!passed_arg_expr && i < f->n_args
                && ASR::is_a<ASR::Var_t>(*f->m_args[i])) {
            ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(f->m_args[i])->m_v;
            if (ASR::is_a<ASR::Variable_t>(*sym)
                    && ASR::down_cast<ASR::Variable_t>(sym)->m_presence
                        != ASR::presenceType::Optional) {
                diag.add(diag::Diagnostic(
                    "`.nil.` is not allowed for the dummy argument `"
                    + std::string(ASRUtils::symbol_name(sym))
                    + "`, which is not optional",
                    diag::Level::Error, diag::Stage::Semantic, {
                        diag::Label("a consequent may be `.nil.` only when "
                            "the dummy argument is optional "
                            "(Fortran 2023 C1540)", {args[i].loc})}));
                throw SemanticAbort();
            }
        }

        if (passed_arg_expr && i < f->n_args) {
            if (ASR::is_a<ASR::Var_t>(*f->m_args[i])) {
                ASR::symbol_t* sym = ASR::down_cast<ASR::Var_t>(f->m_args[i])->m_v;
                if (ASR::is_a<ASR::Variable_t>(*sym)) {
                    ASR::Variable_t* callee_param = ASR::down_cast<ASR::Variable_t>(sym);
                    if (!ASR::is_a<ASR::FunctionType_t>(*callee_param->m_type)) {
                        if ((callee_param->m_intent == ASR::intentType::Out ||
                             callee_param->m_intent == ASR::intentType::InOut)) {
                            if (!ASRUtils::is_modifiable_actual_argument_expr(passed_arg_expr)) {
                                diag.add(diag::Diagnostic(
                                    "Non-variable expression in variable definition context "
                                    "(actual argument to INTENT = OUT/INOUT)",
                                    diag::Level::Error, diag::Stage::Semantic, {
                                        diag::Label("", {passed_arg_expr->base.loc})
                                    }));
                                throw SemanticAbort();
                            }
                        }
                    }
                }
            }
        }

        if (passed_arg_expr && ASR::is_a<ASR::Var_t>(*passed_arg_expr)) {
            ASR::symbol_t* passed_sym = ASR::down_cast<ASR::Var_t>(passed_arg_expr)->m_v;
            if (ASR::is_a<ASR::Variable_t>(*passed_sym)) {
                ASR::Variable_t* passed_var = ASR::down_cast<ASR::Variable_t>(passed_sym);
                if (passed_var->m_intent == ASR::intentType::In) {
                    if (i < f->n_args) {
                        ASR::Variable_t* callee_param = ASRUtils::EXPR2VAR(f->m_args[i]);
                        if (is_intent_in_passed_to_modifying_dummy(passed_var,
                                callee_param)) {
                            diag.add(diag::Diagnostic(
                                "Argument `" + std::string(passed_var->m_name) +
                                "` with intent(in) passed to a dummy argument with modifying intent",
                                diag::Level::Error, diag::Stage::Semantic, {
                                    diag::Label("", {passed_arg_expr->base.loc})
                                }));
                            throw SemanticAbort();
                        }
                    }
                }
            }
        }
    }
}

inline bool is_stringToArray_cast_needed(ASR::ttype_t* const argument_ty, ASR::ttype_t* const parameter_ty){
    ASR::ttype_t* const argument_ty_past  = ASRUtils::type_get_past_allocatable_pointer(argument_ty);
    ASR::ttype_t* const parameter_ty_past = ASRUtils::type_get_past_allocatable_pointer(parameter_ty);
    return ASRUtils::is_array_of_strings(parameter_ty_past)
        && argument_ty_past->type  == ASR::String;
}

ASR::Cast_t* cast_string_to_array(Allocator &al, ASR::expr_t* const string_expr, ASR::ttype_t* const array_type);

// The declared length of an array dummy of default character kind that is passed
// as a pointer to its data. The actual argument is associated with such a dummy
// by the sequence of its characters, so its elements can have another length
// (F2023 15.5.2.12). A null pointer if the length is assumed, or if the
// arguments are not such character arrays.
ASR::expr_t* get_sequence_dummy_string_length(ASR::ttype_t* arg_type,
    ASR::ttype_t* dummy_type, ASR::array_physical_typeType cast_physical_type);

void Call_t_body(Allocator& al, ASR::symbol_t* a_name,
    ASR::call_arg_t* a_args, size_t n_args, ASR::expr_t* a_dt, ASR::stmt_t** cast_stmt,
    bool implicit_argument_casting, SymbolTable* current_scope = nullptr, std::optional<std::reference_wrapper<SetChar>> current_function_dependencies = std::nullopt);

// Matches the arguments of the call `x` with the dummy arguments of its
// procedure again, without cast statements or implicit casting, after a pass
// replaced some of them with expressions of another physical type.
template <typename T>
static inline void rematch_call_args(Allocator &al, T &x) {
    Call_t_body(al, x.m_name, x.m_args, x.n_args, x.m_dt, nullptr, false);
}

// Insert self (a_dt) into args at the PASS position for method calls.
// Callers must invoke this BEFORE make_*Call_t_util so that m_args
// is in 1:1 correspondence with func_type->m_arg_types.
// For procedure pointer Variables whose a_dt is a StructInstanceMember,
// the base object (m_v) is used as self, not the member expression.
// No-op when a_dt is null or the callee has NOPASS.
void insert_self_arg(
    Allocator& al, ASR::symbol_t* a_name,
    ASR::call_arg_t*& a_args, size_t& n_args,
    ASR::expr_t* a_dt);

ASR::asr_t* make_FunctionCall_t_util(
    Allocator &al, const Location &a_loc, ASR::symbol_t* a_name,
    ASR::symbol_t* a_original_name, ASR::call_arg_t* a_args, size_t n_args,
    ASR::ttype_t* a_type, ASR::expr_t* a_value, ASR::expr_t* a_dt, SymbolTable* current_scope = nullptr, std::optional<std::reference_wrapper<SetChar>> current_function_dependencies = std::nullopt,
    bool implicit_argument_casting = false);

ASR::asr_t* make_SubroutineCall_t_util(
    Allocator &al, const Location &a_loc, ASR::symbol_t* a_name,
    ASR::symbol_t* a_original_name, ASR::call_arg_t* a_args, size_t n_args,
    ASR::expr_t* a_dt, ASR::stmt_t** cast_stmt, bool implicit_argument_casting, SymbolTable* current_scope = nullptr, std::optional<std::reference_wrapper<SetChar>> current_function_dependencies = std::nullopt, bool a_strict_bounds_checking = false);

/*
    Checks if the function `f` is elemental and any of argument in
    `args` is an array type, if yes, it returns the first array
    argument, otherwise returns nullptr. An argument of an optional
    dummy is returned only if there is no other array: it can be absent,
    and has no shape then (F2018 15.5.2.12).
*/
ASR::expr_t* find_first_array_arg_if_elemental(
    const ASR::Function_t* f,
    const Vec<ASR::call_arg_t>& args
);

// The array argument that the elemental reference `call` has the shape of, or
// nullptr if there is none
ASR::expr_t* elemental_call_shape_arg(const ASR::FunctionCall_t& call);

// The type of a defined binary operation by the elemental function `f` with an
// array operand: `type`, that of the function result, with the shape of the
// first array operand. nullptr if `f` is not elemental or both operands are
// scalars. The passed object of a type-bound operator is not in the argument
// list of the call, so the shape has to come from the operands.
ASR::ttype_t* elemental_operation_type(Allocator& al, const ASR::Function_t* f,
    ASR::ttype_t* type, ASR::expr_t* left, ASR::expr_t* right);

static inline void promote_ints_to_kind_8(ASR::expr_t** m_args, size_t n_args,
    Allocator& al, const Location& loc) {
    for (size_t i = 0; i < n_args; i++) {
        if (ASRUtils::is_integer(*ASRUtils::expr_type(m_args[i]))) {
            ASR::ttype_t* arg_type = ASRUtils::expr_type(m_args[i]);
            ASR::ttype_t* dest_type = ASRUtils::type_with_kind(al, arg_type, 8);
            m_args[i] = CastingUtil::perform_casting(m_args[i], dest_type, al, loc);
        }
    }
}

ASR::asr_t* make_StringFormat_t_util(Allocator &al, const Location &a_loc,
        ASR::expr_t* a_fmt, ASR::expr_t** a_args, size_t n_args, ASR::string_format_kindType a_kind,
        ASR::dtio_binding_t* a_dtio_bindings, size_t n_dtio_bindings, ASR::expr_t* a_dtio_unit,
        ASR::ttype_t* a_type, ASR::expr_t* a_value);

ASR::expr_t* cast_to_descriptor(Allocator& al, ASR::expr_t* arg);

ASR::asr_t* make_IntrinsicElementalFunction_t_util(
    Allocator &al, const Location &a_loc, int64_t a_intrinsic_id,
    ASR::expr_t** a_args, size_t n_args, int64_t a_overload_id,
    ASR::ttype_t* a_type, ASR::expr_t* a_value);

ASR::asr_t* make_IntrinsicArrayFunction_t_util(
    Allocator &al, const Location &a_loc, int64_t arr_intrinsic_id,
    ASR::expr_t** a_args, size_t n_args, int64_t a_overload_id,
    ASR::ttype_t* a_type, ASR::expr_t* a_value);

// this_image(coarray [, team]): the cosubscripts of the invoking image
ASR::asr_t* make_ThisImageCoarray_t_util(
    Allocator &al, const Location &a_loc, ASR::expr_t** a_args,
    size_t n_args, ASR::ttype_t* a_type);

// Whether `x`, an array variable whose rightmost part-name is `v`, can be
// discontiguous by itself: a pointer, an assumed-shape or an assumed-rank
// array without the CONTIGUOUS attribute.
static inline bool is_possibly_discontiguous_part(ASR::Variable_t* v) {
    if (v->m_contiguous_attr) {
        return false;
    }
    ASR::ttype_t* type = v->m_type;
    if (is_pointer(type) || is_assumed_rank_array(type)) {
        return true;
    }
    return is_arg_dummy(v->m_intent) && !is_allocatable(type) && is_array(type) &&
        extract_physical_type(type) == ASR::array_physical_typeType::DescriptorArray;
}

// The variable of the rightmost part-name of the designator `x`, or nullptr.
// An ArrayPhysicalCast of the designator, such as the selector of SELECT
// RANK, refers to the same variable.
ASR::Variable_t* rightmost_part_variable(ASR::expr_t* x);

// Whether `x` is a whole array variable or array component that is
// contiguous by its declaration: one with the CONTIGUOUS attribute, or one
// that is not a pointer, assumed-shape or assumed-rank.
static inline bool is_contiguous_array_designator(ASR::expr_t* x) {
    ASR::Variable_t* v = rightmost_part_variable(x);
    return v != nullptr && is_array(v->m_type) && !is_possibly_discontiguous_part(v);
}

// Whether the array variable `x` is simply contiguous (F2018 9.5.4): an
// array designator that is contiguous by its form, or a reference to a
// function that returns a pointer with the CONTIGUOUS attribute.
//
// This inspects the subscripts of a section as the frontend builds them. On
// ASR that passes have rewritten, a true result still holds, but a false one
// may be needlessly conservative: a `:` that a pass spells other than below
// counts as a partial triplet, which can only make the section not simply
// contiguous, and a pointer that a pass puts in place of a variable is not
// simply contiguous, even when the variable is. A true result relies on a
// scalar subscript having only an upper bound and a triplet having a stride,
// as both the frontend and the passes build them.
//
// A subscript `:` is represented by the LBOUND and UBOUND of the array, an
// absent stride by 1. As an extension to 9.5.4, a triplet whose bounds are
// the constant declared bounds of an explicit-shape array, such as
// `b(1:4, 2:3)` for `b(4, 5)`, counts as `:`, and an explicit stride 1 as
// none. Such a section is contiguous as well.
bool is_simply_contiguous(ASR::expr_t* x);

ASR::asr_t* make_Associate_t_util(
    Allocator &al, const Location &a_loc,
    ASR::expr_t* a_target, ASR::expr_t* a_value,
    ASR::pointer_bounds_formType a_form=ASR::pointer_bounds_formType::NoPointerBounds);

static inline ASR::expr_t* extract_array_variable(ASR::expr_t* x) {
    LCOMPILERS_ASSERT(ASRUtils::is_array(ASRUtils::expr_type(x)));
    if( x->type == ASR::exprType::ArrayItem ) {
        return ASR::down_cast<ASR::ArrayItem_t>(x)->m_v;
    } else if( x->type == ASR::exprType::ArraySection ) {
        return ASR::down_cast<ASR::ArraySection_t>(x)->m_v;
    }

    return x;
}

void extract_array_indices(ASR::expr_t* x, Allocator &al,
    Vec<ASR::array_index_t>& m_args, int& n_args);

void extract_indices(ASR::expr_t* x,
    ASR::array_index_t*& m_args, size_t& n_args);

bool is_array_indexed_with_array_indices(ASR::array_index_t* m_args, size_t n_args);

template <typename T>
static inline bool is_array_indexed_with_array_indices(T* x) {
    return is_array_indexed_with_array_indices(x->m_args, x->n_args);
}

// Whether `x` is a section or an element selection with a vector subscript,
// as in `w(idx)` or `w(idx, 1:2)`.
static inline bool is_vector_subscripted_selection(ASR::expr_t* x) {
    return (ASR::is_a<ASR::ArraySection_t>(*x) &&
            is_array_indexed_with_array_indices(
                ASR::down_cast<ASR::ArraySection_t>(x))) ||
        (ASR::is_a<ASR::ArrayItem_t>(*x) &&
            is_array_indexed_with_array_indices(
                ASR::down_cast<ASR::ArrayItem_t>(x)));
}

// The part of nonzero rank of a chain of components, as in `w%nest` with `w`
// an array, or `s%w` with `s` a scalar and `w` an array component: walk down
// the chain for as long as the parent of a component is itself an array. What
// is left is the array whose elements the chain takes its components from.
static inline ASR::expr_t* get_struct_member_chain_array_part(ASR::expr_t* expr) {
    while( ASR::is_a<ASR::StructInstanceMember_t>(*expr) ) {
        ASR::expr_t* parent = ASR::down_cast<ASR::StructInstanceMember_t>(expr)->m_v;
        if( !ASRUtils::is_array(ASRUtils::expr_type(parent)) ) {
            break;
        }
        expr = parent;
    }
    return expr;
}

// Selecting an element of an array component of an array, as in `w%u(2)` or
// `w%nest%v(2)` with `w` an array, reads one element of the component out of
// every element of the base. The subscripts consume the rank of the
// component, not the rank of the base, so the reference denotes an array
// shaped like the base although every subscript is scalar. Returns the base
// whose shape the reference carries, or nullptr when it carries none.
//
// What such a reference denotes is a view of the base strided by the size of
// an element of the base, and no `array_physical_type` says that. It is never
// handed to a backend as it is: the passes index the base element by element
// and select the component out of each element. The base has to be reached
// through components that hold their value inline, and has to bottom out in
// an array variable (of any kind: fixed size, `allocatable`, `pointer`,
// assumed-shape), in an array component of a scalar, as in `s%w%u(1)`, or in
// a section of either, as in `w(2:4)%u(1)`. The array passes bind such a
// section to a pointer, or copy it, before they index it. With a vector
// subscript, as in `w(idx)%u(1)`, they copy it or index it as `w(idx(i))`.
ASR::expr_t* struct_base_lending_shape(ASR::ArrayItem_t* x);

// The address of the array with a vector subscript below the components of
// `w(idx)%u`, `w(idx)%u(2)` or `w(idx, 1:2)%u`, which gives the reference its
// shape, or nullptr when there is none. The array passes index it element by
// element, as `w(idx(i))`, and select the components out of each element.
ASR::expr_t** vector_subscripted_struct_base(ASR::expr_t** expr_address);

// The array with a vector subscript below the components of `x`, as found by
// the function above, or nullptr.
static inline ASR::expr_t* get_vector_subscripted_struct_base(ASR::expr_t* x) {
    ASR::expr_t** base = vector_subscripted_struct_base(&x);
    return base != nullptr ? *base : nullptr;
}

ASR::ttype_t* create_array_type_with_empty_dims(Allocator& al,
    size_t value_n_dims, ASR::ttype_t* value_type);


ASR::asr_t* make_ArrayItem_t_util(Allocator &al, const Location &a_loc,
    ASR::expr_t* a_v, ASR::array_index_t* a_args, size_t n_args, ASR::ttype_t* a_type,
    ASR::arraystorageType a_storage_format, ASR::expr_t* a_value,
    bool a_in_bounds = false);

ASR::ttype_t* make_Pointer_t_util(Allocator& al, const Location& loc, ASR::ttype_t* type);

int64_t compute_trailing_zeros(int64_t number, int64_t kind);
int64_t compute_leading_zeros(int64_t number, int64_t kind);
void append_error(diag::Diagnostics& diag, const std::string& msg,
                const Location& loc);

static inline bool is_simd_array(ASR::ttype_t* t) {
    return (ASR::is_a<ASR::Array_t>(*t) &&
        ASR::down_cast<ASR::Array_t>(t)->m_physical_type
            == ASR::array_physical_typeType::SIMDArray);
}

static inline bool is_simd_array(ASR::expr_t *v) {
    return is_simd_array(expr_type(v));
}

bool is_argument_of_type_CPtr(ASR::expr_t *var);

// Converts integer or real arguments of different kinds to a common kind
// (used for MIN and MAX, where mixed kinds are a non-standard extension, and
// for FINDLOC, whose VALUE may have a different kind than ARRAY). By default
// that is the largest kind among the arguments; with `use_first_array_kind`
// it is the kind of the first array argument. Array arguments are converted
// element-wise, keeping their shape.
void promote_arguments_kinds(Allocator &al, const Location &loc,
        Vec<ASR::expr_t*> &args, diag::Diagnostics &diag,
        bool use_first_array_kind=false);

class RemoveArrayProcessingNodeReplacer: public ASR::BaseExprReplacer<RemoveArrayProcessingNodeReplacer> {

    public:

    Allocator& al;
    bool preserve_struct_array_broadcast;
    bool preserve_static_array_broadcast;

    RemoveArrayProcessingNodeReplacer(Allocator& al_): al(al_) {
        preserve_struct_array_broadcast = false;
        preserve_static_array_broadcast = false;
    }

    void replace_ArrayBroadcast(ASR::ArrayBroadcast_t* x);

    void replace_ArrayPhysicalCast(ASR::ArrayPhysicalCast_t* x) {
        if( x->m_new == ASR::array_physical_typeType::SIMDArray ) {
            return ;
        }
        ASR::BaseExprReplacer<RemoveArrayProcessingNodeReplacer>::replace_ArrayPhysicalCast(x);
        if( !ASRUtils::is_array(ASRUtils::expr_type(x->m_arg)) ) {
            *current_expr = x->m_arg;
        }
    }

};

class RemoveArrayProcessingNodeVisitor: public ASR::CallReplacerOnExpressionsVisitor<RemoveArrayProcessingNodeVisitor> {

    private:

    RemoveArrayProcessingNodeReplacer replacer;

    public:

    void call_replacer() {
        replacer.current_expr = current_expr;
        replacer.replace_expr(*current_expr);
    }

    RemoveArrayProcessingNodeVisitor(Allocator& al_): replacer(al_) {}

    void visit_Variable(const ASR::Variable_t& x);

    void visit_ArrayPhysicalCast(const ASR::ArrayPhysicalCast_t& x) {
        if( x.m_new == ASR::array_physical_typeType::SIMDArray ) {
            return ;
        }

        ASR::CallReplacerOnExpressionsVisitor<RemoveArrayProcessingNodeVisitor>::visit_ArrayPhysicalCast(x);
    }
};

static inline int64_t get_fixed_string_len(const ASR::ttype_t* type_t) {
    if (ASR::is_a<ASR::String_t>(*type_t)) {
        ASR::expr_t* len_expr = ASR::down_cast<ASR::String_t>(type_t)->m_len;
        int64_t len = -1;
        if (len_expr && extract_int64_from_constant(len_expr, len)) {
            return len;
        }
    }
    return -1;
}

// Returns the type of `e`, or nullptr if the expression is malformed in a way
// that makes its type unobtainable (a Var referencing a symbol that carries no
// type, such as a Program). Such expressions have their own dedicated checks,
// so type comparisons must simply be skipped for them instead of asking for a
// type that does not exist.
ASR::ttype_t* typed_expr_type(const ASR::expr_t *e);

// Procedure types are compared by their own dedicated checks, and they have no
// type code, so they cannot take part in the generic type comparisons.
bool is_procedure_type(ASR::ttype_t *t);

// A StructType spells out its member types inline, so two StructType nodes for
// the same derived type can differ structurally, for example when a pass
// rewrites the signature of a procedure pointer component in one of them.
// Derived type identity is established from the struct symbol, which a bare
// signature type does not carry, so such types are left to the dedicated
// struct checks.
bool is_struct_like_type(ASR::ttype_t *t);

// The one way in which two procedures that must present the same interface
// fail to do so. `code` names the check that failed, so a caller can label the
// diagnostic it raises; both fields are empty when the interfaces conform.
struct InterfaceMismatch {
    bool mismatch = false;
    std::string code;
    std::string message;
};

// Compares two procedures that must present the same interface. `skip` is the
// position of the one dummy argument they may declare differently (the
// passed-object dummy argument), or `impl->n_args` when there is none. `what`
// names the procedure at the start of the message. Type equality uses the
// argument expressions to resolve the struct symbols they refer to, which
// requires dereferencing ExternalSymbol; pass `use_expr_context = false`
// before externals are resolved to fall back to a structural comparison.
InterfaceMismatch interface_mismatch(const std::string &what,
    ASR::Function_t *impl, ASR::Function_t *decl, size_t skip,
    bool use_expr_context);

// The position of the passed-object dummy argument of a binding, or `n_args`
// when the binding has none.
size_t passed_object_index(const ASR::StructMethodDeclaration_t &x,
    ASR::Function_t *proc);

// Whether the binding `binding` of an ancestor type is accessible in the
// scoping unit that declares the derived type `extension`. A private binding
// is accessible only in its module and that module's submodules.
bool is_binding_accessible_in_extension(
    const ASR::StructMethodDeclaration_t &binding,
    const ASR::symbol_t *extension);

// Whether a binding of the same name declared in the derived type `extension`
// overrides `binding`, the nearest binding of that name of its ancestors:
// `binding` is accessible there (Fortran 2023 7.5.7.3), or it is deferred. A
// private deferred binding that is not accessible is still overridden, as
// GFortran does, because an abstract type with one could otherwise never be
// completed outside its module.
bool is_binding_overridable_in_extension(
    const ASR::StructMethodDeclaration_t &binding,
    const ASR::symbol_t *extension);

// The binding of the same name that `x` overrides, searched up the parent
// chain of the derived type `x` belongs to, or nullptr. Fortran 2023 7.5.7.3:
// only an accessible binding is overridden; a binding with the name of an
// inaccessible private one is a new binding, unless that one is deferred and
// the nearest of its name (see `is_binding_overridable_in_extension`).
ASR::StructMethodDeclaration_t* overridden_binding(
    const ASR::StructMethodDeclaration_t &x);

// Whether the binding `x` is `target` or overrides it, directly or through
// intermediate overrides.
bool binding_overrides(const ASR::StructMethodDeclaration_t *x,
    const ASR::StructMethodDeclaration_t *target);

// The binding that a call through `specific`, a specific procedure of a
// type-bound generic or operator, reaches for an object of declared type
// `type`: the binding named like `specific` in `type` or its nearest ancestor
// that is or overrides `specific`, else `specific` itself. `specific` may be an
// ExternalSymbol to an ancestor's binding (an inherited private specific that
// is not accessible where the extension is declared), and a binding of the
// same name that does not override it is a different binding. With `type`
// nullptr, the binding `specific` denotes. nullptr if `specific` is not a
// binding.
ASR::StructMethodDeclaration_t* type_bound_specific_binding(
    ASR::symbol_t *specific, ASR::Struct_t *type);

// If `x` calls a type-bound procedure and its receiver `m_dt` has a declared
// Struct type that overrides that binding, returns the overriding binding;
// otherwise returns nullptr.
ASR::symbol_t* resolve_overridden_struct_method(ASR::FunctionCall_t *x);

// Fortran 2018 7.5.7.3: an overriding type-bound procedure and the one it
// overrides must have the same interface apart from the passed-object dummy
// argument. Nothing downstream re-derives this, so a mismatch means a dispatch
// through the parent type calls a procedure whose signature does not match the
// call site the parent's interface promised. Returns no mismatch when `x`
// overrides nothing.
InterfaceMismatch binding_override_mismatch(
    const ASR::StructMethodDeclaration_t &x, ASR::Function_t *proc,
    const std::string &what, bool use_expr_context);

std::set<ASR::Function_t*> get_called_functions(ASR::stmt_t **body,
        size_t n_body, bool procedure_values = false);

// Whether calling the function `fn` has no effect but its result: it is
// pure, or it reads its arguments only (all of them `intent(in)`), defines
// nothing but its own locals and result, and calls only such functions --
// as the routines shared lowering gives an intrinsic, such as `maxval`,
// are written. Such a call can be evaluated anywhere its arguments can,
// any number of times.
bool is_side_effect_free_function(ASR::Function_t &fn,
        std::set<ASR::Function_t*> &visiting);

inline bool is_side_effect_free_function(ASR::Function_t &fn) {
    std::set<ASR::Function_t*> visiting;
    return is_side_effect_free_function(fn, visiting);
}

// Whether a member of `s`, of one of its parents, or of one of its derived
// type members, cannot be described by static data and so has to be set up by
// executable code: an array member needs a descriptor of its own or its
// dimensions filled in, a string member its data, and a class member its type
// pointer. A scalar of an intrinsic type, and a pointer or allocatable scalar,
// are fully described by a constant.
//
// It decides two things that have to agree: whether the `global_init` pass
// turns a declaration initializer of such an array into a statement, and
// whether a backend lays that initializer out as static data. Laying an
// element out statically when this is true would give every element the one
// descriptor the constant holds, so a write through one element would be seen
// through all of them.
bool struct_needs_member_init(ASR::Struct_t* s,
        std::set<ASR::Struct_t*>& visited);

// `struct_needs_member_init` for the element type of the array `type`, a
// derived type that `type_declaration` declares. False for anything that is
// not an array of a derived type.
bool needs_struct_array_member_init(ASR::symbol_t* type_declaration,
        ASR::ttype_t* type);

// The zero based offset, in elements, of the array element `x` names in the
// storage of its array, or -1 when it is not known at compile time. Fortran
// lays an array out with its first dimension varying fastest, so the offset
// of `a(i, j)` is `(i - lbound(a, 1)) + (j - lbound(a, 2)) * size(a, 1)`.
int64_t constant_array_item_offset(ASR::ArrayItem_t* x);

// A variable a module declares. Every backend lays those out as static data
// of the module and leaves their declaration initializers on the declaration
// for that; a variable of a procedure, of a block or of a program is instead
// initialized by statements of the scope that declares it, put there by the
// `global_init` pass or by `array_struct_temporary`.
static inline bool is_module_variable(const ASR::Variable_t &v) {
    return v.m_parent_symtab != nullptr
        && v.m_parent_symtab->asr_owner != nullptr
        && ASR::is_a<ASR::symbol_t>(*v.m_parent_symtab->asr_owner)
        && ASR::is_a<ASR::Module_t>(*ASR::down_cast<ASR::symbol_t>(
            v.m_parent_symtab->asr_owner));
}

// The designator `d` names storage whose address a linker can compute: a
// variable of a module, an element of one at constant indices, or a component
// of one.
bool has_link_time_address(ASR::expr_t* d);

// `p => tgt` in the declaration of the pointer `v`, a variable or a
// component, whose initial value is the address of the target, a link-time
// constant.
//
// An array pointer is deliberately not one of these. It is a descriptor --
// data pointer, bounds and strides -- rather than a bare address, and the
// descriptor is filled in from the target by the association itself. Neither
// is a character pointer, whose descriptor carries the length as well, nor a
// polymorphic pointer, whose type pointer is not the target's, nor one whose
// target is a coarray, whose storage the run time allocates.
static inline bool has_static_pointer_target(const ASR::Variable_t &v) {
    if (!is_pointer(v.m_type)
            || !is_pointer_association_initializer(v.m_symbolic_value)) {
        return false;
    }
    if (v.n_codims > 0 || is_array(v.m_type) || is_character(*v.m_type)
            || is_class_type(extract_type(v.m_type))) {
        return false;
    }
    return has_link_time_address(v.m_symbolic_value);
}

// `p => tgt` in a declaration that a backend lays out as the variable's own
// static initializer instead of assigning it with a statement (see
// `has_static_pointer_target`), so the association needs no executable code
// at all and the unit it is declared in needs no startup initializer because
// of it. A pointer of a procedure, of a block or of a program is not one of
// these: its declaration initializer becomes a statement of that scope
// whatever shape it has.
static inline bool is_static_pointer_association(const ASR::Variable_t &v) {
    return is_module_variable(v) && has_static_pointer_target(v);
}

// Every default initial target of a data pointer component of the derived
// type `struct_sym`, of its parents and of its derived type components is
// one that `has_static_pointer_target` lays out as static data.
bool has_only_static_component_targets(ASR::symbol_t* struct_sym);

// The code that describes a scalar of `type` to the runtime's formatted output
// (`_lcompilers_string_format_fortran` in `libasr/runtime/lfortran_intrinsics.c`),
// which every backend that calls it must produce the same way:
//
//     I<kind>, U<kind>      integer, unsigned integer
//     R<kind>               real
//     {R<kind>,R<kind>}     complex, as a pair of reals
//     L<bits>               logical, read as an integer of that many bits
//     S-DESC-K<kind>        character, as a string descriptor
//     S-CCHAR-K<kind>       character, as a pointer to its data
//     CPtr                  type(c_ptr)
//
// A character code leaves out the optional `-<len>` suffix, which a backend
// appends when the runtime should take the length from the code rather than
// from the value. An empty string means the type has no scalar code: an array
// or a derived type is described through its elements or components.
std::string get_format_type_code(ASR::ttype_t* type);

// Order SELECT TYPE guards so exact TYPE IS guards precede CLASS IS guards
// and more specific CLASS IS extensions precede their ancestors (F2018 11.1.11.3).
void order_select_type_guards(ASR::type_stmt_t **guards, size_t n);

// Returns true if a module procedure's body is small, scalar-only, and
// call-free enough to be emitted with `available_externally` linkage for
// cross-module inlining under `--fast`.
bool is_eligible_for_available_externally_body(const ASR::Function_t &x);

ASR::Variable_t *association_variable(ASR::expr_t *expr);
ASR::expr_t *association_value(const ASR::Variable_t &variable);
bool association_is_definable(ASR::expr_t *value);
bool association_has_target(ASR::expr_t *value);

} // namespace ASRUtils

} // namespace LCompilers

#endif // LFORTRAN_ASR_UTILS_H
