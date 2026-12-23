#include <algorithm>
#include <cstdint>
#include <cstring>
#include <limits>
#include <map>
#include <string>
#include <unordered_map>
#include <unordered_set>
#include <vector>

#include <libasr/config.h>
#include <libasr/serialization.h>
#include <libasr/asr_utils.h>
#include <libasr/asr_verify.h>
#include <libasr/bwriter.h>
#include <libasr/string_utils.h>
#include <libasr/exception.h>
#include <libasr/asr_serialization_visitor.h>
#include <libasr/asr_deserialization_visitor.h>
#include <libasr/asr_symbol_visitor.h>

using LCompilers::ASRUtils::symbol_parent_symtab;
using LCompilers::ASRUtils::symbol_name;

namespace LCompilers {


namespace {

// Provably-complete dry-run collector built on ASR::SerializationBaseVisitor:
// every `symbol_t*` that ASRSerializationVisitor would serialize passes
// through `write_symbol`, so no referenced symbol can ever be missed when
// pruning procedure locals or unreferenced private module symbols.
class InterfaceRefCollector :
        public ASR::SerializationBaseVisitor<InterfaceRefCollector> {
public:
    SymbolTable *target_symtab;
    SymbolTable *fn_parent_symtab = nullptr;
    bool collecting_module = false;
    std::unordered_set<const ASR::symbol_t*> kept;
    std::unordered_set<const ASR::ExternalSymbol_t*> visited_externals;
    std::unordered_set<const ASR::ttype_t*> visited_ttypes;
    std::unordered_set<const ASR::expr_t*> visited_exprs;
    std::unordered_set<std::string> mod_deps;
    std::unordered_set<std::string> fn_deps;

    InterfaceRefCollector(SymbolTable *target, bool is_module, SymbolTable *fn_parent = nullptr)
        : target_symtab(target), fn_parent_symtab(fn_parent), collecting_module(is_module) {}

    // No-op write hooks required by SerializationBaseVisitor
    void write_int8(uint8_t) {}
    void write_int64(uint64_t) {}
    void write_bool(bool) {}
    void write_string(const std::string &) {}
    void write_location(const Location &) {}
    void write_real(double, ASR::ttype_t *) {}
    void write_complex_part(double, ASR::ttype_t *) {}
    void write_integer_constant(int64_t, ASR::ttype_t *) {}
    void write_array_constant_data(void *data, int64_t n_data, ASR::ttype_t *type) {
        if (!data || !ASRUtils::array_constant_stores_expr_ptrs(type)) return;
        LCOMPILERS_ASSERT(n_data >= 0 &&
            n_data % static_cast<int64_t>(sizeof(ASR::expr_t*)) == 0);
        int64_t n_exprs = n_data / static_cast<int64_t>(sizeof(ASR::expr_t*));
        ASR::expr_t **exprs = static_cast<ASR::expr_t**>(data);
        for (int64_t i = 0; i < n_exprs; i++) {
            if (exprs[i] != nullptr) {
                visit_expr(*exprs[i]);
            }
        }
    }

    void visit_ttype(const ASR::ttype_t &x) {
        if (!visited_ttypes.insert(&x).second) return;
        ASR::SerializationBaseVisitor<InterfaceRefCollector>::visit_ttype(x);
    }

    void visit_expr(const ASR::expr_t &x) {
        if (!visited_exprs.insert(&x).second) return;
        ASR::SerializationBaseVisitor<InterfaceRefCollector>::visit_expr(x);
    }

    void write_symbol(const ASR::symbol_t &x) {
        mark_symbol(&x);
    }

    void record_external_module(const ASR::ExternalSymbol_t &ext) {
        if (ext.m_external) {
            SymbolTable *st = symbol_parent_symtab(ext.m_external);
            while (st) {
                if (st->asr_owner && ASR::is_a<ASR::symbol_t>(*st->asr_owner)
                        && ASR::is_a<ASR::Module_t>(*ASR::down_cast<ASR::symbol_t>(st->asr_owner))) {
                    ASR::Module_t *owner_mod = ASR::down_cast<ASR::Module_t>(
                        ASR::down_cast<ASR::symbol_t>(st->asr_owner));
                    if (owner_mod->m_intrinsic && ext.m_module_name && ext.m_module_name[0] != '\0') {
                        mod_deps.insert(ext.m_module_name);
                    } else if (owner_mod->m_name && owner_mod->m_name[0] != '\0') {
                        mod_deps.insert(owner_mod->m_name);
                    }
                    return;
                }
                st = st->parent;
            }
            return;
        }
        if (ext.m_module_name && ext.m_module_name[0] != '\0') {
            if (!collecting_module || !target_symtab || !target_symtab->get_symbol(ext.m_module_name)) {
                mod_deps.insert(ext.m_module_name);
            }
        }
    }

    void record_external_target(const ASR::ExternalSymbol_t &ext) {
        if (!visited_externals.insert(&ext).second) return;
        if (collecting_module && target_symtab
                && ext.m_module_name && ext.m_module_name[0] != '\0') {
            ASR::symbol_t *local = target_symtab->get_symbol(ext.m_module_name);
            if (local) mark_symbol(local);
        }
        // An ExternalSymbol in this module or a nested scope (for example, a
        // derived-type component shadowing a private abstract interface or
        // type declared in the same module) serializes module/symbol names
        // rather than a direct write_symbol() reference. Walk its resolved
        // target so interface pruning retains the owning symbol in
        // target_symtab and records any sibling procedure dependency.
        if (ext.m_external) {
            const ASR::symbol_t *cur = ext.m_external;
            SymbolTable *st = symbol_parent_symtab(const_cast<ASR::symbol_t*>(cur));
            while (st) {
                if (fn_parent_symtab && st == fn_parent_symtab
                        && ASR::is_a<ASR::Function_t>(*cur)) {
                    fn_deps.insert(ASR::down_cast<ASR::Function_t>(cur)->m_name);
                }
                if (st == target_symtab) {
                    mark_symbol(cur);
                    break;
                }
                if (st->asr_owner && ASR::is_a<ASR::symbol_t>(*st->asr_owner)) {
                    cur = ASR::down_cast<ASR::symbol_t>(st->asr_owner);
                    st = st->parent;
                } else {
                    break;
                }
            }
        } else if (collecting_module && target_symtab
                && ext.m_module_name && ext.m_module_name[0] != '\0'
                && target_symtab->asr_owner
                && ASR::is_a<ASR::symbol_t>(*target_symtab->asr_owner)
                && ASR::is_a<ASR::Module_t>(
                    *ASR::down_cast<ASR::symbol_t>(target_symtab->asr_owner))) {
            const char *mod_name = ASR::down_cast<ASR::Module_t>(
                ASR::down_cast<ASR::symbol_t>(target_symtab->asr_owner))->m_name;
            if (mod_name && std::strcmp(ext.m_module_name, mod_name) == 0) {
                const char *top_name = (ext.n_scope_names > 0 && ext.m_scope_names[0])
                    ? ext.m_scope_names[0] : ext.m_original_name;
                if (top_name && top_name[0] != '\0') {
                    if (ASR::symbol_t *local = target_symtab->get_symbol(top_name)) {
                        mark_symbol(local);
                    }
                }
            }
        }
        record_external_module(ext);
    }

    void record_external(const ASR::symbol_t *s) {
        if (ASR::is_a<ASR::ExternalSymbol_t>(*s)) {
            record_external_target(*ASR::down_cast<ASR::ExternalSymbol_t>(s));
        }
    }

    void mark_symbol(const ASR::symbol_t *s) {
        if (!s) return;
        record_external(s);
        SymbolTable *parent = symbol_parent_symtab(const_cast<ASR::symbol_t*>(s));
        if (fn_parent_symtab && parent == fn_parent_symtab && ASR::is_a<ASR::Function_t>(*s)) {
            fn_deps.insert(ASR::down_cast<ASR::Function_t>(s)->m_name);
        }
        if (parent != target_symtab) return;
        if (!kept.insert(s).second) return;
        this->visit_symbol(*s);
    }

    static bool is_preserved_fn_local(const ASR::symbol_t *s) {
        return ASR::is_a<ASR::CommonBlock_t>(*s)
            || (ASR::is_a<ASR::Variable_t>(*s)
                && ASR::down_cast<ASR::Variable_t>(s)->m_common_block != nullptr);
    }

    void visit_Function(const ASR::Function_t &x) {
        if (collecting_module) {
            if (ASRUtils::is_eligible_for_available_externally_body(x)) {
                // Keep tiny inlinable bodies intact for `--fast` cross-module
                // available_externally inlining, so also mark symbols they use.
                ASR::SerializationBaseVisitor<InterfaceRefCollector>::visit_Function(x);
                return;
            }
            // Walk ONLY the procedure's interface (never m_body or dead locals).
            InterfaceRefCollector fic(x.m_symtab, false, target_symtab);
            fic.collect_function_interface(x);
            for (const auto &d : fic.mod_deps) mod_deps.insert(d);
            // Visit the kept interface symbols and signature in this collector
            // so any module-scope symbols they reference are marked kept.
            for (const auto &kv : x.m_symtab->get_scope()) {
                if (fic.kept.count(kv.second) || is_preserved_fn_local(kv.second)) {
                    this->visit_symbol(*kv.second);
                }
            }
            visit_ttype(*x.m_function_signature);
            for (size_t i = 0; i < x.n_args; i++) visit_expr(*x.m_args[i]);
            if (x.m_return_var) visit_expr(*x.m_return_var);
            if (x.m_gpu) visit_gpu_kernel_layout(*x.m_gpu);
            if (x.m_interface_body) visit_interface_body(*x.m_interface_body);
            return;
        }
        // Nested function inside a procedure interface: only walk its interface.
        visit_ttype(*x.m_function_signature);
        for (size_t i = 0; i < x.n_args; i++) visit_expr(*x.m_args[i]);
        if (x.m_return_var) visit_expr(*x.m_return_var);
        if (x.m_gpu) visit_gpu_kernel_layout(*x.m_gpu);
        if (x.m_interface_body) visit_interface_body(*x.m_interface_body);
    }

    void visit_Struct(const ASR::Struct_t &x) {
        if (collecting_module) {
            for (size_t i = 0; i < x.n_member_functions; i++) {
                ASR::symbol_t *mf = target_symtab->get_symbol(x.m_member_functions[i]);
                if (mf) mark_symbol(mf);
            }
        }
        ASR::SerializationBaseVisitor<InterfaceRefCollector>::visit_Struct(x);
    }

    void visit_ExternalSymbol(const ASR::ExternalSymbol_t &x) {
        record_external_target(x);
    }

    void collect_function_interface(const ASR::Function_t &x) {
        for (const auto &kv : x.m_symtab->get_scope()) {
            if (is_preserved_fn_local(kv.second)) {
                mark_symbol(kv.second);
            }
        }
        for (size_t i = 0; i < x.n_args; i++) visit_expr(*x.m_args[i]);
        if (x.m_return_var) visit_expr(*x.m_return_var);
        visit_ttype(*x.m_function_signature);
        if (x.m_gpu) visit_gpu_kernel_layout(*x.m_gpu);
        if (x.m_interface_body) visit_interface_body(*x.m_interface_body);
    }
};

bool is_module_interface_root(const ASR::symbol_t *s, const ASR::Module_t &m) {
    if (m.m_global_init && std::string(symbol_name(const_cast<ASR::symbol_t*>(s))) == m.m_global_init) {
        return true;
    }
    switch (s->type) {
        case ASR::symbolType::Variable: {
            const ASR::Variable_t *v = ASR::down_cast<ASR::Variable_t>(s);
            return v->m_access != ASR::accessType::Private
                || v->m_common_block != nullptr
                || v->m_abi == ASR::abiType::BindC;
        }
        case ASR::symbolType::Function: {
            const ASR::Function_t *fn = ASR::down_cast<ASR::Function_t>(s);
            return fn->m_access != ASR::accessType::Private
                || ASRUtils::get_FunctionType(fn)->m_abi == ASR::abiType::BindC;
        }
        case ASR::symbolType::GenericProcedure:
            return ASR::down_cast<ASR::GenericProcedure_t>(s)->m_access != ASR::accessType::Private;
        case ASR::symbolType::CustomOperator:
            return ASR::down_cast<ASR::CustomOperator_t>(s)->m_access != ASR::accessType::Private;
        case ASR::symbolType::ExternalSymbol:
            return ASR::down_cast<ASR::ExternalSymbol_t>(s)->m_access != ASR::accessType::Private;
        case ASR::symbolType::Struct:
            return ASR::down_cast<ASR::Struct_t>(s)->m_access != ASR::accessType::Private;
        case ASR::symbolType::Enum:
            return ASR::down_cast<ASR::Enum_t>(s)->m_access != ASR::accessType::Private;
        case ASR::symbolType::Union:
            return ASR::down_cast<ASR::Union_t>(s)->m_access != ASR::accessType::Private;
        default:
            return true;
    }
}

} // namespace

class ASRSerializationVisitor :
#ifdef WITH_LFORTRAN_BINARY_MODFILES
        public BinaryWriter,
#else
        public TextWriter,
#endif
        public ASR::SerializationBaseVisitor<ASRSerializationVisitor>
{
public:
    // Types and expressions form DAGs: each node is written once and later
    // occurrences refer to it by number so both interned types and shared
    // expression pointer identity (e.g. prepared actuals / overloaded calls)
    // survive serialization round-trips.
    std::unordered_map<const ASR::ttype_t*, uint64_t> ttype_id;
    uint64_t next_ttype_id = 0;
    std::unordered_map<const ASR::expr_t*, uint64_t> expr_id;
    uint64_t next_expr_id = 0;
    // Strings and symbol references are numbered in the order they are
    // first written; a later occurrence is written as its number.
    std::unordered_map<std::string, uint64_t> string_id;
    std::unordered_map<const ASR::symbol_t*, uint64_t> symbol_id;
    // When true, serialize separate-compilation module interfaces without
    // procedure bodies, dead locals, or unreferenced private symbols.
    bool omit_function_bodies = false;
    // When saving a module from a multi-file LocationManager, normalize
    // locations within [loc_offset, loc_end] back to 0-based file-relative
    // offsets (and clamp out-of-range/synthetic locations to 0).
    uint32_t loc_offset = 0;
    uint32_t loc_end = 0;

    void write_location(const Location &loc) {
        Location adj = loc;
        if (loc_offset != 0 || loc_end != 0) {
            if (loc.first >= loc_offset && (loc_end == 0 || loc.first <= loc_end)
                    && loc.last >= loc_offset && (loc_end == 0 || loc.last <= loc_end)) {
                adj.first = loc.first - loc_offset;
                adj.last = loc.last - loc_offset;
            } else {
                adj.first = 0;
                adj.last = 0;
            }
        }
        ASR::SerializationBaseVisitor<ASRSerializationVisitor>::write_location(adj);
    }

    // A string is written as 2*n+1 if it is the string numbered n, and as
    // 2*length followed by its characters otherwise.
    void write_string(const std::string &t) {
        auto it = string_id.find(t);
        if (it != string_id.end()) {
            write_int64(2*it->second + 1);
            return;
        }
        string_id.emplace(t, string_id.size());
        write_int64(2*static_cast<uint64_t>(t.size()));
        write_string_body(t);
    }

    void write_bool(bool b) {
        if (b) {
            write_int8(1);
        } else {
            write_int8(0);
        }
    }

    // A type is written as 2*n+1 if it is the type numbered n, and as 0
    // followed by the type otherwise. Types are numbered in the order they
    // are written, so the number of a new type is implicit. A type is built
    // from its children, so it never refers to itself.
    void visit_ttype(const ASR::ttype_t &x) {
        auto it = ttype_id.find(&x);
        if (it != ttype_id.end()) {
            write_int64(2*it->second + 1);
            return;
        }
        ttype_id.emplace(&x, next_ttype_id++);
        write_int64(0);
        ASR::SerializationBaseVisitor<ASRSerializationVisitor>::visit_ttype(x);
    }

    // Counterpart of visit_ttype() for expressions: preserves DAG sharing of
    // ASR::expr_t* nodes across serialization round-trips.
    void visit_expr(const ASR::expr_t &x) {
        auto it = expr_id.find(&x);
        if (it != expr_id.end()) {
            write_int64(2*it->second + 1);
            return;
        }
        expr_id.emplace(&x, next_expr_id++);
        write_int64(0);
        ASR::SerializationBaseVisitor<ASRSerializationVisitor>::visit_expr(x);
    }

    // A symbol reference is written as 2*n+1 if it is the reference
    // numbered n, and otherwise as twice the id of the symbol's symbol
    // table, its kind and its name. If a symbol is stored under an aliased
    // key in its parent symtab, write that key; if it is an orphaned symbol
    // no longer present in its parent symtab (e.g. an ExternalSymbol shadowed
    // in-place by a GenericProcedure of the same name), emit sentinel type
    // 255 followed by the serialized symbol inline.
    void write_symbol(const ASR::symbol_t &x) {
        auto it = symbol_id.find(&x);
        if (it != symbol_id.end()) {
            write_int64(2*it->second + 1);
            return;
        }
        symbol_id.emplace(&x, symbol_id.size());
        SymbolTable *parent = symbol_parent_symtab(&x);
        write_int64(2*static_cast<uint64_t>(parent->counter));
        std::string sname = symbol_name(&x);
        ASR::symbol_t *at_name = parent->get_symbol(sname);
        if (at_name == &x) {
            write_int8(x.type);
            write_string(sname);
            return;
        }
        for (const auto &kv : parent->get_scope()) {
            if (kv.second == &x) {
                write_int8(x.type);
                write_string(kv.first);
                return;
            }
        }
        // If another symbol of the same kind occupies `sname` (e.g. a
        // duplicate ExternalSymbol created for a second call site), refer to
        // that canonical symtab entry so FixExternalSymbolsVisitor resolves it.
        // Only emit an inline orphaned symbol (sentinel type 255) when `sname`
        // is missing or occupied by a different symbol kind (e.g. a
        // GenericProcedure shadowing an ExternalSymbol of the same name).
        if (at_name != nullptr && at_name->type == x.type) {
            if (ASR::is_a<ASR::ExternalSymbol_t>(x)) {
                const auto *ex = ASR::down_cast<ASR::ExternalSymbol_t>(&x);
                const auto *ea = ASR::down_cast<ASR::ExternalSymbol_t>(at_name);
                if (ex->m_module_name && ea->m_module_name
                        && std::strcmp(ex->m_module_name, ea->m_module_name) == 0
                        && ex->m_original_name && ea->m_original_name
                        && std::strcmp(ex->m_original_name, ea->m_original_name) == 0) {
                    write_int8(x.type);
                    write_string(sname);
                    return;
                }
            } else {
                write_int8(x.type);
                write_string(sname);
                return;
            }
        }
        write_int8(255);
        this->visit_symbol(x);
    }

    // Kind 16 IntegerConstants pack a pointer to 16 arena-allocated bytes in
    // m_n (int128_constant_pack in asr_utils.h). Serialize the 16 payload
    // bytes instead of the pointer; `type` precedes `n` on the wire (see
    // serialization_overrides in asdl_cpp.py).
    void write_integer_constant(int64_t n, ASR::ttype_t *type) {
        if (ASRUtils::extract_kind_from_ttype_t(type) == 16) {
            const uint8_t *bytes = ASRUtils::int128_constant_unpack(n);
            for (int i = 0; i < 16; i++) {
                write_int8(bytes[i]);
            }
        } else {
            write_int64(n);
        }
    }

    // Kind 16 and kind 10 RealConstants do not keep their value in m_r. A
    // double cannot hold binary128 or a host long double, so m_r packs a
    // pointer to arena bytes (real_constant_pack_r16 / real_constant_pack_r10
    // in asr_utils.h). That pointer is worthless once the module file is read
    // back, so write the payload itself. The kind is known here because
    // RealConstant serializes `type` before `r` (see serialization_overrides
    // in asdl_cpp.py). Kind 10 is serialized as canonical 16-byte little-endian
    // IEEE 754 binary128 (lf_float128) so module files are portable across
    // hosts with different long double ABIs.
    void write_real(double r, ASR::ttype_t *type) {
        int64_t kind = ASRUtils::extract_kind_from_ttype_t(type);
        if (kind == 16) {
            const uint8_t *bytes = ASRUtils::real_constant_unpack_r16(r);
            for (int i = 0; i < 16; i++) {
                write_int8(bytes[i]);
            }
        } else if (kind == 10) {
            long double v = ASRUtils::load_long_double(
                ASRUtils::real_constant_unpack_r10(r));
            lf_float128 q = _lfortran_f128_from_long_double(v);
            for (int i = 0; i < 16; i++) {
                write_int8(q.bytes[i]);
            }
        } else {
            write_float64(r);
        }
    }

    // Counterpart of write_real() for the parts of a ComplexConstant: only
    // kind 16 parts are pointers to binary128 payloads.
    void write_complex_part(double part, ASR::ttype_t *type) {
        if (ASRUtils::extract_kind_from_ttype_t(type) == 16) {
            const uint8_t *bytes = ASRUtils::real_constant_unpack_r16(part);
            for (int i = 0; i < 16; i++) {
                write_int8(bytes[i]);
            }
        } else {
            write_float64(part);
        }
    }

    // ArrayConstant::m_data layout depends on the element type:
    // - StructType / CPtr: host ASR::expr_t* pointer array -> element count +
    //   each element expression.
    // - Real(kind=10): host `long double` array -> element count + canonical
    //   16-byte little-endian IEEE 754 binary128 (lf_float128) per element.
    // - Other element types: byte count + raw bytes.
    // `type` precedes `data` on the wire (see serialization_overrides in
    // asdl_cpp.py), so host sizeof(void*) and sizeof(long double) never leak
    // into serialized module files.
    void write_array_constant_data(void *data, int64_t n_data, ASR::ttype_t *type) {
        ASR::ttype_t *element_type = ASRUtils::extract_type(type);
        if (ASRUtils::array_constant_stores_expr_ptrs(type)) {
            LCOMPILERS_ASSERT(n_data >= 0 &&
                n_data % static_cast<int64_t>(sizeof(ASR::expr_t*)) == 0);
            int64_t n_exprs = n_data / static_cast<int64_t>(sizeof(ASR::expr_t*));
            write_int64(static_cast<uint64_t>(n_exprs));
            ASR::expr_t **exprs = static_cast<ASR::expr_t**>(data);
            for (int64_t i = 0; i < n_exprs; i++) {
                write_bool(exprs[i] != nullptr);
                if (exprs[i] != nullptr) {
                    visit_expr(*exprs[i]);
                }
            }
        } else if (ASR::is_a<ASR::Real_t>(*element_type) &&
                ASR::down_cast<ASR::Real_t>(element_type)->m_kind == 10) {
            LCOMPILERS_ASSERT(n_data >= 0 &&
                n_data % static_cast<int64_t>(sizeof(long double)) == 0);
            int64_t n_elems = n_data / static_cast<int64_t>(sizeof(long double));
            write_int64(static_cast<uint64_t>(n_elems));
            const uint8_t *bytes = static_cast<const uint8_t*>(data);
            for (int64_t i = 0; i < n_elems; i++) {
                long double v = ASRUtils::load_long_double(
                    bytes + static_cast<size_t>(i) * sizeof(long double));
                lf_float128 q = _lfortran_f128_from_long_double(v);
                for (int b = 0; b < 16; b++) {
                    write_int8(q.bytes[b]);
                }
            }
        } else {
            LCOMPILERS_ASSERT(n_data >= 0);
            write_int64(static_cast<uint64_t>(n_data));
            write_void(data, n_data);
        }
    }

    void visit_StringConstant(const ASR::StringConstant_t &x) {
        write_int8(x.base.type);
        write_location(x.base.base.loc);

        int64_t len = 0;
        bool len_found = false;
        if (x.m_type && ASR::is_a<ASR::String_t>(*x.m_type)) {
            ASR::String_t* t = ASR::down_cast<ASR::String_t>(x.m_type);
            // Kind > 1 strings (e.g. ISO 10646 / UCS-4) store UTF-8 bytes in
            // m_s while m_len is the character count, so only use m_len for
            // single-byte kind == 1 strings (which may contain embedded NULs).
            if (t->m_kind == 1 && t->m_len && ASR::is_a<ASR::IntegerConstant_t>(*t->m_len)) {
                ASR::IntegerConstant_t* ic = ASR::down_cast<ASR::IntegerConstant_t>(t->m_len);
                len = ic->m_n;
                len_found = true;
            }
        }
        
        if (!len_found) {
            len = strlen(x.m_s);
        }

        std::string str_data(x.m_s, len);
        write_string(str_data);

        visit_ttype(*x.m_type);
    }

    // Serialize symbols in a scope in structural order so type/module symbol
    // tables are always materialized before blocks, functions, templates, and
    // programs that reference symbols inside them.
    void write_scope(const SymbolTable &st, bool is_tu) {
        const auto &scope = st.get_scope();
        write_int64(scope.size());
        if (is_tu) {
            std::vector<std::pair<std::string, ASR::Module_t*>> mods;
            std::vector<std::pair<std::string, ASR::symbol_t*>> types_and_bd;
            std::vector<std::pair<std::string, ASR::symbol_t*>> others;
            std::vector<std::pair<std::string, ASR::symbol_t*>> funcs;
            std::vector<std::pair<std::string, ASR::symbol_t*>> progs;
            for (const auto &a : scope) {
                if (ASR::is_a<ASR::Module_t>(*a.second)) {
                    mods.emplace_back(a.first, ASR::down_cast<ASR::Module_t>(a.second));
                } else if (ASR::is_a<ASR::Struct_t>(*a.second)
                        || ASR::is_a<ASR::Union_t>(*a.second)
                        || ASR::is_a<ASR::Enum_t>(*a.second)
                        || ASR::is_a<ASR::BlockData_t>(*a.second)) {
                    types_and_bd.emplace_back(a.first, a.second);
                } else if (ASR::is_a<ASR::Function_t>(*a.second)) {
                    funcs.emplace_back(a.first, a.second);
                } else if (ASR::is_a<ASR::Program_t>(*a.second)) {
                    progs.emplace_back(a.first, a.second);
                } else {
                    others.emplace_back(a.first, a.second);
                }
            }
            // Emit modules in dependency order (parent/depended modules first).
            std::unordered_map<std::string, size_t> mod_idx;
            for (size_t i = 0; i < mods.size(); i++) {
                mod_idx[mods[i].first] = i;
            }
            std::vector<uint8_t> mod_state(mods.size(), 0); // 0=unvisited,1=visiting,2=done
            auto emit_mod = [&](auto &self_fn, size_t idx) -> void {
                if (mod_state[idx] != 0) return;
                mod_state[idx] = 1;
                ASR::Module_t *m = mods[idx].second;
                if (m->m_parent_module) {
                    auto it = mod_idx.find(m->m_parent_module);
                    if (it != mod_idx.end()) self_fn(self_fn, it->second);
                }
                for (size_t i = 0; i < m->n_dependencies; i++) {
                    auto it = mod_idx.find(m->m_dependencies[i]);
                    if (it != mod_idx.end()) self_fn(self_fn, it->second);
                }
                mod_state[idx] = 2;
                write_string(mods[idx].first);
                this->visit_symbol(m->base);
            };
            for (size_t i = 0; i < mods.size(); i++) {
                emit_mod(emit_mod, i);
            }
            for (const auto &a : types_and_bd) { write_string(a.first); this->visit_symbol(*a.second); }
            for (const auto &a : others) { write_string(a.first); this->visit_symbol(*a.second); }
            for (const auto &a : funcs) { write_string(a.first); this->visit_symbol(*a.second); }
            for (const auto &a : progs) { write_string(a.first); this->visit_symbol(*a.second); }
            return;
        }
        std::vector<std::pair<std::string, ASR::symbol_t*>> types;
        std::vector<std::pair<std::string, ASR::symbol_t*>> decls;
        std::vector<std::pair<std::string, ASR::symbol_t*>> blocks;
        std::vector<std::pair<std::string, ASR::symbol_t*>> funcs;
        for (const auto &a : scope) {
            if (ASR::is_a<ASR::Struct_t>(*a.second)
                    || ASR::is_a<ASR::Union_t>(*a.second)
                    || ASR::is_a<ASR::Enum_t>(*a.second)) {
                types.emplace_back(a.first, a.second);
            } else if (ASR::is_a<ASR::Block_t>(*a.second)
                    || ASR::is_a<ASR::AssociateBlock_t>(*a.second)) {
                blocks.emplace_back(a.first, a.second);
            } else if (ASR::is_a<ASR::Function_t>(*a.second)) {
                funcs.emplace_back(a.first, a.second);
            } else {
                decls.emplace_back(a.first, a.second);
            }
        }
        for (const auto &a : types) { write_string(a.first); this->visit_symbol(*a.second); }
        for (const auto &a : decls) { write_string(a.first); this->visit_symbol(*a.second); }
        for (const auto &a : blocks) { write_string(a.first); this->visit_symbol(*a.second); }
        for (const auto &a : funcs) { write_string(a.first); this->visit_symbol(*a.second); }
    }

    void visit_Module(const ASR::Module_t &x) {
        bool has_template = false;
        if (omit_function_bodies) {
            for (const auto &kv : x.m_symtab->get_scope()) {
                if (ASR::is_a<ASR::Template_t>(*kv.second)) {
                    has_template = true;
                    break;
                }
            }
        }
        if (!omit_function_bodies || x.m_intrinsic || x.m_has_submodules
                || x.m_parent_module != nullptr || has_template) {
            bool prev_omit = omit_function_bodies;
            omit_function_bodies = false;
            ASR::SerializationBaseVisitor<ASRSerializationVisitor>::visit_Module(x);
            omit_function_bodies = prev_omit;
            return;
        }
        InterfaceRefCollector mic(x.m_symtab, true);
        for (const auto &kv : x.m_symtab->get_scope()) {
            if (is_module_interface_root(kv.second, x)) {
                mic.mark_symbol(kv.second);
            }
        }
        // Build filtered dependency list preserving original order.
        // Intrinsic module ExternalSymbols may carry the Fortran name (e.g.
        // "iso_fortran_env") while m_dependencies holds the prefixed module
        // name ("lfortran_intrinsic_iso_fortran_env").
        auto is_mod_dep_used = [&](const std::string &d) -> bool {
            if (mic.mod_deps.count(d)) return true;
            const std::string prefix = "lfortran_intrinsic_";
            if (d.size() > prefix.size() && d.compare(0, prefix.size(), prefix) == 0) {
                if (mic.mod_deps.count(d.substr(prefix.size()))) return true;
            }
            if (mic.mod_deps.count(prefix + d)) return true;
            return false;
        };
        std::vector<std::string> deps;
        std::unordered_set<std::string> deps_seen;
        for (size_t i = 0; i < x.n_dependencies; i++) {
            std::string d(x.m_dependencies[i]);
            if (is_mod_dep_used(d) && deps_seen.insert(d).second) {
                deps.push_back(std::move(d));
            }
        }
        // Also include any transitive module dependencies referenced by
        // surviving ExternalSymbols (e.g. a type re-exported through a direct
        // USE whose own module was pruned from m_dependencies).
        for (const std::string &d_raw : mic.mod_deps) {
            if (d_raw == x.m_name) continue;
            std::string d = d_raw;
            if (d.size() > 22 && d.compare(0, 22, "lfortran_intrinsic_iso") == 0) {
                d = d.substr(19);
            }
            if (deps_seen.count(d) || deps_seen.count("lfortran_intrinsic_" + d)) continue;
            deps_seen.insert(d);
            deps.push_back(std::move(d));
        }

        write_int8(x.base.type);
        write_location(x.base.base.loc);
        write_int64(x.m_symtab->counter);
        write_int64(mic.kept.size());
        for (const auto &a : x.m_symtab->get_scope()) {
            if (!mic.kept.count(a.second) || ASR::is_a<ASR::Function_t>(*a.second)) {
                continue;
            }
            write_string(a.first);
            this->visit_symbol(*a.second);
        }
        for (const auto &a : x.m_symtab->get_scope()) {
            if (!mic.kept.count(a.second) || !ASR::is_a<ASR::Function_t>(*a.second)) {
                continue;
            }
            write_string(a.first);
            this->visit_symbol(*a.second);
        }
        write_string(x.m_name);
        write_bool(false); // m_parent_module is nullptr here
        write_int64(deps.size());
        for (const std::string &d : deps) {
            write_string(d);
        }
        write_bool(x.m_loaded_from_mod);
        write_bool(x.m_intrinsic);
        write_bool(x.m_has_submodules);
        write_bool(x.m_host_only_object);
        if (x.m_global_init) {
            write_bool(true);
            write_string(x.m_global_init);
        } else {
            write_bool(false);
        }
        write_int64(0);
        write_int64(0);
        write_int64(0);
        write_int64(0);
    }

    void visit_Function(const ASR::Function_t &x) {
        if (!omit_function_bodies
                || ASRUtils::is_eligible_for_available_externally_body(x)) {
            ASR::SerializationBaseVisitor<ASRSerializationVisitor>::visit_Function(x);
            return;
        }
        InterfaceRefCollector fic(x.m_symtab, false, x.m_symtab->parent);
        fic.collect_function_interface(x);

        std::vector<std::pair<std::string, ASR::symbol_t*>> kept_non_fn;
        std::vector<std::pair<std::string, ASR::symbol_t*>> kept_fn;
        for (const auto &a : x.m_symtab->get_scope()) {
            const ASR::symbol_t *s = a.second;
            if (!fic.kept.count(s) && !InterfaceRefCollector::is_preserved_fn_local(s)) {
                continue;
            }
            if (ASR::is_a<ASR::Function_t>(*s)) {
                kept_fn.emplace_back(a.first, a.second);
            } else {
                kept_non_fn.emplace_back(a.first, a.second);
            }
        }

        std::vector<std::string> deps;
        std::unordered_set<std::string> deps_seen;
        for (size_t i = 0; i < x.n_dependencies; i++) {
            std::string d(x.m_dependencies[i]);
            if (fic.fn_deps.count(d) && deps_seen.insert(d).second) {
                deps.push_back(std::move(d));
            }
        }

        write_int8(x.base.type);
        write_location(x.base.base.loc);
        write_int64(x.m_symtab->counter);
        write_int64(kept_non_fn.size() + kept_fn.size());
        for (const auto &a : kept_non_fn) {
            write_string(a.first);
            this->visit_symbol(*a.second);
        }
        for (const auto &a : kept_fn) {
            write_string(a.first);
            this->visit_symbol(*a.second);
        }
        write_string(x.m_name);
        visit_ttype(*x.m_function_signature);
        write_int64(deps.size());
        for (const std::string &d : deps) {
            write_string(d);
        }
        write_int64(x.n_args);
        for (size_t i = 0; i < x.n_args; i++) {
            this->visit_expr(*x.m_args[i]);
        }
        // Omit body for separately-compiled module procedures.
        write_int64(0);
        if (x.m_return_var) {
            write_bool(true);
            this->visit_expr(*x.m_return_var);
        } else {
            write_bool(false);
        }
        visit_accessType(x.m_access);
        write_bool(x.m_deterministic);
        write_bool(x.m_side_effect_free);
        if (x.m_module_file) {
            write_bool(true);
            write_string(x.m_module_file);
        } else {
            write_bool(false);
        }
        if (x.m_gpu) {
            write_bool(true);
            this->visit_gpu_kernel_layout(*x.m_gpu);
        } else {
            write_bool(false);
        }
        if (x.m_interface_body) {
            write_bool(true);
            this->visit_interface_body(*x.m_interface_body);
        } else {
            write_bool(false);
        }
        write_int64(0);
        write_int64(0);
        write_int64(0);
        write_int64(0);
    }
};

std::string serialize(const ASR::asr_t &asr, bool omit_function_bodies,
        uint32_t loc_offset, uint32_t loc_end) {
    ASRSerializationVisitor v;
    v.omit_function_bodies = omit_function_bodies;
    v.loc_offset = loc_offset;
    v.loc_end = loc_end;
    v.write_int8(asr.type);
    v.visit_asr(asr);
    return v.get_str();
}

std::string serialize(const ASR::TranslationUnit_t &unit, bool omit_function_bodies,
        uint32_t loc_offset, uint32_t loc_end) {
    return serialize((ASR::asr_t&)(unit), omit_function_bodies, loc_offset, loc_end);
}

class ASRDeserializationVisitor :
#ifdef WITH_LFORTRAN_BINARY_MODFILES
        public BinaryReader,
#else
        public TextReader,
#endif
        public ASR::DeserializationBaseVisitor<ASRDeserializationVisitor>
{
public:
    // The types and expressions read so far, by number; nullptr while being read.
    std::vector<ASR::asr_t*> ttype_by_id;
    std::vector<ASR::asr_t*> expr_by_id;
    // Counterparts of ASRSerializationVisitor::string_id and symbol_id.
    std::vector<std::string> strings;
    std::vector<ASR::symbol_t*> symbols;
    // The stubs read_symbol() created that are not filled yet. Only a stub
    // is filled, so a symbol in `symbols` is never replaced.
    std::unordered_set<ASR::symbol_t*> unfilled_stubs;

    std::string read_string() {
        uint64_t v = read_int64();
        if (v & 1) {
            uint64_t n = v >> 1;
            if (n >= strings.size()) {
                throw LCompilersException("Deserialization failed: string "
                    + std::to_string(n) + " is not defined");
            }
            return strings[n];
        }
        strings.push_back(read_string_body(v >> 1));
        return strings.back();
    }

    ASRDeserializationVisitor(Allocator &al, const std::string &s,
        bool load_symtab_id, uint32_t offset) :
#ifdef WITH_LFORTRAN_BINARY_MODFILES
            BinaryReader(s),
#else
            TextReader(s),
#endif
            DeserializationBaseVisitor(al, load_symtab_id, offset) {}

    bool read_bool() {
        uint8_t b = read_int8();
        return (b == 1);
    }

    char* read_cstring() {
        std::string s = read_string();
        LCompilers::Str cs;
        cs.from_str_view(s);
        char* p = cs.c_str(al);
        return p;
    }

    // Counterpart of ASRSerializationVisitor::write_integer_constant().
    int64_t read_integer_constant(ASR::ttype_t *type) {
        if (ASRUtils::extract_kind_from_ttype_t(type) == 16) {
            uint8_t *bytes = static_cast<uint8_t*>(al.alloc(16));
            for (int i = 0; i < 16; i++) {
                bytes[i] = read_int8();
            }
            return ASRUtils::int128_constant_pack(bytes);
        }
        return read_int64();
    }

    // Counterpart of ASRSerializationVisitor::write_real(): rebuild the m_r
    // payload of a RealConstant. For kind 16 and kind 10 the payload bytes
    // are copied into the current allocator and their address is packed back
    // into m_r. Kind 10 is decoded from canonical 16-byte little-endian IEEE
    // 754 binary128 (lf_float128) into the host long double representation.
    double read_real(ASR::ttype_t *type) {
        int64_t kind = ASRUtils::extract_kind_from_ttype_t(type);
        if (kind == 16) {
            uint8_t *bytes = static_cast<uint8_t*>(al.alloc(16));
            for (int i = 0; i < 16; i++) {
                bytes[i] = read_int8();
            }
            return ASRUtils::real_constant_pack_r16(bytes);
        } else if (kind == 10) {
            lf_float128 q;
            for (int i = 0; i < 16; i++) {
                q.bytes[i] = read_int8();
            }
            long double v = _lfortran_f128_to_long_double(q);
            return ASRUtils::real_constant_alloc_pack_r10(al, v);
        } else {
            return read_float64();
        }
    }

    // Counterpart of ASRSerializationVisitor::write_complex_part().
    double read_complex_part(ASR::ttype_t *type) {
        if (ASRUtils::extract_kind_from_ttype_t(type) == 16) {
            uint8_t *bytes = static_cast<uint8_t*>(al.alloc(16));
            for (int i = 0; i < 16; i++) {
                bytes[i] = read_int8();
            }
            return ASRUtils::real_constant_pack_r16(bytes);
        }
        return read_float64();
    }

    // Counterpart of ASRSerializationVisitor::write_array_constant_data().
    void *read_array_constant_data(ASR::ttype_t *type, int64_t &m_n_data) {
        const uint64_t max_bytes = std::min<uint64_t>(
            static_cast<uint64_t>(std::numeric_limits<int64_t>::max()),
            static_cast<uint64_t>(std::numeric_limits<size_t>::max()));
        ASR::ttype_t *element_type = ASRUtils::extract_type(type);
        if (ASRUtils::array_constant_stores_expr_ptrs(type)) {
            uint64_t n_exprs = read_int64();
            if (n_exprs > max_bytes / sizeof(ASR::expr_t*)) {
                throw LCompilersException(
                    "Deserialization failed: ArrayConstant element count out of range");
            }
            m_n_data = static_cast<int64_t>(n_exprs * sizeof(ASR::expr_t*));
            Vec<ASR::expr_t*> data;
            data.reserve(al, static_cast<size_t>(n_exprs));
            for (uint64_t i = 0; i < n_exprs; i++) {
                ASR::expr_t *value = nullptr;
                if (read_bool()) {
                    value = ASR::down_cast<ASR::expr_t>(deserialize_expr());
                }
                data.push_back(al, value);
            }
            return data.p;
        } else if (ASR::is_a<ASR::Real_t>(*element_type) &&
                ASR::down_cast<ASR::Real_t>(element_type)->m_kind == 10) {
            uint64_t n_elems = read_int64();
            if (n_elems > max_bytes / sizeof(long double)) {
                throw LCompilersException(
                    "Deserialization failed: ArrayConstant element count out of range");
            }
            m_n_data = static_cast<int64_t>(n_elems * sizeof(long double));
            if (n_elems == 0) {
                return nullptr;
            }
            uint8_t *buf = static_cast<uint8_t*>(al.alloc(static_cast<size_t>(m_n_data)));
            std::memset(buf, 0, static_cast<size_t>(m_n_data));
            for (uint64_t i = 0; i < n_elems; i++) {
                lf_float128 q;
                for (int b = 0; b < 16; b++) {
                    q.bytes[b] = read_int8();
                }
                long double v = _lfortran_f128_to_long_double(q);
                std::memcpy(buf + static_cast<size_t>(i) * sizeof(long double),
                    &v, ASRUtils::real10_value_size);
            }
            return buf;
        } else {
            uint64_t n_bytes = read_int64();
            if (n_bytes > max_bytes) {
                throw LCompilersException(
                    "Deserialization failed: ArrayConstant byte count out of range");
            }
            m_n_data = static_cast<int64_t>(n_bytes);
            return read_void(m_n_data);
        }
    }

    // Counterpart of ASRSerializationVisitor::visit_ttype().
    ASR::asr_t* deserialize_ttype() {
        uint64_t tag = read_int64();
        if (tag != 0) {
            uint64_t id = tag / 2;
            if (tag % 2 == 0 || id >= ttype_by_id.size()
                    || ttype_by_id[id] == nullptr) {
                throw LCompilersException(
                    "Deserialization failed: type id "
                    + std::to_string(id) + " is not defined");
            }
            return ttype_by_id[id];
        }
        size_t id = ttype_by_id.size();
        ttype_by_id.push_back(nullptr);
        // The generated constructors intern the type.
        ASR::asr_t *t = ASR::DeserializationBaseVisitor<
            ASRDeserializationVisitor>::deserialize_ttype();
        ttype_by_id[id] = t;
        return t;
    }

    // Counterpart of ASRSerializationVisitor::visit_expr().
    ASR::asr_t* deserialize_expr() {
        uint64_t tag = read_int64();
        if (tag != 0) {
            uint64_t id = tag / 2;
            if (tag % 2 == 0 || id >= expr_by_id.size()
                    || expr_by_id[id] == nullptr) {
                throw LCompilersException(
                    "Deserialization failed: expr id "
                    + std::to_string(id) + " is not defined");
            }
            return expr_by_id[id];
        }
        size_t id = expr_by_id.size();
        expr_by_id.push_back(nullptr);
        ASR::asr_t *e = ASR::DeserializationBaseVisitor<
            ASRDeserializationVisitor>::deserialize_expr();
        expr_by_id[id] = e;
        return e;
    }

    ASR::symbol_t *read_symbol() {
        uint64_t v = read_int64();
        if (v & 1) {
            uint64_t n = v >> 1;
            if (n >= symbols.size()) {
                throw LCompilersException("Deserialization failed: symbol "
                    "reference " + std::to_string(n) + " is not defined");
            }
            return symbols[n];
        }
        uint64_t symtab_id = v >> 1;
        uint64_t symbol_type = read_int8();
        if (symbol_type == 255) {
            // Inline orphaned symbol (not present in its parent symtab scope).
            size_t slot = symbols.size();
            symbols.push_back(nullptr);
            ASR::symbol_t *sym = ASR::down_cast<ASR::symbol_t>(deserialize_symbol());
            symbols[slot] = sym;
            return sym;
        }
        std::string symbol_name  = read_string();
        if (id_symtab_map.find(symtab_id) == id_symtab_map.end()) {
            throw LCompilersException(
                "Deserialization failed: symbol '" + symbol_name
                + "' references symbol table with ID "
                + std::to_string(symtab_id)
                + " which has not been deserialized yet. "
                + "This likely indicates a missing ExternalSymbol in the ASR.");
        }
        SymbolTable *symtab = id_symtab_map[symtab_id];
        if (symtab->get_symbol(symbol_name) == nullptr) {
            // Symbol is not in the symbol table yet. We construct an empty
            // symbol of the correct type and put it in the symbol table.
            // Later when constructing the symbol table, we will check for this
            // and fill it in correctly.
            ASR::symbolType ty = static_cast<ASR::symbolType>(symbol_type);
            Location loc{0, 0};
            ASR::symbol_t *s = ASR::make_symbol_stub(al, ty, loc);
            symtab->add_symbol(symbol_name, s);
            unfilled_stubs.insert(s);
        }
        // Filling a stub keeps its pointer, so the symbol can be remembered.
        ASR::symbol_t *sym = symtab->get_symbol(symbol_name);
        symbols.push_back(sym);
        return sym;
    }

    void symtab_insert_symbol(SymbolTable &symtab, const std::string &name,
        ASR::symbol_t *sym) {
        if (symtab.get_symbol(name) == nullptr) {
            symtab.add_symbol(name, sym);
        } else {
            // We have to copy the contents of `sym` into `sym2` without
            // changing the `sym2` pointer already in the table
            ASR::symbol_t *sym2 = symtab.get_symbol(name);
            if (unfilled_stubs.erase(sym2) == 0) {
                throw LCompilersException("Deserialization failed: symbol '"
                    + name + "' is defined twice");
            }
            ASR::fill_symbol_stub(sym2, sym);
        }
    }
};

namespace ASR {

class FixExternalSymbolsVisitor : public BaseWalkVisitor<FixExternalSymbolsVisitor>
{
private:
    SymbolTable *global_symtab;
    SymbolTable *current_scope;
    SymbolTable *external_symtab;
public:
    int attempt;
    bool fixed_external_syms;


    FixExternalSymbolsVisitor(SymbolTable &symtab)
        : global_symtab{&symtab}, current_scope{&symtab}, external_symtab{&symtab},
          attempt{0}, fixed_external_syms{true} {}

    void visit_TranslationUnit(const TranslationUnit_t &x) {
        global_symtab = x.m_symtab;
        SymbolTable* current_scope_copy = current_scope;
        current_scope = x.m_symtab;
        for (auto &a : x.m_symtab->get_scope()) {
            this->visit_symbol(*a.second);
        }
        current_scope = current_scope_copy;
    }

    void visit_Program(const Program_t& x) {
        SymbolTable* current_scope_copy = current_scope;
        current_scope = x.m_symtab;
        BaseWalkVisitor<FixExternalSymbolsVisitor>::visit_Program(x);
        current_scope = current_scope_copy;
    }

    void visit_BlockData(const BlockData_t& x) {
        SymbolTable* current_scope_copy = current_scope;
        current_scope = x.m_symtab;
        BaseWalkVisitor<FixExternalSymbolsVisitor>::visit_BlockData(x);
        current_scope = current_scope_copy;
    }

    void visit_Module(const Module_t& x) {
        SymbolTable* current_scope_copy = current_scope;
        current_scope = x.m_symtab;
        BaseWalkVisitor<FixExternalSymbolsVisitor>::visit_Module(x);
        current_scope = current_scope_copy;
    }

    void visit_Function(const Function_t& x) {
        SymbolTable* current_scope_copy = current_scope;
        current_scope = x.m_symtab;
        BaseWalkVisitor<FixExternalSymbolsVisitor>::visit_Function(x);
        current_scope = current_scope_copy;
    }

    void visit_Struct(const Struct_t& x) {
        SymbolTable* current_scope_copy = current_scope;
        current_scope = x.m_symtab;
        BaseWalkVisitor<FixExternalSymbolsVisitor>::visit_Struct(x);
        current_scope = current_scope_copy;
    }

    void visit_Enum(const Enum_t& x) {
        SymbolTable* current_scope_copy = current_scope;
        current_scope = x.m_symtab;
        BaseWalkVisitor<FixExternalSymbolsVisitor>::visit_Enum(x);
        current_scope = current_scope_copy;
    }

    void visit_Union(const Union_t& x) {
        SymbolTable* current_scope_copy = current_scope;
        current_scope = x.m_symtab;
        BaseWalkVisitor<FixExternalSymbolsVisitor>::visit_Union(x);
        current_scope = current_scope_copy;
    }

    void visit_AssociateBlock(const AssociateBlock_t& x) {
        SymbolTable* current_scope_copy = current_scope;
        current_scope = x.m_symtab;
        BaseWalkVisitor<FixExternalSymbolsVisitor>::visit_AssociateBlock(x);
        current_scope = current_scope_copy;
    }

    void visit_Block(const Block_t& x) {
        SymbolTable* current_scope_copy = current_scope;
        current_scope = x.m_symtab;
        BaseWalkVisitor<FixExternalSymbolsVisitor>::visit_Block(x);
        current_scope = current_scope_copy;
    }

    std::unordered_set<const StructType_t*> visited_struct_types_;

    void visit_StructType(const StructType_t& x) {
        if (!visited_struct_types_.insert(&x).second) return;
        BaseWalkVisitor<FixExternalSymbolsVisitor>::visit_StructType(x);
    }
    /**
     * Searches for an enum containing a specific enumerator across all loaded
     * modules.  When multiple modules define an enum with the same name (e.g.
     * lcompilers__nameless_enum) the caller needs the one that actually holds
     * the requested enumerator, so we match on the member name.
     */
    ASR::symbol_t* enum_in_symtab(SymbolTable *symtab,
                                  const std::string &ext_sym_enum_name,
                                  const std::string &member_name){
        for(auto &sym : symtab->get_scope()){
            if(ASR::is_a<ASR::Module_t>(*sym.second)){
                ASR::symbol_t* enum_sym = ASR::down_cast<ASR::Module_t>(sym.second)->m_symtab->get_symbol(ext_sym_enum_name);
                if(enum_sym && ASR::is_a<ASR::Enum_t>(*enum_sym)) {
                    ASR::Enum_t* e = ASR::down_cast<ASR::Enum_t>(enum_sym);
                    if(e->m_symtab->get_symbol(member_name)) {
                        return enum_sym;
                    }
                }
            }
        }
        return nullptr;
    }
    ASR::symbol_t* enum_in_module(const std::string &ext_sym_enum_name,
                                  const std::string &member_name){
        ASR::symbol_t* result = enum_in_symtab(global_symtab,
            ext_sym_enum_name, member_name);
        if (!result && external_symtab != global_symtab) {
            result = enum_in_symtab(external_symtab,
                ext_sym_enum_name, member_name);
        }
        return result;
    }
    void resolve_if_external(ASR::symbol_t *s) {
        if (s && ASR::is_a<ASR::ExternalSymbol_t>(*s)) {
            auto *es = ASR::down_cast<ASR::ExternalSymbol_t>(s);
            if (es->m_external == nullptr) {
                visit_ExternalSymbol(*es);
            }
        }
    }

    void visit_GenericProcedure(const GenericProcedure_t &x) {
        for (size_t i = 0; i < x.n_procs; i++) {
            resolve_if_external(x.m_procs[i]);
        }
    }

    void visit_CustomOperator(const CustomOperator_t &x) {
        for (size_t i = 0; i < x.n_procs; i++) {
            resolve_if_external(x.m_procs[i]);
        }
    }

    void visit_SubroutineCall(const SubroutineCall_t &x) {
        resolve_if_external(x.m_name);
        resolve_if_external(x.m_original_name);
        BaseWalkVisitor<FixExternalSymbolsVisitor>::visit_SubroutineCall(x);
    }

    void visit_FunctionCall(const FunctionCall_t &x) {
        resolve_if_external(x.m_name);
        resolve_if_external(x.m_original_name);
        BaseWalkVisitor<FixExternalSymbolsVisitor>::visit_FunctionCall(x);
    }

    void visit_Var(const Var_t &x) {
        resolve_if_external(x.m_v);
    }

    void visit_StructInstanceMember(const StructInstanceMember_t &x) {
        resolve_if_external(x.m_m);
        BaseWalkVisitor<FixExternalSymbolsVisitor>::visit_StructInstanceMember(x);
    }

    void visit_ExternalSymbol(const ExternalSymbol_t &x) {
        if (x.m_external != nullptr) {
            // Nothing to do, the external symbol is already resolved
            return;
        }
        LCOMPILERS_ASSERT(x.m_external == nullptr);
        if (x.m_module_name == nullptr) {
            throw LCompilersException("The ExternalSymbol was referenced in some ASR node, but it was not loaded as part of the SymbolTable");
        }
        std::string module_name = x.m_module_name;
        std::string original_name = x.m_original_name;
        auto is_intrinsic_mod_sym = [](ASR::symbol_t *s) {
            return s != nullptr && ASR::is_a<Module_t>(*s)
                && down_cast<Module_t>(s)->m_intrinsic;
        };
        std::string runtime_alias_prefix(ASRUtils::runtime_module_alias_prefix);
        if (startswith(module_name, "lfortran_intrinsic_iso") &&
                global_symtab->get_symbol(module_name) == nullptr &&
                external_symtab->get_symbol(module_name) == nullptr) {
            std::string short_name = module_name.substr(19);
            if (is_intrinsic_mod_sym(global_symtab->get_symbol(short_name)) ||
                    is_intrinsic_mod_sym(external_symtab->get_symbol(short_name))) {
                module_name = short_name;
            }
        } else if (startswith(module_name, runtime_alias_prefix) &&
                global_symtab->get_symbol(module_name) == nullptr &&
                external_symtab->get_symbol(module_name) == nullptr) {
            std::string short_name = module_name.substr(runtime_alias_prefix.size());
            if (is_intrinsic_mod_sym(global_symtab->get_symbol(short_name)) ||
                    is_intrinsic_mod_sym(external_symtab->get_symbol(short_name))) {
                module_name = short_name;
            }
        } else if (!startswith(module_name, "lfortran_intrinsic_") &&
                global_symtab->get_symbol(module_name) == nullptr &&
                external_symtab->get_symbol(module_name) == nullptr &&
                (global_symtab->get_symbol("lfortran_intrinsic_" + module_name) != nullptr ||
                 external_symtab->get_symbol("lfortran_intrinsic_" + module_name) != nullptr)) {
            module_name = "lfortran_intrinsic_" + module_name;
        } else if (!startswith(module_name, runtime_alias_prefix) &&
                global_symtab->get_symbol(module_name) == nullptr &&
                external_symtab->get_symbol(module_name) == nullptr &&
                (is_intrinsic_mod_sym(global_symtab->get_symbol(runtime_alias_prefix + module_name)) ||
                 is_intrinsic_mod_sym(external_symtab->get_symbol(runtime_alias_prefix + module_name)))) {
            module_name = runtime_alias_prefix + module_name;
        }

        if (global_symtab->get_symbol(module_name) != nullptr
                && ASR::is_a<Module_t>(*global_symtab->get_symbol(module_name))) {
            Module_t *m = down_cast<Module_t>(global_symtab->get_symbol(module_name));
            symbol_t *sym = m->m_symtab->find_scoped_symbol(original_name, x.n_scope_names, x.m_scope_names);
            if (sym) {
                // FIXME: this is a hack, we need to pass in a non-const `x`.
                ExternalSymbol_t &xx = const_cast<ExternalSymbol_t&>(x);
                xx.m_external = sym;
            } else {
                throw LCompilersException("ExternalSymbol cannot be resolved, the symbol '"
                    + original_name + "' was not found in the module '"
                    + module_name + "' (but the module was found)");
            }
        } else if (external_symtab->get_symbol(module_name) != nullptr
                && ASR::is_a<Module_t>(*external_symtab->get_symbol(module_name))) {
            Module_t *m = down_cast<Module_t>(external_symtab->get_symbol(module_name));
            symbol_t *sym = m->m_symtab->find_scoped_symbol(original_name, x.n_scope_names, x.m_scope_names);
            if (sym) {
                // FIXME: this is a hack, we need to pass in a non-const `x`.
                ExternalSymbol_t &xx = const_cast<ExternalSymbol_t&>(x);
                xx.m_external = sym;
            } else {
                throw LCompilersException("ExternalSymbol cannot be resolved, the symbol '"
                    + original_name + "' was not found in the module '"
                    + module_name + "' (but the module was found)");
            }
        } else if (current_scope->resolve_symbol(module_name) != nullptr) {
            // Walk enclosing scopes to find a Struct/Enum/Function matching
            // `module_name` so a local variable of the same name (e.g. a
            // dummy argument named `o` whose type is renamed `o => outer`)
            // does not shadow the enclosing type declaration.
            symbol_t *sym = nullptr;
            bool unresolved_ext_owner = false;
            for (SymbolTable *st = current_scope; st != nullptr; st = st->parent) {
                ASR::symbol_t *raw = st->get_symbol(module_name);
                if (!raw) continue;
                ASR::symbol_t *m_sym = ASRUtils::symbol_get_past_external(raw);
                if (!m_sym) {
                    unresolved_ext_owner = true;
                    continue;
                }
                if (ASR::is_a<ASR::Struct_t>(*m_sym)) {
                    Struct_t *m = down_cast<Struct_t>(m_sym);
                    sym = m->m_symtab->find_scoped_symbol(original_name,
                            x.n_scope_names, x.m_scope_names);
                    if (sym) break;
                } else if (ASR::is_a<ASR::Enum_t>(*m_sym)) {
                    Enum_t *m = down_cast<Enum_t>(m_sym);
                    sym = m->m_symtab->find_scoped_symbol(original_name,
                            x.n_scope_names, x.m_scope_names);
                    if (sym) break;
                } else if (ASR::is_a<ASR::Function_t>(*m_sym)) {
                    Function_t *m = down_cast<Function_t>(m_sym);
                    sym = m->m_symtab->find_scoped_symbol(original_name,
                            x.n_scope_names, x.m_scope_names);
                    if (sym) break;
                }
            }
            if (!sym && unresolved_ext_owner) {
                fixed_external_syms = false;
                return;
            }
            if (sym) {
                // FIXME: this is a hack, we need to pass in a non-const `x`.
                ExternalSymbol_t &xx = const_cast<ExternalSymbol_t&>(x);
                xx.m_external = sym;
            } else if(ASR::symbol_t* enum_sym = enum_in_module(module_name, original_name)) {
                // The symbol was not in the locally resolved enum (e.g. a
                // module has its own nameless enum but re-exports an
                // enumerator from a different module's nameless enum).
                // Fall through to search all loaded modules.
                ASR::Enum_t* enum_ = ASR::down_cast<ASR::Enum_t>(enum_sym);
                ExternalSymbol_t &xx = const_cast<ExternalSymbol_t&>(x);
                xx.m_external = enum_->m_symtab->get_symbol(x.m_original_name);
                if(!xx.m_external) {
                    throw LCompilersException("ExternalSymbol cannot be resolved, the symbol '"
                        + original_name + "' was not found in the module '"
                        + module_name + "' (but the module was found)");
                }
            } else {
                throw LCompilersException("ExternalSymbol cannot be resolved, the symbol '"
                    + original_name + "' was not found in the module '"
                    + module_name + "' (but the module was found)");
            }
        } else if(ASR::symbol_t* enum_sym = enum_in_module(module_name, original_name)){ // External -> External in module -> points to internal enum symboltable
            ASR::Enum_t* enum_ = ASR::down_cast<ASR::Enum_t>(enum_sym);
            ExternalSymbol_t &xx = const_cast<ExternalSymbol_t&>(x);
            xx.m_external = enum_->m_symtab->get_symbol(x.m_original_name);;
            if(!xx.m_external) { 
                throw LCompilersException("Enumerator variable : '"+ original_name +"' not found, but enum symtab found.");
            }
        } else {
            if( attempt <= 1 ) {
                fixed_external_syms = false;
                return ;
            }
            throw LCompilersException("ExternalSymbol cannot be resolved, the module '"
                + module_name + "' was not found, so the symbol '"
                + original_name + "' could not be resolved");
        }
    }


};

} // namespace ASR

// Fix ExternalSymbol's symbol to point to symbols from `external_symtab`
// or from `unit`.
void fix_external_symbols(ASR::TranslationUnit_t &unit,
        SymbolTable &external_symtab) {
    ASR::FixExternalSymbolsVisitor e(external_symtab);
    for (int pass = 1; pass <= 3; pass++) {
        e.fixed_external_syms = true;
        e.attempt = (pass == 3) ? 2 : 1;
        e.visit_TranslationUnit(unit);
        if (e.fixed_external_syms) {
            break;
        }
    }
}

void fix_external_symbols(const std::vector<ASR::Module_t*> &modules,
        SymbolTable &external_symtab) {
    ASR::FixExternalSymbolsVisitor e(external_symtab);
    e.fixed_external_syms = true;
    e.attempt = 1;
    for (ASR::Module_t *m : modules) {
        e.visit_Module(*m);
    }
    if( !e.fixed_external_syms ) {
        e.attempt = 2;
        for (ASR::Module_t *m : modules) {
            e.visit_Module(*m);
        }
    }
}

ASR::asr_t* deserialize_asr(Allocator &al, const std::string &s,
        bool load_symtab_id, SymbolTable & /*external_symtab*/, uint32_t offset) {
    return deserialize_asr(al, s, load_symtab_id, offset);
}

ASR::asr_t* deserialize_asr(Allocator &al, const std::string &s,
        bool load_symtab_id, uint32_t offset) {
    ASRDeserializationVisitor v(al, s, load_symtab_id, offset);
    ASR::asr_t *node = v.deserialize_node();
    ASR::TranslationUnit_t *tu = ASR::down_cast2<ASR::TranslationUnit_t>(node);

    // Connect the `parent` member of symbol tables
    // Also set the `asr_owner` member correctly for all symbol tables
    ASR::fix_symbol_table_parents(*tu);

#if defined(WITH_LFORTRAN_ASSERT)
    diag::Diagnostics diagnostics;
    if (!asr_verify(*tu, false, diagnostics)) {
        std::cerr << diagnostics.render2();
        throw LCompilersException("Verify failed");
    };
 #endif

    return node;
}

namespace {

// Calls `visit_symbol_ref` of `Derived` for each reference to a symbol, and
// visits a type or an expression that several nodes share only once.
template <class Derived>
class SymbolRefVisitor : public ASR::BaseSymbolRefWalkVisitor<Derived> {
public:
    std::unordered_set<const ASR::ttype_t *> visited_ttypes;
    std::unordered_set<const ASR::expr_t *> visited_exprs;

    void visit_ttype(const ASR::ttype_t &x) {
        if (!visited_ttypes.insert(&x).second) return;
        ASR::BaseSymbolRefWalkVisitor<Derived>::visit_ttype(x);
    }

    void visit_expr(const ASR::expr_t &x) {
        if (!visited_exprs.insert(&x).second) return;
        ASR::BaseSymbolRefWalkVisitor<Derived>::visit_expr(x);
    }

    void visit_ArrayConstant(const ASR::ArrayConstant_t &x) {
        ASR::BaseSymbolRefWalkVisitor<Derived>::visit_ArrayConstant(x);
        if (x.m_data && ASRUtils::array_constant_stores_expr_ptrs(x.m_type)) {
            int64_t n_exprs = x.m_n_data / static_cast<int64_t>(sizeof(ASR::expr_t*));
            ASR::expr_t **exprs = static_cast<ASR::expr_t**>(x.m_data);
            for (int64_t i = 0; i < n_exprs; i++) {
                if (exprs[i] != nullptr) {
                    this->visit_expr(*exprs[i]);
                }
            }
        }
    }
};

class SymbolPointerRemapper : public SymbolRefVisitor<SymbolPointerRemapper> {
public:
    const std::unordered_map<ASR::symbol_t *, ASR::symbol_t *> &remap;

    explicit SymbolPointerRemapper(
            const std::unordered_map<ASR::symbol_t *, ASR::symbol_t *> &r)
        : remap(r) {}

    void visit_symbol_ref(ASR::symbol_t *&s) {
        auto it = remap.find(s);
        if (it != remap.end()) {
            s = it->second;
        }
    }
};

// Removes the symbols that something references from `candidates`.
class ReferencedSymbolRemover : public SymbolRefVisitor<ReferencedSymbolRemover> {
public:
    std::unordered_set<ASR::symbol_t *> &candidates;

    explicit ReferencedSymbolRemover(std::unordered_set<ASR::symbol_t *> &c)
        : candidates(c) {}

    void visit_symbol_ref(ASR::symbol_t *&s) {
        candidates.erase(s);
    }
};

// Collects the use-associated entities in `scope` and in the scopes nested in
// it that are not resolved yet, and that the module of `modules` they come
// from does not have.
void collect_missing_externals(SymbolTable &scope, SymbolTable &modules,
        std::unordered_set<ASR::symbol_t *> &missing) {
    for (auto &item : scope.get_scope()) {
        if (ASR::is_a<ASR::ExternalSymbol_t>(*item.second)) {
            ASR::ExternalSymbol_t *x = ASR::down_cast<ASR::ExternalSymbol_t>(item.second);
            if (x->m_external != nullptr || x->m_module_name == nullptr) {
                continue;
            }
            ASR::symbol_t *module = modules.get_symbol(x->m_module_name);
            if (module != nullptr && ASR::is_a<ASR::Module_t>(*module)
                    && ASR::down_cast<ASR::Module_t>(module)->m_symtab->find_scoped_symbol(
                        x->m_original_name, x->n_scope_names, x->m_scope_names) == nullptr) {
                missing.insert(item.second);
            }
        } else if (SymbolTable *nested = ASRUtils::symbol_symtab(item.second)) {
            collect_missing_externals(*nested, modules, missing);
        }
    }
}

} // namespace

void drop_unused_missing_externals(ASR::TranslationUnit_t &unit) {
    std::unordered_set<ASR::symbol_t *> missing;
    collect_missing_externals(*unit.m_symtab, *unit.m_symtab, missing);
    if (missing.empty()) return;
    ReferencedSymbolRemover remover(missing);
    remover.visit_TranslationUnit(unit);
    for (ASR::symbol_t *s : missing) {
        ASR::ExternalSymbol_t *x = ASR::down_cast<ASR::ExternalSymbol_t>(s);
        x->m_parent_symtab->erase_symbol(x->m_name);
    }
}

void remap_symbol_pointers(ASR::TranslationUnit_t &unit,
        const std::unordered_map<ASR::symbol_t *, ASR::symbol_t *> &remap) {
    if (remap.empty()) return;
    SymbolPointerRemapper remapper(remap);
    remapper.visit_TranslationUnit(unit);
}

void remap_symbol_pointers(ASR::symbol_t &sym,
        const std::unordered_map<ASR::symbol_t *, ASR::symbol_t *> &remap) {
    if (remap.empty()) return;
    SymbolPointerRemapper remapper(remap);
    remapper.visit_symbol(sym);
}

} // namespace LCompilers
