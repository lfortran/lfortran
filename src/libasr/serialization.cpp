#include <cstdint>
#include <map>
#include <string>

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


class ASRSerializationVisitor :
#ifdef WITH_LFORTRAN_BINARY_MODFILES
        public BinaryWriter,
#else
        public TextWriter,
#endif
        public ASR::SerializationBaseVisitor<ASRSerializationVisitor>
{
public:
    // A derived type's component types are one DAG. Writing each pointer in
    // full turns that DAG into a tree of size W^D in the module file.
    std::map<const ASR::ttype_t*, uint64_t> ttype_id;
    uint64_t next_ttype_id = 0;

    void write_bool(bool b) {
        if (b) {
            write_int8(1);
        } else {
            write_int8(0);
        }
    }

    // Each ttype is preceded by (is_ref, id). The id is recorded before the
    // body so a cycle emits a reference instead of recursing.
    void visit_ttype(const ASR::ttype_t &x) {
        auto it = ttype_id.find(&x);
        if (it != ttype_id.end()) {
            write_bool(true);
            write_int64(it->second);
            return;
        }
        uint64_t id = next_ttype_id++;
        ttype_id.emplace(&x, id);
        write_bool(false);
        write_int64(id);
        ASR::SerializationBaseVisitor<ASRSerializationVisitor>::visit_ttype(x);
    }

    void write_symbol(const ASR::symbol_t &x) {
        write_int64(symbol_parent_symtab(&x)->counter);
        write_int8(x.type);
        write_string(symbol_name(&x));
    }

    // Kind 16 and kind 10 RealConstants do not keep their value in m_r. A
    // double cannot hold binary128 or a host long double, so m_r packs a
    // pointer to arena bytes (real_constant_pack_r16 / real_constant_pack_r10
    // in asr_utils.h). That pointer is worthless once the module file is read
    // back, so write the payload itself. The kind is known here because
    // RealConstant serializes `type` before `r` (see serialization_overrides
    // in asdl_cpp.py). Kind 10's payload is sizeof(long double) bytes.
    void write_real(double r, ASR::ttype_t *type) {
        int64_t kind = ASRUtils::extract_kind_from_ttype_t(type);
        if (kind == 16) {
            const uint8_t *bytes = ASRUtils::real_constant_unpack_r16(r);
            for (int i = 0; i < 16; i++) {
                write_int8(bytes[i]);
            }
        } else if (kind == 10) {
            const uint8_t *bytes = ASRUtils::real_constant_unpack_r10(r);
            for (size_t i = 0; i < sizeof(long double); i++) {
                write_int8(bytes[i]);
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

    void visit_StringConstant(const ASR::StringConstant_t &x) {
        write_int8(x.base.type);
        write_int64(x.base.base.loc.first);
        write_int64(x.base.base.loc.last);

        int64_t len = 0;
        bool len_found = false;
        if (x.m_type && ASR::is_a<ASR::String_t>(*x.m_type)) {
            ASR::String_t* t = ASR::down_cast<ASR::String_t>(x.m_type);
            if (t->m_len && ASR::is_a<ASR::IntegerConstant_t>(*t->m_len)) {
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
};

std::string serialize(const ASR::asr_t &asr) {
    ASRSerializationVisitor v;
    v.write_int8(asr.type);
    v.visit_asr(asr);
    return v.get_str();
}

std::string serialize(const ASR::TranslationUnit_t &unit) {
    return serialize((ASR::asr_t&)(unit));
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
    std::map<uint64_t, ASR::asr_t*> ttype_by_id;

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

    // Counterpart of ASRSerializationVisitor::write_real(): rebuild the m_r
    // payload of a RealConstant. For kind 16 and kind 10 the payload bytes
    // are copied into the current allocator and their address is packed back
    // into m_r. Kind 10 is sizeof(long double) host long-double bytes.
    double read_real(ASR::ttype_t *type) {
        int64_t kind = ASRUtils::extract_kind_from_ttype_t(type);
        if (kind == 16) {
            uint8_t *bytes = static_cast<uint8_t*>(al.alloc(16));
            for (int i = 0; i < 16; i++) {
                bytes[i] = read_int8();
            }
            return ASRUtils::real_constant_pack_r16(bytes);
        } else if (kind == 10) {
            constexpr size_t n = sizeof(long double);
            uint8_t *bytes = static_cast<uint8_t*>(al.alloc(n));
            for (size_t i = 0; i < n; i++) {
                bytes[i] = read_int8();
            }
            return ASRUtils::real_constant_pack_r10(bytes);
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

    // The generated deserialize_*() allocates a fresh node. Children that see
    // this id while the body is still being read must observe that same
    // pointer, so the shell is published first and then overwritten.
    template <typename T>
    ASR::asr_t* alloc_ttype_shell() {
        T *n = al.make_new<T>();
        n->base.type = T::class_type;
        n->base.base.type = ASR::asrType::ttype;
        return (ASR::asr_t*) n;
    }

    template <typename T>
    ASR::asr_t* adopt_ttype(ASR::asr_t *shell, ASR::asr_t *filled) {
        *ASR::down_cast2<T>(shell) = *ASR::down_cast2<T>(filled);
        return shell;
    }

    ASR::asr_t* alloc_ttype_shell_for(ASR::ttypeType ty) {
        switch (ty) {
            case ASR::ttypeType::Integer: return alloc_ttype_shell<ASR::Integer_t>();
            case ASR::ttypeType::UnsignedInteger: return alloc_ttype_shell<ASR::UnsignedInteger_t>();
            case ASR::ttypeType::Real: return alloc_ttype_shell<ASR::Real_t>();
            case ASR::ttypeType::Complex: return alloc_ttype_shell<ASR::Complex_t>();
            case ASR::ttypeType::String: return alloc_ttype_shell<ASR::String_t>();
            case ASR::ttypeType::Logical: return alloc_ttype_shell<ASR::Logical_t>();
            case ASR::ttypeType::Set: return alloc_ttype_shell<ASR::Set_t>();
            case ASR::ttypeType::List: return alloc_ttype_shell<ASR::List_t>();
            case ASR::ttypeType::Tuple: return alloc_ttype_shell<ASR::Tuple_t>();
            case ASR::ttypeType::StructType: return alloc_ttype_shell<ASR::StructType_t>();
            case ASR::ttypeType::EnumType: return alloc_ttype_shell<ASR::EnumType_t>();
            case ASR::ttypeType::UnionType: return alloc_ttype_shell<ASR::UnionType_t>();
            case ASR::ttypeType::Dict: return alloc_ttype_shell<ASR::Dict_t>();
            case ASR::ttypeType::Pointer: return alloc_ttype_shell<ASR::Pointer_t>();
            case ASR::ttypeType::Allocatable: return alloc_ttype_shell<ASR::Allocatable_t>();
            case ASR::ttypeType::CPtr: return alloc_ttype_shell<ASR::CPtr_t>();
            case ASR::ttypeType::SymbolicExpression: return alloc_ttype_shell<ASR::SymbolicExpression_t>();
            case ASR::ttypeType::TypeParameter: return alloc_ttype_shell<ASR::TypeParameter_t>();
            case ASR::ttypeType::Array: return alloc_ttype_shell<ASR::Array_t>();
            case ASR::ttypeType::FunctionType: return alloc_ttype_shell<ASR::FunctionType_t>();
            case ASR::ttypeType::Reference: return alloc_ttype_shell<ASR::Reference_t>();
        }
        throw LCompilersException("Unknown type in deserialize_ttype()");
    }

    ASR::asr_t* read_ttype_body(ASR::ttypeType ty, ASR::asr_t *shell) {
        switch (ty) {
            case ASR::ttypeType::Integer: return adopt_ttype<ASR::Integer_t>(shell, deserialize_Integer());
            case ASR::ttypeType::UnsignedInteger: return adopt_ttype<ASR::UnsignedInteger_t>(shell, deserialize_UnsignedInteger());
            case ASR::ttypeType::Real: return adopt_ttype<ASR::Real_t>(shell, deserialize_Real());
            case ASR::ttypeType::Complex: return adopt_ttype<ASR::Complex_t>(shell, deserialize_Complex());
            case ASR::ttypeType::String: return adopt_ttype<ASR::String_t>(shell, deserialize_String());
            case ASR::ttypeType::Logical: return adopt_ttype<ASR::Logical_t>(shell, deserialize_Logical());
            case ASR::ttypeType::Set: return adopt_ttype<ASR::Set_t>(shell, deserialize_Set());
            case ASR::ttypeType::List: return adopt_ttype<ASR::List_t>(shell, deserialize_List());
            case ASR::ttypeType::Tuple: return adopt_ttype<ASR::Tuple_t>(shell, deserialize_Tuple());
            case ASR::ttypeType::StructType: return adopt_ttype<ASR::StructType_t>(shell, deserialize_StructType());
            case ASR::ttypeType::EnumType: return adopt_ttype<ASR::EnumType_t>(shell, deserialize_EnumType());
            case ASR::ttypeType::UnionType: return adopt_ttype<ASR::UnionType_t>(shell, deserialize_UnionType());
            case ASR::ttypeType::Dict: return adopt_ttype<ASR::Dict_t>(shell, deserialize_Dict());
            case ASR::ttypeType::Pointer: return adopt_ttype<ASR::Pointer_t>(shell, deserialize_Pointer());
            case ASR::ttypeType::Allocatable: return adopt_ttype<ASR::Allocatable_t>(shell, deserialize_Allocatable());
            case ASR::ttypeType::CPtr: return adopt_ttype<ASR::CPtr_t>(shell, deserialize_CPtr());
            case ASR::ttypeType::SymbolicExpression: return adopt_ttype<ASR::SymbolicExpression_t>(shell, deserialize_SymbolicExpression());
            case ASR::ttypeType::TypeParameter: return adopt_ttype<ASR::TypeParameter_t>(shell, deserialize_TypeParameter());
            case ASR::ttypeType::Array: return adopt_ttype<ASR::Array_t>(shell, deserialize_Array());
            case ASR::ttypeType::FunctionType: return adopt_ttype<ASR::FunctionType_t>(shell, deserialize_FunctionType());
            case ASR::ttypeType::Reference: return adopt_ttype<ASR::Reference_t>(shell, deserialize_Reference());
        }
        throw LCompilersException("Unknown type in deserialize_ttype()");
    }

    // Counterpart of ASRSerializationVisitor::visit_ttype().
    ASR::asr_t* deserialize_ttype() {
        bool is_ref = read_bool();
        uint64_t id = read_int64();
        if (is_ref) {
            auto it = ttype_by_id.find(id);
            if (it == ttype_by_id.end()) {
                throw LCompilersException(
                    "Deserialization failed: type id "
                    + std::to_string(id) + " is not defined");
            }
            return it->second;
        }
        if (ttype_by_id.find(id) != ttype_by_id.end()) {
            throw LCompilersException(
                "Deserialization failed: type id "
                + std::to_string(id) + " is defined twice");
        }
        uint8_t t = read_int8();
        ASR::ttypeType ty = static_cast<ASR::ttypeType>(t);
        ASR::asr_t *shell = alloc_ttype_shell_for(ty);
        ttype_by_id.emplace(id, shell);
        return read_ttype_body(ty, shell);
    }

    ASR::symbol_t *read_symbol() {
        uint64_t symtab_id = read_int64();
        uint64_t symbol_type = read_int8();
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
        }
        ASR::symbol_t *sym = symtab->get_symbol(symbol_name);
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


    FixExternalSymbolsVisitor(SymbolTable &symtab) : external_symtab{&symtab},
    attempt{0}, fixed_external_syms{true} {}

    void visit_TranslationUnit(const TranslationUnit_t &x) {
        global_symtab = x.m_symtab;
        for (auto &a : x.m_symtab->get_scope()) {
            this->visit_symbol(*a.second);
        }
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
        if (startswith(module_name, "lfortran_intrinsic_iso")) {
            module_name = module_name.substr(19);
        }

        if (global_symtab->get_symbol(module_name) != nullptr) {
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
        } else if (external_symtab->get_symbol(module_name) != nullptr) {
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
            ASR::symbol_t* m_sym = ASRUtils::symbol_get_past_external(
                                    current_scope->resolve_symbol(module_name));
            if( !m_sym ) {
                fixed_external_syms = false;
                return ;
            }

            symbol_t *sym = nullptr;
            if( ASR::is_a<ASR::Struct_t>(*m_sym) ) {
                Struct_t *m = down_cast<Struct_t>(m_sym);
                sym = m->m_symtab->find_scoped_symbol(original_name,
                        x.n_scope_names, x.m_scope_names);
            } else if( ASR::is_a<ASR::Enum_t>(*m_sym) ) {
                Enum_t *m = down_cast<Enum_t>(m_sym);
                sym = m->m_symtab->find_scoped_symbol(original_name,
                        x.n_scope_names, x.m_scope_names);
            } else if( ASR::is_a<ASR::Function_t>(*m_sym) ) {
                Function_t *m = down_cast<Function_t>(m_sym);
                sym = m->m_symtab->find_scoped_symbol(original_name,
                        x.n_scope_names, x.m_scope_names);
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
    e.fixed_external_syms = true;
    e.attempt = 1;
    e.visit_TranslationUnit(unit);
    if( !e.fixed_external_syms ) {
        e.attempt = 2;
        e.visit_TranslationUnit(unit);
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

} // namespace LCompilers
