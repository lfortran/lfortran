#include <cstdint>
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


class ASRSerializationVisitor :
#ifdef WITH_LFORTRAN_BINARY_MODFILES
        public BinaryWriter,
#else
        public TextWriter,
#endif
        public ASR::SerializationBaseVisitor<ASRSerializationVisitor>
{
public:
    // Types form a DAG, and equal (interned) types are one node, so each
    // node is written once and then referred to by its number.
    std::unordered_map<const ASR::ttype_t*, uint64_t> ttype_id;
    uint64_t next_ttype_id = 0;
    // Strings and symbol references are numbered in the order they are
    // first written; a later occurrence is written as its number.
    std::unordered_map<std::string, uint64_t> string_id;
    std::unordered_map<const ASR::symbol_t*, uint64_t> symbol_id;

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

    // A symbol reference is written as 2*n+1 if it is the reference
    // numbered n, and otherwise as twice the id of the symbol's symbol
    // table, its kind and its name.
    void write_symbol(const ASR::symbol_t &x) {
        auto it = symbol_id.find(&x);
        if (it != symbol_id.end()) {
            write_int64(2*it->second + 1);
            return;
        }
        symbol_id.emplace(&x, symbol_id.size());
        write_int64(2*static_cast<uint64_t>(symbol_parent_symtab(&x)->counter));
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
        write_location(x.base.base.loc);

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
    // The types read so far, by number; nullptr while a type is being read.
    std::vector<ASR::asr_t*> ttype_by_id;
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

// The value of a defined assignment is the second argument of its call, but
// the module file stores them as two copies. Make them one node again.
class ShareDefinedAssignmentValueVisitor :
    public BaseWalkVisitor<ShareDefinedAssignmentValueVisitor>
{
public:
    void visit_Assignment(const Assignment_t &x) {
        BaseWalkVisitor<ShareDefinedAssignmentValueVisitor>::visit_Assignment(x);
        if (x.m_overloaded == nullptr || !is_a<SubroutineCall_t>(*x.m_overloaded)) {
            return;
        }
        SubroutineCall_t* call = down_cast<SubroutineCall_t>(x.m_overloaded);
        if (call->n_args != 2 || call->m_args[1].m_value == nullptr) {
            return;
        }
        // The value may be in an ArrayBroadcast or cast, the argument in a cast or substring.
        expr_t** value = &const_cast<Assignment_t&>(x).m_value;
        if (is_a<ArrayBroadcast_t>(**value)) {
            value = &down_cast<ArrayBroadcast_t>(*value)->m_array;
        }
        while (is_a<ArrayPhysicalCast_t>(**value)) {
            value = &down_cast<ArrayPhysicalCast_t>(*value)->m_arg;
        }
        expr_t* shared = nullptr;
        for (expr_t* arg = call->m_args[1].m_value; arg != nullptr; ) {
            if (arg->type == (*value)->type) {
                shared = arg;
            }
            if (is_a<ArrayPhysicalCast_t>(*arg)) {
                arg = down_cast<ArrayPhysicalCast_t>(arg)->m_arg;
            } else if (is_a<StringPhysicalCast_t>(*arg)) {
                arg = down_cast<StringPhysicalCast_t>(arg)->m_arg;
            } else if (is_a<StringSection_t>(*arg)) {
                arg = down_cast<StringSection_t>(arg)->m_arg;
            } else {
                arg = nullptr;
            }
        }
        if (shared != nullptr) {
            *value = shared;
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
    ASR::ShareDefinedAssignmentValueVisitor share_values;
    share_values.visit_TranslationUnit(*tu);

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
