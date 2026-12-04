#include <algorithm>
#include <cstdint>
#include <unordered_set>
#include <vector>

#include <libasr/asr_type_table.h>
#include <libasr/asr_type_intern_visitor.h>

namespace LCompilers::ASR {

namespace {

// The interned types of one allocator. Equal types (ttype_intern_equal) are
// one node, so a type is compared by pointer and stored once.
struct TypeTable : public Allocator::Attachment {
    struct Entry {
        ttype_t *t;
        uint64_t hash;
    };
    struct EntryHash {
        size_t operator()(const Entry &e) const { return e.hash; }
    };
    struct EntryEqual {
        bool operator()(const Entry &a, const Entry &b) const {
            return a.hash == b.hash && ttype_intern_equal(a.t, b.t);
        }
    };
    std::vector<ttype_t*> types;
    std::unordered_set<Entry, EntryHash, EntryEqual> index;
    // The number of TypeInterningPause objects that exist.
    size_t paused = 0;
};

TypeTable &type_table(Allocator &al) {
    if (al.type_table == nullptr) {
        al.type_table = new TypeTable();
    }
    return *static_cast<TypeTable*>(al.type_table);
}

} // namespace

ttype_t* intern_ttype(Allocator &al, const ttype_t *candidate) {
    if (!ttype_internable(candidate)) {
        return ttype_heap_copy(al, candidate);
    }
    TypeTable &table = type_table(al);
    if (table.paused > 0) {
        return ttype_heap_copy(al, candidate);
    }
    uint64_t hash = ttype_intern_hash(candidate);
    auto it = table.index.find({const_cast<ttype_t*>(candidate), hash});
    if (it != table.index.end()) {
        return it->t;
    }
    // The copy owns its arrays, strings and constants, so the caller may
    // reuse or change what `candidate` points to.
    ttype_t *t = ttype_intern_copy(al, candidate);
    table.types.push_back(t);
    t->intern_id = static_cast<uint32_t>(table.types.size());
    t->intern_hash = static_cast<uint32_t>(hash);
    table.index.insert({t, hash});
    return t;
}

ttype_t* ttype_mutable_copy(Allocator &al, const ttype_t *t) {
    return ttype_mutable_copy_impl(al, t);
}

ttype_t* intern_ttype_node(Allocator &al, ttype_t *t) {
    if (t->intern_id != 0 || !ttype_internable(t)) {
        return t;
    }
    return intern_ttype(al, t);
}

ttype_t* intern_ttype_tree(Allocator &al, ttype_t *t) {
    return ttype_intern_tree_impl(al, t, intern_ttype_node);
}

bool ttype_is_own_interned(Allocator &al, const ttype_t *t) {
    if (t->intern_id == 0 || al.type_table == nullptr) {
        return false;
    }
    TypeTable &table = type_table(al);
    return table.paused == 0 && t->intern_id <= table.types.size()
        && table.types[t->intern_id - 1] == t;
}

TypeInterningPause::TypeInterningPause(Allocator &al) : al(al) {
    type_table(al).paused++;
}

TypeInterningPause::~TypeInterningPause() {
    type_table(al).paused--;
}

} // namespace LCompilers::ASR
