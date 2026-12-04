#ifndef LIBASR_ASR_TYPE_TABLE_H
#define LIBASR_ASR_TYPE_TABLE_H

#include <libasr/asr.h>

// Interned ASR types. The generated ttype constructors (ASR::make_Integer_t()
// and so on) return one shared node for equal types when a type contains
// only values: interned child types, and expressions that are absent or
// integer constants. Such a node must never be changed in place; build a new
// type instead. asr_verify reports an interned type that was changed.

namespace LCompilers::ASR {

// A copy of `t` that is not interned, for code that sets the fields of a type
// one at a time. Its arrays (such as the dimensions) are its own; its child
// types and expressions are those of `t`. Pass it to intern_ttype_node() once
// it is complete.
ttype_t* ttype_mutable_copy(Allocator &al, const ttype_t *t);

// The interned node equal to `t` if `t` can be interned, otherwise `t`.
ttype_t* intern_ttype_node(Allocator &al, ttype_t *t);

// Like intern_ttype_node(), after replacing each child type of `t` that is
// not interned by intern_ttype_tree() of it. For a type built by
// ttype_mutable_copy() or duplicate_type_mutable() and then changed.
ttype_t* intern_ttype_tree(Allocator &al, ttype_t *t);

// While one exists for `al`, the constructors do not intern new types, so
// the caller may still write through pointers into the arrays it passed to
// them (a bound that is computed later, for example).
class TypeInterningPause {
    Allocator &al;
public:
    explicit TypeInterningPause(Allocator &al);
    ~TypeInterningPause();
    TypeInterningPause(const TypeInterningPause&) = delete;
    TypeInterningPause& operator=(const TypeInterningPause&) = delete;
};

} // namespace LCompilers::ASR

#endif // LIBASR_ASR_TYPE_TABLE_H
