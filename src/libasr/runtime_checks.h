#ifndef LIBASR_RUNTIME_CHECKS_H
#define LIBASR_RUNTIME_CHECKS_H

#include <libasr/asr.h>
#include <libasr/containers.h>

namespace LCompilers {

// Bounds checking is a property of the compilation, read by every place
// that builds an index. The frontend and the pass manager set it for the
// duration of their work and restore the previous value afterwards.
bool runtime_bounds_checking();
void set_runtime_bounds_checking(bool enabled);

struct RuntimeBoundsChecking {
    bool saved;
    explicit RuntimeBoundsChecking(bool enabled) : saved(runtime_bounds_checking()) {
        set_runtime_bounds_checking(enabled);
    }
    ~RuntimeBoundsChecking() {
        set_runtime_bounds_checking(saved);
    }
};

namespace ASRUtils {

// True when an element reference with these fields is one the builder
// below attaches a check to. A section, an array subscript, an index that
// is not safe to evaluate twice, and a physical type other than a
// descriptor or a data array are left alone.
bool element_runtime_check_expected(ASR::expr_t *base,
        const ASR::array_index_t *args, size_t n_args, ASR::ttype_t *item_type,
        ASR::expr_t *value, bool in_bounds);

// The checks that belong to this element: an unallocated check for an
// allocatable descriptor that is not polymorphic, then one bounds check
// per dimension. Empty when bounds checking is off, the element is known
// to be in bounds or folded, or `element_runtime_check_expected` is false.
// The index expressions are the ones in `args`, so the check and the
// element read the same subscript.
void build_element_runtime_checks(Allocator &al, ASR::expr_t *base,
        const ASR::array_index_t *args, size_t n_args, ASR::ttype_t *item_type,
        ASR::expr_t *value, bool in_bounds, Vec<ASR::stmt_t*> &checks);

// `make_ArrayItem_t` plus the element check, when bounds checking is on.
ASR::asr_t *make_ArrayItem_t_checked(Allocator &al, const Location &loc,
        ASR::expr_t *v, ASR::array_index_t *args, size_t n_args,
        ASR::ttype_t *type, ASR::arraystorageType storage_format,
        ASR::expr_t *value, bool in_bounds);

// The subscripts of `item` were replaced after its checks were built.
// Those checks still name the previous subscripts, so they are built
// again from the subscripts the element has now.
void rebuild_element_runtime_checks(Allocator &al, ASR::ArrayItem_t *item);

// True when a check on `item` names a function call as the array itself.
// That call is shared with the bound and the source span, so a pass that
// walks every expression would evaluate it once per use. A call that is
// only the index is not this: the check already evaluates that index
// once, and building the check again would drop it, because a call is
// not a safe subscript.
bool element_checks_name_array_call(const ASR::ArrayItem_t *item);

// The RuntimeCheck statements a DebugCheckArrayBounds node used to become.
// An allocatable descriptor that is not a move assignment is tested for
// allocation first. A move assignment wraps the shape checks in
// `if (allocated(target))`.
void append_shape_runtime_checks(Allocator &al, const Location &loc,
        ASR::expr_t *target, ASR::expr_t **components, size_t n_components,
        ASR::array_extent_check_t *extent_checks, size_t n_extent_checks,
        bool move_allocation, bool scalar_rhs, Vec<ASR::stmt_t*> &out);

// Attaches checks to elements that a pass made checkable after they were
// built: a dimension length that was a call and is now a variable, for
// example. An unallocated check whose array is no longer an allocatable
// descriptor is removed: a later pass may have promoted that array, and
// allocated() on a plain array is not the check.
void fill_missing_element_runtime_checks(Allocator &al,
        ASR::TranslationUnit_t &unit);

} // namespace ASRUtils

} // namespace LCompilers

#endif
