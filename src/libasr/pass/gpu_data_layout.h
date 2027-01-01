#ifndef LIBASR_PASS_GPU_DATA_LAYOUT_H
#define LIBASR_PASS_GPU_DATA_LAYOUT_H

#include <libasr/asr.h>
#include <string>
#include <vector>

namespace LCompilers {

// How one component of a derived-type kernel argument reaches the device.
//
// A kernel carries its own copy of every derived-type definition it uses,
// so the component the kernel layout names and the component a launch site
// has to read out of the caller's variable are two `Variable_t` of one
// name in two copies of one type. This pairs them up, and is the single
// answer to what the component's elements are, how many dimensions they
// are indexed by, and which kernel arguments carry the component's data,
// its per-element offsets and its per-element extents.
struct GpuComponentLayout {
    // The component in the definition asked for -- the launch's copy when
    // one was named, the kernel's own otherwise.
    ASR::symbol_t *component = nullptr;
    // Its type with the allocatable wrapper taken off, and the type of one
    // element of it.
    ASR::ttype_t *type = nullptr;
    ASR::ttype_t *element_type = nullptr;
    // The definition of the element type, when the elements are themselves
    // of a derived type.
    ASR::Struct_t *element_struct = nullptr;
    size_t rank = 0;
    bool allocatable = false;
    // A derived type with no data members occupies no bytes on the host and
    // one byte in the device languages, so its elements are sized to stay
    // addressable and never copied.
    bool element_is_empty = false;
    // The kernel arguments backing it: the elements' data laid end to end,
    // where each element's component starts, and how far each one runs.
    const ASR::gpu_kernel_argument_t *data = nullptr;
    const ASR::gpu_kernel_argument_t *offsets = nullptr;
    const ASR::gpu_kernel_argument_t *sizes = nullptr;

    std::string name() const;
};

// Whether the device layout of a derived-type kernel argument hands this
// component over as a device buffer of its own, rather than storing it
// inline in the element. See `gpu_decomposed_components`.
bool gpu_component_is_decomposed(ASR::symbol_t *component);

// Whether the device layout of a derived-type kernel argument carries this
// component as the host's bytes without giving them a meaning: an
// allocatable scalar component, whose host representation is a pointer to
// the value (and its length, for a character). The device copy of the
// variable keeps these bytes so that the components after it sit where the
// host put them, and copies them back unchanged; the kernel must not read
// or write the component itself. See `gpu_opaque_component_words`.
bool gpu_component_is_opaque(ASR::symbol_t *component);

// The number of 64-bit words the host representation of a component takes:
// an array is its inline descriptor, a character is a pointer and a length,
// any other allocatable component is a pointer. This is what the device declares in place of a
// component it does not interpret -- an opaque component or a decomposed
// one, whose data is handed over in buffers of its own.
size_t gpu_opaque_component_words(ASR::symbol_t *component);

// What `gpu_decomposed_components` records about one component, for a
// caller holding the component and not the type it belongs to.
GpuComponentLayout gpu_component_layout(ASR::symbol_t *component);

// The components of `definition` that a derived-type kernel argument's
// device layout hands over as device buffers of their own, in the order
// they are laid out: the components it inherits first, then its own.
//
// This is where the GPU path decides which components are decomposed.
// Widening it -- to an allocatable scalar component, a pointer component,
// or an allocatable component of an allocatable component -- is a change
// here and in what the launch and the emitters make of a descriptor,
// rather than in each place that walks a derived type of its own accord.
std::vector<GpuComponentLayout> gpu_decomposed_components(
    ASR::Struct_t *definition);

// Whether a derived-type kernel argument of type `definition` may hold a
// deferred-length character component that the device layout would hand
// over as a device buffer of its own: one of `definition`'s decomposed
// components, or one of a derived-type component that is neither opaque
// nor a pointer, stored inline or decomposed, followed recursively. This
// follows every derived-type component the layout may walk, and also the
// components of a decomposed one, which the layout does not hand over (a
// type like that is not offloaded with a constant-length string in their
// place either). Each such buffer becomes a kernel parameter of the
// component's type without its Allocatable wrapper, which a
// deferred-length string cannot be declared with, so the GPU path declines
// the argument instead (gpu_offload.cpp, gpu_kernel_parameter_decline).
bool gpu_struct_hands_over_deferred_length_string(ASR::Struct_t *definition);

// The components of `variable`'s derived type that `layout` hands over as
// device buffers of their own, in the order the layout lists them.
//
// `in_struct`, when given, is the definition the components are taken
// from: a launch site holds the caller's copy of the type, not the
// kernel's, and reads the component out of that one.
std::vector<GpuComponentLayout> gpu_component_layouts(
    const ASR::gpu_kernel_layout_t &layout, ASR::symbol_t *variable,
    ASR::Struct_t *in_struct = nullptr);

ASR::Struct_t* gpu_struct_definition(ASR::symbol_t *symbol);
void gpu_collect_data_members(ASR::Struct_t *type,
    std::vector<ASR::symbol_t*> &members);
bool gpu_struct_has_allocatable_parts(ASR::symbol_t *symbol);
ASR::ttype_t* gpu_size_of_type_argument(Allocator &al, ASR::expr_t *value,
    ASR::ttype_t *type);

} // namespace LCompilers

#endif
