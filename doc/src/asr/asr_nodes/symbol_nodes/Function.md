# Function

A function or a subroutine, with or without a body.

## Declaration

### Syntax

```text
Function(symbol_table symtab, identifier name,
    ttype function_signature, identifier* dependencies, expr* args,
    stmt* body, expr? return_var, access access, bool deterministic,
    bool side_effect_free, string? module_file, gpu_kernel_layout? gpu,
    interface_body? interface_body, location start_name, location end_name)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `symtab` | the symbol table of the procedure: its dummy arguments, its result variable and its local variables. |
| `name` | the name of the procedure. |
| `function_signature` | a [FunctionType](../type_nodes/FunctionType.md) giving the argument types, the result type (`nil` for a subroutine), the ABI and the attributes (`elemental`, `pure`, `module`, ...). |
| `dependencies` | the names of the symbols the body refers to. |
| `args` | the dummy arguments, as [Var](../expression_nodes/Var.md) expressions pointing into `symtab`. The order is the calling order. |
| `body` | the statements of the procedure. Empty for an interface (`deftype=Interface`) and for an external procedure. |
| `return_var` | the result variable of a function, as a `Var`; `nil` for a subroutine. |
| `access` | `Public` or `Private`, from the module's access specification. |
| `deterministic` | `true` when the procedure returns the same result and outputs for the same arguments: no reads or writes of mutable non-local, module, host-associated, `Save`, `Threadprivate`, or `CommonBlock` state, no I/O, no `Stop`/`ErrorStop`, no `Allocate`/`Deallocate`, and no non-deterministic or impure calls. |
| `side_effect_free` | `true` when a call has no observable effects outside its return value and non-`Intent(In)` dummy arguments: no writes to mutable non-local, `Save`, `Threadprivate`, or `CommonBlock` state, no I/O, no `Stop`/`ErrorStop`, no `Allocate`/`Deallocate`, and no impure calls. |
| `module_file` | the module file the procedure was loaded from, when it was; `nil` otherwise. |
| `gpu` | the finalized GPU kernel layout, or `nil`. Records buffer and scalar bindings, workspace extents and parameters, and the device call graph. |
| `interface_body` | facts about an interface body (`deftype=Interface`), or `nil`. See [interface_body](../helper_nodes/interface_body.md). |
| `start_name` | the source span of the name in the `function` or `subroutine` statement. |
| `end_name` | the source span of the name in the matching `end` statement. |

### Return values

None.

## Description

One constructor represents both Fortran functions and Fortran subroutines. A
subroutine is a **Function** whose `return_var` is `nil` and whose
`function_signature` has no `return_var_type`; it is called by
[SubroutineCall](../statement_nodes/SubroutineCall.md) rather than by
[FunctionCall](../expression_nodes/FunctionCall.md).

The dummy arguments appear twice: in `symtab`, which owns the
[Variable](Variable.md) symbols, and in `args`, which fixes their order. The
result variable of a function is likewise owned by `symtab`, with
`intent=ReturnVar`, and referenced by `return_var`.

A nonallocatable, nonpointer character dummy (a scalar, or an explicit-shape
or assumed-size array) of a procedure without BIND(C) is passed as a pointer
to its data, with the length of the actual (the element length of an array)
passed by value in a hidden argument, as gfortran does. The
`string_length_arguments` pass makes this explicit: it gives each such dummy an
`integer(8), value, intent(in)` dummy after all the other dummies, in the order
of the character dummies, makes it the `len` of an assumed-length dummy, and
appends the lengths of the actuals to every call. Afterwards ASR verification
requires every such dummy to have its hidden dummy and every call to pass it.
`ASRUtils::is_string_dummy_with_hidden_length()` says which dummies these are;
a code generator passes them as their data pointer alone.

`deterministic` and `side_effect_free` are computed by the frontend during
AST-to-ASR translation (including fixed-point propagation across direct calls)
and carried across module boundaries in `.mod` files. For interfaces, external
procedures, or any procedure whose body cannot be proved to satisfy these
properties, the frontend must leave `deterministic` as `false` (and
`side_effect_free` as `false` unless declared `pure`/`elemental`). ASR
verification enforces that `Implementation` procedures with `deterministic` or
`side_effect_free` set do not contain contradicting persistent storage, I/O,
`Stop`, or forbidden non-local accesses.

Only a kernel may own `gpu` metadata. It is produced after shared array and
procedure lowering, before host launch expansion. Runtime workspace extents
are expressions over the original kernel arguments; the host evaluates each
once and passes the result in an additional scalar argument. The device uses
that same scalar for its workspace slice. Buffer order and device-procedure
identity are explicit rather than inferred from generated names.

ASR verification checks binding identities, ranks, workspace slots, extent
dependencies and the ordered device-call closure. Absent optional aggregate
metadata is omitted from readable ASR, so ordinary procedures retain their
existing text representation.

## Examples

An ASR text document that uses it:

```{literalinclude} ../../examples/function.asr
:language: clojure
```

## See Also

[Module](Module.md), [Variable](Variable.md), [FunctionCall](../expression_nodes/FunctionCall.md), [SubroutineCall](../statement_nodes/SubroutineCall.md), [FunctionType](../type_nodes/FunctionType.md)
