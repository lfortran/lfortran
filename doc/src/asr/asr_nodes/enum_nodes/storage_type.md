# storage_type

How a variable's storage behaves.

## Declaration

### Syntax

```text
storage_type = Default | Save | Parameter | Threadprivate | Association | ResultArgument | HostAssociated | TemporaryValue
```

### Values

| Value | Meaning |
|----------|-------------|
| `Default` | storage lasting as long as the scope it is declared in. |
| `Save` | the `save` attribute: the variable keeps its value between calls, so it is allocated statically. |
| `Parameter` | a named constant. Its `value` is required and is substituted wherever the name is used, so it needs no storage at all. |
| `Threadprivate` | the `save` attribute with a separate persistent instance for each thread. |
| `Association` | a scalar construct-local data alias, bound once by `Associate`; owns no payload or wrapper storage. |
| `ResultArgument` | caller-provided storage for a function result lowered to an output dummy argument. |
| `HostAssociated` | no storage of its own: the variable of the host that its `symbolic_value` designates. |
| `TemporaryValue` | local compiler storage holding a copy of a value rather than a Fortran variable; its owned memory is freed without calling `FINAL` subroutines. |

### Return values

None. An enumeration value is not evaluated.

## Description

A `Parameter` requires the [Variable](../symbol_nodes/Variable.md) to have a
folded `value`: a named constant with no value could not be used in a constant
expression.

`Threadprivate` represents an OpenMP `threadprivate` directive processed with
`--openmp`. It is given to a module variable, a variable of a main program or
a variable with the `save` attribute (from a SAVE attribute or statement, or
implied by its initialization in a declaration or a DATA statement), once the
specification part of its scoping unit has been processed. It replaces the `Save` marker while retaining the variable's
lifetime and declaration initializer, and is preserved in module files. The
`openmp` pass moves such a variable of a procedure, a BLOCK or a main program
into the translation unit as a private global, so that the procedures it
outlines from parallel regions refer to it directly. LLVM emits thread-local
globals, including imported declarations. The C and C++ backends report this
storage as unsupported. A common block is threadprivate through the storage
of its [CommonBlock](../symbol_nodes/CommonBlock.md) view, while its variables
keep `Default` or `Save` storage.

`Association` separates the reference representation of a SELECT TYPE associate
name from source POINTER and ALLOCATABLE attributes. Its type has neither
qualifier; `intent=In` records a nondefinable selector and `target_attr` records
the selector's TARGET/POINTER eligibility. It has no initializer, is bound
exactly once in its own executable scope, and is never finalized by that scope.
Concrete narrowing is checked against the enclosing nominal type guard.

`ResultArgument` is recorded when return-value lowering converts a result
variable into a dummy argument. It preserves the result's provenance through
symbol copying, rather than inferring it from argument position or shape.
Verification requires the variable to be a dummy of a procedure with no
`return_var`, and its intent to be `Out` or `InOut`. Alias analysis must not
give this caller-provided result storage the ordinary dummy-argument noalias
promise; it can overlap other arguments through result temporaries.

`HostAssociated` is given by the `nested_vars` pass to a local variable of an
internal procedure that stands for a variable of its host (see "Host
Association" in the design document). Its `symbolic_value` is a
[StructInstanceMember](../expression_nodes/StructInstanceMember.md) of a
member of [Reference](../type_nodes/Reference.md) type of the frame dummy
argument of its own procedure (in a thunk that a procedure value of an
internal procedure names, of the frame slot of its host: a `Save` pointer to
the frame), and its type is that of the designated variable. It is bound when the procedure is entered, before any other
declaration is evaluated, like a dummy argument associated by reference, so
it may have a type otherwise allowed only for a dummy argument. Nothing
allocates, initializes, finalizes or deallocates it: the host owns the
storage. The verifier requires such a variable to be a local variable of a
procedure, without a `value`, and not a dummy argument.

`TemporaryValue` is given to a compiler-generated local temporary that holds a
copy of a value rather than a Fortran variable of its own, such as the
parenthesized value `(x2)` passed to a defined assignment (F2023 15.4.3.4.3).
Its lifetime is that of `Default` storage, and deallocation and scope exit free
the memory it owns (including allocatable components and dynamic-type storage)
without invoking user `FINAL` subroutines (F2018 7.5.6.3). The verifier
requires it to be a plain local variable without an initializer, common block,
or codimensions.

## See Also

[Variable](../symbol_nodes/Variable.md), [IntegerConstant](../expression_nodes/IntegerConstant.md)
