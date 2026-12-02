# len_member

A component whose type depends on the length type parameters of its derived
type.

## Declaration

### Syntax

```text
len_member = (identifier name, ttype type)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `name` | the name of the component, one of the `members` of the [Struct](../symbol_nodes/Struct.md). |
| `type` | the declared type of the component. Its bounds, its character length or the `len_values` of a nested [StructType](../type_nodes/StructType.md) refer to the length type parameters of the type, as [Var](../expression_nodes/Var.md) nodes of their member [Variable](../symbol_nodes/Variable.md)s, or of an [ExternalSymbol](../symbol_nodes/ExternalSymbol.md) in the symbol table of the type for a parameter inherited from the parent type. |

### Return values

None.

## Description

The `len_members` of a [Struct](../symbol_nodes/Struct.md) list every
component whose declared type depends on a length type parameter, such as
`real :: x(n)` or `character(len=n) :: s` in a type with `integer, len :: n`,
and every component that is an object of a derived type with length type
parameters.

The size of such a component differs from one object to another, so the
member [Variable](../symbol_nodes/Variable.md) of the component does not have
the declared type. It has a storage type: an array is an
[Allocatable](../type_nodes/Allocatable.md) array of deferred shape, a string
an [Allocatable](../type_nodes/Allocatable.md) string of `DeferredLength`, and
a nested object a [StructType](../type_nodes/StructType.md) without
`len_values`. Whenever an object of the type is created, its length type
parameters are set and each of these components is allocated with the
declared type, evaluated with the values of the parameters of that object.
Copying, finalizing and deallocating the object then treat the component like
any other allocatable component.

## Examples

The component `x` of `type :: vec(n)` declared `real :: x(n)`:

```clojure
(len_member
  :name "x"
  :type (Array
    :type (Real
      :kind 4
    )
    :dims [
      (dimension
        :start (IntegerConstant
          :n 1
          :type (Integer
            :kind 4
          )
          :intboz_type :Decimal
        )
        :length (Var
          :v (SymbolRef 2 "n")
        )
      )
    ]
    :physical_type :PointerArray
    :memory_space :Global
  )
)
```

It comes from this complete ASR text document:

```{literalinclude} ../../examples/struct_len_params.asr
:language: clojure
```

## See Also

[Struct](../symbol_nodes/Struct.md), [StructType](../type_nodes/StructType.md), [type_param_value](type_param_value.md), [Allocatable](../type_nodes/Allocatable.md)
