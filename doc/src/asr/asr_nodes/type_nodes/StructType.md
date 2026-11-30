# StructType

The type of a derived type object.

## Declaration

### Syntax

```text
StructType(ttype* data_member_types, ttype* member_function_types,
    bool is_cstruct, bool is_unlimited_polymorphic,
    type_param_value* len_values)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `data_member_types` | the types of the data components, in the order the [Struct](../symbol_nodes/Struct.md) lists them in `members`. |
| `member_function_types` | the types of the type-bound procedures. |
| `is_cstruct` | `true` for a type that must be laid out the way C would lay it out, as for `bind(c)`. |
| `is_unlimited_polymorphic` | `true` for `class(*)`, which may hold a value of any type. |
| `len_values` | the values of all length type parameters of the type, those of the parent type first, as [type_param_value](../helper_nodes/type_param_value.md)s; empty when they are not known statically. |

### Return values

None. A type is not evaluated.

## Description

The definition of a derived type is the [Struct](../symbol_nodes/Struct.md)
symbol; **StructType** is what a *variable* of that type has. It carries the
component types so that most of what a backend needs is available without
following the symbol, and the
`type_declaration` member of the [Variable](../symbol_nodes/Variable.md) is
what names the definition when it is needed.

A polymorphic variable, `class(t)`, has the **StructType** of `t`: the dynamic
type is a run time property, and
[SelectType](../statement_nodes/SelectType.md) is what examines it.

For a type with length type parameters, `len_values` gives the values of a
declared entity: expressions, assumed (`*`) or deferred (`:`). Empty
`len_values` mean that the values are not known statically; every object
holds the values of its own length type parameters, which are then read from
the object. The `struct_signature` of a [Struct](../symbol_nodes/Struct.md)
and the types in a procedure signature
([FunctionType](FunctionType.md)) never keep `len_values`.

## Examples

```clojure
(StructType
  :data_member_types [
    (Integer
      :kind 4
    )
    (Real
      :kind 4
    )
  ]
  :member_function_types []
  :is_cstruct false
  :is_unlimited_polymorphic false
  :len_values []
)
```

It comes from this complete ASR text document:

```{literalinclude} ../../examples/struct_expr.asr
:language: clojure
```

A type with length type parameters:

```{literalinclude} ../../examples/struct_len_params.asr
:language: clojure
```

## See Also

[type_param_value](../helper_nodes/type_param_value.md), [Struct](../symbol_nodes/Struct.md), [StructInstanceMember](../expression_nodes/StructInstanceMember.md), [StructConstructor](../expression_nodes/StructConstructor.md), [UnionType](UnionType.md), [SelectType](../statement_nodes/SelectType.md)
