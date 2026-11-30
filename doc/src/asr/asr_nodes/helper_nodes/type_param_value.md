# type_param_value

The value of a length type parameter of a derived type object.

## Declaration

### Syntax

```text
type_param_value = (expr? value, string_length_kind kind)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `value` | the value, an integer expression, when `kind` is `ExpressionLength`; `nil` otherwise. |
| `kind` | `ExpressionLength` for a value given by an expression, `AssumedLength` for `*` and `DeferredLength` for `:`; see [string_length_kind](../enum_nodes/string_length_kind.md). |

### Return values

None.

## Description

The `len_values` of a [StructType](../type_nodes/StructType.md) hold one
**type_param_value** per length type parameter of the type, in the order the
parameters are declared, the parameters of the parent type first. They are
the values of the derived-type-spec of a declared entity, with the default
values filled in for the parameters it does not give: `type(vec(3))` has the
value `3`, `type(vec(*))` an assumed and `type(vec(:))` a deferred one.

The kinds mean for a length type parameter what they mean for the length of a
[String](../type_nodes/String.md): an assumed value is taken from the actual
argument of a dummy argument, and a deferred one is set when an allocatable or
pointer object is allocated or associated. `ImplicitLength` is not used.

An expression is evaluated in the scope of the entity, where the entity is
declared. Each object also holds the values of its own length type
parameters, as its members, so an empty `len_values` means only that the
values are not known statically.

## Examples

The value of `n` in `type(vec(3)) :: v`:

```clojure
(type_param_value
  :value (IntegerConstant
    :n 3
    :type (Integer
      :kind 4
    )
    :intboz_type :Decimal
  )
  :kind :ExpressionLength
)
```

The value of `n` in `type(vec(:)), allocatable :: w`:

```clojure
(type_param_value
  :value nil
  :kind :DeferredLength
)
```

They come from this complete ASR text document:

```{literalinclude} ../../examples/struct_len_params.asr
:language: clojure
```

## See Also

[StructType](../type_nodes/StructType.md), [len_member](len_member.md), [Struct](../symbol_nodes/Struct.md), [string_length_kind](../enum_nodes/string_length_kind.md)
