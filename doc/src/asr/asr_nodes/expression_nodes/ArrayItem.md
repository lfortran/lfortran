# ArrayItem

One element of an array.

## Declaration

### Syntax

```text
ArrayItem(expr v, array_index* args, ttype type,
    arraystorage storage_format, expr? value, bool in_bounds,
    stmt* runtime_checks)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `v` | the array. |
| `args` | one [array_index](../helper_nodes/array_index.md) per dimension, each with only `right` set to the subscript. |
| `type` | the type of the element. |
| `storage_format` | the element order of the array; see [arraystorage](../enum_nodes/arraystorage.md). |
| `value` | the compile time value of the expression, when the frontend could fold it; `nil` otherwise. |
| `in_bounds` | `true` when every subscript is known to be within the bounds of `v`, so no runtime check is attached; `false` otherwise. |
| `runtime_checks` | the [RuntimeCheck](../statement_nodes/RuntimeCheck.md) statements that belong to this element. Empty when bounds checking is off, when `in_bounds` is true, when `value` is set, or when the reference is not a scalar element whose subscripts can be evaluated again for the check. |

### Return values

The value of the expression.

## Description

`a(i, j)`. The result is a scalar of the element type, which is what
distinguishes it from [ArraySection](ArraySection.md): a section keeps the
array type.

Subscripts are as written, so an array declared `a(2:5)` is indexed from two.
A backend subtracts the lower bound itself, using the `dims` of the array
type.

With runtime bounds checking, the creator of an element reference attaches
one [RuntimeCheck](../statement_nodes/RuntimeCheck.md) per dimension to
`runtime_checks`, and an unallocated check for an allocatable descriptor
that is not polymorphic. The checks are part of the element: a backend runs
them when it evaluates the element, and does not invent its own. The
frontend sets `in_bounds` when every subscript is a compile-time constant
and the array, neither allocatable nor a pointer, has compile-time constant
bounds in every dimension, as for `a(2, 3)` with `a(8, 4)`; a constant
subscript outside such bounds is a compile-time error. With legacy array
sections enabled, it also sets it for an element of a dummy whose last
dimension is `1`, as in `a(lda, 1)`: that is the FORTRAN 66 form of an
assumed-size `a(lda, *)`, whose element references are not checked, and the
dummy keeps its declared shape for whole-array references. A reference into
an assumed-shape, assumed-size, allocatable or pointer array, or with a
subscript that is not a constant, carries a check when the subscript can be
evaluated again. The `array_op` pass sets `in_bounds` in the loops it
creates for an array assignment: for the operand whose bounds the loops run
over, and for every operand whose shape a preceding shape check compares
with the target, or whose extents are compile-time constants equal to those
of the target. With a runtime check the claim holds only because that check
stops the program on a mismatch.

A section target such as `a(:, i)` is assigned through its base array, with
the loops running over its subscript triplets. Its element references are
marked when the end of every triplet is known to lie within the bounds of
`a`, for example a bound of `a` itself, and the subscripts of the first
element, the starts of the triplets and the scalar subscripts, are known to
as well. With bounds checking, `array_op` checks the latter once instead,
by referencing that element before the loops if the section is not empty.

## Examples

```clojure
(ArrayItem
  :v (Var
    :v (SymbolRef 1 "a")
  )
  :args [
    (array_index
      :left nil
      :right (IntegerConstant
        :n 2
        :type (Integer
          :kind 4
        )
        :intboz_type :Decimal
      )
      :step nil
    )
  ]
  :type (Integer
    :kind 4
  )
  :storage_format :ColMajor
  :value nil
  :in_bounds false
  :runtime_checks []
)
```

It comes from this complete ASR text document:

```{literalinclude} ../../examples/array_expr.asr
:language: clojure
```

## See Also

[ArraySection](ArraySection.md), [array_index](../helper_nodes/array_index.md), [ArrayBound](ArrayBound.md), [Array](../type_nodes/Array.md)
