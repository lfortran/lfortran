# runtime_check_kind

Which run-time check a [RuntimeCheck](../statement_nodes/RuntimeCheck.md) is.

## Declaration

### Syntax

```text
runtime_check_kind = ArrayIndex | Unallocated | ShapeMismatch
```

### Values

| Value | Meaning |
|----------|-------------|
| `ArrayIndex` | an index is outside the bounds of its dimension. |
| `Unallocated` | an allocatable is used before it is allocated. |
| `ShapeMismatch` | two arrays in one operation have different extents. |

### Return values

None. An enumeration value is not evaluated.

## Description

The kind tells a later pass which check it is looking at. The diagnostic
itself is the statement's message, not the kind.

## See Also

[RuntimeCheck](../statement_nodes/RuntimeCheck.md), [runtime_check_label](../helper_nodes/runtime_check_label.md)
