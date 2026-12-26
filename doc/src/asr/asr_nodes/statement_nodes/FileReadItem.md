# FileReadItem

Transfers one input item of the enclosing [FileRead](FileRead.md).

## Declaration

### Syntax

```text
FileReadItem(expr value, expr? last, expr? count)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `value` | the scalar or array the data is read into. It must be writable. With `count`, the first of several array elements. |
| `last` | with `count`, the last of the array elements |
| `count` | the number of array elements, greater than 0. Absent if `value` is the whole item. |

### Return values

None.

## Description

The node is only valid in the `body` of a `FileRead`, also inside loops and
conditions there. The `implied_do_loops` pass creates it; the frontend does not.

An array is one item, transferred by one call of the runtime library. So are
`count` equally spaced elements of an array, from the `ArrayItem` `value` to the
`ArrayItem` `last`, which is the lowered form of an implied DO loop such as
`(a(i, j), i = m, n)`. Both `last` and `count` are present or neither is. The unit,
the I/O status and the position in the input are those of the enclosing
statement.

## See Also

[FileRead](FileRead.md), [DoLoop](DoLoop.md)
