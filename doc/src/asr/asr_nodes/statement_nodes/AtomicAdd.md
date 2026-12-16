# AtomicAdd

Adds a contribution to a host scalar in one atomic read-modify-write operation.

## Declaration

### Syntax

```text
AtomicAdd(expr target, expr increment)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `target` | A naturally aligned scalar variable or structure member of integer or real type, kind 4 or 8. |
| `increment` | The contribution, of the same type and kind as `target`. |

### Return values

None.

## Description

This operation uses relaxed memory ordering. It does not synchronize accesses
to other variables. For example, a worker in an OpenMP parallel reduction can
add its private partial sum to the shared result. The parallel join ensures
that the caller sees all contributions before reading the result. The order
of floating-point additions can vary between runs.
