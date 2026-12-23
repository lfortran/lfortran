# BufferCast

Reinterprets the storage address of a physically normalized actual argument as
the formal parameter type of a dummy argument carrying
[ignore_tkr](../helper_nodes/ignore_tkr.md).

## Declaration

### Syntax

```text
BufferCast(expr arg, ttype type, expr? value)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `arg` | the physically normalized actual argument expression. |
| `type` | the formal parameter type expected by the callee, valid in the caller's scope. |
| `value` | reserved compile-time value slot; always `nil`. |

### Return values

The reinterpreted call argument passed to the callee.

## Description

`BufferCast` keeps every [SubroutineCall](../statement_nodes/SubroutineCall.md)
and [FunctionCall](FunctionCall.md) strictly well-typed in ASR even when a
dummy argument carries `!GCC$ attributes no_arg_check` or
`!DIR$/!DEC$ ignore_tkr`. The inner expression `arg` preserves the actual
argument's true element type, rank, and extents (after any required physical
cast such as [ArrayPhysicalCast](ArrayPhysicalCast.md) or
[StringPhysicalCast](StringPhysicalCast.md)) so ASR passes that materialize
temporaries or contiguous copy-in/copy-out buffers operate on the true layout.

`BufferCast` may only appear as a direct, top-level argument of a call to a
dummy argument whose [Variable](../symbol_nodes/Variable.md) has a non-null
`ignore_tkr`. Code generation lowers `arg` to its raw data address (or
descriptor when the dummy is a descriptor) and bitcasts the pointer to the
expected formal parameter type without performing any value conversion.

## See Also

[ignore_tkr](../helper_nodes/ignore_tkr.md), [ArrayPhysicalCast](ArrayPhysicalCast.md), [StringPhysicalCast](StringPhysicalCast.md)
