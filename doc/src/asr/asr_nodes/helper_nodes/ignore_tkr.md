# ignore_tkr

Argument checking exclusions for a dummy argument [Variable](../symbol_nodes/Variable.md),
from compiler directives such as `!GCC$ attributes no_arg_check` and
`!DIR$/!DEC$ ignore_tkr`.

## Declaration

### Syntax

```text
ignore_tkr = (bool type, bool kind, bool rank, bool device, bool contiguous)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `type` | `true` when actual-to-dummy type checking is ignored (`t`). |
| `kind` | `true` when actual-to-dummy kind checking is ignored (`k`). |
| `rank` | `true` when actual-to-dummy rank checking is ignored (`r`, `d`). |
| `device` | `true` when host/device memory-space checking is ignored (`d`, `m`). |
| `contiguous` | `true` when contiguous copy-in/copy-out checking is ignored (`c`). |

### Return values

None.

## Description

An absent `ignore_tkr` means standard Fortran TKR and contiguity rules apply.
When present on a dummy argument, the enabled flags relax the corresponding
call-site argument compatibility checks and permit a top-level
[BufferCast](../expression_nodes/BufferCast.md) wrapper on the actual argument
at call sites.

ASR verification requires `ignore_tkr` to appear only on dummy arguments, never
with the `value` attribute, never with `rank = true` on assumed-shape or
assumed-rank descriptor dummies, never with `type`, `kind`, or `rank` on
`allocatable`, `pointer`, or coarray dummies, and with at least one flag set.

## See Also

[Variable](../symbol_nodes/Variable.md), [BufferCast](../expression_nodes/BufferCast.md)
