# ignore_tkr

Argument checking exclusions for a dummy argument [Variable](../symbol_nodes/Variable.md),
owned by its `ignore_tkr` field.

## Declaration

### Syntax

```text
ignore_tkr = (bool type, bool kind, bool rank, bool device, bool contiguous)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `type` | `true` to ignore type mismatches between actual and dummy arguments. |
| `kind` | `true` to ignore kind mismatches between actual and dummy arguments. |
| `rank` | `true` to ignore rank and shape mismatches between actual and dummy arguments. |
| `device` | `true` to ignore memory/device space mismatches. |
| `contiguous` | `true` to ignore contiguity mismatches. |

### Return values

None.

## Description

Compiler directives such as `!GCC$ attributes no_arg_check` and
`!DIR$ ignore_tkr` / `!DEC$ ignore_tkr` relax argument compatibility checks on a
dummy argument so a caller can pass buffers of varying type, kind, or rank
directly by address (without inserting value-converting casts).

An absent `ignore_tkr` means normal argument checking applies. ASR verification
requires `ignore_tkr` to appear only on dummy arguments that do not have the
`value` attribute.

## See Also

[Variable](../symbol_nodes/Variable.md)
