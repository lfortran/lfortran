# runtime_check_label

One source span printed under a
[RuntimeCheck](../statement_nodes/RuntimeCheck.md).

## Declaration

### Syntax

```text
runtime_check_label = (bool primary, string message, expr* spans, expr* args)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `primary` | true when this label is the primary one. |
| `message` | the printf format printed under the first span, or empty. |
| `spans` | the expressions whose source locations are underlined. |
| `args` | the values of `message`. |

### Return values

None.

## Description

A span expression is not evaluated. The backend reads its location and prints
that. `args` are evaluated, in order, after the arguments of the check's own
message.

## See Also

[RuntimeCheck](../statement_nodes/RuntimeCheck.md), [runtime_check_kind](../enum_nodes/runtime_check_kind.md)
