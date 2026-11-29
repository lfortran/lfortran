# RuntimeCheck

Stops the program when a condition is true.

## Declaration

### Syntax

```text
RuntimeCheck(expr cond, runtime_check_kind kind, identifier? var_name, string message, expr* args, runtime_check_label* labels)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `cond` | true when the check has failed. |
| `kind` | which check this is. |
| `var_name` | the user's name of the variable, or `nil`. |
| `message` | the printf format of the diagnostic. |
| `args` | the values of `message`. |
| `labels` | the spans printed under the diagnostic. |

### Return values

None.

## Description

**RuntimeCheck** has no Fortran spelling. A pass inserts it for a check the
compiler makes at run time, such as an array index that is out of bounds.
`cond` is true when the check fails, and the program then stops. `message`
and each label's message are printf formats; their arguments are `args` and
the label's own arguments. A span expression is not evaluated: only its source
location is printed.

## See Also

[runtime_check_kind](../enum_nodes/runtime_check_kind.md), [runtime_check_label](../helper_nodes/runtime_check_label.md), [DebugCheckArrayBounds](DebugCheckArrayBounds.md)
