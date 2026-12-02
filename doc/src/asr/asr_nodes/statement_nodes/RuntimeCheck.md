# RuntimeCheck

Checks at run time a requirement that the program must meet.

## Declaration

### Syntax

```text
RuntimeCheck(expr test, string message, string label, expr* args)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `test` | a scalar logical that is true when the requirement is violated. |
| `message` | the error message, a printf-style format (`%lld`) of `args`. |
| `label` | the text that points at the location of the statement. |
| `args` | the `integer(8)` values that `message` formats. |

### Return values

None.

## Description

**RuntimeCheck** has no Fortran spelling. A pass inserts it before a
statement whose execution requires something the compiler cannot verify,
such as the agreement of the length type parameters of two derived-type
objects (F2023 15.5.2.5, 10.2.1.2). When `test` is true, the program
terminates with the runtime error `message`, and shows the source location of
the statement with `label`. Otherwise it does nothing.

The `pdt_len_checks` pass emits it. The LLVM backend lowers it.

## See Also

[Assert](Assert.md), [DebugCheckArrayBounds](DebugCheckArrayBounds.md),
[ErrorStop](ErrorStop.md)
