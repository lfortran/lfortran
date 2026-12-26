# NotifyWait

Waits until the count of a notify variable of the executing image reaches a
threshold, and decrements it by that threshold.

## Declaration

### Syntax

```text
NotifyWait(expr notify_var, expr? until_count, expr? stat, expr? errmsg)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `notify_var` | the notify variable: a scalar of type `notify_type` from `iso_fortran_env` that is not coindexed. |
| `until_count` | the threshold, a scalar integer; absent, or less than 1, it is 1. |
| `stat` | a variable receiving the status. |
| `errmsg` | a character variable receiving the error message. |

### Return values

None.

## Description

`notify wait` blocks until the count of the notify variable has been
incremented to at least the threshold by assignments with the `NOTIFY=`
specifier on other images, then decreases the count by the threshold. It works
like [EventWait](EventWait.md).

## Examples

```clojure
(NotifyWait
  :notify_var (Var
    :v (SymbolRef 3 "nv")
  )
  :until_count (Var
    :v (SymbolRef 3 "n")
  )
  :stat nil
  :errmsg nil
)
```

It comes from this complete ASR text document:

```{literalinclude} ../../examples/coarray_notify.asr
:language: clojure
```

## See Also

[EventWait](EventWait.md)
