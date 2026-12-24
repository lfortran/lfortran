# EventWait

Waits until the count of an event variable of the executing image reaches a
threshold, and decrements it by that threshold.

## Declaration

### Syntax

```text
EventWait(expr event_var, expr? until_count, expr? stat, expr? errmsg)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `event_var` | the event variable: a scalar of type `event_type` from `iso_fortran_env` that is not coindexed. |
| `until_count` | the threshold, a scalar integer; absent, or less than 1, it is 1. |
| `stat` | a variable receiving the status. |
| `errmsg` | a character variable receiving the error message. |

### Return values

None.

## Description

`event wait` blocks until [EventPost](EventPost.md) statements on any images
have incremented the count of the event variable to at least the threshold,
then decreases the count by the threshold. It is a segment boundary of the
executing image.

## Examples

```clojure
(EventWait
  :event_var (Var
    :v (SymbolRef 3 "ev")
  )
  :until_count (Var
    :v (SymbolRef 3 "n")
  )
  :stat nil
  :errmsg nil
)
```

It comes from this complete ASR text document:

```{literalinclude} ../../examples/coarray_event.asr
:language: clojure
```

## See Also

[EventPost](EventPost.md), [SyncAll](SyncAll.md)
