# EventPost

Increments the count of an event variable.

## Declaration

### Syntax

```text
EventPost(expr event_var, expr? stat, expr? errmsg)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `event_var` | the event variable: a scalar of type `event_type` from `iso_fortran_env`, on the image its cosubscripts select when it is a [CoarrayRef](../expression_nodes/CoarrayRef.md), otherwise on the executing image. |
| `stat` | a variable receiving the status. |
| `errmsg` | a character variable receiving the error message. |

### Return values

None.

## Description

`event post` atomically increments the count of the event variable, on
another image when it is coindexed, so that an [EventWait](EventWait.md) on
that image can proceed. It is a segment boundary of the executing image.

## Examples

```clojure
(EventPost
  :event_var (CoarrayRef
    :var (Var
      :v (SymbolRef 3 "ev")
    )
    :coindices [
      (coarray_index
        :index (IntegerConstant
          :n 1
          :type (Integer
            :kind 4
          )
          :intboz_type :Decimal
        )
        :star :CodimensionExpr
      )
    ]
    :notify nil
    :stat nil
    :team nil
    :type (StructType
      :data_member_types [
        (Integer
          :kind 8
        )
      ]
      :member_function_types []
      :is_cstruct false
      :is_unlimited_polymorphic false
    )
    :value nil
  )
  :stat (Var
    :v (SymbolRef 3 "stat")
  )
  :errmsg nil
)
```

It comes from this complete ASR text document:

```{literalinclude} ../../examples/coarray_event.asr
:language: clojure
```

## See Also

[EventWait](EventWait.md), [SyncAll](SyncAll.md)
