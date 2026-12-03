# ExplicitDeallocate

The `deallocate` statement written by the user, or a deallocation that the
compiler inserts.

## Declaration

### Syntax

```text
ExplicitDeallocate(expr* vars, expr? stat, expr? errmsg, bool finalize)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `vars` | the allocatables and pointers to deallocate. |
| `stat` | a variable receiving the status: zero on success, non-zero if an object is not allocated. With `stat` the program continues after a failed deallocation. |
| `errmsg` | a character variable receiving the error message. |
| `finalize` | whether the objects are finalized before they are freed. |

### Return values

None.

## Description

Deallocating something that is not allocated is an error at run time. That is
the difference from [ImplicitDeallocate](ImplicitDeallocate.md), which the
compiler inserts and which does nothing in that case.

An object is finalized when it is deallocated (F2018 7.5.6.3), so `finalize`
is true for every deallocation but one: when an ASR pass passes a copy of an
actual argument and frees the copy after the call
(`array_passed_in_function_call`), `finalize` is false. The copy is not an
entity of the program, and gfortran does not finalize it either. The verifier
accepts `finalize` false only for local pointer variables.

## Examples

```clojure
(ExplicitDeallocate
  :vars [
    (Var
      :v (SymbolRef 1 "a")
    )
  ]
  :stat (Var
    :v (SymbolRef 1 "stat")
  )
  :errmsg nil
  :finalize true
)
```

It comes from this complete ASR text document:

```{literalinclude} ../../examples/allocate_stmt.asr
:language: clojure
```

## See Also

[ImplicitDeallocate](ImplicitDeallocate.md), [Allocate](Allocate.md), [Nullify](Nullify.md)
