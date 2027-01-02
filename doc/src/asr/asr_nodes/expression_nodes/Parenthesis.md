# Parenthesis

The value of a variable in parentheses, as an actual argument.

## Declaration

### Syntax

```text
Parenthesis(expr arg, ttype type, expr? value)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `arg` | the variable: a name, an array element, a section, a component or a substring. |
| `type` | the type of the value: that of `arg`, but neither a pointer nor allocatable, and with lower bounds of 1. |
| `value` | the compile time value of the expression, when the frontend could fold it; `nil` otherwise. |

### Return values

The value of `arg`.

## Description

`(x)` is an expression, not a variable (Fortran 2018 R1001). In `call f((x))`
the dummy argument is therefore not associated with `x`: it keeps its value
when `x` is defined during the call through another argument, a module variable
or a common block.

The Fortran front end creates **Parenthesis** only for an actual argument of a
procedure that is a variable in parentheses. It is left out where the copy
cannot be noticed: for a reference to a pure function and for a dummy argument
with the VALUE attribute. In other expressions parentheses need no
representation, because the tree already gives the order of the operations.

The `array_struct_temporary` pass copies arrays, characters and derived types
into a temporary of `TemporaryValue` storage before the statement. Other
scalars reach the backends as **Parenthesis**: the value is loaded when the
argument is evaluated, and the procedure gets the address of a copy, as for any
other expression.

## Examples

```clojure
(Parenthesis
  :arg (Var
    :v (SymbolRef 3 "n")
  )
  :type (Integer
    :kind 4
  )
  :value nil
)
```

It comes from this complete ASR text document:

```{literalinclude} ../../examples/parenthesis.asr
:language: clojure
```

## See Also

[FunctionCall](FunctionCall.md), [SubroutineCall](../statement_nodes/SubroutineCall.md)
