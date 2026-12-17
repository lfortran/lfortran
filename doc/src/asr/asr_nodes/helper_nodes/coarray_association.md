# coarray_association

One coarray association of a CHANGE TEAM statement.

## Declaration

### Syntax

```text
coarray_association = (expr associate_name, expr selector)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `associate_name` | a `Var` of the associate name: a coarray of its own codimensions, declared in the AssociateBlock that encloses the ChangeTeam. |
| `selector` | a `Var` of the coarray the associate name is associated with. |

### Return values

None.

## Description

In `change team (t, b[2,*] => a)`, the associate name `b` is the storage of
the coarray `a` while the construct runs, with the cobounds `[2,*]`, and its
coindices select images of the new team. It has the type, type parameters and
shape of `a`, but not its allocatable attribute; because it is associated
with storage that `a` owns, its type is a pointer, as the associate name of an
ASSOCIATE construct with a variable selector is.

## Examples

```clojure
(coarray_association
  :associate_name (Var
    :v (SymbolRef 2 "b")
  )
  :selector (Var
    :v (SymbolRef 1 "a")
  )
)
```

It comes from this complete ASR text document:

```{literalinclude} ../../examples/change_team_association.asr
:language: clojure
```

## See Also

[ChangeTeam](../statement_nodes/ChangeTeam.md), [AssociateBlock](../symbol_nodes/AssociateBlock.md), [codimension](codimension.md)
