# OMPAtomicKind

The operation kind of an `atomic` construct.

## Declaration

### Syntax

```text
OMPAtomicKind(omp_atomic_kind kind)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `kind` | the atomic operation kind (`AtomicUpdate`, `AtomicRead`, `AtomicWrite`, or `AtomicCapture`). |

### Return values

None.

## Description

It appears only on an [OMPRegion](../statement_nodes/OMPRegion.md) whose
region is `Atomic`. It records whether the construct is an `update`, `read`,
`write`, or `capture` atomic operation. When absent, the default is `update`.

## Examples

`!$omp atomic read` gives:

```clojure
(OMPAtomicKind
  :kind AtomicRead
)
```

## See Also

[OMPRegion](../statement_nodes/OMPRegion.md),
[omp_atomic_kind](omp_atomic_kind.md), [omp_clause](omp_clauses.md)
