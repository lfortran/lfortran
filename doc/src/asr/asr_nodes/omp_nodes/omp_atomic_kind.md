# omp_atomic_kind

The kinds of OpenMP `atomic` operations.

## Declaration

### Syntax

```text
omp_atomic_kind
    = AtomicUpdate | AtomicRead | AtomicWrite | AtomicCapture
```

### Values

| Value | Meaning |
|----------|-------------|
| `AtomicUpdate` | atomically update a scalar storage location in place. |
| `AtomicRead` | atomically read a scalar storage location. |
| `AtomicWrite` | atomically write a scalar storage location. |
| `AtomicCapture` | atomically update or swap a scalar storage location and capture its old or new value. |

### Return values

None.

## Description

Carried by [OMPAtomicKind](OMPAtomicKind.md) on an `Atomic`
[OMPRegion](../statement_nodes/OMPRegion.md).

## Examples

`!$omp atomic capture` uses `AtomicCapture`.

## See Also

[OMPAtomicKind](OMPAtomicKind.md), [OMPRegion](../statement_nodes/OMPRegion.md)
