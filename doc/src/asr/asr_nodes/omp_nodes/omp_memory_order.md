# omp_memory_order

The memory-ordering clauses for OpenMP `atomic` constructs.

## Declaration

### Syntax

```text
omp_memory_order
    = AtomicRelaxed | AtomicAcquire | AtomicRelease | AtomicAcqRel | AtomicSeqCst
```

### Values

| Value | Meaning |
|----------|-------------|
| `AtomicRelaxed` | relaxed (monotonic) atomicity without cross-variable ordering. |
| `AtomicAcquire` | acquire memory ordering. |
| `AtomicRelease` | release memory ordering. |
| `AtomicAcqRel` | acquire-release memory ordering. |
| `AtomicSeqCst` | sequentially consistent memory ordering. |

### Return values

None.

## Description

Carried by [OMPAtomicMemoryOrder](OMPAtomicMemoryOrder.md) on an `Atomic`
[OMPRegion](../statement_nodes/OMPRegion.md).

## Examples

`!$omp atomic read acquire` uses `AtomicAcquire`.

## See Also

[OMPAtomicMemoryOrder](OMPAtomicMemoryOrder.md), [OMPRegion](../statement_nodes/OMPRegion.md)
