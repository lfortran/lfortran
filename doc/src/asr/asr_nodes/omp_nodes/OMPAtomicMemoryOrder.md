# OMPAtomicMemoryOrder

The memory-ordering clause of an `atomic` construct.

## Declaration

### Syntax

```text
OMPAtomicMemoryOrder(omp_memory_order order)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `order` | the memory ordering (`AtomicRelaxed`, `AtomicAcquire`, `AtomicRelease`, `AtomicAcqRel`, or `AtomicSeqCst`). |

### Return values

None.

## Description

It appears only on an [OMPRegion](../statement_nodes/OMPRegion.md) whose
region is `Atomic`. It records the memory-order clause (`relaxed`, `acquire`,
`release`, `acq_rel`, or `seq_cst`) requested on the atomic construct. When
absent, the default is `relaxed`.

## Examples

`!$omp atomic seq_cst` gives:

```clojure
(OMPAtomicMemoryOrder
  :order AtomicSeqCst
)
```

## See Also

[OMPRegion](../statement_nodes/OMPRegion.md),
[omp_memory_order](omp_memory_order.md), [omp_clause](omp_clauses.md)
