# OMPOrdered

`ordered`: mark a worksharing loop as containing an ordered region.

## Declaration

### Syntax

```text
OMPOrdered()
```

### Arguments

None.

### Return values

None.

## Description

An `ordered` clause on a `do` or `parallel do` region declares that iterations
of the loop may contain an `Ordered` region whose body must execute in strict
sequential loop-iteration order.

## Examples

```clojure
(OMPOrdered)
```

## See Also

[OMPNowait](OMPNowait.md), [OMPRegion](../statement_nodes/OMPRegion.md), [omp_clause](omp_clauses.md), [omp_region_type](omp_region_type.md)
