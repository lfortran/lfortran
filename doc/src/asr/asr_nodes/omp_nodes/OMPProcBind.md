# OMPProcBind

`proc_bind`: how the threads of a parallel region are placed on the machine.

## Declaration

### Syntax

```text
OMPProcBind(proc_bind_kind kind)
```

### Arguments

| Argument | Description |
|----------|-------------|
| `kind` | which placement policy; see [proc_bind_kind](proc_bind_kind.md). |

### Return values

None.

## Description

It appears only on an [OMPRegion](../statement_nodes/OMPRegion.md) that
creates a team of threads. Semantics accepts it on the directives `parallel`,
`parallel do`, `parallel do simd`, `parallel sections`, `parallel workshare`
and `distribute parallel do`, which become regions of type `Parallel`,
`ParallelDo`, `ParallelSections` and `DistributeParallelDo`. It rejects
`proc_bind` on any other directive, more than one `proc_bind` on a directive,
and a policy other than `primary`, `master`, `close` or `spread`.
`master` is the deprecated spelling of `primary` and gives the same node.

The OpenMP pass passes the policy to the runtime in the flags argument of
`GOMP_parallel`, numbered like `omp_proc_bind_kind`: 2 for `ProcBindPrimary`,
3 for `ProcBindClose` and 4 for `ProcBindSpread`. A region without this clause
passes 0, which leaves the placement to `OMP_PROC_BIND`.

## Examples

`!$omp parallel proc_bind(spread)` gives:

```clojure
(OMPProcBind
  :kind :ProcBindSpread
)
```

## See Also

[proc_bind_kind](proc_bind_kind.md), [OMPNumThreads](OMPNumThreads.md),
[OMPRegion](../statement_nodes/OMPRegion.md), [omp_clause](omp_clauses.md)
