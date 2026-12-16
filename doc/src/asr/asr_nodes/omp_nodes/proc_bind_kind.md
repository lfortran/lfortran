# proc_bind_kind

The thread placement policies of a `proc_bind` clause.

## Declaration

### Syntax

```text
proc_bind_kind
    = ProcBindPrimary | ProcBindClose | ProcBindSpread
```

### Values

| Value | Meaning |
|----------|-------------|
| `ProcBindPrimary` | place every thread of the team on the place of the primary thread; written `primary` or, deprecated, `master`. |
| `ProcBindClose` | place the threads on places close to the place of the primary thread. |
| `ProcBindSpread` | spread the threads evenly over the available places. |

### Return values

None.

## Description

`ProcBindPrimary` keeps the team together, which suits threads that share
data in cache. `ProcBindSpread` spreads it out, which gives each thread more
of the machine's cores and memory bandwidth. `ProcBindClose` lies in between.

The OpenMP pass numbers the values like `omp_proc_bind_kind` (2, 3 and 4)
when it passes them to `GOMP_parallel`.

## Examples

`!$omp parallel proc_bind(master)` gives:

```clojure
(OMPProcBind
  :kind :ProcBindPrimary
)
```

## See Also

[OMPProcBind](OMPProcBind.md), [OMPRegion](../statement_nodes/OMPRegion.md)
