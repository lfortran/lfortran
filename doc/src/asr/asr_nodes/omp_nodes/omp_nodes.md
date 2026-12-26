# ASR OpenMP Nodes

OpenMP is represented by one statement,
[OMPRegion](../statement_nodes/OMPRegion.md), holding a directive, its clauses
and the block it applies to. The directive is an
[omp_region_type](omp_region_type.md) and the clauses are
[omp_clause](omp_clauses.md) values.

Nesting in ASR follows the nesting of the directives: `!$omp parallel`
containing `!$omp do` is an **OMPRegion** whose body holds another
**OMPRegion**.

```{toctree}
---
maxdepth: 1
---
map_type
omp_clauses
omp_region_type
OMPCollapse
OMPCriticalName
OMPDevice
OMPFirstPrivate
OMPIf
OMPIndependent
OMPLastPrivate
OMPLiveOut
OMPMap
OMPNowait
OMPNumTeams
OMPNumThreads
OMPOverwrite
OMPPrivate
OMPProcBind
OMPReduction
OMPSchedule
OMPShared
OMPTargetRequested
OMPThreadLimit
proc_bind_kind
schedule_type
```
