# OMPLiveOut

Each thread keeps a copy of its own of a variable, and what an iteration
defines of it is stored back.

## Declaration

### Syntax

```text
OMPLiveOut(expr* vars)
```

### Arguments

| Argument name | Argument type | Argument description |
|---------------|---------------|----------------------|
| `vars` | `expr*` | The variables, each a `Var`. |

### Return values

None.

## Description

Each thread of a canonical parallel loop (an
[OMPRegion](../statement_nodes/OMPRegion.md) of kind `ParallelDo` that
carries [OMPIndependent](OMPIndependent.md)) has a copy of its own of each of
`vars`, which starts with the value the variable had on entry to the loop,
as with [OMPFirstPrivate](OMPFirstPrivate.md). In addition, what an
iteration defines of its copy is stored back to the variable, right after
the statement that defines it.

This is how a variable of unspecified locality whose value may be read after
the loop is lowered. A conforming loop either defines such a variable in one
iteration only, whose value then survives the loop, or defines it in several
iterations, each of which defines it before referencing it, in which case
the variable is undefined after the loop. A copy that starts with the entry
value serves every iteration in both cases, and storing back what an
iteration defines loses nothing.

The source never writes it. Only the pass that decides where each variable
of a parallel loop lives (`parallel_locality`) does, and the verifier allows
it only on a canonical parallel loop assigned to the host threads
(`ExecHostThreads`, where each variable must be one the host threads can have
a copy of) or to the device (`ExecDevice`). A loop that device code runs is
assigned to run serially (`ExecSerial`) once the offload knows it, which
drops the clause: its iterations run in order on the variables themselves,
so nothing has to be stored back, and the OpenMP pass leaves such a loop to
run serially rather than on threads.

## Examples

```clojure
(OMPLiveOut
    [(Var 2 found)]
)
```

## See Also

[OMPFirstPrivate](OMPFirstPrivate.md),
[OMPPrivate](OMPPrivate.md),
[OMPRegion](../statement_nodes/OMPRegion.md),
[omp_clause](omp_clauses.md)
