# rank_stmt

One branch of a `select rank` construct.

## Declaration

### Syntax

```text
rank_stmt
    = RankExpr(expr rank, stmt* body)
    | RankStar(stmt* body)
```

### Arguments

None.

### Return values

None.

## Description

A branch is one of two constructors.

**RankExpr** is `rank (n)`:

| Argument | Description |
|----------|-------------|
| `rank` | the rank this branch matches. |
| `body` | the statements of the branch. |

Inside the branch the assumed-rank selector has that rank, so it can be
indexed and sectioned. The branch does not match a selector that is
associated with an assumed-size array.

**RankStar** is `rank (*)`, matching a selector that is associated with an
assumed-size array:

| Argument | Description |
|----------|-------------|
| `body` | the statements of the branch. |

Inside the branch the selector is a rank 1 assumed-size array with lower
bound 1.

## Examples

```clojure
(RankExpr
  :rank (IntegerConstant
    :n 1
    :type (Integer
      :kind 4
    )
    :intboz_type :Decimal
  )
  :body [
    (Assignment
      :target (Var
        :v (SymbolRef 2 "n")
      )
      :value (IntegerConstant
        :n 1
        :type (Integer
          :kind 4
        )
        :intboz_type :Decimal
      )
      :overloaded nil
      :realloc_lhs false
      :move_allocation false
      :new_target false
      :new_allocation false
    )
  ]
)
```

It comes from this complete ASR text document:

```{literalinclude} ../../examples/selectrank_stmt.asr
:language: clojure
```

## See Also

[SelectRank](../statement_nodes/SelectRank.md), [ArrayRank](../expression_nodes/ArrayRank.md), [case_stmt](case_stmt.md)
