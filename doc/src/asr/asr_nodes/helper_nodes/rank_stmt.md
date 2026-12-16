# rank_stmt

One branch of a `select rank` construct.

## Declaration

### Syntax

```text
rank_stmt = RankExpr(expr rank, stmt* body) | RankStar(stmt* body)
```

### Arguments

None.

### Return values

None.

## Description

**RankExpr** is a `rank (n)` branch:

| Argument | Description |
|----------|-------------|
| `rank` | the rank this branch matches. |
| `body` | the statements of the branch. |

Inside the branch the assumed-rank selector has that rank, so it can be
indexed and sectioned. It never matches an assumed-size selector.

**RankStar** is a `rank (*)` branch:

| Argument | Description |
|----------|-------------|
| `body` | the statements of the branch. |

It matches an assumed-size selector, whose descriptor has the extent -1 in
its last dimension, and is tested before every **RankExpr**. Inside the
branch the selector is a rank-one assumed-size array.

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
