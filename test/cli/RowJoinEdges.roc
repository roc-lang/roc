## Programs whose join edges (design.md "Row Joins") SpecConstr creates or
## rewrites rather than Monotype lowering: an optimized `roc test` runs
## SpecConstr over them. Debug compilers check before lambda-set solving that
## every join edge in the program was recorded by the pass that made it.
RowJoinEdges := [RowJoinEdges].{
    Id := [Id(U64)].{
        from_number : U64 -> Try(Id, [Zero])
        from_number = |n| if n == 0 { Err(Zero) } else { Ok(Id(n)) }

        number : Id -> U64
        number = |Id(n)| n
    }

    ## SpecConstr rewrites the join after `?` in place, leaving a return.
    object_id : U64 -> Try(Id, [Overflow])
    object_id = |number| {
        id = Id.from_number(number) ? |_| Overflow
        Ok(id)
    }

    checked : U64 -> U64
    checked = |n| match object_id(n) {
        Ok(id) => id.number()
        Err(Overflow) => 0
    }

    ## SpecConstr materializes a known value at a wider row.
    widen : Bool -> [A, B, C]
    widen = |b| {
        small : [A, B]
        small = if b { A } else { B }
        small
    }

    first_ok : List(U64) -> Try(U64, [ListWasEmpty, Empty])
    first_ok = |xs| {
        h = List.first(xs)?
        if h > 2 { return Ok(h) }
        Ok(h + 1)
    }
}

expect RowJoinEdges.checked(0) == 0
expect RowJoinEdges.checked(4) == 4
expect RowJoinEdges.widen(True) == A
expect RowJoinEdges.first_ok([1, 2]) == Ok(2)
expect RowJoinEdges.first_ok([]) == Err(ListWasEmpty)
