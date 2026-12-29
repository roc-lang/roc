pick = |_, b| b

# The scrutinee's own type holds an anonymous recursive type, so the `match`
# is retired: it evaluates its scrutinee, which evaluates `dbg 41` and then
# crashes at `[Nil].first()`, so no branch is chosen.
expect {
    n = match pick(dbg 41, [Nil].first()) {
        Ok(v) => if v == Cons(v) 1.U64 else 0
        Err(_) => 2
    }
    n == 1
}
expect (match pick(dbg 43, [Nil].first()) {
    Ok(v) => if v == Cons(v) 1.U64 else 0
    Err(_) => 2
}) == 1
expect 1 + 1 == 2
