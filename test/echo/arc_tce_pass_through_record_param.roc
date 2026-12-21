# A self-tail-recursive loop passing its own record parameter through
# unchanged must keep every unread refcounted field live until the exit path,
# rather than releasing it before the loop entry jump.

walk : { xs: List(U64), ys: List(U64), n: U64 }, U64 -> U64
walk = |r, acc| {
    if acc >= 1000 { acc + List.len(r.xs) } else { walk(r, acc + r.n) }
}

main! = |args| {
    k = List.len(args)
    echo!(Str.inspect(walk({ xs: List.repeat(1, 5 + k), ys: List.repeat(2, 6 + k), n: 3 }, 0)))
    Ok({})
}
