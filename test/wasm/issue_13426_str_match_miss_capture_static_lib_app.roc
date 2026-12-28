app [main!] { pf: platform "./static-lib-platform/main.roc" }

# https://github.com/roc-lang/roc/issues/13426
# "x/b0" does not match "${a}/${b}.b" (no ".b" after the "/"), so the second
# branch runs and binds `pair` to (1, 2). Capturing `a` before the arm has
# matched must not disturb the value the next branch binds.
f : (Str, (U8, U8)) -> (U8, U8)
f = |x| match x {
    ("${a}/${b}.b", _) => if a == b (0, 0) else (0, 1)
    (_, pair) => pair
}

main! = |seed| {
    (p, q) = f((Str.concat("x/b", seed.to_str()), (1, 2)))
    "${p.to_str()} ${q.to_str()}"
}
