# repro for https://github.com/roc-lang/roc/issues/13427
# `A(_)` and `N.A(3)` name the same tag of `N`, so this match tests the tag
# position once and the empty `B` payload selects the `B("")` row.
N := [A(I64), B(Str)]

f : N -> U64
f = |x| match x {
    A(_) => 1
    B("") => 2
    N.A(3) => 3
    B(_) => 4
}

main! = |args| {
    echo!(f(N.B(Str.repeat("a", args.len()))).to_str())
    Ok({})
}
