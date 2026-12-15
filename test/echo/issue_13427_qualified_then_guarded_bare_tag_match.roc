# repro for https://github.com/roc-lang/roc/issues/13427
# `N.X(_)` and `X(s)` name the same tag of `N`, so the first row catches every
# `X` and the guarded `X(s)` row is never reached.
N := [X(Str), Y]

R : [Arm0, Arm1(Str), Arm2(N)]

f : N, U64 -> R
f = |x, k| match x {
    N.X(_) => Arm0
    X(s) if k == 0 => Arm1(s)
    z => Arm2(z)
}

main! = |args| {
    echo!(match f(N.X(Str.repeat("a", args.len())), args.len()) { Arm0 => "0", Arm1(_) => "1", Arm2(_) => "2" })
    Ok({})
}
