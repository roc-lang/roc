# repro for https://github.com/roc-lang/roc/issues/13428
# A guarded or-pattern whose alternatives bind an owned parameter, returned
# inside a tag, must pass ARC certification. `args.len()` is 0, so the guard
# holds and the program prints "ok".
R : [Arm0(List(I64)), Arm1(List(I64))]

f : List(I64), U64 -> R
f = |x, k| match x {
    y | y if k == 0 => Arm0(y)
    z => Arm1(z)
}

main! = |args| {
    r = f([1, 2], args.len())
    echo!(if r == Arm0([1, 2]) "ok\n" else "bad\n")
    Ok({})
}
