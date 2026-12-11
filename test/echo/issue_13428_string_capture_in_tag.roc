# repro for https://github.com/roc-lang/roc/issues/13428
# A string-pattern capture of an owned parameter, returned inside a tag, must
# pass ARC certification. `args.len()` is 0, so `f("")` misses the pattern and
# returns `Arm2("")`, and the program prints "bad".
R : [Arm0(Str), Arm2(Str)]

f : Str -> R
f = |x| match x {
    "/${a}a" => Arm0(a)
    y => Arm2(y)
}

main! = |args| {
    r = f(Str.repeat("/a", args.len()))
    echo!(if r == Arm0("") "ok\n" else "bad\n")
    Ok({})
}
