Outer := [Wrap(Outer.Inner)].{
    Inner := [Empty, Value(U64)].{
        get : Inner -> U64
        get = |inner| match inner {
            Empty => 0
            Value(n) => n
        }
    }
}

Opaque :: U64
