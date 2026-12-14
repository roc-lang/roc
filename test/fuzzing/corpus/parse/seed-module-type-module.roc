Foo := [A, B(U64)].{
    to_str : Foo -> Str
    to_str = |foo| match foo {
        A => "a"
        B(n) => n.to_str()
    }
}
