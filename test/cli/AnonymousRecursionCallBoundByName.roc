# Each `List.map` call holds a lambda whose parameter has an anonymous
# recursive type, so the call crashes where it runs. The call's own type,
# `List(U64)`, is sound, so a name bound to it is bound normally, annotated or
# not, and the binding crashes where the call runs.
expect {
    s = List.map([Nil], |x| if x == Cons(x) 1.U64 else 0)
    s == [0]
}
expect {
    s : List(U64)
    s = List.map([Nil], |x| if x == Cons(x) 1.U64 else 0)
    List.len(s) == 1
}
expect 1 + 1 == 2
