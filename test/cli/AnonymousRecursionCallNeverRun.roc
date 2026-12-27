# Each `List.map` call holds a lambda whose parameter has an anonymous
# recursive type, so the call crashes where it runs. None of them runs here:
# not an `if` branch never taken, not the body of a local function never
# called, not a `match` branch never selected. So every expect passes.
expect {
    n = if Bool.False List.map([Nil], |x| if x == Cons(x) 1.U64 else 0) else []
    List.len(n) == 0
}
expect {
    f = |_| List.map([Nil], |x| if x == Cons(x) 1.U64 else 0)
    g = |b| if b List.len(f(0)) else 5
    g(Bool.False) == 5
}
expect {
    n = match 4.U64 {
        3 => List.map([Nil], |x| if x == Cons(x) 1.U64 else 0)
        _ => []
    }
    List.len(n) == 0
}
