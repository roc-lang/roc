# A lambda whose parameter is inferred at an anonymous recursive type, passed
# straight to a call, holds a cycle no binding's type reaches. The call that
# reads it is the runtime error: code before it runs, code after it does not,
# and an expect independent of it still runs.
expect {
    dbg 41
    n = List.len(List.map([Nil], |x| if x == Cons(x) 1.U64 else 0))
    dbg 42
    n == 1
}

expect {
    n = match [Nil].first() {
        Ok(v) => if v == Cons(v) 1.U64 else 0
        Err(_) => 0
    }
    n == 0
}

expect 1 + 1 == 2
