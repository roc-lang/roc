# Repro for https://github.com/roc-lang/roc/issues/14088: a function whose
# result is written `_` returns a value whose type an enclosing scope still
# decides, and a caller dispatches a method on that result.
one = "a"

two = "b"

show : a -> Str where [a.to_str : a -> Str]
show = |v| v.to_str()

item : {} -> _
item = |_| one

txt = |d| show(item(d))

expect txt({}) == "a"

txt_through_local = |d| {
    v = item(d)
    show(v)
}

expect txt_through_local({}) == "a"

expect show(item({})) == "a"

items = ["a"]

first : {} -> _
first = |_| items.first() ?? crash "empty"

expect show(first({})) == "a"

pick : Bool -> _
pick = |c| if c one else two

expect show(pick(True)) == "a"

expect show(pick(False)) == "b"

tagged : {} -> [Held(_), Empty]
tagged = |_| Held(one)

shown = |held| match held {
    Held(s) => show(s)
    Empty => "empty"
}

expect shown(tagged({})) == "a"

unwrap = |p| {
    inner : {} -> Try(_, [Bad])
    inner = |_| p
    match inner({}) {
        Ok(v) => v
        Err(Bad) => crash "bad"
    }
}

expect unwrap(Ok("s")) == "s"

expect unwrap(Ok(3.U8)) == 3

# `p` stands at the declared position and at the hole, and its own function
# gives it a narrower row than the declared one.
only_a : [A] -> U8
only_a = |_| 1

declared_and_inferred = |p| {
    inner : {} -> [T([A, B], _)]
    inner = |_| T(p, p)
    n = only_a(p)
    match inner({}) {
        T(A, A) => 10.U8 + n
        T(B, _) => 20
        _ => 30
    }
}

expect declared_and_inferred(A) == 11
