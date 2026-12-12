# Let-bound closures inside a polymorphic function, passed as function
# values: 0-argument ones, and one whose unused argument has a type variable
# for its type. Every expect passes under every backend.
Node(ctx) := [
    Leaf((ctx -> Str)),
    When(Bool, (() -> Node(ctx)), (() -> Node(ctx))),
]

CtxA := { text : Str }.{
    read : CtxA -> Str
    read = |c| c.text
}

CtxB := { num : U64 }.{
    read : CtxB -> Str
    read = |c| c.num.to_str()
}

eval : Node(ctx), ctx -> Str
eval = |n, c| match n {
    Leaf(f) => f(c)
    When(cond, yes, no) => if (cond) eval(yes(), c) else eval(no(), c)
}

when_node : Bool, (() -> Node(ctx)), (() -> Node(ctx)) -> Node(ctx)
when_node = |cond, yes, no| When(cond, yes, no)

widget : { flag : Bool, label : Str } -> Node(ctx)
    where [ctx.read : ctx -> Str]
widget = |props| {
    display_elem = || Leaf(|c| "${c.read()}:${props.label}")
    editor_elem = || if (props.flag) display_elem() else Leaf(|c| c.read())
    if (props.flag) when_node(props.flag, editor_elem, display_elem) else display_elem()
}

call_with : (a -> Node(ctx)), a -> Node(ctx)
call_with = |f, x| f(x)

ignoring_widget : { label : Str } -> Node(ctx)
    where [ctx.read : ctx -> Str]
ignoring_widget = |props| {
    ignoring = |_unused| Leaf(|c| "${c.read()}:${props.label}")
    call_with(ignoring, ["dropped", "words"])
}

expect {
    n : Node(CtxA)
    n = widget({ flag: Bool.True, label: "hi" })
    eval(n, { text: "world" }) == "world:hi"
}

expect {
    n : Node(CtxB)
    n = widget({ flag: Bool.False, label: "hi" })
    eval(n, { num: 7 }) == "7:hi"
}

expect {
    n : Node(CtxA)
    n = ignoring_widget({ label: "hi" })
    eval(n, { text: "world" }) == "world:hi"
}
