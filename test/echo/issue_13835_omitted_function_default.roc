# repro for https://github.com/roc-lang/roc/issues/13835
# Each record below omits a field whose `??` default is a call returning a
# function over the nominal's type parameter. The default is materialized at
# the field's type, so its call is specialized there.
const : a -> (ctx -> a)
const = |v| |_| v

Props(ctx) := {
    enabled : (ctx -> Bool) ?? const(Bool.True),
}

enabled : Props(ctx) -> (ctx -> Bool)
enabled = |props| props.enabled

Sig(ctx, a) := { read : ctx -> a }

Row(ctx) := { outer : ctx, index : U64 }

Elem(ctx) := { render : ctx -> Str }

sig_const : a -> Sig(ctx, a)
sig_const = |v| { read: |_| v }

Button(ctx) := {
    on : Sig(ctx, Bool) ?? sig_const(Bool.True),
}

button : Button(ctx) -> Elem(ctx)
button = |props| {
    read = props.on.read
    { render: |c| if read(c) "yes" else "no" }
}

each : List(U64), (U64 -> Elem(Row(ctx))) -> Elem(ctx)
each = |items, row| {
    {
        render: |c| Str.join_with(items.map(|i| {
            r = row(i).render
            r({ outer: c, index: i })
        }), ","),
    }
}

direct : Elem(Row({}))
direct = button({})

nested : Elem({})
nested = each([1, 2], |_| button({}))

main! = |_args| {
    through_fn : {} -> Bool
    through_fn = enabled({})
    local : Props({})
    local = {}
    echo!(if through_fn({}) "through a function: yes\n" else "through a function: no\n")
    echo!(if (local.enabled)({}) "local: yes\n" else "local: no\n")
    render_direct = direct.render
    echo!("direct: ${render_direct({ outer: {}, index: 0 })}\n")
    render_nested = nested.render
    echo!("nested: ${render_nested({})}\n")
    Ok({})
}
