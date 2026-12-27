# Repro for https://github.com/roc-lang/roc/issues/13898
# A record field whose `??` default is a call returning a function, left out,
# runs that function and prints `yes` under every specialization strategy.
Sig(ctx, a) := { read : ctx -> a }

Row(ctx) := { outer : ctx, index : U64 }

Elem(ctx) := { render : ctx -> Str }

const : a -> Sig(ctx, a)
const = |v| { read: |_| v }

Props(ctx) := {
	enabled : Sig(ctx, Bool) ?? const(Bool.True),
}

button : Props(ctx) -> Elem(ctx)
button = |props| {
	read = props.enabled.read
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

view : Elem(Row({}))
view = button({})

main! = |_args| {
	r = view.render
	echo!(r({ outer: {}, index: 0 }))
	Ok({})
}
