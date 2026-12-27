# repro for https://github.com/roc-lang/roc/issues/11992 under `--specialize=no`
#
# A top-level value may refer to itself from inside a function in its own
# definition, and a local function may refer to itself when it is a plain
# lambda. The program also covers a callable-holding nominal value placed in a
# tag payload, which Boxy converts through lowering rather than a runtime
# adapter.

Thing := { call : {} -> [Again(Thing), Done], name : Str }

Holder := { call : {} -> Str }

walk : Thing, U64, Str -> Str
walk = |t, n, acc| if n == 0 acc else match (t.call)({}) {
	Again(next) => walk(next, n - 1, acc.concat(next.name))
	Done => acc
}

top : Thing
top = { call: |{}| Again(top), name: "t" }

pair : a, b -> (a, b)
pair = |x, y| {
	n = x
	f = |{}| (n, y)
	f({})
}

countdown : U64 -> Str
countdown = |start| {
	step : U64 -> Str
	step = |n| if start > 100 "big" else if n == 0 "done" else step(n - 1)
	step(start)
}

main! = |args| {
	k = List.len(args)
	holder : Holder
	holder = { call: |{}| "h" }
	wrapped = if k == 0 Wrap(holder) else Missing
	(p, q) = pair(Str.repeat("x", 3), k + 2)
	echo!(
		Str.join_with(
			[
				walk(top, 2, ""),
				"${p}${q.to_str()}",
				countdown(k + 5),
				countdown(k + 500),
				match wrapped {
					Wrap(h) => (h.call)({})
					Missing => "m"
				},
			],
			",",
		),
	)
	Ok({})
}
