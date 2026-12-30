app [main!] {}

# Each state holds the function that takes the next number. Both functions call
# `advance` in tail position and hand it their own allocation to repack:
# `narrow`'s holds one `U64`, and `wide`'s holds nine. `advance` returns either
# kind of state, so it can repack both allocations, each only with a closure of
# the size it has room for.

State := [State(U64, Box((U64 -> State)))]

Eight : { a : U64, b : U64, c : U64, d : U64, e : U64, f : U64, g : U64, h : U64 }

eight : U64 -> Eight
eight = |n| { a: n, b: n, c: n, d: n, e: n, f: n, g: n, h: n }

advance : U64, Eight, U64 -> State
advance = |total, kept, n| if n % 3 == 0 {
	narrow(total + kept.a + kept.h)
} else {
	wide(total + n, { ..kept, a: kept.h + n, h: kept.b + n })
}

wide : U64, Eight -> State
wide = |total, kept| State.State(total, Box.box(|n| advance(total, kept, n)))

narrow : U64 -> State
narrow = |total| State.State(total, Box.box(|n| advance(total, eight(n), n)))

# Steps two states in turn, with lists allocated between them, and counts the
# list items that no longer hold the value they were made with.
run : State, State, U64, U64, U64 -> (U64, U64)
run = |State.State(left_total, left), State.State(right_total, right), n, last, changed| if n == last {
	(left_total + right_total, changed)
} else {
	before = List.repeat(n, 6)
	next_left = (Box.unbox(left))(n)
	after = List.repeat(n, 2)
	next_right = (Box.unbox(right))(n + 1)
	run(next_left, next_right, n + 1, last, changed + before.count_if(|item| item != n) + after.count_if(|item| item != n))
}

main! = |args| {
	n = args.len()
	(total, changed) = run(narrow(n), wide(n, eight(n + 1)), n, n + 60, 0)
	echo!("${total.to_str()} ${changed.to_str()}")
	Ok({})
}
