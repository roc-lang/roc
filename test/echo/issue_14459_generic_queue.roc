# repro for https://github.com/roc-lang/roc/issues/14459
# `pop` calls itself with its two lists swapped, and each list must stay alive
# for the next round. `walk` visits the numbers 1 to 15 breadth first.
Queue(a) : { front : List(a), back : List(a) }

pop : Queue(a) -> Try((a, Queue(a)), [Empty])
pop = |{ front, back }| match front {
	[x, .. as rest] => Ok((x, { front: rest, back }))
	[] => if back.is_empty() Err(Empty) else pop({ front: back, back: [] })
}

walk : Queue(a), List(a), (a -> List(a)) -> List(a)
walk = |queue, out, next| match pop(queue) {
	Err(Empty) => out
	Ok((x, rest)) => walk({ ..rest, back: rest.back.concat(next(x)) }, out.append(x), next)
}

main! = |_| {
	next = |n| if n < 8 [n * 2, n * 2 + 1] else []
	echo!(Str.inspect(walk({ front: [1.U64], back: [] }, [], next)))
	Ok({})
}
