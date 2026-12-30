# `both` puts two rows that end in one open tail in one list, so the tail holds
# the tags of both.
both = |source| {
	first = || {
		_ = source?
		Err(First)
	}
	second = || {
		_ = source?
		Err(Second(2.U8))
	}
	[first(), second()]
}

pair : [..e] -> ([Third, ..e], [Fourth(U8), ..e])
pair = |_| (Third, Fourth(4))

joined = |seed| {
	(a, b) = pair(seed)
	[a, b, seed]
}

show = |result| match result {
	Ok(_) => "ok"
	Err(First) => "First"
	Err(Second(n)) => "Second ${n.to_str()}"
	Err(Boom(n)) => "Boom ${n.to_str()}"
}

main! = |_| {
	start : U8 -> Try({}, [Boom(U8), First, Second(U8)])
	start = |n| if n == 0 Ok({}) else if n == 1 Err(Second(9)) else Err(Boom(n))
	for n in [0, 1, 3] {
		echo!("${Str.join_with(both(start(n)).map(show), ", ")}\n")
	}

	seed : [Third, Fourth(U8), Seed(Str)]
	seed = Seed("s")
	echo!("${Str.inspect(joined(seed))}\n")
	Ok({})
}
