# Constants whose own types a join in one program widens or lifts: each `bare`
# constant shares `ask`'s result row with a constant declaring more tags or a
# named type, and is stored at the type it has itself. So is a value a constant's
# function captures.

send : {} -> [Mid([Text])]
send = |_| Mid(Text)

ask : ({} -> [Mid([Text])]) -> [Mid([Text])]
ask = |make| make({})

asks : Bool -> Bool
asks = |b| b

show = |v, n| if n > 100 {
	"many"
} else {
	Str.inspect(v)
}

# Data alone: the payload's bare `Ok` meets a `Try`.
bare_data = if asks(True) {
	Data(Ok("a bare string long enough for the heap"))
} else {
	ask(send)
}

lifted_data : [Alpha, Mid([Big, Text]), Data(Try(Str, U64))]
lifted_data = if asks(True) {
	Data(Err(2))
} else {
	ask(send)
}

# The same beside a function.
bare_beside = {
	f: |n| n + 1.U64,
	t: if asks(True) {
		Beside(Ok(1.U64))
	} else {
		ask(send)
	},
}

lifted_beside : { f : U64 -> U64, t : [Alpha, Mid([Big, Text]), Beside(Try(U64, U64))] }
lifted_beside = {
	f: |n| n + 2,
	t: if asks(True) {
		Beside(Ok(2))
	} else {
		ask(send)
	},
}

# The widened tag holds the function, so its payloads are reached at a tag
# position the wider row does not share.
bare_inside = if asks(True) {
	Inside(|n| n + 3.U64, [Ok("listed"), Ok("b")], 7.U64)
} else {
	ask(send)
}

lifted_inside : [Alpha, Mid([Big, Text]), Inside((U64 -> U64), List(Try(Str, U64)), U64)]
lifted_inside = if asks(True) {
	Inside(|n| n + 4, [Ok("c"), Err(4)], 8)
} else {
	ask(send)
}

# A box holds both a function and a lifted part.
bare_boxed = if asks(True) {
	Boxed(Box.box({ g: |n| n + 5.U64, r: Ok(1.U64) }))
} else {
	ask(send)
}

lifted_boxed : [Alpha, Mid([Big, Text]), Boxed(Box({ g : U64 -> U64, r : Try(U64, Str) }))]
lifted_boxed = if asks(True) {
	Boxed(Box.box({ g: |n| n + 6, r: Ok(2) }))
} else {
	ask(send)
}

# A recursive type holds functions beside a lifted part.
Chain := [End, Link({ run : U64 -> U64, rest : Chain })]

bare_chain = if asks(True) {
	Chained({ chain: Chain.Link({ run: |n| n + 1, rest: Link({ run: |n| n + 10, rest: End }) }), r: Ok(1.U64) })
} else {
	ask(send)
}

lifted_chain : [Alpha, Mid([Big, Text]), Chained({ chain : Chain, r : Try(U64, Str) })]
lifted_chain = if asks(True) {
	Chained({ chain: Link({ run: |n| n + 100, rest: End }), r: Ok(2) })
} else {
	ask(send)
}

# A function captures the value, beside data and in a box.
bare_captured = {
	v = if asks(True) {
		Held(Ok("a captured string long enough for the heap"), |n| n + 7.U64)
	} else {
		ask(send)
	}
	{ go: |n| read_held(v, n), boxed: Box.box(|n| read_held(v, n + 1)) }
}

lifted_captured = {
	v : [Alpha, Mid([Big, Text]), Held(Try(Str, U64), (U64 -> U64))]
	v = if asks(True) {
		Held(Err(9), |n| n + 8)
	} else {
		ask(send)
	}
	{ go: |n| read_held(v, n), boxed: Box.box(|n| read_held(v, n + 1)) }
}

# A captured tag of a row the program widens, with no named type.
widened_captured = {
	v = if asks(True) {
		Zed([1.U8, 2], "a widened string long enough for the heap")
	} else {
		ask(send)
	}
	|n| show(v, n)
}

wider_captured = {
	v : [Alpha(U64, U64, U64), Mid([Big, Text]), Beta, Zed(List(U8), Str)]
	v = if asks(True) {
		Alpha(1, 2, 3)
	} else {
		ask(send)
	}
	|n| show(v, n)
}

read_held = |value, n| match value {
	Held(result, f) => Str.inspect((f(n), show(result, n)))
	Mid(_) => "mid"
	Alpha => "alpha"
}

follow : Chain, U64 -> U64
follow = |chain, n| match chain {
	End => n
	Link(link) => follow(link.rest, (link.run)(n))
}

read_inside = |value, n| match value {
	Inside(f, list, k) => Str.inspect((f(n), list, k))
	Mid(_) => "mid"
	Alpha => "alpha"
}

read_boxed = |value, n| match value {
	Boxed(boxed) => {
		held = Box.unbox(boxed)
		Str.inspect(((held.g)(n), show(held.r, n)))
	}
	Mid(_) => "mid"
	Alpha => "alpha"
}

read_chain = |value, n| match value {
	Chained(held) => Str.inspect((follow(held.chain, n), show(held.r, n)))
	Mid(_) => "mid"
	Alpha => "alpha"
}

main! = |args| {
	# Known only at run time, so every constant is read from its stored value.
	n = List.len(args)

	echo!("${show(bare_data, n)} ${show(lifted_data, n)}\n")
	echo!("${Str.inspect(((bare_beside.f)(n), show(bare_beside.t, n), (lifted_beside.f)(n), show(lifted_beside.t, n)))}\n")
	echo!("${read_inside(bare_inside, n)} ${read_inside(lifted_inside, n)}\n")
	echo!("${read_boxed(bare_boxed, n)} ${read_boxed(lifted_boxed, n)}\n")
	echo!("${read_chain(bare_chain, n)} ${read_chain(lifted_chain, n)}\n")
	echo!("${(bare_captured.go)(n)} ${(lifted_captured.go)(n)}\n")
	echo!("${Box.unbox(bare_captured.boxed)(n)} ${Box.unbox(lifted_captured.boxed)(n)}\n")
	echo!("${widened_captured(n)} ${wider_captured(n)}\n")
	Ok({})
}
