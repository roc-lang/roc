# Methods that pass a literal on at their type parameter, chosen by an operator
# or a derived codec rather than by a call.

Near(a) := [At(a)].{
	at : a -> Near(a)
	at = |x| Near.At(x)

	holds : Near(a), a -> Bool where [a.is_eq : a, a -> Bool]
	holds = |Near.At(x), y| x == y

	is_eq = |l, r| l.holds(5) and r.holds(6)
}

Chain(a) := [Link(a, List(Chain(a)))].{
	is_eq = |Chain.Link(x, xs), Chain.Link(y, ys)| x == y + 1 and xs == ys
}

Label(a) := [Of(List(a))].{
	none : {} -> Label(a)
	none = |_| Label.Of([])

	first : a -> Label(a)
	first = |x| Label.Of([x])

	get : Label(a), a -> a
	get = |Label.Of(xs), default|
		match xs {
			[x, ..] => x
			[] => default
		}

	encoder_for : encoding -> (Label(a), state -> Try(state, err))
		where [
			encoding.encode_str : Str, state -> Try(state, err),
			a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]),
			a.to_str : a -> Str,
		]
	encoder_for = |_encoding| {
		Encoding : encoding

		|l, state| Encoding.encode_str(l.get(5).to_str(), state)
	}
}

equal = |a, b| a == b

in_lists = |a, b| [a] == [b]

in_tags = |a, b| [T({ a, n: 1.U8 })] == [T({ a: b, n: 1.U8 })]

near = |x, y| Near.at(x) == Near.at(y)

near_lists = |x, y| [Near.at(x)] == [Near.at(y)]

link = |x, xs| Chain.Link(x, xs)

unlabeled = |_| Json.to_str({ f: Label.none({}) })

unlabeled_deep = |_| {
	go = |_| Json.to_str({ f: [{ g: Label.none({}) }] })
	go({})
}

labeled = |l| Json.to_str({ f: Label.none({}), g: l })

expect Near.at(5.U8) == Near.at(6)
expect !(Near.at(5.U8) == Near.at(5))
expect Near.at(5) == Near.at(6)
expect !(Near.at(6.I64) == Near.at(6))
expect equal(Near.at(5.U8), Near.at(6)) and !equal(Near.at(5.U8), Near.at(5))
expect in_lists(Near.at(5.U16), Near.at(6)) and !in_lists(Near.at(5.U16), Near.at(5))
expect in_tags(Near.at(5.U64), Near.at(6)) and !in_tags(Near.at(5.U64), Near.at(7))
expect near(5.U8, 6) and !near(5.U8, 5)
expect near_lists(5.U32, 6) and !near_lists(5.U32, 7)
expect link(3.U8, [link(9, [])]) == link(2, [link(8, [])])
expect !(link(3.U8, [link(9, [])]) == link(2, [link(9, [])]))
expect in_lists(link(3.U8, [link(9, [])]), link(2, [link(8, [])]))
expect Json.to_str({ f: Label.none({}) }) == Json.to_str({ f: Label.first(5.0) })
expect unlabeled({}) == Json.to_str({ f: Label.first(5.0) })
expect unlabeled_deep({}) == Json.to_str({ f: [{ g: Label.first(5.0) }] })
expect labeled(Label.first(7.U8)) == Json.to_str({ f: Label.first(5.0), g: "7" })
expect labeled(Label.none({})) == Json.to_str({ f: Label.first(5.0), g: Label.first(5.0) })

main! = |_args| Ok({})
