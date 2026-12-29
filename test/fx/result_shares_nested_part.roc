app [main!] { pf: platform "./platform/main.roc" }

import pf.Stdout

# Each function returns a record that stores one value twice: directly in a
# field, and inside a nested record or tuple in another field.

Player : { name : Str, rival : Str, tag : (Str, Str) }

play : U64 -> Player
play = |n| if n == 0 {
	{ name: "Sam", rival: "nobody", tag: ("", "") }
} else {
	before = play(n - 1)
	name = "${before.name}+${n.to_str()}"
	{ name, rival: before.name, tag: (name, "level ${n.to_str()}") }
}

Point : { x : U64, y : U64 }

Shape : { p : Point, q : U64 }

Outer : { a : Point, b : U64, c : Shape }

wrap : Shape, U64 -> Outer
wrap = |s, k| {
	if k > 5 {
		{ a: s.p, b: 100, c: s }
	} else {
		{ a: { x: 0, y: 0 }, b: 0, c: s }
	}
}

# Recursive, so that its result is not known while compiling.
seven : U64 -> U64
seven = |n| if n > 7 { seven(n - 1) } else { n }

main! = || {
	n = seven(20)
	Stdout.line!(Str.inspect(play(n - 4)))

	shape = { p: { x: 1, y: 2 }, q: n }
	Stdout.line!(Str.inspect(wrap(shape, n)))
	Stdout.line!(Str.inspect(wrap(shape, n - 4)))
}
