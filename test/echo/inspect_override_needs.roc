# A `to_inspect` that inspection uses can need more than its value: number
# literals whose type the use decides, and the codecs of what it encodes. Here
# the overrides belong to a type of this module, to a generic type, to a local
# type of a recursive function, and to an imported module.

import InspectOverrideLib
Count := { count : U64 }.{
	to_inspect = |c| "N(${(c.count + 1).to_str()})"
}

Phantom(a) := [P(U8)].{
	to_inspect = |P(n)| "P(${n.plus(1).to_str()})"
}

Enc := { inner : { x : U8 } }.{
	to_inspect = |e| Json.to_str({ inner: e.inner, n: 2 })
}

show = |n, v| {
	Local(b) := [L(U8), M(b)].{
		to_inspect = |_l| show(0, 7)
	}
	local : Local(Str)
	local = Local.M("z")
	if (n == 0) Json.to_str({ v: v }) else Str.inspect({ l: [local], i: Local.M(1.I64) }).concat(Json.to_str({ v: v }))
}

main! = |_| {
	p : Phantom(Str)
	p = Phantom.P(4)
	echo!("${Str.inspect([Count.{ count: 3 }])} ${Str.inspect({ p, q: [p] })} ${Str.inspect(Enc.{ inner: { x: 1 } })}\n")
	echo!("${show(0, 3.U8)} ${show(1, 3.U8)}\n")
	echo!("${Str.inspect([InspectOverrideLib.Count.{ count: 3 }])} ${Str.inspect({ e: InspectOverrideLib.Enc.{ inner: { x: 1 } } })} ${Str.inspect(InspectOverrideLib.Gen.{ v: "s", n: 4 })}\n")
	echo!("${InspectOverrideLib.show(0, 3.U8)} ${InspectOverrideLib.show(1, 3.U8)}\n")
	Ok({})
}
