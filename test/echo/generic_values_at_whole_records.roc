# A literal of a custom type and a polymorphic value read inside a generic
# function are evaluated once for each closed type the function's callers give
# them. Where that type is built from one of the function's records, it is built
# from the whole type the caller's record has: a nominal type with its own field
# order and `to_inspect`, or a plain record. That holds however many functions
# the read is forwarded through, and for two records of one signature with the
# same fields and the same row variable.
Pad(p) := { x : U8, _ : p, w : U16 }.{
	to_inspect : Pad(p) -> Str
	to_inspect = |s| "<pad ${s.w.to_str()}>"
	name : Pad(p) -> Str
	name = |s| "pad${s.w.to_str()}"
}

Shower(a) := { n : U64, f : a -> Str }.{
	from_numeral : Numeral -> Try(Shower(a), [InvalidNumeral(Str)])
	from_numeral = |_| Ok({ n: 7, f: |x| Str.inspect(x) })
	run : Shower(a), a -> Str
	run = |s, a| "${s.n.to_str()}${(s.f)(a)}"
}

Namer(a) := { f : a -> Str }.{
	from_numeral : Numeral -> Try(Namer(a), [InvalidNumeral(Str)]) where [a.name : a -> Str]
	from_numeral = |_| Ok({ f: |x| x.name() })
	run : Namer(a), a -> Str
	run = |n, a| (n.f)(a)
}

show = { f: |p| "${p.w.to_str()}${Str.inspect(p)}" }

pairs = ({ f: |p| (show.f)(p) }, 1.U8)

(one, _) = pairs

value = |p| (show.f)(p)

destructured = |p| (one.f)(p)

literal = |p| {
	shower : Shower(_)
	shower = 5
	shower.run(p)
}

alias = literal

named = |p| {
	namer : Namer(_)
	namer = 5
	"${namer.run(p)} ${p.w.to_str()}"
}

each : { w : U16, ..r }, { w : U16, ..r } -> Str
each = |a, b| "${value(a)} ${value(b)} ${destructured(b)} ${literal(a)} ${alias(b)}"

mixed : { w : U16, ..r }, { w : U16, ..r } -> Str
mixed = |a, b| "${literal((a, a, b))} ${literal((a, b, b))} ${literal([Ok(a), Err(b)])}"

captured : { w : U16, ..r }, { w : U16, ..r } -> Str
captured = |a, b| {
	inner = |k| "${Str.inspect(k)} ${value(a)} ${literal([b])}"
	local_alias = inner
	"${inner(1.U8)} ${local_alias(b)}"
}

flip : U64, { w : U16, ..r }, { w : U16, ..r } -> Str
flip = |n, a, b| if (n == 0) "" else "${value(a)}${literal(b)};${flop(n - 1, b, a)}"

flop : U64, { w : U16, ..r }, { w : U16, ..r } -> Str
flop = |n, a, b| if (n == 0) "" else "${literal(a)}${value(b)};${flip(n - 1, b, a)}"

main! = |args| {
	pad : Pad(U64)
	pad = { x: 1, w: if (args.len() == 0) 2 else 3 }
	small : Pad(U8)
	small = { x: 1, w: 4 }
	plain = { x: 1.U8, w: 5.U16 }

	echo!("${each(pad, plain)} | ${each(plain, pad)}\n")
	echo!("${mixed(pad, plain)} | ${mixed(plain, pad)}\n")
	echo!("${captured(pad, plain)} | ${captured(plain, pad)}\n")
	echo!("${flip(3, pad, plain)} | ${flip(2, plain, pad)}\n")
	echo!("${named(pad)} | ${named(small)}\n")
	Ok({})
}
