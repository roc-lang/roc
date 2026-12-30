# A polymorphic top-level value is evaluated once for each closed type it is
# used at. A use where a nominal type stands for one of the value's records or
# tag unions is an instance at that nominal type, with its field order, its
# methods, and its `to_inspect`, not at the plain record of the same fields.
Pad(p) := { x : U8, _ : p, w : U16 }.{
	to_inspect : Pad(p) -> Str
	to_inspect = |s| "<pad ${s.w.to_str()}>"
}

Color := [Red, Blue].{
	to_inspect : Color -> Str
	to_inspect = |_| "<color>"
}

# An opaque type without a `to_inspect` hides its fields.
Sealed :: { x : U8, w : U16 }.{
	make : U16 -> Sealed
	make = |w| { x: 1, w }
}

Outer := { pad : Pad(U8), tail : U64 }

read = { f: |p| p.w }

show = { f: |p| "${p.w.to_str()} ${Str.inspect(p)}" }

both = { f: |p| (p, p.w) }

tag = {
	f: |c| match c {
		Red => "red ${Str.inspect(c)}"
		_ => "other ${Str.inspect(c)}"
	},
}

deep = { f: |o| (o.pad.w, Str.inspect(o.pad)) }

# A function made by a call.
labeled = |prefix| |p| "${prefix}${p.w.to_str()}${Str.inspect(p)}"

named = labeled("n")

{ first, second } = { first: |p| "${p.w.to_str()}${Str.inspect(p)}", second: 1.U8 }

# The instance is named by this function's caller.
via = |q| ((both.f)(q), q.w)

# Each argument is an instance of its own, whatever the other one is.
two : { w : U16, ..r }, { w : U16, ..r } -> Str
two = |a, b| "${(show.f)(a)} ${(show.f)(b)}"

alias = show.f

out = alias(small)

small : Pad(U8)
small = { x: 1, w: 2 }

main! = |args| {
	n = args.len()
	big : Pad(U64)
	big = { x: 3, w: if (n == 0) 4 else 5 }
	plain = { w: 7.U16, z: "z" }
	red : Color
	red = if (n == 0) Red else Blue
	outer : Outer
	outer = { pad: small, tail: n }

	echo!("${(read.f)(small).to_str()} ${(read.f)(big).to_str()} ${(read.f)(plain).to_str()}\n")
	echo!("${(show.f)(small)} ${(show.f)(big)} ${(show.f)(plain)}\n")
	echo!("${two(small, { x: 1.U8, w: 6.U16 })} ${two({ x: 1.U8, w: 6.U16 }, small)}\n")
	echo!("${out} ${alias(big)}\n")
	echo!("${Str.inspect(via(small))} ${Str.inspect(via(big))} ${Str.inspect(via(plain))}\n")
	echo!("${(tag.f)(red)} ${(tag.f)(Green)}\n")
	echo!("${Str.inspect((deep.f)(outer))}\n")
	echo!("${first(small)} ${first(big)} ${first({ w: 5.U16, z: second })}\n")
	echo!("${named(small)} ${named(big)} ${named(plain)} ${named(Sealed.make(3))}\n")
	Ok({})
}
