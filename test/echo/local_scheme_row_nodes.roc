# Each use of a generalized local function gives the records and tag unions in
# its type a whole type: a nominal, with its field order and methods, or the
# plain one. Every way of using such a function hands that whole type on.
Pad(p) := { x : U8, _ : p, w : U16 }.{
	to_inspect : Pad(p) -> Str
	to_inspect = |s| "<pad ${s.w.to_str()}>"

	name : Pad(p) -> Str
	name = |s| "pad${s.w.to_str()}"

	is_eq : Pad(p), Pad(p) -> Bool
	is_eq = |a, b| a.w == b.w
}

Color := [Red, Blue].{
	to_inspect : Color -> Str
	to_inspect = |_| "<color>"
}

Id := { id : U64 }.{
	to_inspect : Id -> Str
	to_inspect = |_| "<id>"
}

top_name = |l| "${l.x.to_str()}${l.name()}"

twice = |f, v| "${f(v)}${f(v)}"

make = |p| || (p.w, Str.inspect(p))

stored_pad : Pad(U8)
stored_pad = { x: 1, w: 2 }

stored = make(stored_pad)

# A polymorphic value holding a function, instantiated at each use.
holder = { f: |p| "${p.w.to_str()} ${Str.inspect(p)}" }

main! = |args| {
	n = args.len()
	a : Pad(U8)
	a = { x: 1, w: 2 }
	b : Pad(U64)
	b = { x: 3, w: 4 }
	plain = { w: 7.U16, z: "z" }

	# Results closed at a use, or lifted into a nominal there.
	pick = |k| {
		c = if (k == n) Red else Blue
		(c, Str.inspect(c))
	}
	mk = |x| {
		r = { id: x + n }
		(r, Str.inspect(r))
	}
	color : (Color, Str)
	color = pick(0)
	id : (Id, Str)
	id = mk(3)
	echo!("${color.1} ${pick(0).1} ${id.1} ${mk(3).1}\n")

	# Methods the use's whole type selects.
	named = |l| "${(l.x.to_u64() + n).to_str()}${l.name()}"
	eq = |l, r| (l.x.to_u64() + n == r.x.to_u64() + n, l == r)
	alias = named
	held = { f: |l| "${(l.x.to_u64() + n).to_str()}${l.name()}" }
	echo!("${named(a)} ${twice(named, b)} ${alias(a)} ${(held.f)(b)} ${top_name(a)} ${twice(top_name, b)}\n")
	echo!("${Str.inspect(eq(a, { x: 3, w: 2 }))} ${Str.inspect(eq({ x: 1.U8, z: 1.U8 }, { x: 1, z: 2 }))}\n")

	# Recursion, and a rest pattern.
	loop = |p, k| if (k == n) Str.inspect(p) else loop(p, k - 1)
	walk = |p, k, acc| if (k == n) (p.w, p, acc) else walk(p, k - 1, acc + p.w)
	split = |p| {
		{ w, ..rest } = p
		(w, Str.inspect(rest), Str.inspect(p))
	}
	echo!("${loop(a, 3)} ${loop(plain, 3)}\n")
	echo!("${Str.inspect(walk(b, 3, 0))} ${Str.inspect(walk(plain, 3, 0))}\n")
	echo!("${Str.inspect(split(a))} ${Str.inspect(split(plain))}\n")

	# A local function made inside another, reading both records.
	outer = |q, r| {
		inner = |t| (t.w.to_u64() + q.w.to_u64() + n, Str.inspect(t), Str.inspect(q))
		again = || q.w.to_u64() + n
		(inner(q), inner(r), again())
	}
	echo!("${Str.inspect(outer(a, b))}\n${Str.inspect(outer(plain, a))}\n")

	# Function values stored at compile time, called there and at run time.
	echo!("${Str.inspect(stored())} ${(holder.f)(stored_pad)} ${(holder.f)(b)} ${(holder.f)({ w: 5.U16, z: "z" })}\n")
	Ok({})
}
