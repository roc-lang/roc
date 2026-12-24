# A padded nominal record is stored in its declared field order, and a plain
# record is not. A function made by an expression takes any record with the
# fields it reads, so its worker under `--specialize=no` learns where each
# field is, and which `to_inspect` prints the record, from the whole type each
# use passes.
Pad(p) := { x : U8, _ : p, w : U16 }.{
	make : U8, U16 -> Pad(p)
	make = |x, w| { x, w }

	in_record : Pad(p) -> U16
	in_record = { f: |s| s.w }.f

	in_tuple : Pad(p) -> U16
	in_tuple = (|s| s.w, 1.U8).0

	through_call : Pad(p) -> U16
	through_call = wrap(|s| s.w).f
}

Plain := { x : U8, _ : U8, w : U16 }.{
	make : U8, U16 -> Plain
	make = |x, w| { x, w }

	in_record : Plain -> U16
	in_record = { f: |s| s.w }.f
}

Wide := { a : U64, _ : U64, b : U64 }

Named := { small : U8, _ : U8, name : Str, count : U16 }.{
	to_inspect : Named -> Str
	to_inspect = |n| "<named ${n.name} ${n.count.to_str()}>"
}

Secret := { id : U64, key : Str }.{
	to_inspect : Secret -> Str
	to_inspect = |_| "<secret>"
}

wrap : (a -> b) -> { f : a -> b }
wrap = |f| { f: f }

apply_all = |fs, v| fs.map(|f| f(v))

main! = |args| {
	n = args.len()

	a : Pad(U8)
	a = Pad.make(1, 2)
	b : Pad(U64)
	b = Pad.make(1, 2)
	c = Plain.make(1, 2)
	echo!("${a.in_record().to_str()} ${b.in_record().to_str()} ${a.in_tuple().to_str()} ${b.in_tuple().to_str()} ${a.through_call().to_str()} ${b.through_call().to_str()} ${c.in_record().to_str()}\n")

	# A closure over a value only known at run time, called directly.
	get = |x| x.b + n
	wide : Wide
	wide = { a: 1, b: 2 }
	echo!("${get(wide).to_str()} ${get({ b: 5, z: 1.U8 }).to_str()}\n")

	# The same closures as values: in a record, in a list, and passed on.
	field = { f: |s| s.w.to_u64() + n }
	show = { f: |s| "${n.to_str()} ${s.id.to_str()} ${Str.inspect(s)}" }
	log = |s| "${n.to_str()} ${s.id.to_str()} ${Str.inspect(s)}"
	secret = Secret.{ id: 1, key: "hunter2" }
	echo!("${(field.f)(b).to_str()} ${(show.f)(secret)} ${log(secret)} ${log({ id: 3.U64 })}\n")
	echo!("${Str.inspect(apply_all([|s| s.w.to_u64() + n, |s| s.x.to_u64() + n], b))}\n")

	# Refcounted fields read and replaced through the use's layout.
	named : Named
	named = { small: 1, name: "a name too long to be stored inline", count: 7 }
	rename = |r| { ..r, name: Str.concat(r.name, n.to_str()) }
	pair = |r| (r.name, r, [r, rename(r)])
	echo!("${Str.inspect(pair(named))}\n")
	echo!("${Str.inspect(pair({ name: "plain", z: 1.U8 }))}\n")
	Ok({})
}
