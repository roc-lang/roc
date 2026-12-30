# A type parameter that only an unnamed field mentions still decides the layout
# of every value of the type, whatever a function given one reads of it.
Ph(p) := { x : U8, _ : p, w : U16 }.{
	skip : Ph(p) -> Str
	skip = |_| "<ph>"
}

Wrap(p) := { ph : Ph(p), n : U8 }.{
	skip : Wrap(p) -> Str
	skip = |_| "<wrap>"
}

Many(p) := { x : U8, _ : List(p), w : U16 }.{
	skip : Many(p) -> Str
	skip = |_| "<many>"
}

main! = |args| {
	w = if (args.len() == 0) 2.U16 else 3
	a : Ph(U8)
	a = { x: 1, w }
	b : Ph(U64)
	b = { x: 1, w }
	c : Wrap(U64)
	c = { ph: b, n: 1 }
	d : Many(U64)
	d = { x: 1, w }
	echo!("${a.skip()} ${b.skip()} ${c.skip()} ${d.skip()}\n")
	Ok({})
}
