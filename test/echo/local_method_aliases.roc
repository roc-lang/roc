# Methods a local type binds to functions by name, called in the function that
# declares the type, elsewhere in its module, and from another module
import LocalMethodAliasLib

shown : a -> Str where [a.num : a -> U8]
shown = |x| "shown ${x.num().to_str()}"

make = |n| {
	Local := { v : U8 }.{
		num = |l| l.v
		label = shown
		to_inspect = shown
	}
	Local.({ v: n })
}

within = |n, other| {
	Local := { v : U8 }.{
		num = |l| l.v
		label = shown
		to_inspect = shown
	}
	l = Local.({ v: n })
	"${l.label()} ${Str.inspect(l)} ${Str.inspect({ l, other })}"
}

paired : a, b -> Str where [b.to_str : b -> Str]
paired = |_, b| "pair ${b.to_str()}"

ignored : a, b -> Str
ignored = |_, _| "ignored"

# The bindings' annotations name the enclosing function's type variable
annotated : t, t -> Str where [t.to_str : t -> Str]
annotated = |v, w| {
	Local := { v : t }.{
		conv : Local, t -> Str
		conv = paired
		skip : Local, t -> Str
		skip = ignored
		both : Local, c -> Str where [c.to_str : c -> Str]
		both = paired
	}
	l = Local.({ v: v })
	nested = |x, y| "${l.conv(w)} ${l.both(x)} ${l.both(y)}"
	"${l.conv(w)} ${l.skip(w)} ${Local.conv(l, w)} ${nested(w, "s")}"
}

main! = |_| {
	lib = LocalMethodAliasLib.make(1)
	echo!("${lib.label()} ${Str.inspect(lib)} ${Str.inspect([lib])}\n")
	l = make(2)
	echo!("${l.label()} ${Str.inspect(l)} ${Str.inspect([l])}\n")
	echo!("${within(3, "s")} ${within(4, 5.U8)}\n")
	echo!("${annotated(6.U8, 7)}\n")
	echo!("${annotated(8.5.Dec, 9)}\n")
	Ok({})
}
