# The compiler generates `map` for a tag union. Where these programs call it, a
# part of the union's type is still undecided, or only the caller decides which
# named type a part of it is.

A := [A].{
	value : A -> U64
	value = |_| 7
}

Only := [One].{
	name : Only -> Str
	name = |One| "one"
}

Paint := [Red, Blue].{
	name : Paint -> Str
	name = |paint| match paint {
		Red => "red"
		Blue => "blue"
	}
}

Light := [Red, Blue].{
	name : Light -> Str
	name = |light| match light {
		Red => "stop"
		Blue => "go"
	}
}

first = |v| match v.map(|a| a.value()) {
	Some(n) => n
	Nothing => 0
}

first! = |v| match v.map!(
	|a| {
		echo!("visit\n")
		a.value()
	},
) {
	Some(n) => n
	Nothing => 0
}

index = |color| match color {
	Red => 1.U8
	Blue => 2
}

indexed = |v| v.map(|color| (index(color), color))

raise = |v| {
	raised = v.map(|n| n + 1)
	match raised {
		Num(n) => (n, raised)
		Mark(One) => (0, raised)
	}
}

search = |word| if (word == "") NoSearch else Found([])

main! = |args| {
	word = args.first() ?? "a"

	some : [Some(A), Nothing]
	some = if (word == "") Nothing else Some(A.A)
	echo!("unannotated ${first(some).to_str()}\n")
	echo!("effectful ${first!(some).to_str()}\n")

	echo!("empty list ${Str.inspect(search(word).map(|_| "found"))}\n")
	echo!("literal ${Str.inspect(Some("12").map(|text| U64.from_str(text)))}\n")

	paint : [Lit(Paint), Dark]
	paint = if (word == "") Dark else Lit(Blue)
	light : [Lit(Light), Dark]
	light = if (word == "") Dark else Lit(Blue)
	match (indexed(paint), indexed(light)) {
		(Lit((i, p)), Lit((j, l))) => echo!("named ${(i + j).to_str()} ${p.name()} ${l.name()}\n")
		_ => echo!("named dark\n")
	}

	mark : [Num(U64), Mark(Only)]
	mark = if (word == "") Num(1) else Mark(One)
	(n, raised) = raise(mark)
	match raised {
		Mark(only) => echo!("other payload ${n.to_str()} ${only.name()}\n")
		Num(more) => echo!("other payload ${more.to_str()}\n")
	}
	Ok({})
}
