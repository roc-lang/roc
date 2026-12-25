# A method that performs effects runs where the program calls it by name.
Points := { n : U64 }.{
	plus! : Points, Points => Points
	plus! = |a, b| {
		echo!("adding\n")
		{ n: a.n + b.n }
	}
}

twice! = |p| p.plus!(p)

main! = |_| {
	echo!("${twice!(Points.{ n: 4 }).n.to_str()}\n")
	Ok({})
}
