# An operator needs a pure method, so both uses of `+` are errors, and neither
# runs at compile time, where the host function that `echo!` calls does not
# exist.
Points := { n : U64 }.{
	plus : Points, Points => Points
	plus = |a, b| {
		echo!("adding")
		{ n: a.n + b.n }
	}
}

total = Points.{ n: 1 } + Points.{ n: 2 }

twice = |p| p + p

main! = |_| {
	echo!(total.n.to_str())
	echo!(twice(Points.{ n: 4 }).n.to_str())
	Ok({})
}
