# `x`'s value is computed at compile time, where it crashes. Running the program
# anyway crashes at the declaration: after "before", and before anything that
# follows it, although no use of `x` runs.
boom : Str -> Str
boom = |_| {
	crash "boom"
}

main! = |args| {
	echo!("before")
	x = boom("s")
	echo!("after")
	if args.len() > 100 {
		echo!(x)
	} else {
		echo!("unused")
	}
	Ok({})
}
