# Issue 13722: a closure reads a captured dictionary twice, once for its
# length and once to insert into it. The second read binds the dictionary
# owned, so taking a field from that binding is no take from the first read.

main! = |args| {
	d0 : Dict(U64, U64)
	d0 = Dict.with_capacity(args.len())
	f = if args.len() > 1 |i| d0.insert(i, d0.len()).len() else |i| i + 10
	echo!(f(1).to_str())
	Ok({})
}
