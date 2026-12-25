# A Dec multiplication by a literal whose product does not fit crashes with the
# general multiplication's message. The factor comes from the arguments, so
# the compiler cannot evaluate the product ahead of time.
main! = |args| {
	n = U64.from_str(args.get(0) ?? "1") ?? 1
	x = Dec.from_attos(170141183460469231731687303715884105727 // (n.to_i128() + 1))
	echo!("half ${(x * 0.5).to_str()}\n")
	echo!("product ${(x * 3.5).to_str()}\n")
	Ok({})
}
