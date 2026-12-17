# Dec is a fixed-point decimal, so a Dec difference that leaves Dec's range
# crashes with the Decimal subtraction message, not an integer's. The
# subtrahend comes from the arguments, so the compiler cannot evaluate the
# difference ahead of time.
main! = |args| {
	n = U64.from_str(args.get(0) ?? "1") ?? 1
	x = Dec.lowest + n.to_dec()
	echo!("start ${x.to_str()}\n")
	echo!("difference ${(x - 2.0).to_str()}\n")
	Ok({})
}
