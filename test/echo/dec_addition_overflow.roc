# Dec is a fixed-point decimal, so a Dec sum that leaves Dec's range crashes
# with the Decimal addition message, not an integer's. The addend comes from
# the arguments, so the compiler cannot evaluate the sum ahead of time.
main! = |args| {
	n = U64.from_str(args.get(0) ?? "1") ?? 1
	x = Dec.highest - n.to_dec()
	echo!("start ${x.to_str()}\n")
	echo!("sum ${(x + 2.0).to_str()}\n")
	Ok({})
}
