app [main!] { pf: platform "./static-lib-platform/main.roc" }

# A lane mask that is either itself or its complement, chosen at run time,
# then tested against zero. LLVM folds that test into a comparison of the
# mask against a run-time value, which wasm32's SIMD instruction selection
# must compile rather than crash on. The host's seed is 0, which LLVM cannot
# know.
any_hits : U64, U64, Bool -> Bool
any_hits = |lo, hi, invert| {
	bytes = U8x16.from_u128_bits(lo.to_u128().bitwise_or(hi.to_u128().shl_wrap(64)))
	mask = bytes.eq_lanes(U8x16.splat(32)).to_bitmask()
	hits = if invert mask.bitwise_not() else mask
	hits != 0
}

main! = |seed| {
	spaces = seed + 0x2020_2020_2020_2020
	Str.inspect(
		[
			any_hits(seed, spaces, seed == 0),
			any_hits(seed, spaces, seed != 0),
			any_hits(spaces, spaces, seed == 0),
			any_hits(spaces, spaces, seed != 0),
			any_hits(seed, seed, seed == 0),
			any_hits(seed, seed, seed != 0),
		],
	)
}
