Ticks :: [].{
	advance : { tick : U32, .. }, U32 -> U32
	advance = |state, n| {
		x = state.tick.plus_wrap(n)
		match x.bitwise_and(3) {
			0 => x.plus_wrap(1).bitwise_xor(x.shr_wrap(1))
			1 => x.plus_wrap(2).bitwise_xor(x.shr_wrap(2))
			2 => x.plus_wrap(3).bitwise_xor(x.shr_wrap(3))
			_ => x.plus_wrap(4).bitwise_xor(x.shr_wrap(4))
		}
	}

	## Returns the bytes it was given.
	checked : List(U8), U32 -> List(U8)
	checked = |bytes, n| {
		if bytes.len() <= n.to_u64() {
			crash "too few bytes"
		}
		bytes
	}
}
