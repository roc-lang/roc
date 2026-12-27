# Constants whose stored function values hold lambdas written in their own
# bodies: each lambda's owner is its constant's entry wrapper, which this
# module's object never emits.
Inner :: {}.{
	Gen(a) : U64 -> { value : a, state : U64 }

	map2 : Gen(a), Gen(b), (a, b -> c) -> Gen(c)
	map2 = |ga, gb, combine| |s0| {
		ra = ga(s0)
		rb = gb(ra.state)
		{ value: combine(ra.value, rb.value), state: rb.state }
	}

	u8 : Gen(U8)
	u8 = |s| { value: (s % 256).to_u8_wrap(), state: s + 1 }

	u64 : Gen(U64)
	u64 = |s| { value: s * 10, state: s + 1 }

	# A closure of `map2` capturing a lambda written in `piece`'s body.
	piece : Gen({ kind : U8, raw : U64 })
	piece = map2(u8, u64, |kind, raw| { kind, raw })

	base : U64
	base = 7

	# A lambda written in `scaled`'s body, capturing a local.
	scaled : U64 -> U64
	scaled = {
		factor = base + 1
		|x| x * factor
	}

	# A lambda nested in one written in `adder`'s body.
	adder : U64 -> (U64 -> U64)
	adder = {
		offset = base + 1
		|x| |y| x + y + offset
	}

	# A lambda written in `boxed`'s body, held in a record field.
	boxed : { f : U64 -> U64, label : Str }
	boxed = {
		k = base + 2
		{ f: |x| x + k, label: "boxed" }
	}

	# A lambda written in `tagged`'s body, held in a tag's payload.
	tagged : [Apply(U64 -> U64), Skip]
	tagged = {
		k = base + 3
		Apply(|x| x * k)
	}

	# This module's own code restores `scaled` and returns it.
	get_scaled : {} -> (U64 -> U64)
	get_scaled = |_| scaled
}
