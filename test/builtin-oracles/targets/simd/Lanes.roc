## A scalar model of the 128-bit SIMD vector types, written without any
## vector builtin. A vector is a list of lane values held exactly as [I128],
## so every reference result below is plain wide integer arithmetic: a sum is
## never computed in the lane width and then corrected, a product is never
## split into halves, and a shift is a multiplication or floor division by a
## power of two.
##
## A `Kind` names a lane format. Lane `i` of a vector occupies bits
## `[i * bits, (i + 1) * bits)` of its 128 bits, which `pack` and `unpack`
## state with arithmetic on [U128].
Lanes :: {}.{
	Kind : { bits : U64, signed : Bool }

	u8 : Kind
	u8 = { bits: 8, signed: Bool.False }
	i8 : Kind
	i8 = { bits: 8, signed: Bool.True }
	u16 : Kind
	u16 = { bits: 16, signed: Bool.False }
	i16 : Kind
	i16 = { bits: 16, signed: Bool.True }
	u32 : Kind
	u32 = { bits: 32, signed: Bool.False }
	i32 : Kind
	i32 = { bits: 32, signed: Bool.True }
	u64 : Kind
	u64 = { bits: 64, signed: Bool.False }
	i64 : Kind
	i64 = { bits: 64, signed: Bool.True }

	## The same width with the other signedness.
	flip : Kind -> Kind
	flip = |kind| { bits: kind.bits, signed: !kind.signed }

	## The same signedness at another width.
	resize : Kind, U64 -> Kind
	resize = |kind, bits| { bits, signed: kind.signed }

	count : Kind -> U64
	count = |kind| 128 // kind.bits

	## `2^k` for `k <= 126`.
	pow2 : U64 -> I128
	pow2 = |k| {
		var $p = 1.I128
		var $i = 0.U64
		while $i < k {
			$p = $p * 2
			$i = $i + 1
		}
		$p
	}

	## `2^k` for `k <= 127`.
	pow2u : U64 -> U128
	pow2u = |k| {
		var $p = 1.U128
		var $i = 0.U64
		while $i < k {
			$p = $p * 2
			$i = $i + 1
		}
		$p
	}

	modulus : Kind -> I128
	modulus = |kind| pow2(kind.bits)

	lowest : Kind -> I128
	lowest = |kind| if (kind.signed) 0 - pow2(kind.bits - 1) else 0

	highest : Kind -> I128
	highest = |kind| if (kind.signed) pow2(kind.bits - 1) - 1 else pow2(kind.bits) - 1

	## The lane value congruent to `x` modulo `2^bits`.
	wrap : Kind, I128 -> I128
	wrap = |kind, x| {
		u = x.mod_by(modulus(kind))
		if kind.signed and u >= pow2(kind.bits - 1) {
			u - modulus(kind)
		} else {
			u
		}
	}

	## The lane value nearest to `x`.
	clamp : Kind, I128 -> I128
	clamp = |kind, x| if (x < lowest(kind)) lowest(kind) else if (x > highest(kind)) highest(kind) else x

	## The bit pattern of a lane as a value in `0..2^bits`.
	pattern : Kind, I128 -> I128
	pattern = |kind, x| x.mod_by(modulus(kind))

	## Floor of `x / 2^k`: an arithmetic right shift without a width.
	floor_shr : I128, U64 -> I128
	floor_shr = |x, k| x.div_floor_by(pow2(k))

	in_range : Kind, I128 -> Bool
	in_range = |kind, x| x >= lowest(kind) and x <= highest(kind)

	## The 128 bits of a vector with these lanes, lane 0 lowest.
	pack : Kind, List(I128) -> U128
	pack = |kind, lanes| {
		var $bits = 0.U128
		var $i = 0.U64
		for lane in lanes {
			$bits = $bits + pattern(kind, lane).to_u128_wrap() * pow2u($i * kind.bits)
			$i = $i + 1
		}
		$bits
	}

	## The lanes of a vector with these 128 bits.
	unpack : Kind, U128 -> List(I128)
	unpack = |kind, bits| {
		var $out = List.with_capacity(count(kind))
		var $i = 0.U64
		while $i < count(kind) {
			raw = (bits // pow2u($i * kind.bits)) % pow2u(kind.bits)
			$out = $out.append(wrap(kind, raw.to_i128_wrap()))
			$i = $i + 1
		}
		$out
	}

	## Read the same 128 bits as lanes of another kind.
	reinterpret : Kind, Kind, List(I128) -> List(I128)
	reinterpret = |from, to, lanes| unpack(to, pack(from, lanes))

	## Bytes of the vector, lane 0 first and each lane little-endian.
	bytes : Kind, List(I128) -> List(U8)
	bytes = |kind, lanes| unpack(u8, pack(kind, lanes)).map(|b| b.to_u8_wrap())

	## Debug rendering, e.g. `U8x16(1, 2, ...)`, with each lane printed from
	## its exact value.
	inspect : Str, List(I128) -> Str
	inspect = |name, lanes| {
		var $out = "${name}("
		var $first = Bool.True
		for lane in lanes {
			if !$first {
				$out = "${$out}, "
			}
			$out = "${$out}${lane.to_str()}"
			$first = Bool.False
		}
		"${$out})"
	}

	## The comparison mask lane: every bit set, or none.
	mask : Kind, Bool -> I128
	mask = |kind, set| if (set) wrap(kind, -1) else 0

	## Whether a lane's most significant bit is set.
	top_bit : Kind, I128 -> Bool
	top_bit = |kind, x| pattern(kind, x) >= pow2(kind.bits - 1)

	## Repeat a byte across a lane: `0x55` gives `0x5555` for 16 bits.
	repeated : Kind, I128 -> I128
	repeated = |kind, byte| {
		var $x = 0.I128
		var $i = 0.U64
		while $i < kind.bits // 8 {
			$x = $x * 256 + byte
			$i = $i + 1
		}
		wrap(kind, $x)
	}

	## A generated lane. Kinds `0..=12` are boundary values and random bits;
	## kinds `13..=15` relate the lane to the lane at the same index of a
	## previous vector, so equal and adjacent lanes are common.
	Piece : { kind : U8, raw : U64 }

	piece_kinds : U8
	piece_kinds = 16

	piece : Kind, Piece, I128 -> I128
	piece = |kind, p, other| match p.kind % piece_kinds {
		0 => 0
		1 => 1
		2 => highest(kind)
		3 => lowest(kind)
		4 => wrap(kind, pow2(kind.bits - 1))
		5 => wrap(kind, -1)
		6 => repeated(kind, 0x55)
		7 => repeated(kind, 0xAA)
		8 => pow2(kind.bits - 1) - 1
		9 => wrap(kind, p.raw.to_i128() % 9 - 4)
		10 => wrap(kind, (p.raw // 0x1_0000_0000).to_i128())
		11 => wrap(kind, p.raw.to_i128())
		12 => wrap(kind, 0 - p.raw.to_i128())
		13 => other
		14 => wrap(kind, other + 1)
		_ => wrap(kind, other - 1)
	}

	## Lanes for a vector of `kind` from pieces, relative to `others`.
	from_pieces : Kind, List(Piece), List(I128) -> List(I128)
	from_pieces = |kind, pieces, others| {
		var $out = List.with_capacity(count(kind))
		var $i = 0.U64
		while $i < count(kind) {
			p = pieces.get($i) ?? { kind: 0, raw: 0 }
			$out = $out.append(piece(kind, p, others.get($i) ?? 0))
			$i = $i + 1
		}
		$out
	}

	## Lane `i` of `a` and lane `i` of `b`, combined.
	lanewise : List(I128), List(I128), (I128, I128 -> I128) -> List(I128)
	lanewise = |a, b, f| a.map2(b, f)

	## Pairs `(2i, 2i + 1)` of the lanes, combined.
	pairwise : List(I128), (I128, I128 -> I128) -> List(I128)
	pairwise = |lanes, f| {
		var $out = List.with_capacity(lanes.len() // 2)
		var $i = 0.U64
		while $i + 1 < lanes.len() {
			$out = $out.append(f(lanes.get($i) ?? 0, lanes.get($i + 1) ?? 0))
			$i = $i + 2
		}
		$out
	}

	low_half : List(I128) -> List(I128)
	low_half = |lanes| lanes.take_first(lanes.len() // 2)

	high_half : List(I128) -> List(I128)
	high_half = |lanes| lanes.drop_first(lanes.len() // 2)

	## `a0, b0, a1, b1, ...` over the given lanes.
	interleave : List(I128), List(I128) -> List(I128)
	interleave = |a, b| {
		var $out = List.with_capacity(a.len() + b.len())
		var $i = 0.U64
		while $i < a.len() {
			$out = $out.append(a.get($i) ?? 0).append(b.get($i) ?? 0)
			$i = $i + 1
		}
		$out
	}

	## Lanes at even (`parity` 0) or odd (`parity` 1) indices.
	every_other : List(I128), U64 -> List(I128)
	every_other = |lanes, parity| {
		var $out = List.with_capacity(lanes.len() // 2)
		var $i = parity
		while $i < lanes.len() {
			$out = $out.append(lanes.get($i) ?? 0)
			$i = $i + 2
		}
		$out
	}

	sum : List(I128) -> I128
	sum = |lanes| lanes.fold(0, |acc, x| acc + x)

	## The carryless product of two 64-bit patterns, by shifting and xor.
	carryless : I128, I128 -> U128
	carryless = |a, b| {
		x = pattern(u64, a).to_u128_wrap()
		y = pattern(u64, b).to_u128_wrap()
		var $acc = 0.U128
		var $i = 0.U64
		while $i < 64 {
			if (y // pow2u($i)) % 2 == 1 {
				$acc = $acc.bitwise_xor(x * pow2u($i))
			}
			$i = $i + 1
		}
		$acc
	}
}
