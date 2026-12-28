## A Set key that turns the builtin Hasher into an observable equality probe.
##
## `Hasher` is opaque, so a program can only observe a hash through a hash
## table. Every `HashKey` is equal to every other one, so `Set.contains`
## finds the stored key exactly when the probe key lands in the same bucket
## with the same fingerprint, which compares about 11 bits of the two
## finished hashes. Each key first feeds its own salt, so several salts give
## independent comparisons: equal hashes always agree, and different hashes
## agree on all of them with probability about 2^-88.
##
## `mode` selects how the writes are fed: through the `Hasher.write_*`
## builtins, through each type's `to_hash`, or through one of several
## defective feeds that model realistic hashing bugs.
HashKey := { salt : U64, mode : U8, writes : List(HashKey.Write) }.{
	Write : [
		WBool(Bool),
		WU8(U8),
		WU16(U16),
		WU32(U32),
		WU64(U64),
		WU128(U128),
		WI8(I8),
		WI16(I16),
		WI32(I32),
		WI64(I64),
		WI128(I128),
		WF32(U32),
		WF64(U64),
		WDec(I128),
		WBytes(List(U8)),
		WStr(Str),
	]

	writers : U8
	writers = 0

	via_to_hash : U8
	via_to_hash = 1

	## Floats fed as their raw bits, without collapsing signed zero or NaN.
	raw_float : U8
	raw_float = 2

	## 128-bit integers fed as their low 64 bits only.
	low_half : U8
	low_half = 3

	## Writes fed in an order that depends only on their values.
	sorted : U8
	sorted = 4

	## The final write is lost.
	drop_last : U8
	drop_last = 5

	## Byte lists fed together with their capacity.
	with_capacity : U8
	with_capacity = 6

	is_eq : HashKey, HashKey -> Bool
	is_eq = |_, _| True

	to_hash : HashKey, Hasher -> Hasher
	to_hash = |probe, hasher| {
		ordered = if probe.mode == sorted {
			probe.writes.sort_by(order_key)
		} else if probe.mode == drop_last {
			probe.writes.drop_last(1)
		} else {
			probe.writes
		}
		ordered.fold(Hasher.write_u64(hasher, probe.salt), |h, w| feed(probe.mode, h, w))
	}

	order_key : Write -> U64
	order_key = |w| match w {
		WBool(b) => if (b) 1 else 0
		WU8(x) => x.to_u64()
		WU16(x) => x.to_u64()
		WU32(x) => x.to_u64()
		WU64(x) => x
		WU128(x) => x.to_u64_wrap()
		WI8(x) => x.to_u64_wrap()
		WI16(x) => x.to_u64_wrap()
		WI32(x) => x.to_u64_wrap()
		WI64(x) => x.to_u64_wrap()
		WI128(x) => x.to_u64_wrap()
		WF32(x) => x.to_u64()
		WF64(x) => x
		WDec(x) => x.to_u64_wrap()
		WBytes(b) => b.len()
		WStr(s) => s.count_utf8_bytes()
	}

	feed : U8, Hasher, Write -> Hasher
	feed = |mode, h, w| {
		via = mode == via_to_hash
		match w {
			WBool(x) => if (via) x.to_hash(h) else Hasher.write_bool(h, x)
			WU8(x) => if (via) x.to_hash(h) else Hasher.write_u8(h, x)
			WU16(x) => if (via) x.to_hash(h) else Hasher.write_u16(h, x)
			WU32(x) => if (via) x.to_hash(h) else Hasher.write_u32(h, x)
			WU64(x) => if (via) x.to_hash(h) else Hasher.write_u64(h, x)
			WU128(x) =>
				if mode == low_half {
					Hasher.write_u64(h, x.to_u64_wrap())
				} else if via {
					x.to_hash(h)
				} else {
					Hasher.write_u128(h, x)
				}
			WI8(x) => if (via) x.to_hash(h) else Hasher.write_i8(h, x)
			WI16(x) => if (via) x.to_hash(h) else Hasher.write_i16(h, x)
			WI32(x) => if (via) x.to_hash(h) else Hasher.write_i32(h, x)
			WI64(x) => if (via) x.to_hash(h) else Hasher.write_i64(h, x)
			WI128(x) =>
				if mode == low_half {
					Hasher.write_i64(h, x.to_i64_wrap())
				} else if via {
					x.to_hash(h)
				} else {
					Hasher.write_i128(h, x)
				}
			WF32(bits) =>
				if mode == raw_float {
					Hasher.write_u32(h, bits)
				} else if via {
					F32.from_bits(bits).to_hash(h)
				} else {
					Hasher.write_f32(h, F32.from_bits(bits))
				}
			WF64(bits) =>
				if mode == raw_float {
					Hasher.write_u64(h, bits)
				} else if via {
					F64.from_bits(bits).to_hash(h)
				} else {
					Hasher.write_f64(h, F64.from_bits(bits))
				}
			WDec(attos) => if (via) Dec.from_attos(attos).to_hash(h) else Hasher.write_dec(h, Dec.from_attos(attos))
			WBytes(b) =>
				if mode == with_capacity {
					Hasher.write_bytes(Hasher.write_u64(h, b.capacity()), b)
				} else if via {
					b.to_hash(h)
				} else {
					Hasher.write_bytes(h, b)
				}
			WStr(s) =>
				if via {
					s.to_hash(h)
				} else {
					Hasher.write_str(h, s)
				}
		}
	}

	salts : List(U64)
	salts = [0x9E3779B97F4A7C15, 1, 0xFFFFFFFFFFFFFFFF, 0x0123456789ABCDEF, 42, 0x8000000000000000, 0xDEADBEEF, 7]

	## Whether the two write sequences finish to the same hash under every salt.
	same : U8, List(Write), List(Write) -> Bool
	same = |mode, p, q| salts.all(|salt| Set.empty().insert(HashKey.{ salt, mode, writes: p }).contains(HashKey.{ salt, mode, writes: q }))

	key : U8, List(Write) -> HashKey
	key = |mode, writes| HashKey.{ salt: 3, mode, writes }
}
