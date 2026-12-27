## A Set key that observes the `to_hash` of compound builtin values, in the
## manner of HashKey: every key is equal to every other, so `Set.contains`
## compares the salted hashes of the stored and the probe value.
##
## `mode` 0 feeds the value through its builtin `to_hash`. The other modes
## are defective feeds that model realistic hashing bugs; each touches one
## kind and feeds every other kind normally.
CompoundKey := { salt : U64, mode : U8, value : CompoundKey.Value }.{
	Value : [
		CList(List(Str)),
		CNested(List(List(U8))),
		CTry(Try(Str, Str)),
		CDict(Dict(Str, List(U8))),
		CSet(Set(Str)),
		CSha(Crypto.SHA256.Digest),
		CBlake(Crypto.BLAKE3.Digest),
		CU8x16(U8x16),
		CI8x16(I8x16),
		CU16x8(U16x8),
		CI16x8(I16x8),
		CU32x4(U32x4),
		CI32x4(I32x4),
		CU64x2(U64x2),
		CI64x2(I64x2),
	]

	builtin : U8
	builtin = 0

	## List elements fed in sorted order, losing their positions.
	unordered_list : U8
	unordered_list = 1

	## Inner lists fed without their lengths.
	no_length : U8
	no_length = 2

	## Try payloads fed without the Ok/Err tag.
	no_tag : U8
	no_tag = 3

	## Dict entries fed in their internal order.
	ordered_dict : U8
	ordered_dict = 4

	## Dict keys fed without their values.
	keys_only : U8
	keys_only = 5

	## SIMD vectors fed as their low 64 bits.
	low_bits : U8
	low_bits = 6

	## Digests fed as their first 16 bytes.
	half_digest : U8
	half_digest = 7

	## Set elements fed in their internal order.
	ordered_set : U8
	ordered_set = 8

	modes : List(U8)
	modes = [1, 2, 3, 4, 5, 6, 7, 8]

	is_eq : CompoundKey, CompoundKey -> Bool
	is_eq = |_, _| True

	before : List(U8), List(U8) -> Bool
	before = |a, b| {
		var $i = 0
		while $i < a.len() and $i < b.len() {
			x = a.get($i) ?? 0
			y = b.get($i) ?? 0
			if x != y {
				return x < y
			}
			$i = $i + 1
		}
		a.len() < b.len()
	}

	## Insertion sort by bytes; lists here are short.
	sorted : List(Str) -> List(Str)
	sorted = |items| items.fold(
		[],
		|acc, s| {
			at = acc.find_first_index(|t| before(s.to_utf8(), t.to_utf8())) ?? acc.len()
			acc.insert(at, s) ?? acc.append(s)
		},
	)

	to_hash : CompoundKey, Hasher -> Hasher
	to_hash = |probe, hasher| {
		h = Hasher.write_u64(hasher, probe.salt)
		mode = probe.mode
		match probe.value {
			CList(items) =>
				if mode == unordered_list {
					sorted(items).to_hash(h)
				} else {
					items.to_hash(h)
				}
			CNested(items) =>
				if mode == no_length {
					items.fold(Hasher.write_u64(h, items.len()), |acc, inner| inner.fold(acc, |a, b| Hasher.write_u8(a, b)))
				} else {
					items.to_hash(h)
				}
			CTry(t) =>
				if mode == no_tag {
					match t {
						Ok(s) => s.to_hash(h)
						Err(s) => s.to_hash(h)
					}
				} else {
					t.to_hash(h)
				}
			CDict(d) =>
				if mode == ordered_dict {
					d.to_list().to_hash(h)
				} else if mode == keys_only {
					Set.from_list(d.keys()).to_hash(h)
				} else {
					d.to_hash(h)
				}
			CSet(s) => if (mode == ordered_set) s.to_list().to_hash(h) else s.to_hash(h)
			CSha(d) => if (mode == half_digest) Hasher.write_bytes(h, d.to_bytes().take_first(16)) else d.to_hash(h)
			CBlake(d) => if (mode == half_digest) Hasher.write_bytes(h, d.to_bytes().take_first(16)) else d.to_hash(h)
			CU8x16(v) => if (mode == low_bits) Hasher.write_u64(h, v.to_u128_bits().to_u64_wrap()) else v.to_hash(h)
			CI8x16(v) => if (mode == low_bits) Hasher.write_u64(h, v.to_u128_bits().to_u64_wrap()) else v.to_hash(h)
			CU16x8(v) => if (mode == low_bits) Hasher.write_u64(h, v.to_u128_bits().to_u64_wrap()) else v.to_hash(h)
			CI16x8(v) => if (mode == low_bits) Hasher.write_u64(h, v.to_u128_bits().to_u64_wrap()) else v.to_hash(h)
			CU32x4(v) => if (mode == low_bits) Hasher.write_u64(h, v.to_u128_bits().to_u64_wrap()) else v.to_hash(h)
			CI32x4(v) => if (mode == low_bits) Hasher.write_u64(h, v.to_u128_bits().to_u64_wrap()) else v.to_hash(h)
			CU64x2(v) => if (mode == low_bits) Hasher.write_u64(h, v.to_u128_bits().to_u64_wrap()) else v.to_hash(h)
			CI64x2(v) => if (mode == low_bits) Hasher.write_u64(h, v.to_u128_bits().to_u64_wrap()) else v.to_hash(h)
		}
	}

	salts : List(U64)
	salts = [0x9E3779B97F4A7C15, 1, 0xFFFFFFFFFFFFFFFF, 0x0123456789ABCDEF, 42, 0x8000000000000000, 0xDEADBEEF, 7]

	## Whether the two values finish to the same hash under every salt.
	same : U8, Value, Value -> Bool
	same = |mode, p, q| salts.all(|salt| Set.empty().insert(CompoundKey.{ salt, mode, value: p }).contains(CompoundKey.{ salt, mode, value: q }))

	key : U8, Value -> CompoundKey
	key = |mode, value| CompoundKey.{ salt: 3, mode, value }
}
