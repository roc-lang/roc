app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import CompoundKey
import OraclePolicy

## `to_hash` of compound builtins: `List` (of strings and of byte lists),
## `Try`, `Dict`, `Set`, both crypto `Digest` types and all eight SIMD
## vector types, observed through CompoundKey.
##
## The reference is a canonical form computed here: lists by their elements
## in order, `Try` by its tag and payload, a dict by its key-to-value map
## (the last insertion of a key wins) and a set by its members, both in
## sorted order, a digest by its 32 bytes and a vector by its 128 bits.
## Values with equal canonical forms must hash equal under every salt,
## however they are stored: seamless slices, spare capacity, element slices,
## another insertion order, an extra entry inserted then removed, or a
## digest rebuilt from its hex. Values with different canonical forms must
## hash differently (a false agreement on all salts has probability about
## 2^-88). Looking a key up allocates nothing.
Input : { items : List(List(U8)), other : List(List(U8)), kind : U8, op : U8, respell : U8, at : U8, bits : U64, high : U64 }

Spec : { kind : U8, items : List(List(U8)), bits : U64, high : U64, flip : U64 }

Canon : [KStrs(List(List(U8))), KNested(List(List(U8))), KTry(Bool, List(U8)), KEntries(List((List(U8), List(U8)))), KItems(List(List(U8))), KBytes(List(U8)), KBits(U128)]

kind_names : List(Str)
kind_names = ["List(Str)", "List(List(U8))", "Try", "Dict", "Set", "SHA256.Digest", "BLAKE3.Digest", "U8x16", "I8x16", "U16x8", "I16x8", "U32x4", "I32x4", "U64x2", "I64x2"]

kind_name : U8 -> Str
kind_name = |k| kind_names.get(k.to_u64()) ?? "?"

## Printable ASCII, so every byte list is a valid string.
text : List(U8) -> List(U8)
text = |bytes| bytes.map(|b| 0x21 + b % 94)

str : List(U8) -> Str
str = |bytes| Str.from_utf8_lossy(text(bytes))

wide : U64, U64 -> U128
wide = |high, low| high.to_u128().shl_wrap(64).bitwise_or(low.to_u128())

digest_bytes : Spec -> List(U8)
digest_bytes = |spec| {
	flat = spec.items.join_map(|x| x).concat(List.repeat(0, 32)).take_first(32)
	if spec.flip == 0 {
		flat
	} else {
		at = (spec.flip - 1) % 32
		flat.update(at, |b| b.bitwise_xor(0x10)) ?? flat
	}
}

vector_bits : Spec -> U128
vector_bits = |spec| {
	bits = wide(spec.high, spec.bits)
	if (spec.flip == 0) bits else bits.bitwise_xor((1.U128).shl_wrap(((spec.flip - 1) % 128).to_u8_wrap()))
}

entry : List(U8) -> (List(U8), List(U8))
entry = |item| (text(item.take_first(2)), item.drop_first(2))

## Last insertion of a key wins.
assoc : List((List(U8), List(U8))) -> List((List(U8), List(U8)))
assoc = |pairs| pairs.fold(
	[],
	|acc, (k, v)| match acc.find_first_index(|(j, _)| j == k) {
		Ok(at) => acc.set(at, (k, v)) ?? acc
		Err(_) => acc.append((k, v))
	},
)

before : List(U8), List(U8) -> Bool
before = |a, b| CompoundKey.before(a, b)

sort_by : List(a), (a -> List(U8)) -> List(a)
sort_by = |items, key| items.fold(
	[],
	|acc, x| {
		at = acc.find_first_index(|y| before(key(x), key(y))) ?? acc.len()
		acc.insert(at, x) ?? acc.append(x)
	},
)

canon : Spec -> Canon
canon = |spec| match spec.kind {
	0 => KStrs(spec.items.map(text))
	1 => KNested(spec.items)
	2 => KTry(spec.bits % 2 == 0, text(spec.items.first() ?? []))
	3 => KEntries(sort_by(assoc(spec.items.map(entry)), |(k, _)| k))
	4 => KItems(sort_by(assoc(spec.items.map(|x| (text(x), []))).map(|(k, _)| k), |k| k))
	5 | 6 => KBytes(digest_bytes(spec))
	_ => KBits(vector_bits(spec))
}

respell_names : List(Str)
respell_names = ["fresh", "outer slice or reversed insertion", "spare capacity or removed extra entry", "element slices or reserved capacity"]

reversed : List(a) -> List(a)
reversed = |items| items.fold([], |acc, x| acc.prepend(x))

## Copy a byte list into a fresh allocation.
copy : List(U8) -> List(U8)
copy = |bytes| List.with_capacity(bytes.len()).concat(bytes)

slice_of : List(a), a -> List(a)
slice_of = |items, pad| [pad].concat(items).drop_first(1)

## A string built as a seamless slice of a longer heap string.
str_slice : List(U8) -> Str
str_slice = |bytes| {
	prefix = "a prefix long enough to live on the heap "
	Str.concat(prefix, str(bytes)).drop_prefix(prefix)
}

build : Spec, U8 -> CompoundKey.Value
build = |spec, respell| match spec.kind {
	0 => {
		strs = spec.items.map(str)
		match respell % 4 {
			0 => CList(strs)
			1 => CList(slice_of(strs, "pad"))
			2 => CList(List.with_capacity(strs.len() + 9).concat(strs))
			_ => CList(spec.items.map(str_slice))
		}
	}
	1 =>
		match respell % 4 {
			0 => CNested(spec.items.map(copy))
			1 => CNested(slice_of(spec.items.map(copy), [7]))
			2 => CNested(spec.items.map(|x| List.with_capacity(x.len() + 5).concat(x)))
			_ => CNested(spec.items.map(|x| slice_of(x, 9)))
		}
	2 => {
		payload = if (respell % 2 == 0) str(spec.items.first() ?? []) else str_slice(spec.items.first() ?? [])
		CTry(if (spec.bits % 2 == 0) Ok(payload) else Err(payload))
	}
	3 => {
		pairs = spec.items.map(
			|x| {
				(k, v) = entry(x)
				(Str.from_utf8_lossy(k), v)
			},
		)
		match respell % 4 {
			0 => CDict(Dict.from_list(pairs))
			1 => {
				# Reversed insertion keeps the last value of each key.
				final = assoc(spec.items.map(entry))
				CDict(reversed(final).fold(Dict.empty(), |d, (k, v)| d.insert(Str.from_utf8_lossy(k), v)))
			}
			2 => CDict(Dict.from_list(pairs).insert("\u(01) extra", [1, 2]).remove("\u(01) extra"))
			_ => CDict(pairs.fold(Dict.with_capacity(64), |d, (k, v)| d.insert(k, v)))
		}
	}
	4 => {
		strs = spec.items.map(str)
		match respell % 4 {
			0 => CSet(Set.from_list(strs))
			1 => CSet(Set.from_list(reversed(strs)))
			2 => CSet(Set.from_list(strs).insert("\u(01) extra").remove("\u(01) extra"))
			_ => CSet(strs.fold(Set.with_capacity(64), |s, x| s.insert(x)))
		}
	}
	5 => {
		bytes = digest_bytes(spec)
		first = Crypto.SHA256.Digest.from_bytes(copy(bytes)) ?? crash "a 32-byte digest was rejected"
		CSha(
			match respell % 3 {
				0 => first
				1 => Crypto.SHA256.Digest.from_bytes(slice_of(bytes, 0)) ?? crash "a 32-byte digest slice was rejected"
				_ => Crypto.SHA256.Digest.from_hex(first.to_hex()) ?? crash "a digest's own hex was rejected"
			},
		)
	}
	6 => {
		bytes = digest_bytes(spec)
		first = Crypto.BLAKE3.Digest.from_bytes(copy(bytes)) ?? crash "a 32-byte digest was rejected"
		CBlake(
			match respell % 3 {
				0 => first
				1 => Crypto.BLAKE3.Digest.from_bytes(slice_of(bytes, 0)) ?? crash "a 32-byte digest slice was rejected"
				_ => Crypto.BLAKE3.Digest.from_hex(first.to_hex()) ?? crash "a digest's own hex was rejected"
			},
		)
	}
	k => {
		bits = vector_bits(spec)
		relist = respell % 2 == 1
		match k {
			7 => CU8x16(if (relist) U8x16.from_list(U8x16.from_u128_bits(bits).to_list()) ?? crash "lanes" else U8x16.from_u128_bits(bits))
			8 => CI8x16(if (relist) I8x16.from_list(I8x16.from_u128_bits(bits).to_list()) ?? crash "lanes" else I8x16.from_u128_bits(bits))
			9 => CU16x8(if (relist) U16x8.from_list(U16x8.from_u128_bits(bits).to_list()) ?? crash "lanes" else U16x8.from_u128_bits(bits))
			10 => CI16x8(if (relist) I16x8.from_list(I16x8.from_u128_bits(bits).to_list()) ?? crash "lanes" else I16x8.from_u128_bits(bits))
			11 => CU32x4(if (relist) U32x4.from_list(U32x4.from_u128_bits(bits).to_list()) ?? crash "lanes" else U32x4.from_u128_bits(bits))
			12 => CI32x4(if (relist) I32x4.from_list(I32x4.from_u128_bits(bits).to_list()) ?? crash "lanes" else I32x4.from_u128_bits(bits))
			13 => CU64x2(if (relist) U64x2.from_list(U64x2.from_u128_bits(bits).to_list()) ?? crash "lanes" else U64x2.from_u128_bits(bits))
			_ => CI64x2(if (relist) I64x2.from_list(I64x2.from_u128_bits(bits).to_list()) ?? crash "lanes" else I64x2.from_u128_bits(bits))
		}
	}
}

## A small change: swap two neighbours, move a byte across an element
## boundary, append an empty element, flip the last byte of an element, flip
## the Try tag, or flip one digest byte or vector bit.
change : Spec, U8 -> Spec
change = |spec, at| {
	i = at.to_u64() % U64.max(1, spec.items.len())
	match spec.kind {
		2 => { ..spec, bits: spec.bits.plus_wrap(1) }
		5 | 6 | 7 | 8 | 9 | 10 | 11 | 12 | 13 | 14 => { ..spec, flip: at.to_u64() + 1 }
		_ =>
			match at % 4 {
				0 => {
					a = spec.items.get(i) ?? []
					b = spec.items.get(i + 1) ?? []
					{ ..spec, items: (spec.items.set(i, b) ?? spec.items).set(i + 1, a) ?? spec.items }
				}
				1 => {
					next = spec.items.get(i + 1) ?? []
					match next.first() {
						Ok(moved) => {
							grown = (spec.items.get(i) ?? []).append(moved)
							{ ..spec, items: (spec.items.set(i, grown) ?? spec.items).set(i + 1, next.drop_first(1)) ?? spec.items }
						}
						Err(_) => { ..spec, items: spec.items.append([]) }
					}
				}
				2 => { ..spec, items: spec.items.append([]) }
				_ => { ..spec, items: spec.items.update(i, |x| x.update(x.len().max(1) - 1, |b| b.bitwise_xor(1)) ?? x) ?? spec.items }
			}
	}
}

mutant_names : List(Str)
mutant_names = ["", "mutant:list order ignored", "mutant:inner lengths dropped", "mutant:Try tag dropped", "mutant:dict order observed", "mutant:dict values dropped", "mutant:vector high bits dropped", "mutant:digest second half dropped", "mutant:set order observed"]

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.items.len() > 10 or input.other.len() > 10 or input.items.any(|x| x.len() > 40) or input.other.any(|x| x.len() > 40) {
		return Fuzz.reject
	}
	kind = input.kind % 15
	spec = { kind, items: input.items, bits: input.bits, high: input.high, flip: 0 }
	p = build(spec, 0)
	q_spec = match input.op % 3 {
		0 => spec
		1 => { ..spec, items: input.other, bits: input.high, high: input.bits }
		_ => change(spec, input.at)
	}
	q = build(q_spec, input.respell)
	required = canon(spec) == canon(q_spec)

	# One measured lookup in the builtin mode.
	stored = Set.empty().insert(CompoundKey.key(CompoundKey.builtin, p))
	probe = CompoundKey.key(CompoundKey.builtin, q)
	looked = Star.measure!("lookup", || stored.contains(probe))
	if OraclePolicy.lss_violated(looked.stats.allocs + looked.stats.reallocs != 0) or looked.stats.exit_live_allocs > looked.stats.entry_live_allocs {
		crash "hashing allocated: ${Str.inspect(looked.stats)}"
	}
	same = CompoundKey.same(CompoundKey.builtin, p, q)
	if same != required {
		crash "${kind_name(kind)}: canonical forms ${if (required) "agree" else "differ"} but the hashes ${if (same) "agree" else "differ"}"
	}
	Star.mark!("${kind_name(kind)}: ${if (required) "equal" else "distinct"}")
	if required and input.op % 3 == 0 {
		Star.mark!("respelled: ${respell_names.get((input.respell % 4).to_u64()) ?? ""}")
	}
	for mode in CompoundKey.modes {
		if CompoundKey.same(mode, p, q) != required {
			Star.mark!(mutant_names.get(mode.to_u64()) ?? "")
		}
	}
	Fuzz.keep
}

example : Str, Input -> Fuzz.Example(Input)
example = |name, input| Fuzz.example({ name, revision: "1", make: || input })

base : Input
base = { items: [[1, 2, 3], [4, 5, 6, 7], [8], [], [200, 201, 202, 203, 204, 205, 206, 207, 208, 209, 210, 211, 212, 213, 214, 215, 216, 217, 218, 219, 220, 221, 222, 223, 224, 225, 226, 227, 228, 229]], other: [[1, 2, 3], [9]], kind: 0, op: 0, respell: 0, at: 0, bits: 0x0123456789ABCDEF, high: 0xFEDCBA9876543210 }

## For every kind: equal under each respelling, distinct after a change,
## and against an unrelated value.
per_kind : U8 -> List(Fuzz.Example(Input))
per_kind = |k| {
	name = kind_name(k)
	[
		example("${name} fresh", { ..base, kind: k }),
		example("${name} respelled 1", { ..base, kind: k, respell: 1 }),
		example("${name} respelled 2", { ..base, kind: k, respell: 2 }),
		example("${name} respelled 3", { ..base, kind: k, respell: 3 }),
		example("${name} swapped", { ..base, kind: k, op: 2, at: 0 }),
		example("${name} moved boundary", { ..base, kind: k, op: 2, at: 1 }),
		example("${name} appended empty", { ..base, kind: k, op: 2, at: 2 }),
		example("${name} flipped high", { ..base, kind: k, op: 2, at: 248 }),
		example("${name} flipped last byte", { ..base, kind: k, op: 2, at: 11 }),
		example("${name} against another", { ..base, kind: k, op: 1 }),
	]
}

property = Fuzz.target_with!({
	name: "heHashCompound",
	generator: {
		items: Fuzz.list(Fuzz.list(Fuzz.u8, 12), 6),
		other: Fuzz.list(Fuzz.list(Fuzz.u8, 12), 6),
		kind: Fuzz.u8,
		op: Fuzz.u8,
		respell: Fuzz.u8,
		at: Fuzz.u8,
		bits: Fuzz.u64,
		high: Fuzz.u64,
	}.Fuzz,
	examples: List.from_iter((0.U8).until(15)).join_map(per_kind).concat([
		example("duplicate dict keys", { ..base, kind: 3, items: [[1, 2, 3], [1, 2, 4], [5, 6]], respell: 1 }),
		example("duplicate set members", { ..base, kind: 4, items: [[1], [1], [2]], respell: 1 }),
		example("empty list", { ..base, items: [], other: [[]], op: 1 }),
		example("first element flipped", { ..base, kind: 1, op: 2, at: 15 }),
		example("Try payload changed", { ..base, kind: 2, op: 1, high: base.bits, other: [[9]] }),
		example("SHA256 final byte flipped", { ..base, kind: 5, op: 2, at: 31 }),
		example("BLAKE3 final byte flipped", { ..base, kind: 6, op: 2, at: 31 }),
	]),
	test!,
	show: Str.inspect,
}).with_goals(
	["lookup"]
		.concat(kind_names.join_map(|n| ["${n}: equal", "${n}: distinct"]))
		.concat(respell_names.map(|r| "respelled: ${r}"))
		.concat(mutant_names.drop_first(1)),
)

## Hashing visits every element once.
hashing = Bench.workload({
	name: "hash a dict of strings",
	cases: [128, 256, 512, 1024, 2048, 4096],
	setup: |n| List.from_iter((0.U64).until(n)).fold(Dict.empty(), |d, i| d.insert(i.to_str(), [i.to_u8_wrap()])),
	run: |d| Set.empty().insert(CompoundKey.key(0, CDict(d))).contains(CompoundKey.key(0, CDict(d))),
	max_growth: Linear,
})

target = Star.suite([property, hashing])
