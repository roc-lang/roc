app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import HashKey
import OraclePolicy

## Every `Hasher.write_*` builtin and the scalar `to_hash` methods (Bool,
## the ten integer widths, F32, F64, Dec, Str, and List(U8)).
##
## The hash function itself is unspecified, so the reference is an
## equivalence model over the sequence of writes. Each write maps to its
## kind and the canonical bytes of its value: little-endian integers, Dec
## attos, raw bytes, and float bits with both zeros and every NaN collapsed,
## as `write_f32` and `write_f64` document. Two sequences with the same
## canonical model must hash equal, whatever the storage of their byte lists
## and strings. Two sequences of the same kinds and lengths whose models
## differ (one changed value, or two writes swapped) must hash differently.
## Sequences of different shapes are not compared.
Spec : { kind : U8, sel : U8, a : U64, b : U64, bytes : List(U8) }

Input : { writes : List(Spec), op : U8, i : U8, j : U8, bit : U8, cut : U8 }

Write : HashKey.Write

f32_special : U8, U64 -> U32
f32_special = |sel, a| match sel % 12 {
	0 => 0
	1 => 0x80000000
	2 => 0x7FC00000
	3 => 0xFFC00001
	4 => 0x7F800001
	5 => 0x7F800000
	6 => 0xFF800000
	7 => 1
	8 => 0x3F800000
	_ => a.to_u32_wrap()
}

f64_special : U8, U64 -> U64
f64_special = |sel, a| match sel % 12 {
	0 => 0
	1 => 0x8000000000000000
	2 => 0x7FF8000000000000
	3 => 0xFFF8000000000001
	4 => 0x7FF0000000000001
	5 => 0x7FF0000000000000
	6 => 0xFFF0000000000000
	7 => 1
	8 => 0x3FF0000000000000
	_ => a
}

wide : U64, U64 -> U128
wide = |a, b| a.to_u128().shl_wrap(64).bitwise_or(b.to_u128())

write_of : Spec -> Write
write_of = |s| match s.kind % 16 {
	0 => WBool(s.a % 2 == 1)
	1 => WU8(s.a.to_u8_wrap())
	2 => WU16(s.a.to_u16_wrap())
	3 => WU32(s.a.to_u32_wrap())
	4 => WU64(s.a)
	5 => WU128(wide(s.a, s.b))
	6 => WI8(s.a.to_i8_wrap())
	7 => WI16(s.a.to_i16_wrap())
	8 => WI32(s.a.to_i32_wrap())
	9 => WI64(s.a.to_i64_wrap())
	10 => WI128(wide(s.a, s.b).to_i128_wrap())
	11 => WF32(f32_special(s.sel, s.a))
	12 => WF64(f64_special(s.sel, s.a))
	13 => WDec(wide(s.a, s.b).to_i128_wrap())
	14 => WBytes(s.bytes)
	_ => WStr(Str.from_utf8_lossy(s.bytes))
}

le : U128, U64 -> List(U8)
le = |x, width| (0.U64).until(width).fold([], |out, i| out.append(x.shr_zf_wrap((8 * i).to_u8_wrap()).to_u8_wrap()))

f32_canonical : U32 -> U32
f32_canonical = |bits| {
	magnitude = bits.bitwise_and(0x7FFFFFFF)
	if magnitude == 0 {
		0
	} else if magnitude > 0x7F800000 {
		0x7FC00000
	} else {
		bits
	}
}

f64_canonical : U64 -> U64
f64_canonical = |bits| {
	magnitude = bits.bitwise_and(0x7FFFFFFFFFFFFFFF)
	if magnitude == 0 {
		0
	} else if magnitude > 0x7FF0000000000000 {
		0x7FF8000000000000
	} else {
		bits
	}
}

## The kind of a write and the canonical bytes of its value.
canon : Write -> (U8, List(U8))
canon = |w| match w {
	WBool(x) => (0, [if (x) 1 else 0])
	WU8(x) => (1, [x])
	WU16(x) => (2, le(x.to_u128(), 2))
	WU32(x) => (3, le(x.to_u128(), 4))
	WU64(x) => (4, le(x.to_u128(), 8))
	WU128(x) => (5, le(x, 16))
	WI8(x) => (6, le(x.to_u128_wrap(), 1))
	WI16(x) => (7, le(x.to_u128_wrap(), 2))
	WI32(x) => (8, le(x.to_u128_wrap(), 4))
	WI64(x) => (9, le(x.to_u128_wrap(), 8))
	WI128(x) => (10, le(x.to_u128_wrap(), 16))
	WF32(x) => (11, le(f32_canonical(x).to_u128(), 4))
	WF64(x) => (12, le(f64_canonical(x).to_u128(), 8))
	WDec(x) => (13, le(x.to_u128_wrap(), 16))
	WBytes(b) => (14, List.from_iter(b.iter()))
	WStr(s) => (15, List.from_iter(s.iter_utf8()))
}

shape : Write -> (U8, U64)
shape = |w| {
	(kind, bytes) = canon(w)
	(kind, bytes.len())
}

Verdict : [Correct, MissedEquality, Collision]

## The equivalence model's verdict on one observed comparison.
judge : List(Write), List(Write), Bool -> Verdict
judge = |p, q, same| {
	if p.map(canon) == q.map(canon) {
		if (same) Correct else MissedEquality
	} else {
		if (same) Collision else Correct
	}
}

copy : List(U8) -> List(U8)
copy = |bytes| bytes.fold(List.with_capacity(bytes.len()), |out, b| out.append(b))

## Fresh storage holding the same value.
rebuild : Write -> Write
rebuild = |w| match w {
	WBytes(b) => WBytes(copy(b))
	WStr(s) => WStr(Str.from_utf8_lossy(copy(s.to_utf8())))
	other => other
}

## The same canonical value in a different representation: the other zero,
## another NaN payload, a byte list with spare capacity or as an interior
## slice, and a string on the heap with spare capacity or as a slice.
respell : Write, U8 -> Write
respell = |w, cut| match w {
	WF32(bits) =>
		if bits.bitwise_and(0x7FFFFFFF) == 0 {
			WF32(bits.bitwise_xor(0x80000000))
		} else if bits.bitwise_and(0x7FFFFFFF) > 0x7F800000 {
			WF32(if (bits == 0x7FC00000) 0xFFC12345 else 0x7FC00000)
		} else {
			w
		}
	WF64(bits) =>
		if bits.bitwise_and(0x7FFFFFFFFFFFFFFF) == 0 {
			WF64(bits.bitwise_xor(0x8000000000000000))
		} else if bits.bitwise_and(0x7FFFFFFFFFFFFFFF) > 0x7FF0000000000000 {
			WF64(if (bits == 0x7FF8000000000000) 0xFFF0000000ABCDEF else 0x7FF8000000000000)
		} else {
			w
		}
	WBytes(b) =>
		match cut % 3 {
			0 => WBytes(List.with_capacity(b.len() + 33).concat(copy(b)))
			1 => WBytes([9, 9, 9].concat(b).append(9).sublist({ start: 3, len: b.len() }))
			_ => WBytes(copy(b))
		}
	WStr(s) =>
		match cut % 3 {
			0 => WStr(Str.with_capacity(s.count_utf8_bytes() + 40).concat(s))
			1 => {
				lead = "a heap prefix that is longer than any small string: "
				whole = lead.concat(s).concat("!")
				rest = whole.drop_first_bytes(lead.count_utf8_bytes()) ?? crash "lead cut"
				WStr(rest.drop_last_bytes(1) ?? crash "trailing cut")
			}
			_ => rebuild(w)
		}
	other => other
}

flip : U128, U8, U64 -> U128
flip = |x, bit, width| x.bitwise_xor((1.U128).shl_wrap((bit.to_u64() % (8 * width)).to_u8_wrap()))

## A value of the same kind and length that differs in one bit.
change : Write, U8 -> Write
change = |w, bit| match w {
	WBool(x) => WBool(!x)
	WU8(x) => WU8(flip(x.to_u128(), bit, 1).to_u8_wrap())
	WU16(x) => WU16(flip(x.to_u128(), bit, 2).to_u16_wrap())
	WU32(x) => WU32(flip(x.to_u128(), bit, 4).to_u32_wrap())
	WU64(x) => WU64(flip(x.to_u128(), bit, 8).to_u64_wrap())
	WU128(x) => WU128(flip(x, bit, 16))
	WI8(x) => WI8(flip(x.to_u128_wrap(), bit, 1).to_i8_wrap())
	WI16(x) => WI16(flip(x.to_u128_wrap(), bit, 2).to_i16_wrap())
	WI32(x) => WI32(flip(x.to_u128_wrap(), bit, 4).to_i32_wrap())
	WI64(x) => WI64(flip(x.to_u128_wrap(), bit, 8).to_i64_wrap())
	WI128(x) => WI128(flip(x.to_u128_wrap(), bit, 16).to_i128_wrap())
	WF32(x) => WF32(flip(x.to_u128(), bit, 4).to_u32_wrap())
	WF64(x) => WF64(flip(x.to_u128(), bit, 8).to_u64_wrap())
	WDec(x) => WDec(flip(x.to_u128_wrap(), bit, 16).to_i128_wrap())
	WBytes(b) =>
		if b.is_empty() {
			w
		} else {
			WBytes(b.update(bit.to_u64() % b.len(), |x| x.bitwise_xor(1)) ?? crash "byte index")
		}
	WStr(s) => {
		units = s.to_utf8()
		if units.is_empty() {
			w
		} else {
			index = bit.to_u64() % units.len()
			# An ASCII byte stays ASCII with its low bit flipped.
			WStr(Str.from_utf8_lossy(units.update(index, |x| if (x < 128) x.bitwise_xor(1) else x) ?? crash "unit index"))
		}
	}
}

kind_name : Write -> Str
kind_name = |w| match w {
	WBool(_) => "bool"
	WU8(_) => "u8"
	WU16(_) => "u16"
	WU32(_) => "u32"
	WU64(_) => "u64"
	WU128(_) => "u128"
	WI8(_) => "i8"
	WI16(_) => "i16"
	WI32(_) => "i32"
	WI64(_) => "i64"
	WI128(_) => "i128"
	WF32(_) => "f32"
	WF64(_) => "f64"
	WDec(_) => "dec"
	WBytes(_) => "bytes"
	WStr(_) => "str"
}

edited : Input, List(Write) -> List(Write)
edited = |input, p| {
	n = p.len()
	if n == 0 {
		return []
	}
	i = input.i.to_u64() % n
	j = input.j.to_u64() % n
	match input.op % 4 {
		0 => p.map(rebuild)
		1 => p.map(|w| respell(w, input.cut))
		2 => p.update(i, |w| change(w, input.bit)) ?? crash "edit index"
		_ => p.swap(i, j) ?? crash "swap index"
	}
}

snapshot : List(Write) -> List((U8, List(U8)))
snapshot = |writes| writes.map(canon)

mutants : List((U8, Str))
mutants = [
	(HashKey.raw_float, "mutant:raw float bits"),
	(HashKey.low_half, "mutant:low half of 128 bits"),
	(HashKey.sorted, "mutant:order-insensitive"),
	(HashKey.drop_last, "mutant:lost final write"),
	(HashKey.with_capacity, "mutant:capacity-sensitive bytes"),
]

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.writes.len() > 16 or input.writes.any(|s| s.bytes.len() > 300) {
		return Fuzz.reject
	}
	p = input.writes.map(write_of)
	q = edited(input, p)
	before_p = snapshot(p)
	before_q = snapshot(q)
	for route in [HashKey.writers, HashKey.via_to_hash] {
		route_name = if (route == HashKey.writers) "writers" else "to_hash"
		stored = Set.empty().insert(HashKey.key(route, p))
		probe = HashKey.key(route, q)
		looked = Star.measure!("lookup", || stored.contains(probe))
		if OraclePolicy.lss_violated(looked.stats.allocs + looked.stats.reallocs != 0) or looked.stats.exit_live_allocs > looked.stats.entry_live_allocs {
			crash "hashing allocated: ${Str.inspect(looked.stats)}"
		}
		observed = HashKey.same(route, p, q)
		if looked.value != observed and observed {
			crash "one salt disagreed with all salts"
		}
		verdict = judge(p, q, observed)
		if verdict != Correct {
			crash "${route_name}: ${Str.inspect(verdict)} comparing ${Str.inspect(before_p)} with ${Str.inspect(before_q)}"
		}
		if before_p.map(|(k, _)| k) == before_q.map(|(k, _)| k) and before_p.map(|(_, b)| b.len()) == before_q.map(|(_, b)| b.len()) {
			if before_p == before_q {
				Star.mark!("${route_name}: equal")
				for w in p {
					Star.mark!("${route_name} equal: ${kind_name(w)}")
				}
			} else {
				Star.mark!("${route_name}: distinct")
				for (w, (cp, cq)) in p.map2(before_p.map2(before_q, |a, b| (a, b)), |w, pair| (w, pair)) {
					if cp != cq {
						Star.mark!("${route_name} distinct: ${kind_name(w)}")
					}
				}
			}
		}
		if route == HashKey.writers {
			for (mode, label) in mutants {
				if judge(p, q, HashKey.same(mode, p, q)) != Correct {
					Star.mark!(label)
				}
			}
		}
	}
	if snapshot(p) != before_p or snapshot(q) != before_q {
		crash "hashing changed a hashed value"
	}
	if p.map(|w| p.len() > 0 and input.op % 4 == 1 and respell(w, input.cut) != w).any(|x| x) {
		Star.mark!("respelled value")
	}
	if input.cut == 32 and input.writes.len() == 2 and input.op == 0 {
		check_domains_framing_and_tail!()
	}
	Fuzz.keep
}

check_domains_framing_and_tail! : () => {}
check_domains_framing_and_tail! = || {
	for route in [HashKey.writers, HashKey.via_to_hash] {
		# Domain separation: distinct types carrying identical underlying byte 1.
		if HashKey.same(route, [WU8(1)], [WBool(True)]) or HashKey.same(route, [WU8(1)], [WBytes([1])]) or HashKey.same(route, [WBool(True)], [WBytes([1])]) or HashKey.same(route, [WU8(1)], [WI8(1)]) or HashKey.same(route, [WStr("a")], [WBytes(['a'])]) {
			crash "Wyhash domain separation collided"
		}
		# Length-prefix framing: ("ab", "c") vs ("a", "bc").
		if HashKey.same(route, [WStr("ab"), WStr("c")], [WStr("a"), WStr("bc")]) or HashKey.same(route, [WBytes(['a', 'b']), WBytes(['c'])], [WBytes(['a']), WBytes(['b', 'c'])]) {
			crash "Wyhash length-prefix framing collided"
		}
		# Sweep 0..32 bytes across WyhashStateless.final tail switch and 23/24B Str boundary.
		for len in (0.U64).until(33) {
			bytes = List.repeat(0x61.U8, len)
			next = List.repeat(0x61.U8, len + 1)
			if !HashKey.same(route, [WBytes(bytes)], [respell(WBytes(bytes), 1)]) {
				crash "WBytes slice hash disagreed at len ${len.to_str()}"
			}
			if HashKey.same(route, [WBytes(bytes)], [WBytes(next)]) {
				crash "WBytes len ${len.to_str()} collided with len ${(len + 1).to_str()}"
			}
			s = Str.from_utf8_lossy(bytes)
			s_next = Str.from_utf8_lossy(next)
			if !HashKey.same(route, [WStr(s)], [respell(WStr(s), 1)]) {
				crash "WStr slice hash disagreed at len ${len.to_str()}"
			}
			if HashKey.same(route, [WStr(s)], [WStr(s_next)]) {
				crash "WStr len ${len.to_str()} collided with len ${(len + 1).to_str()}"
			}
			if len > 0 {
				flipped = bytes.set(len - 1, 0x62) ?? bytes
				if HashKey.same(route, [WBytes(bytes)], [WBytes(flipped)]) or HashKey.same(route, [WStr(s)], [WStr(Str.from_utf8_lossy(flipped))]) {
					crash "Wyhash tail byte change collided at len ${len.to_str()}"
				}
			}
		}
	}
	Star.mark!("domain separation")
	Star.mark!("length framing")
	Star.mark!("0..32 tail sweep")
	Star.mark!("23/24 byte str boundary")
}

spec : U8, U64, U64, List(U8) -> Spec
spec = |kind, a, b, bytes| { kind, sel: 9, a, b, bytes }

special : U8, U8 -> Spec
special = |kind, sel| { kind, sel, a: 0, b: 0, bytes: [] }

ascii : Str -> List(U8)
ascii = |s| s.to_utf8()

example : Str, List(Spec), U8, U8, U8, U8, U8 -> Fuzz.Example(Input)
example = |name, writes, op, i, j, bit, cut| Fuzz.example({ name, revision: "1", make: || { writes, op, i, j, bit, cut } })

all_kinds : List(Spec)
all_kinds = List.from_iter((0.U8).until(16)).fold([], |out, k| out.append(spec(k, 0x0102030405060708 * (k.to_u64() + 1), 0x1112131415161718, ascii("kind"))))

fixed : List(Fuzz.Example(Input))
fixed = [
	example("signed zeros", [special(11, 0), special(12, 0), special(11, 1)], 1, 0, 0, 0, 0),
	example("NaN payloads", [special(11, 2), special(12, 2), special(11, 3), special(12, 4)], 1, 0, 0, 0, 0),
	example("infinity and its negation", [special(11, 5), special(12, 5)], 2, 0, 0, 31, 0),
	example("negative infinity and NaN", [special(12, 6)], 2, 0, 0, 51, 0),
	example("U128 high half", [spec(5, 0, 7, [])], 2, 0, 0, 100, 0),
	example("I128 sign bit", [spec(10, 0, 0, [])], 2, 0, 0, 127, 0),
	example("U16 high byte", [spec(2, 0x0001, 0, [])], 2, 0, 0, 8, 0),
	example("I32 sign bit", [spec(8, 5, 0, [])], 2, 0, 0, 31, 0),
	example("U64 top bit", [spec(4, 5, 0, [])], 2, 0, 0, 63, 0),
	example("Dec atto", [spec(13, 1, 0, [])], 2, 0, 0, 0, 0),
	example("Dec sign", [spec(13, 0, 1, [])], 2, 0, 0, 127, 0),
	example("bool", [spec(0, 1, 0, []), spec(0, 0, 0, [])], 2, 1, 0, 0, 0),
	example("U8 order", [spec(1, 1, 0, []), spec(1, 2, 0, [])], 3, 0, 1, 0, 0),
	example("I8 order", [spec(6, 0x80, 0, []), spec(6, 0x7F, 0, [])], 3, 0, 1, 0, 0),
	example("str order", [spec(15, 0, 0, ascii("left")), spec(15, 0, 0, ascii("rite"))], 3, 0, 1, 0, 0),
	example("16 and 17 bytes in spare capacity", [spec(14, 0, 0, List.repeat(3, 16)), spec(14, 0, 0, List.repeat(3, 17))], 1, 0, 0, 0, 0),
	example("32 and 33 bytes as slices", [spec(14, 0, 0, List.repeat(4, 32)), spec(14, 0, 0, List.repeat(4, 33))], 1, 0, 0, 0, 1),
	example("change the 17th byte", [spec(14, 0, 0, List.repeat(5, 17))], 2, 0, 0, 16, 0),
	example("empty bytes and string", [spec(14, 0, 0, []), spec(15, 0, 0, [])], 1, 0, 0, 0, 1),
	example("small string on the heap", [spec(15, 0, 0, ascii("abc"))], 1, 0, 0, 0, 0),
	example("string slice", [spec(15, 0, 0, ascii("a string long enough to live on the heap"))], 1, 0, 0, 0, 1),
	example("change a heap string", [spec(15, 0, 0, ascii("a string long enough to live on the heap"))], 2, 0, 0, 30, 0),
	example("domain framing and tail sweep", [spec(14, 0, 0, ascii("ab")), spec(15, 0, 0, ascii("cd"))], 0, 0, 0, 0, 32),
	example("every kind rebuilt", all_kinds, 0, 0, 0, 0, 2),
	example("every kind, last changed", all_kinds, 2, 15, 0, 1, 0),
	example("every kind respelled", all_kinds, 1, 0, 0, 0, 0),
	example("every kind, first and last swapped", all_kinds, 3, 0, 15, 0, 0),
]

examples : List(Fuzz.Example(Input))
examples =
	fixed
		.concat(List.from_iter((0.U8).until(16)).map(|k| example("change kind ${k.to_str()}", [spec(k, 0x00FF00FF00FF00FF, 3, ascii("abcd"))], 2, 0, 0, 2, 0)))
		.concat(List.from_iter((0.U8).until(16)).map(|k| example("change top bit of kind ${k.to_str()}", [spec(k, 0x00FF00FF00FF00FF, 3, ascii("abcd"))], 2, 0, 0, 255, 0)))

kinds : List(Str)
kinds = ["bool", "u8", "u16", "u32", "u64", "u128", "i8", "i16", "i32", "i64", "i128", "f32", "f64", "dec", "bytes", "str"]

goals : List(Str)
goals = ["lookup", "respelled value", "domain separation", "length framing", "0..32 tail sweep", "23/24 byte str boundary", "writers: equal", "writers: distinct", "to_hash: equal", "to_hash: distinct"]
	.concat(kinds.map(|k| "writers equal: ${k}"))
	.concat(kinds.map(|k| "writers distinct: ${k}"))
	.concat(kinds.map(|k| "to_hash equal: ${k}"))
	.concat(kinds.map(|k| "to_hash distinct: ${k}"))
	.concat(mutants.map(|(_, label)| label))

spec_gen : Fuzz.Generator(Spec)
spec_gen = { kind: Fuzz.u8_in(0, 15), sel: Fuzz.u8, a: Fuzz.u64, b: Fuzz.u64, bytes: Fuzz.list(Fuzz.u8, 40) }.Fuzz

property = Fuzz.target_with!({
	name: "heHashWriters",
	generator: { writes: Fuzz.list(spec_gen, 8), op: Fuzz.u8, i: Fuzz.u8, j: Fuzz.u8, bit: Fuzz.u8, cut: Fuzz.u8 }.Fuzz,
	examples,
	test!,
	show: Str.inspect,
}).with_goals(goals)

long_key : U64 -> (Set(HashKey), HashKey)
long_key = |n| {
	writes = [WBytes(List.repeat(7, n)), WStr(Str.repeat("x", n))]
	(Set.empty().insert(HashKey.key(HashKey.writers, writes)), HashKey.key(HashKey.writers, writes))
}

target = Star.suite([
	property,
	Bench.workload({ name: "hash long bytes and string", cases: [1024, 4096, 16384, 65536, 262144], setup: long_key, run: |(set, key)| set.contains(key), max_growth: Linear }),
])
