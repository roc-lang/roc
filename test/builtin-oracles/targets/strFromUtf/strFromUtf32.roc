app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import Utf
import Wide

## Differential checker for the UTF-32 decoders: `Str.from_utf32_le`,
## `Str.from_utf32_be` and `Str.from_utf32_bom`, each strict and `_lossy`.
##
## Code units are composed from typed chunks (ASCII, BMP and supplementary
## scalars, surrogates, values above U+10FFFF, byte order marks in either
## order and long runs), encoded in one byte order after an optional leading
## marker, and may end partway through a unit; one input in eight is raw
## bytes. The same bytes go through all six decoders, as the caller's list,
## as unique copies and as an offset view, and are compared with the Utf.roc
## oracle: the exact first problem and its byte offset on failure, the exact
## string on success, and one U+FFFD per invalid unit or partial tail in
## lossy output (`Wide.check!`).
generator : Fuzz.Generator(Utf.Case(U32))
generator = Utf.case_generator(Utf.units32(128), 7)

test! : Utf.Case(U32) => Fuzz.Outcome
test! = |case| {
	if !Utf.in_bounds(case, 128, 7) {
		return Fuzz.reject
	}
	bytes = Utf.case32_bytes(case)
	Wide.check!(Wide.utf32, bytes)
	for little in [Bool.True, Bool.False] {
		decoded = Utf.decode32(bytes, little)
		Utf.position!(decoded.problem, 4, bytes.len())
		if decoded.problem == NoProblem and decoded.bytes.len() > 23 {
			Star.mark!("heap ${if (little) "le" else "be"}")
		}
	}
	match Utf.bom32(bytes) {
		HasBom(_, decoded) => {
			if decoded.bytes == [0xF4, 0x8F, 0xBF, 0xBF] and decoded.problem == NoProblem {
				Star.mark!("largest scalar")
			}
			if decoded.bytes == [0xEF, 0xBB, 0xBF, 65] and decoded.problem == NoProblem {
				Star.mark!("preserved second marker")
			}
			match decoded.problem {
				EndOfSequence(_) => Star.mark!("partial unit")
				Surrogate(_) => Star.mark!("surrogate")
				TooLarge(_) => Star.mark!("out of range")
				_ => {}
			}
		}
		MissingBom => {}
	}
	if !case.use_raw and case.lead != 2 {
		Star.mark!("no marker")
	}
	Fuzz.keep
}

ascii : U64, U64 -> List(U32)
ascii = |seed, len| Utf.ascii_seq(seed, len)

marked : List(U32), List(U8) -> Utf.Case(U32)
marked = |units, tail| Utf.sample(True, 2, units, tail)

malformations : List((Str, List(U32)))
malformations = [
	("first surrogate", [0xD800]),
	("last surrogate", [0xDFFF]),
	("surrogate pair", [0xD83D, 0xDC26]),
	("first too large", [0x110000]),
	("sign bit", [0x80000000]),
	("all ones", [0xFFFFFFFF]),
]

placed : List(Fuzz.Example(Utf.Case(U32)))
placed = List.join(
	malformations.map(
		|(name, units)| [
			Fuzz.example({ name: "${name} at start", revision: "1", make: || Utf.sample(True, 0, units.concat(ascii(1, 5)), []) }),
			Fuzz.example({ name: "${name} in middle", revision: "1", make: || Utf.sample(False, 2, ascii(2, 20).concat(units).concat(ascii(3, 20)), []) }),
			Fuzz.example({ name: "${name} at end", revision: "1", make: || marked(ascii(4, 20).concat(units), []) }),
		],
	),
)

## Scalars and invalid units placed across the sixteen-unit ASCII chunk edges.
edges : List(Fuzz.Example(Utf.Case(U32)))
edges = List.join(
	[15.U64, 16, 17, 31, 32, 33].map(
		|k| [
			Fuzz.example({ name: "scalar after ${k.to_str()}", revision: "1", make: || Utf.sample(True, 0, ascii(k, k).concat([0x1F426]).concat(ascii(k, 20)), []) }),
			Fuzz.example({ name: "too large after ${k.to_str()}", revision: "1", make: || Utf.sample(False, 0, ascii(k, k).concat([0x110000]).concat(ascii(k, 20)), []) }),
		],
	),
)

## Every tail length after a sixteen-unit ASCII chunk, with every partial
## final unit length.
tails : List(Fuzz.Example(Utf.Case(U32)))
tails = List.from_iter((0.U64).until(16)).map(|t|
	Fuzz.example({ name: "tail ${t.to_str()}", revision: "1", make: || Utf.sample(t % 2 == 0, 0, ascii(t, 16 + t).concat([0xE9]), List.repeat(0x41, t % 4)) }))

property = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "empty", revision: "1", make: || Utf.sample(True, 0, [], []) }),
		Fuzz.example({ name: "marker only", revision: "1", make: || marked([], []) }),
		Fuzz.example({ name: "ascii", revision: "1", make: || marked([0, 0x41, 0x7F], []) }),
		Fuzz.example({ name: "two-byte", revision: "1", make: || marked([0x80, 0x7FF], []) }),
		Fuzz.example({ name: "three-byte", revision: "1", make: || marked([0x800, 0xD7FF, 0xE000, 0xFFFF], []) }),
		Fuzz.example({ name: "four-byte", revision: "1", make: || Utf.sample(False, 2, [0x10000, 0x1F426], []) }),
		Fuzz.example({ name: "max-scalar", revision: "1", make: || marked([0x10FFFF], []) }),
		Fuzz.example({ name: "ascii-le-marked", revision: "1", make: || marked(List.repeat(65, 32), []) }),
		Fuzz.example({ name: "inline-be", revision: "1", make: || Utf.sample(False, 0, [0x41, 0xE9, 0x20AC, 0xFEFF], []) }),
		Fuzz.example({ name: "double-marker", revision: "1", make: || Utf.sample(False, 4, [0x41], []) }),
		Fuzz.example({ name: "swapped marker", revision: "1", make: || Utf.sample(True, 3, [0x41], []) }),
		Fuzz.example({ name: "lone marker bytes", revision: "1", make: || Utf.sample(True, 5, [0x41], []) }),
		Fuzz.example({ name: "partial", revision: "1", make: || marked([65], [0x41]) }),
		Fuzz.example({ name: "partial only", revision: "1", make: || Utf.sample(True, 0, [], [0x41, 0x42, 0x43]) }),
		Fuzz.example({ name: "partial after heap", revision: "1", make: || marked(ascii(5, 30), [0, 0]) }),
		Fuzz.example({ name: "surrogate", revision: "1", make: || marked([0xDFFF], []) }),
		Fuzz.example({ name: "out-of-range", revision: "1", make: || Utf.sample(False, 2, [0x41, 0x110000], []) }),
		Fuzz.example({ name: "inline limit", revision: "1", make: || marked(ascii(6, 19).concat([0x1F426]), []) }),
		Fuzz.example({ name: "heap limit", revision: "1", make: || marked(ascii(6, 20).concat([0x1F426]), []) }),
		Fuzz.example({ name: "big-endian heap", revision: "1", make: || Utf.sample(False, 0, ascii(7, 20).concat([0x1F426]), []) }),
	]
		.concat(placed)
		.concat(edges)
		.concat(tails),
	name: "strFromUtf32",
	generator,
	test!,
	show: |case| Str.inspect(Utf.case32_bytes(case)),
}).with_goals(Wide.goals.concat(Utf.position_goals).concat(["heap le", "heap be", "no marker", "largest scalar", "preserved second marker", "partial unit", "surrogate", "out of range", "utf32 problem equal and unequal"]))

sizes : List(U64)
sizes = [1024, 4096, 16384, 65536]

target = Star.suite([
	property,
	Bench.workload({ name: "ascii le", cases: sizes, setup: |n| Utf.units32_bytes(List.repeat(0x61, n), True), run: |bytes| Str.from_utf32_le(bytes), max_growth: Linear }),
	Bench.workload({ name: "supplementary be", cases: sizes, setup: |n| Utf.units32_bytes(List.repeat(0x1F426, n), False), run: |bytes| Str.from_utf32_be(bytes), max_growth: Linear }),
	Bench.workload({ name: "surrogates lossy", cases: sizes, setup: |n| Utf.units32_bytes(List.join(List.repeat([0x61, 0xD800], n // 2)), True), run: |bytes| Str.from_utf32_le_lossy(bytes), max_growth: Linear }),
])
