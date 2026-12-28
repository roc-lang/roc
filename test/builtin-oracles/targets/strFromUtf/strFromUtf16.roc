app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import Utf
import Wide

## Differential checker for the UTF-16 decoders: `Str.from_utf16_le`,
## `Str.from_utf16_be` and `Str.from_utf16_bom`, each strict and `_lossy`.
##
## Code units are composed from typed chunks (ASCII, BMP scalars, high and
## low surrogates, pairs, byte order marks in either order, noncharacters and
## long runs), encoded in one byte order after an optional leading marker,
## and may end partway through a unit; one input in eight is raw bytes. The
## same bytes go through all six decoders, as the caller's list, as unique
## copies and as an offset view, and are compared with the Utf.roc oracle:
## the exact first problem and its byte offset on failure, the exact string
## on success, and one U+FFFD per invalid unit or partial tail in lossy
## output (`Wide.check!`).
generator : Fuzz.Generator(Utf.Case(U16))
generator = Utf.case_generator(Utf.units16(128), 3)

test! : Utf.Case(U16) => Fuzz.Outcome
test! = |case| {
	if !Utf.in_bounds(case, 128, 3) {
		return Fuzz.reject
	}
	bytes = Utf.case16_bytes(case)
	Wide.check!(Wide.utf16, bytes)
	for little in [Bool.True, Bool.False] {
		decoded = Utf.decode16(bytes, little)
		Utf.position!(decoded.problem, 2, bytes.len())
		if decoded.problem == NoProblem and decoded.bytes.len() > 23 {
			Star.mark!("heap ${if (little) "le" else "be"}")
		}
	}
	match Utf.bom16(bytes) {
		HasBom(_, decoded) => {
			if decoded.bytes == [0xF4, 0x8F, 0xBF, 0xBF] and decoded.problem == NoProblem {
				Star.mark!("largest scalar")
			}
			if decoded.bytes == [0xEF, 0xBB, 0xBF, 65] and decoded.problem == NoProblem {
				Star.mark!("preserved second marker")
			}
			match decoded.problem {
				EndOfSequence(_) => Star.mark!("partial unit")
				UnpairedHigh(i) if i + 3 == bytes.len() => Star.mark!("high before partial")
				UnpairedHigh(_) => Star.mark!("unpaired high")
				UnpairedLow(_) => Star.mark!("unpaired low")
				_ => {}
			}
		}
		MissingBom => {}
	}
	if !case.use_raw and case.lead != 2 {
		Star.mark!("no marker")
	}
	# A pair whose two units sit in different eight-unit blocks, in the byte
	# order it was encoded in. A decoder that sizes each block on its own
	# would report its high surrogate as unpaired.
	units = Utf.lead_units(case.lead, 0xFEFF, 0xFFFE).concat(case.units)
	expected = Utf.decode16(bytes, case.little)
	for i in (1.U64).until(units.len()) {
		if i % 8 == 0 and Utf.is_high(units.get(i - 1) ?? 0) and Utf.is_low(units.get(i) ?? 0) and !case.use_raw and case.lead != 5 {
			Star.mark!("pair across blocks ${if (case.little) "le" else "be"}")
			at = 2 * (i - 1)
			earlier = match Utf.offset(expected.problem) {
				At(first) => first < at
				None => False
			}
			if !earlier {
				if Wide.check(expected, Invalid(UnpairedHigh(at)), expected.bytes) != WrongStrict {
					crash "accepted a pair split at an eight-unit block edge"
				}
				Star.mark!("mutant:pair-split-at-block")
			}
		}
	}
	Fuzz.keep
}

ascii : U64, U64 -> List(U16)
ascii = |seed, len| Utf.ascii_seq(seed, len).map(|cp| cp.to_u16_wrap())

marked : List(U16), List(U8) -> Utf.Case(U16)
marked = |units, tail| Utf.sample(True, 2, units, tail)

malformations : List((Str, List(U16)))
malformations = [
	("high", [0xD800]),
	("last high", [0xDBFF]),
	("low", [0xDC00]),
	("last low", [0xDFFF]),
	("reversed pair", [0xDC00, 0xD800]),
	("high before pair", [0xD800, 0xD83D, 0xDC26]),
]

placed : List(Fuzz.Example(Utf.Case(U16)))
placed = List.join(
	malformations.map(
		|(name, units)| [
			Fuzz.example({ name: "${name} at start", revision: "1", make: || Utf.sample(True, 0, units.concat(ascii(1, 5)), []) }),
			Fuzz.example({ name: "${name} in middle", revision: "1", make: || Utf.sample(False, 2, ascii(2, 20).concat(units).concat(ascii(3, 20)), []) }),
			Fuzz.example({ name: "${name} at end", revision: "1", make: || marked(ascii(4, 20).concat(units), []) }),
		],
	),
)

## Pairs (in both byte orders) and lone surrogates placed across the
## eight-unit block edges and the sixteen-unit ASCII chunk edges.
edges : List(Fuzz.Example(Utf.Case(U16)))
edges = List.join(
	[7.U64, 8, 15, 16, 23, 31, 32].map(
		|k| [
			Fuzz.example({ name: "pair after ${k.to_str()}", revision: "1", make: || Utf.sample(True, 0, ascii(k, k).concat([0xD83D, 0xDC26]).concat(ascii(k, 20)), []) }),
			Fuzz.example({ name: "big-endian pair after ${k.to_str()}", revision: "1", make: || Utf.sample(False, 0, ascii(k, k).concat([0xD83D, 0xDC26]).concat(ascii(k, 20)), []) }),
			Fuzz.example({ name: "high after ${k.to_str()}", revision: "1", make: || Utf.sample(False, 0, ascii(k, k).concat([0xD83D]).concat(ascii(k, 20)), []) }),
		],
	),
)

## Every tail length after a sixteen-unit ASCII chunk.
tails : List(Fuzz.Example(Utf.Case(U16)))
tails = List.from_iter((0.U64).until(16)).map(|t|
	Fuzz.example({ name: "tail ${t.to_str()}", revision: "1", make: || Utf.sample(t % 2 == 0, 0, ascii(t, 16 + t).concat([0xE9]), List.repeat(0x41, t % 2)) }))

property = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "empty", revision: "1", make: || Utf.sample(True, 0, [], []) }),
		Fuzz.example({ name: "marker only", revision: "1", make: || marked([], []) }),
		Fuzz.example({ name: "ascii", revision: "1", make: || marked([0, 0x41, 0x7F], []) }),
		Fuzz.example({ name: "two-byte", revision: "1", make: || marked([0x80, 0x7FF], []) }),
		Fuzz.example({ name: "three-byte", revision: "1", make: || marked([0x800, 0xD7FF, 0xE000, 0xFFFF], []) }),
		Fuzz.example({ name: "largest pair", revision: "1", make: || marked([0xDBFF, 0xDFFF], []) }),
		Fuzz.example({ name: "smallest pair", revision: "1", make: || Utf.sample(False, 2, [0xD800, 0xDC00], []) }),
		Fuzz.example({ name: "ascii-le-marked", revision: "1", make: || marked(List.repeat(65, 32), []) }),
		Fuzz.example({ name: "inline-be", revision: "1", make: || Utf.sample(False, 0, [0x41, 0xE9, 0x20AC, 0xFEFF], []) }),
		Fuzz.example({ name: "double-marker", revision: "1", make: || Utf.sample(False, 4, [0x41], []) }),
		Fuzz.example({ name: "swapped marker", revision: "1", make: || Utf.sample(True, 3, [0x41], []) }),
		Fuzz.example({ name: "lone marker byte", revision: "1", make: || Utf.sample(True, 5, [0x41], []) }),
		Fuzz.example({ name: "partial", revision: "1", make: || marked([65], [0x41]) }),
		Fuzz.example({ name: "partial only", revision: "1", make: || Utf.sample(True, 0, [], [0x41]) }),
		Fuzz.example({ name: "partial after heap", revision: "1", make: || marked(ascii(5, 30), [0xD8]) }),
		Fuzz.example({ name: "high-partial", revision: "1", make: || marked([65, 0xD800], [0x41]) }),
		Fuzz.example({ name: "inline limit", revision: "1", make: || marked(ascii(6, 19).concat([0xD83D, 0xDC26]), []) }),
		Fuzz.example({ name: "heap limit", revision: "1", make: || marked(ascii(6, 20).concat([0xD83D, 0xDC26]), []) }),
	]
		.concat(placed)
		.concat(edges)
		.concat(tails),
	name: "strFromUtf16",
	generator,
	test!,
	show: |case| Str.inspect(Utf.case16_bytes(case)),
}).with_goals(Wide.goals.concat(Utf.position_goals).concat(["heap le", "heap be", "no marker", "largest scalar", "preserved second marker", "partial unit", "high before partial", "unpaired high", "unpaired low", "pair across blocks le", "pair across blocks be", "mutant:pair-split-at-block", "utf16 problem equal and unequal"]))

sizes : List(U64)
sizes = [1024, 4096, 16384, 65536]

target = Star.suite([
	property,
	Bench.workload({ name: "ascii le", cases: sizes, setup: |n| Utf.units16_bytes(List.repeat(0x61, n), True), run: |bytes| Str.from_utf16_le(bytes), max_growth: Linear }),
	Bench.workload({ name: "pairs be", cases: sizes, setup: |n| Utf.units16_bytes(List.join(List.repeat([0xD83D, 0xDC26], n // 2)), False), run: |bytes| Str.from_utf16_be(bytes), max_growth: Linear }),
	Bench.workload({ name: "lone surrogates lossy", cases: sizes, setup: |n| Utf.units16_bytes(List.join(List.repeat([0x61, 0xDC00], n // 2)), True), run: |bytes| Str.from_utf16_le_lossy(bytes), max_growth: Linear }),
])
