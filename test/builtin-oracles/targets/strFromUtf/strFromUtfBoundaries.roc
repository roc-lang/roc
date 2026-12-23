app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import Utf
import Wide

## Boundary checker for the wide-UTF decoders.
##
## Both decoder passes skip ASCII 16 code units at a time (32 bytes of UTF-16,
## 64 of UTF-32), UTF-16 sizes eight-unit blocks at once when every surrogate
## in them is paired inside the block, output of at most 23 bytes is built as
## a small string, and longer output is encoded into one exact-capacity list.
## Each input is an ASCII prefix of chosen length, one probe (a 1-4 byte
## scalar or an invalid unit) placed right at that offset, and a suffix of
## ASCII or dense multi-byte scalars, encoded in either byte order, optionally
## after a marker that shifts everything by one unit, and optionally cut short
## by a partial final unit. The probe so lands on every block and chunk edge
## and both sides of the small-string limit. All six decoders of the encoding
## are checked against the Utf.roc oracle (`Wide.check!`).
Case : { utf32 : Bool, little : Bool, marked : Bool, prefix : U64, probe : U64, suffix_dense : Bool, suffix : U64, partial : U64, seed : U64 }

flag : Fuzz.Generator(Bool)
flag = Fuzz.map(Fuzz.u8_in(0, 1), |n| n == 1)

generator : Fuzz.Generator(Case)
generator = {
	utf32: flag,
	little: flag,
	marked: flag,
	prefix: Fuzz.u64_in(0, 200),
	probe: Fuzz.u64_in(0, 15),
	suffix_dense: flag,
	suffix: Fuzz.u64_in(0, 300),
	partial: Fuzz.u64_in(0, 3),
	seed: Fuzz.u64,
}.Fuzz

## Probes 0-10 are valid scalars of every UTF-8 width; the rest are invalid.
probe_units : Bool, U64 -> List(U32)
probe_units = |utf32, probe|
	if probe <= 10 {
		[Utf.width_scalar(probe)]
	} else {
		invalid : List(U32)
		invalid = if (utf32) [0xD800, 0xDFFF, 0x110000, 0xFFFFFFFF, 0xDC00] else [0xD800, 0xDBFF, 0xDC00, 0xDFFF, 0xD83D]
		[invalid.get(probe - 11) ?? crash "invalid probe"]
	}

scalars : Case -> List(U32)
scalars = |case| {
	suffix = if (case.suffix_dense) List.repeat(Utf.width_scalar(case.seed // 0x80), case.suffix) else Utf.ascii_seq(case.seed, case.suffix)
	marker = if (case.marked) [0xFEFF] else []
	marker.concat(Utf.ascii_seq(case.seed, case.prefix)).concat(probe_units(case.utf32, case.probe)).concat(suffix)
}

units16 : List(U32) -> List(U16)
units16 = |cps| List.join(cps.map(|cp| if (cp > 0xFFFF) Utf.scalar_utf16(cp) else [cp.to_u16_wrap()]))

## The encoded input, ending with up to three bytes of a cut-short unit.
bytes : Case -> List(U8)
bytes = |case| {
	cps = scalars(case)
	if case.utf32 {
		Utf.units32_bytes(cps, case.little).concat(List.repeat(0x41, case.partial))
	} else {
		Utf.units16_bytes(units16(cps), case.little).concat(List.repeat(0x41, case.partial % 2))
	}
}

test! : Case => Fuzz.Outcome
test! = |case| {
	if case.prefix > 200 or case.suffix > 300 or case.partial > 3 or case.probe > 15 {
		return Fuzz.reject
	}

	input = bytes(case)
	if case.utf32 {
		Wide.check!(Wide.utf32, input)
	} else {
		Wide.check!(Wide.utf16, input)
	}

	# Where the probe and the input end sit relative to the decoder's blocks.
	width = if (case.utf32) 4 else 2
	at = case.prefix + (if (case.marked) 1 else 0)
	units = if (case.utf32) scalars(case).len() else units16(scalars(case)).len()
	decoded = if (case.utf32) Utf.decode32(input, case.little) else Utf.decode16(input, case.little)
	Utf.position!(decoded.problem, width, input.len())
	if at > 0 and at % 16 == 0 {
		Star.mark!("probe starts a chunk")
	}
	if at % 16 == 15 {
		Star.mark!("probe ends a chunk")
	}
	if !case.utf32 and at % 8 == 7 and probe_units(False, case.probe).any(|cp| cp > 0xFFFF) {
		Star.mark!("pair across eight units")
	}
	if units >= 16 {
		Star.mark!("tail ${(units % 16).to_str()}")
	}
	if case.marked {
		Star.mark!("marked ${if (case.utf32) "utf32" else "utf16"} ${if (case.little) "le" else "be"}")
	}
	match Utf.offset(decoded.problem) {
		At(i) => {
			if i > 0 and i % 16 == 0 {
				Star.mark!("invalid at block edge")
			}
			if decoded.problem == EndOfSequence(i) and i >= 16 * width {
				Star.mark!("partial after chunk")
			}
			if decoded.problem == UnpairedHigh(i) and i + 3 == input.len() {
				# The high surrogate is reported, not the partial unit after
				# it that the input cuts short.
				Star.mark!("high before partial")
				if Wide.check(decoded, Invalid(EndOfSequence(i + 2)), decoded.bytes) != WrongStrict {
					crash "accepted the partial unit after an unpaired high surrogate"
				}
				Star.mark!("mutant:partial-before-high")
			}
		}
		None => {
			if decoded.bytes.len() == 23 {
				Star.mark!("last inline byte")
			}
			if decoded.bytes.len() == 24 {
				Star.mark!("first heap byte")
			}
			if case.prefix >= 16 and case.suffix_dense and case.suffix >= 16 {
				Star.mark!("ASCII then dense")
			}
		}
	}
	Fuzz.keep
}

sample : Bool, Bool, Bool, U64, U64, U64, U64 -> Case
sample = |utf32, little, marked, prefix, probe, suffix, partial| {
	utf32,
	little,
	marked,
	prefix,
	probe,
	suffix_dense: True,
	suffix,
	partial,
	seed: 384,
}

## A pair, a lone high and a lone low surrogate at each UTF-16 block and
## chunk edge; a supplementary scalar, a surrogate and a value above
## U+10FFFF at each UTF-32 chunk edge.
edges : List(Fuzz.Example(Case))
edges = List.join(
	[
		[7.U64, 8, 15, 16, 17, 23, 31, 32].map(|k| (False, k)),
		[15.U64, 16, 17, 31, 32, 33].map(|k| (True, k)),
	]
		.map(|group| List.join(group.map(|(utf32, k)| [3.U64, 11, 13].map(|probe|
			Fuzz.example({ name: "${if (utf32) "utf32" else "utf16"} probe ${probe.to_str()} at ${k.to_str()}", revision: "1", make: || sample(utf32, k % 2 == 0, False, k, probe, 20, 0) }))))),
)

## Every tail length after a sixteen-unit chunk, in both encodings, with
## partial final units.
tails : List(Fuzz.Example(Case))
tails = List.join(
	List.from_iter((0.U64).until(16)).map(
		|t| [
			Fuzz.example({ name: "utf16 tail ${t.to_str()}", revision: "1", make: || sample(False, True, False, 15 + t, 1, 0, t % 2) }),
			Fuzz.example({ name: "utf32 tail ${t.to_str()}", revision: "1", make: || sample(True, False, False, 15 + t, 1, 0, t % 4) }),
		],
	),
)

property = Fuzz.target_with!({
	examples: [
		# Every input holds a probe; strFromUtf16 and strFromUtf32 cover empty input.
		Fuzz.example({ name: "probe alone", revision: "1", make: || { utf32: False, little: True, marked: False, prefix: 0, probe: 0, suffix_dense: False, suffix: 0, partial: 0, seed: 0 } }),
		Fuzz.example({ name: "last-inline", revision: "1", make: || sample(False, True, False, 22, 0, 0, 0) }),
		Fuzz.example({ name: "first-heap", revision: "1", make: || sample(True, False, False, 23, 0, 0, 0) }),
		Fuzz.example({ name: "pair-across-lanes", revision: "1", make: || sample(False, False, False, 7, 3, 12, 0) }),
		Fuzz.example({ name: "ascii-dense", revision: "1", make: || sample(True, True, False, 16, 2, 32, 0) }),
		Fuzz.example({ name: "ascii-high", revision: "1", make: || sample(False, True, False, 15, 11, 5, 0) }),
		Fuzz.example({ name: "ascii-too-large", revision: "1", make: || sample(True, False, True, 15, 13, 8, 0) }),
		Fuzz.example({ name: "incomplete", revision: "1", make: || sample(True, True, True, 15, 0, 0, 3) }),
		Fuzz.example({ name: "marked heap utf16", revision: "1", make: || sample(False, False, True, 40, 3, 0, 0) }),
		Fuzz.example({ name: "marked heap utf16 le", revision: "1", make: || sample(False, True, True, 40, 3, 0, 0) }),
		Fuzz.example({ name: "high before partial", revision: "1", make: || sample(False, True, False, 15, 11, 0, 1) }),
		Fuzz.example({ name: "invalid first", revision: "1", make: || sample(True, True, False, 0, 13, 4, 0) }),
		Fuzz.example({ name: "invalid last", revision: "1", make: || sample(False, False, False, 30, 12, 0, 0) }),
	]
		.concat(edges)
		.concat(tails),
	name: "strFromUtfBoundaries",
	generator,
	test!,
	show: Str.inspect,
}).with_goals(
	Wide.goals
		.concat(Utf.position_goals)
		.concat(["last inline byte", "first heap byte", "pair across eight units", "ASCII then dense", "probe starts a chunk", "probe ends a chunk", "invalid at block edge", "partial after chunk"])
		.concat(["marked utf16 le", "marked utf16 be", "marked utf32 le", "marked utf32 be", "high before partial", "mutant:partial-before-high", "utf16 problem equal and unequal", "utf32 problem equal and unequal"])
		.concat(List.from_iter((0.U64).until(16)).map(|k| "tail ${k.to_str()}")),
)

sizes : List(U64)
sizes = [256, 1024, 4096, 16384]

## Inputs whose scalars alternate with ASCII so neither fast path applies.
mixed : Bool, U64 -> List(U8)
mixed = |utf32, n| {
	cps = List.join(List.repeat([0x41, 0x1F426], n // 2))
	if (utf32) Utf.units32_bytes(cps, True) else Utf.units16_bytes(units16(cps), True)
}

target = Star.suite([
	property,
	Bench.workload({ name: "utf16 mixed", cases: sizes, setup: |n| mixed(False, n), run: |input| Str.from_utf16_le(input), max_growth: Linear }),
	Bench.workload({ name: "utf32 mixed", cases: sizes, setup: |n| mixed(True, n), run: |input| Str.from_utf32_le(input), max_growth: Linear }),
])
