app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import Utf
import Wide

check : List(U8), Utf.Strict, Str -> [Correct, WrongStrict, WrongLossy]
check = |expected, strict, lossy|
	if strict != Valid(expected) {
		WrongStrict
	} else if lossy.to_utf8() != expected {
		WrongLossy
	} else {
		Correct
	}

## The UTF-8 of `expected` with its first four-byte scalar replaced by U+FFFD.
replace_astral : List(U8) -> [NoAstral, Replaced(List(U8))]
replace_astral = |expected| {
	var $i = 0
	while $i < expected.len() {
		if (expected.get($i) ?? 0) >= 0xF0 {
			return Replaced(expected.take_first($i).concat([0xEF, 0xBF, 0xBD]).concat(expected.drop_first($i + 4)))
		}
		$i = $i + 1
	}
	NoAstral
}

## Round trip composed strings through hand-encoded UTF-16 and UTF-32, in
## both byte orders and with a leading marker, and back through every
## decoder.
##
## Each decoder must return the original string exactly, independently of the
## oracle; the encoded bytes then also go through `Wide.check!` (oracle,
## allocation ceilings, unique copies, offset views, no leaks). Decoded
## strings must be independent of the borrowed bytes: growing one must not
## disturb the input, and the input must decode the same way afterwards.
round_trip! : Wide.Ops(e, eb, p), Str, Bool => {}
round_trip! = |ops, original, little| {
	label = "${ops.name} ${if (little) "le" else "be"}"
	bytes = (ops.encode)(original, little)
	marked = (ops.marker)(little).concat(bytes)
	strict = if (little) (ops.le)(bytes) else (ops.be)(bytes)
	lossy = if (little) (ops.le_lossy)(bytes) else (ops.be_lossy)(bytes)
	expected = Utf.copy(original.to_utf8())
	observed = (ops.observe)(strict)
	if check(expected, observed, lossy) != Correct {
		crash "${label} round trip changed the string"
	}
	match replace_astral(expected) {
		Replaced(replaced) => {
			if check(expected, Valid(replaced), lossy) != WrongStrict {
				crash "accepted replacement of an astral scalar"
			}
			Star.mark!("mutant:replace-astral")
		}
		NoAstral => {}
	}
	if (ops.observe_bom)((ops.bom)(marked)) != Got(Valid(original.to_utf8())) or (ops.bom_lossy)(marked) != Ok(original) {
		crash "${label} marker-led round trip changed the string"
	}
	grown = lossy.concat("!")
	if grown != original.concat("!") {
		crash "${label}: growing a decoded string produced the wrong contents"
	}
	if original.to_utf8() != expected or bytes != (ops.encode)(original, little) or marked != (ops.marker)(little).concat(bytes) {
		crash "${label}: decoding or growing mutated the borrowed input bytes"
	}
	Wide.check!(ops, bytes)
	Wide.check!(ops, marked)
}

test! : Str => Fuzz.Outcome
test! = |original| {
	if original.count_utf8_bytes() > 4096 {
		return Fuzz.reject
	}
	round_trip!(Wide.utf16, original, Bool.True)
	round_trip!(Wide.utf16, original, Bool.False)
	round_trip!(Wide.utf32, original, Bool.True)
	round_trip!(Wide.utf32, original, Bool.False)
	scalars = Utf.scalars(original)
	if scalars.is_empty() {
		Star.mark!("empty")
	}
	if scalars.any(|cp| cp < 0x80) and scalars.any(|cp| cp >= 0x80 and cp < 0x800) and scalars.any(|cp| cp >= 0x800 and cp < 0x10000) and scalars.any(|cp| cp >= 0x10000) {
		Star.mark!("all widths")
	}
	if scalars.first() == Ok(0xFEFF) {
		Star.mark!("leading U+FEFF")
	}
	if original.count_utf8_bytes() > 23 {
		Star.mark!("grown heap string")
	}
	# A supplementary scalar whose UTF-16 pair straddles an eight-unit block:
	# a decoder that sizes each block alone reports its high surrogate.
	units = List.join(scalars.map(Utf.scalar_utf16))
	for i in (0.U64).until(units.len()) {
		if i % 8 == 7 and Utf.is_high(units.get(i) ?? 0) {
			Star.mark!("pair across eight units")
			if check(original.to_utf8(), Invalid(UnpairedHigh(2 * i)), original) != WrongStrict {
				crash "accepted a pair split at an eight-unit block edge"
			}
			Star.mark!("mutant:pair-split-at-block")
		}
	}
	Fuzz.keep
}

## One typed piece of a string: an ASCII run long enough to cross a chunk,
## a scalar of two, three or four UTF-8 bytes, or a code point at an
## encoding edge (the ends of each width, around the surrogates, U+FEFF and
## the noncharacters).
piece : U8, U64 -> List(U32)
piece = |class, n| match class {
	0 => Utf.ascii_seq(n, 1 + n % 40)
	1 => [(0x80 + n % 0x780).to_u32_wrap()]
	2 => {
		cp = (0x800 + n % 0xF000).to_u32_wrap()
		[if (cp >= 0xD800) cp + 0x800 else cp]
	}
	3 => [(0x10000 + n % 0x100000).to_u32_wrap()]
	_ => {
		edges : List(U32)
		edges = [0, 0x7F, 0x80, 0x7FF, 0x800, 0xD7FF, 0xE000, 0xFEFF, 0xFFFD, 0xFFFE, 0xFFFF, 0x10000, 0x10FFFF]
		[edges.get(n % edges.len()) ?? crash "edge outside the sample"]
	}
}

text : List(U32) -> Str
text = |scalars| Str.from_utf8(scalars.fold([], Utf.push_scalar)) ?? crash "the UTF-8 encoder produced invalid bytes"

generator : Fuzz.Generator(Str)
generator = Fuzz.map(Fuzz.list(Fuzz.map2(Fuzz.u8_in(0, 4), Fuzz.u64, piece), 64), |pieces| text(List.join(pieces)))

property = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "empty", revision: "1", make: || "" }),
		Fuzz.example({ name: "all-widths", revision: "1", make: || "Aé€🐦" }),
		Fuzz.example({ name: "astral", revision: "1", make: || "🐦" }),
		Fuzz.example({ name: "leading-marker", revision: "1", make: || "\u(Feff)A" }),
		Fuzz.example({ name: "heap", revision: "1", make: || "long enough for the heap and another 🐦" }),
		Fuzz.example({ name: "edges", revision: "1", make: || text([0, 0x7F, 0x80, 0x7FF, 0x800, 0xD7FF, 0xE000, 0xFFFD, 0xFFFE, 0xFFFF, 0x10000, 0x10FFFF]) }),
		Fuzz.example({ name: "chunk then astral", revision: "1", make: || "x".repeat(32).concat("🐦") }),
		Fuzz.example({ name: "astral across eight units", revision: "1", make: || "x".repeat(7).concat("🐦").concat("y".repeat(9)) }),
		# Read in the other byte order, U+00D8 and U+00DC become surrogates.
		Fuzz.example({ name: "swapped surrogate bytes", revision: "1", make: || text([0xD8, 0xDC, 0x41]) }),
		# There they pair, so these are separated: the swapped UTF-16 is an
		# unpaired high surrogate, then an unpaired low one.
		Fuzz.example({ name: "swapped lone surrogate bytes", revision: "1", make: || text([0xD8, 0x41, 0xDC, 0x41]) }),
	],
	name: "strUtfRoundTrip",
	generator,
	test!,
	show: Str.inspect,
}).with_goals(Wide.goals.concat(["empty", "all widths", "leading U+FEFF", "grown heap string", "mutant:replace-astral", "pair across eight units", "mutant:pair-split-at-block", "utf16 problem equal and unequal", "utf32 problem equal and unequal"]))

sizes : List(U64)
sizes = [256, 1024, 4096, 16384]

target = Star.suite([
	property,
	Bench.workload({ name: "utf16 mixed widths", cases: sizes, setup: |n| Utf.encode16("é🐦".repeat(n // 2), True), run: |bytes| Str.from_utf16_le(bytes), max_growth: Linear }),
	Bench.workload({ name: "utf32 mixed widths", cases: sizes, setup: |n| Utf.encode32("é🐦".repeat(n // 2), False), run: |bytes| Str.from_utf32_be(bytes), max_growth: Linear }),
])
