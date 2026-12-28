app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import Utf
import Wide

## Seamless-slice checker for the wide-UTF decoders.
##
## The decoders borrow their bytes and load 16 at a time from them; the
## marker-led forms decode a slice of their own input. A slice shares its
## parent's allocation from an offset, so a slice at any byte offset
## (including ones misaligned for code units and for 16-byte loads) must
## decode exactly like a fresh list of the same bytes, and nothing outside it
## may influence the result. The parent has arbitrary bytes before the slice,
## and after it sometimes a low surrogate / invalid unit, so an out-of-bounds
## read would pair with it or change the problem reported. Every decoder's
## result on the slice must equal its result on a fresh copy, the slice is
## checked against the Utf.roc oracle with the fresh list's allocation
## ceilings (`Wide.check!`), the parent is unchanged afterwards, and nothing
## leaks. A decoder that reads past the slice is caught by the trap units.
Case : { utf32 : Bool, how : U8, before : List(U8), body16 : Utf.Case(U16), body32 : Utf.Case(U32), trap : Bool, after : List(U8) }

generator : Fuzz.Generator(Case)
generator = {
	utf32: Fuzz.map(Fuzz.u8_in(0, 1), |n| n == 1),
	how: Fuzz.u8_in(0, 2),
	before: Fuzz.list(Fuzz.u8, 40),
	body16: Utf.case_generator(Utf.units16(48), 3),
	body32: Utf.case_generator(Utf.units32(48), 7),
	trap: Fuzz.map(Fuzz.u8_in(0, 1), |n| n == 1),
	after: Fuzz.list(Fuzz.u8, 40),
}.Fuzz

## Take `len` bytes at `start` of `parent` as a slice, three ways.
slice_of : List(U8), U8, U64, U64 -> List(U8)
slice_of = |parent, how, start, len| match how {
	0 => parent.sublist({ start, len })
	1 => parent.drop_first(start).drop_last(parent.len() - start - len)
	_ => parent.split_at(start).others.take_first(len)
}

body : Case -> List(U8)
body = |case| if (case.utf32) Utf.case32_bytes(case.body32) else Utf.case16_bytes(case.body16)

## Units that would pair with, or replace, a read past the slice's end.
trap : Case -> List(U8)
trap = |case| {
	little = if (case.utf32) case.body32.little else case.body16.little
	if !case.trap {
		[]
	} else if case.utf32 {
		Utf.units32_bytes([0xDC00, 0x110000], little)
	} else {
		Utf.units16_bytes([0xDC00, 0xD800], little)
	}
}

## Every decoder's result on the slice must equal its result on a fresh list.
same! : Wide.Ops(e, eb, p), List(U8), List(U8) => {}
same! = |ops, slice, fresh| {
	if (ops.observe)((ops.le)(slice)) != (ops.observe)((ops.le)(fresh)) or (ops.observe)((ops.be)(slice)) != (ops.observe)((ops.be)(fresh)) {
		crash "Str.from_${ops.name}_le/be decoded a slice differently from a fresh list"
	}
	if (ops.le_lossy)(slice) != (ops.le_lossy)(fresh) or (ops.be_lossy)(slice) != (ops.be_lossy)(fresh) {
		crash "Str.from_${ops.name}_le/be_lossy decoded a slice differently from a fresh list"
	}
	if (ops.observe_bom)((ops.bom)(slice)) != (ops.observe_bom)((ops.bom)(fresh)) or (ops.bom_lossy)(slice) != (ops.bom_lossy)(fresh) {
		crash "Str.from_${ops.name}_bom decoded a slice differently from a fresh list"
	}
	Wide.check!(ops, slice)
}

in_bounds : Case -> Bool
in_bounds = |case| case.how <= 2 and case.before.len() <= 40 and case.after.len() <= 40 and Utf.in_bounds(case.body16, 48, 3) and Utf.in_bounds(case.body32, 48, 7)

test! : Case => Fuzz.Outcome
test! = |case| {
	if !in_bounds(case) {
		return Fuzz.reject
	}
	content = body(case)
	fresh = Utf.copy(content)
	parent = case.before.concat(content).concat(trap(case)).concat(case.after)
	parent_copy = Utf.copy(parent)
	start = case.before.len()
	slice = slice_of(parent, case.how, start, content.len())
	if slice != fresh {
		crash "slice construction did not reproduce the body bytes"
	}
	if case.utf32 {
		same!(Wide.utf32, slice, fresh)
	} else {
		same!(Wide.utf16, slice, fresh)
	}
	if parent != parent_copy or slice != fresh {
		crash "decoding a slice changed its parent list or the slice"
	}
	if start % 2 == 1 and !fresh.is_empty() {
		match case.how {
			0 => Star.mark!("odd sublist")
			1 => Star.mark!("odd drop")
			_ => Star.mark!("odd split")
		}
	}
	if case.trap and !case.utf32 and fresh.len() >= 2 {
		expected = Utf.decode16(fresh, case.body16.little)
		if expected.problem == UnpairedHigh(fresh.len() - 2) {
			# The first unit in the parent suffix would pair with this
			# surrogate. Reading it must change the observed result.
			past_end = Utf.decode16(fresh.concat(trap(case).take_first(2)), case.body16.little)
			if Wide.check(expected, Utf.expected_strict(past_end), expected.bytes) != WrongStrict {
				crash "accepted a pair crossing the end of a slice"
			}
			Star.mark!("mutant:pair-outside-slice")
		}
	}
	if case.trap {
		little = if (case.utf32) case.body32.little else case.body16.little
		decode = |input| if (case.utf32) Utf.decode32(input, little) else Utf.decode16(input, little)
		expected = decode(fresh)
		match expected.problem {
			EndOfSequence(i) => {
				Star.mark!("partial before trap")
				# The parent's next bytes would complete the partial unit.
				past_end = decode(fresh.concat(trap(case)))
				if past_end.problem == EndOfSequence(i) or Wide.check(expected, Utf.expected_strict(past_end), expected.bytes) != WrongStrict {
					crash "accepted a unit completed past the end of a slice"
				}
				Star.mark!("mutant:partial-outside-slice")
			}
			_ => {}
		}
	}
	Fuzz.keep
}

sample : U8, U64, Bool, Utf.Case(U16), Utf.Case(U32) -> Case
sample = |how, offset, utf32, body16, body32| {
	how,
	utf32,
	body16,
	body32,
	before: List.repeat(0xFF, offset),
	trap: True,
	after: [0x41, 0x42],
}

none16 : Utf.Case(U16)
none16 = Utf.sample(True, 0, [], [])

none32 : Utf.Case(U32)
none32 = Utf.sample(True, 0, [], [])

## Every way of slicing, at offsets misaligned for code units and for
## 16-byte loads, of a heap-sized valid body, a body ending in a high
## surrogate that the parent's next unit would pair with, and a body ending
## in a partial unit that the parent's next bytes would complete.
offsets : List(Fuzz.Example(Case))
offsets = List.join(
	[1.U64, 3, 15, 16, 17, 33].map(
		|offset| {
			how = (offset % 3).to_u8_wrap()
			[
				Fuzz.example({ name: "utf16 heap at ${offset.to_str()}", revision: "1", make: || sample(how, offset, False, Utf.sample(offset % 2 == 0, 2, List.repeat(0xE9, 20), []), none32) }),
				Fuzz.example({ name: "utf16 high at ${offset.to_str()}", revision: "1", make: || sample(how, offset, False, Utf.sample(True, 0, List.repeat(0x41, 20).concat([0xD83D]), []), none32) }),
				Fuzz.example({ name: "utf16 partial at ${offset.to_str()}", revision: "1", make: || sample(how, offset, False, Utf.sample(False, 0, [0x41, 0x42], [0xD8]), none32) }),
				Fuzz.example({ name: "utf32 heap at ${offset.to_str()}", revision: "1", make: || sample(how, offset, True, none16, Utf.sample(offset % 2 == 0, 2, List.repeat(0x1F426, 8), [])) }),
				Fuzz.example({ name: "utf32 partial at ${offset.to_str()}", revision: "1", make: || sample(how, offset, True, none16, Utf.sample(True, 0, [0x41], [0, 0, 0])) }),
			]
		},
	),
)

property = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "empty", revision: "1", make: || sample(0, 5, False, none16, none32) }),
		Fuzz.example({ name: "high-before-low", revision: "1", make: || sample(0, 1, False, Utf.sample(True, 2, [65, 0xD800], []), none32) }),
		Fuzz.example({ name: "partial-before-trap", revision: "1", make: || sample(1, 3, True, none16, Utf.sample(False, 2, [65], [0, 0, 0])) }),
		Fuzz.example({ name: "misaligned-heap", revision: "1", make: || sample(2, 15, True, none16, Utf.sample(True, 0, List.repeat(65, 33), [])) }),
		Fuzz.example({ name: "big-endian-pair", revision: "1", make: || sample(1, 17, False, Utf.sample(False, 0, [0xD800, 0xDC00], []), none32) }),
	]
		.concat(offsets),
	name: "strFromUtfSlices",
	generator,
	test!,
	show: |case| if (!in_bounds(case)) "outside bounds" else "parent=${Str.inspect(case.before.concat(body(case)).concat(trap(case)).concat(case.after))} start=${case.before.len().to_str()} len=${body(case).len().to_str()} how=${case.how.to_str()}",
}).with_goals(Wide.goals.concat(["odd sublist", "odd drop", "odd split", "partial before trap", "mutant:pair-outside-slice", "mutant:partial-outside-slice", "utf16 problem equal and unequal", "utf32 problem equal and unequal"]))

## A view one byte into its parent: misaligned for code units and loads.
view : List(U8) -> List(U8)
view = |payload| [0xFF].concat(payload).drop_first(1)

target = Star.suite([
	property,
	Bench.workload({ name: "misaligned utf16 view", cases: [1024, 4096, 16384, 65536], setup: |n| view(Utf.units16_bytes(List.repeat(0xE9, n), True)), run: |bytes| Str.from_utf16_le(bytes), max_growth: Linear }),
	Bench.workload({ name: "misaligned utf32 view", cases: [1024, 4096, 16384, 65536], setup: |n| view(Utf.units32_bytes(List.repeat(0x41, n), False)), run: |bytes| Str.from_utf32_be(bytes), max_growth: Linear }),
])
