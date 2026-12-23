app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import StrKit

## `Str.with_ascii_lowercased`, `Str.with_ascii_uppercased` and
## `Str.caseless_ascii_equals` against a byte-at-a-time model that maps only
## 'A'..'Z' and 'a'..'z'. The case maps are runtime-uniqueness operations:
## unique storage (inline, exact or spare heap, or a seamless slice whose
## parent is gone) is rewritten in place with no allocation, and a shared
## string or a slice of a live parent costs at most one copy and leaves the
## alias intact. The comparison never allocates.
lower : Str -> Str
lower = |value| value.with_ascii_lowercased()

upper : Str -> Str
upper = |value| value.with_ascii_uppercased()

caseless : Str, Str -> Bool
caseless = |left, right| left.caseless_ascii_equals(right)

Input : { text : List(U8), alt : List(U8), flips : List(U8), mode : U8, at : U8, shape : U8, other_shape : U8 }

other_bytes : Input -> List(U8)
other_bytes = |input| match input.mode % 6 {
	0 => StrKit.flipped(input.text, input.flips)
	1 => StrKit.near_miss(StrKit.flipped(input.text, input.flips), input.at.to_u64())
	2 => StrKit.flipped(StrKit.near_miss(input.text, input.at.to_u64()), input.flips)
	3 => StrKit.truncated(StrKit.flipped(input.text, input.flips))
	4 => input.alt
	_ => StrKit.truncated(input.text)
}

lowered : List(U8) -> List(U8)
lowered = |bytes| bytes.map(StrKit.lower_byte)

uppered : List(U8) -> List(U8)
uppered = |bytes| bytes.map(StrKit.upper_byte)

## A unique string is rewritten in place. A shared one may be copied once.
case_budget : StrKit.Kind, U64 -> StrKit.Budget
case_budget = |kind, n| if (StrKit.unique(kind)) StrKit.none else StrKit.copy(n)

## Run one case map on one storage shape and check bytes, the alias and
## the allocator traffic.
check_map! : Str, (Str -> Str), (List(U8) -> List(U8)), List(U8), StrKit.Kind => List(U8)
check_map! = |label, op, model, bytes, kind| {
	expected = model(bytes)
	{ value, held } = StrKit.shape(bytes, kind)
	{ value: result, stats } = Star.measure!(label, || op(value))
	actual = StrKit.bytes_of(result)
	outcome = StrKit.judge(expected, actual, held, StrKit.bytes_of(held.holder))
	if outcome != Correct {
		crash "${label} of ${StrKit.kind_name(kind)} ${Str.inspect(bytes)}: ${Str.inspect(outcome)}, got ${Str.inspect(actual)}, expected ${Str.inspect(expected)}"
	}
	limit = case_budget(kind, bytes.len())
	StrKit.check_budget(label, limit, stats)
	# The result is an independent string: growing or re-casing it leaves the
	# alias alone (including when `op` is a no-op on already-cased inputs).
	grown = result.concat("!")
	recased = if (label == "lower") result.with_ascii_uppercased() else result.with_ascii_lowercased()
	want_recased = if (label == "lower") uppered(expected) else lowered(expected)
	if StrKit.bytes_of(grown) != expected.append('!') or StrKit.bytes_of(recased) != want_recased or !StrKit.holder_intact(held) {
		crash "${label}: mutating the result changed it or the alias"
	}
	if expected == bytes and bytes.len() >= 24 {
		Star.mark!("noop case map")
		if !StrKit.unique(kind) {
			Star.mark!("noop case map shared")
		}
	}
	Star.mark!(StrKit.kind_name(kind))
	if expected != bytes {
		if StrKit.unique(kind) and StrKit.on_heap(kind, bytes.len()) {
			Star.mark!(if (kind == Slice) "slice rewritten in place" else "heap rewritten in place")
		}
		if !StrKit.unique(kind) {
			if bytes.len() >= 24 {
				Star.mark!("shared copy")
			}
			# Writing through the alias is diagnosed even with correct bytes.
			if StrKit.judge(expected, actual, held, if (kind == Shared) expected else StrKit.pad.concat(expected).append('>')) != CorruptHolder {
				crash "a write through the alias went undetected"
			}
			Star.mark!("mutant:write through alias")
		}
	}
	if StrKit.unique(kind) and bytes.len() >= 24 {
		# Copying a unique input is the defect the in-place contract forbids.
		copied = Star.measure!("copy control", || op(StrKit.fresh(bytes.concat(StrKit.pad))))
		if StrKit.over(limit, copied.stats) == Within {
			crash "copying a unique input went undetected"
		}
		Star.mark!("mutant:copy unique")
	}
	actual
}

## Lowercasing that ignores bit 7 maps the lead bytes 0xC1..0xDA as if they
## were 'A'..'Z'. Uppercasing that ignores bit 7 maps 0xE1..0xFA.
high_bit_lower : List(U8) -> List(U8)
high_bit_lower = |bytes| bytes.map(|b| if (b >= 0xC1 and b <= 0xDA) b + 32 else StrKit.lower_byte(b))

high_bit_upper : List(U8) -> List(U8)
high_bit_upper = |bytes| bytes.map(|b| if (b >= 0xE1 and b <= 0xFA) b - 32 else StrKit.upper_byte(b))

## Off-by-one letter ranges take in '@' and '[' or '`' and '{'.
wide_lower : List(U8) -> List(U8)
wide_lower = |bytes| bytes.map(|b| if (b >= '@' and b <= '[') b + 32 else b)

wide_upper : List(U8) -> List(U8)
wide_upper = |bytes| bytes.map(|b| if (b >= '`' and b <= '{') b - 32 else b)

## Comparison models a careless implementation might use instead.
fold_all : List(U8), List(U8) -> Bool
fold_all = |a, b| a.len() == b.len() and a.map(|x| x.bitwise_or(0x20)) == b.map(|x| x.bitwise_or(0x20))

prefix_only : List(U8), List(U8) -> Bool
prefix_only = |a, b| {
	n = if (a.len() < b.len()) a.len() else b.len()
	StrKit.caseless_bytes(a.take_first(n), b.take_first(n))
}

decide : Bool, Bool -> [Right, Wrong]
decide = |expected, got| if (expected == got) Right else Wrong

check_caseless! : List(U8), List(U8), StrKit.Kind, StrKit.Kind => Bool
check_caseless! = |left, right, left_kind, right_kind| {
	expected = StrKit.caseless_bytes(left, right)
	{ value: first, held: a } = StrKit.shape(left, left_kind)
	{ value: second, held: b } = StrKit.shape(right, right_kind)
	forward = Star.measure!("caseless", || caseless(first, second))
	backward = Star.measure!("caseless swapped", || caseless(second, first))
	if decide(expected, forward.value) != Right or decide(expected, backward.value) != Right {
		crash "caseless_ascii_equals(${Str.inspect(left)}, ${Str.inspect(right)}) gave ${Str.inspect((forward.value, backward.value))}, expected ${Str.inspect(expected)}"
	}
	StrKit.check_budget("caseless", StrKit.none, forward.stats)
	StrKit.check_budget("caseless swapped", StrKit.none, backward.stats)
	same = Star.measure!("caseless self", || caseless(first, first))
	if !same.value {
		crash "a string is not caseless-equal to itself"
	}
	if !StrKit.holder_intact(a) or !StrKit.holder_intact(b) or StrKit.bytes_of(first) != left or StrKit.bytes_of(second) != right {
		crash "comparison changed an operand"
	}
	expected
}

test! : Input => Fuzz.Outcome
test! = |input| {
	text = input.text
	n = text.len()
	if n > 1024 or input.flips.len() > 1024 or input.alt.len() > 1024 or !StrKit.valid(text) or !StrKit.valid(input.alt) {
		return Fuzz.reject
	}
	StrKit.boundary!(n)
	kind = StrKit.kind_of(input.shape)
	low = check_map!("lower", lower, lowered, text, kind)
	up = check_map!("upper", upper, uppered, text, kind)

	# Case maps compose: each undoes the other's effect on letters only.
	if lowered(up) != low or uppered(low) != up {
		crash "case maps do not compose"
	}
	if text.any(|b| b >= 0x80) {
		Star.mark!("non-ASCII")
	}
	if text.any(|b| b == '@' or b == '[' or b == '`' or b == '{') {
		Star.mark!("letter boundary")
	}
	if n > 8 and n % 8 != 0 {
		Star.mark!("word tail")
	}

	other = other_bytes(input)
	other_kind = StrKit.kind_of(input.other_shape)
	equal = check_caseless!(text, other, kind, other_kind)
	_ = check_caseless!(text, low, other_kind, kind)
	_ = check_caseless!(up, text, kind, other_kind)
	if equal {
		Star.mark!(if (other != text) "caseless equal, different bytes" else "caseless equal")
	} else if other.len() == n {
		Star.mark!("caseless unequal, same length")
	}
	small = |k| k == Fresh or k == Shared
	if n >= 1 and n <= 7 and other.len() == n and small(kind) and small(other_kind) {
		Star.mark!("inline words")
	}

	# Witnesses: each defective model must disagree with the oracle here.
	if high_bit_lower(text) != low {
		if StrKit.judge(low, high_bit_lower(text), StrKit.unheld, []) == Correct {
			crash "lowercasing lead bytes went undetected"
		}
		Star.mark!("mutant:ignore bit 7")
	}
	if high_bit_upper(text) != up {
		if StrKit.judge(up, high_bit_upper(text), StrKit.unheld, []) == Correct {
			crash "uppercasing lead bytes went undetected"
		}
		Star.mark!("mutant:ignore bit 7 upper")
	}
	if wide_lower(text) != low or wide_upper(text) != up {
		if StrKit.judge(low, wide_lower(text), StrKit.unheld, []) == Correct and StrKit.judge(up, wide_upper(text), StrKit.unheld, []) == Correct {
			crash "an off-by-one letter range went undetected"
		}
		Star.mark!("mutant:letter range edge")
	}
	if !equal and fold_all(text, other) {
		if decide(equal, fold_all(text, other)) != Wrong {
			crash "folding every byte went undetected"
		}
		Star.mark!("mutant:fold every byte")
	}
	if equal and text != other {
		if decide(equal, text == other) != Wrong {
			crash "a case-sensitive comparison went undetected"
		}
		Star.mark!("mutant:case-sensitive comparison")
	}
	if !equal and other.len() != n and prefix_only(text, other) {
		if text.starts_with(other) or other.starts_with(text) {
			Star.mark!("exact prefix")
		}
		if decide(equal, prefix_only(text, other)) != Wrong {
			crash "comparing only the common prefix went undetected"
		}
		Star.mark!("mutant:common prefix only")
	}
	StrKit.resource_controls!(case_budget(kind, n), n)
	Fuzz.keep
}

## A literal is static data: it is never written, and its first runtime copy
## is the only allocation.
literal! : {} => {}
literal! = |{}| {
	source = "Static LITERAL, [@`{] with ÀÉ and ß!"
	snapshot = StrKit.bytes_of(source)
	n = snapshot.len()
	low = Star.measure!("lower literal", || lower(source))
	up = Star.measure!("upper literal", || upper(source))
	if StrKit.bytes_of(low.value) != lowered(snapshot) or StrKit.bytes_of(up.value) != uppered(snapshot) or StrKit.bytes_of(source) != snapshot {
		crash "case maps of a literal were wrong or wrote into it"
	}
	if !caseless(low.value, up.value) or caseless(low.value, source.concat("x")) {
		crash "caseless comparison of literal case maps failed"
	}
	StrKit.check_budget("lower literal", StrKit.copy(n), low.stats)
	StrKit.check_budget("upper literal", StrKit.copy(n), up.stats)

	already_low = "already lowercase static heap literal string 123!"
	already_up = "ALREADY UPPERCASE STATIC HEAP LITERAL STRING 123!"
	low_snap = StrKit.bytes_of(already_low)
	up_snap = StrKit.bytes_of(already_up)
	if StrKit.bytes_of(lower(already_low).with_ascii_uppercased().concat("!")) != uppered(low_snap).append('!') or StrKit.bytes_of(already_low) != low_snap {
		crash "no-op lower on static literal corrupted it"
	}
	if StrKit.bytes_of(upper(already_up).with_ascii_lowercased().concat("!")) != lowered(up_snap).append('!') or StrKit.bytes_of(already_up) != up_snap {
		crash "no-op upper on static literal corrupted it"
	}
	Star.mark!("static literal")
}

property! : Input => Fuzz.Outcome
property! = |input| {
	outcome = test!(input)
	literal!({})
	outcome
}

ex : Str, List(U8), U8, U8 -> Fuzz.Example(Input)
ex = |name, text, mode, shape| Fuzz.example({ name, revision: "1", make: || { text, alt: "Other".to_utf8(), flips: [1, 0, 1], mode, at: 0, shape, other_shape: shape + 3 } })

property = Fuzz.target_with!({
	name: "strAsciiCase",
	generator: { text: StrKit.text(48), alt: StrKit.text(8), flips: Fuzz.bytes, mode: Fuzz.u8, at: Fuzz.u8, shape: Fuzz.u8, other_shape: Fuzz.u8 }.Fuzz,
	examples: [
		ex("empty", [], 0, 0),
		ex("single letter", ['Q'], 0, 0),
		ex("letter range edges", "@AZ[`az{".to_utf8(), 1, 0),
		ex("seven inline", "AbCdEfG".to_utf8(), 0, 0),
		ex("eight", "aBcDeFgH".to_utf8(), 0, 3),
		ex("nine", "aBcDeFgHi".to_utf8(), 1, 0),
		ex("non-ASCII leads", "ÃÉé世🦆ßſıK".to_utf8(), 2, 0),
		ex("accent case pair", "CAFé".to_utf8(), 2, 3),
		ex("inline limit", "ABCDEFGHIJKLMNOPQRSTUVW".to_utf8(), 0, 3),
		ex("heap boundary", "abcdefghijklmnopqrstuvwx".to_utf8(), 0, 0),
		ex("spare heap", "Mixed Case Text That Lives On The Heap".to_utf8(), 3, 1),
		ex("unique slice", "Slice WITH an offset parent, ÀÉ!".to_utf8(), 0, 2),
		ex("shared slice", "Shared Slice: [@`{] keep the parent".to_utf8(), 1, 4),
		ex("shared heap", "SHARED heap string that must be copied".to_utf8(), 0, 3),
		ex("already lowercase shared", "already lowercase heap string for noop".to_utf8(), 0, 3),
		ex("already uppercase slice", "ALREADY UPPERCASE HEAP STRING FOR NOOP".to_utf8(), 0, 4),
		ex("short shared slice", "Ab@".to_utf8(), 1, 4),
		ex("short spare", "aZ".to_utf8(), 3, 1),
		ex("word straddle", "abcdefg\u(E9)HIJKLMN".to_utf8(), 2, 0),
		ex("independent", "Hello".to_utf8(), 4, 0),
		ex("embedded NUL", [0, 'A', 0, 'z'], 0, 2),
		ex("exact prefix", "Prefix".to_utf8(), 5, 0),
		ex("one scalar", "Q".to_utf8(), 5, 3),
		Fuzz.example({ name: "empty other", revision: "1", make: || { text: "nonempty".to_utf8(), alt: [], flips: [], mode: 4, at: 0, shape: 1, other_shape: 0 } }),
	],
	test!: property!,
	show: Str.inspect,
}).with_goals(
	StrKit.boundary_goals.concat(StrKit.shape_goals).concat([
		"heap rewritten in place",
		"slice rewritten in place",
		"shared copy",
		"noop case map",
		"noop case map shared",
		"static literal",
		"non-ASCII",
		"letter boundary",
		"word tail",
		"caseless equal",
		"caseless equal, different bytes",
		"caseless unequal, same length",
		"inline words",
		"exact prefix",
		"mutant:write through alias",
		"mutant:copy unique",
		"mutant:ignore bit 7",
		"mutant:ignore bit 7 upper",
		"mutant:letter range edge",
		"mutant:fold every byte",
		"mutant:case-sensitive comparison",
		"mutant:common prefix only",
		"mutant:extra copy",
		"mutant:extra call",
	]),
)

target = Star.suite([
	property,
	Bench.in_place({ name: "lowercase unique", cases: StrKit.sizes, setup: |n| Str.with_capacity(n).concat(StrKit.sample(n)), update: lower, max_growth: Linear }),
	Bench.workload({ name: "caseless equal", cases: StrKit.sizes, setup: |n| (StrKit.sample(n), StrKit.sample(n).with_ascii_uppercased()), run: |(a, b)| caseless(a, b), max_growth: Linear }),
])
