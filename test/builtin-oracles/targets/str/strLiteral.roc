app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import StrKit

## The literal hooks: `Str.from_quote` and `Str.from_interpolation`, called
## directly on generated text in every storage shape, and through the
## syntax the compiler lowers to them.
##
## `from_quote` returns its argument: same bytes, no allocation, and a
## result that survives the source. `from_interpolation` with n segments
## returns an assembler for n - 1 values that interleaves them, segment
## first; the compiler always passes exactly that many. A source
## interpolation writes its parts once, into one buffer. Literal escapes
## and multiline strings produce fixed bytes.
from_quote : Str -> Try(Str, [BadQuotedBytes(Str)])
from_quote = |value| Str.from_quote(value)

from_interpolation : List(Str) -> Try((Iter(Str) -> Str), [InvalidInterpolation(Str)])
from_interpolation = |segments| Str.from_interpolation(segments)

Input : { segments : List(List(U8)), values : List(List(U8)), shapes : List(U8) }

## Interleave segments and values, starting and ending with a segment.
model : List(List(U8)), List(List(U8)) -> List(U8)
model = |segments, values| {
	var $out = segments.first() ?? []
	var $i = 0
	for value in values {
		$out = $out.concat(value).concat(segments.get($i + 1) ?? [])
		$i = $i + 1
	}
	$out
}

shape_at : List(U8), U64 -> StrKit.Kind
shape_at = |shapes, index| StrKit.kind_of(if (shapes.is_empty()) 0 else shapes.get(index % shapes.len()) ?? 0)

verdict : List(U8), List(U8) -> [Same, Different]
verdict = |expected, got| if (got == expected) Same else Different

check_quote! : List(U8), StrKit.Kind => {}
check_quote! = |bytes, kind| {
	kept = {
		{ value, held } = StrKit.shape(bytes, kind)
		{ value: result, stats } = Star.measure!("from_quote", || from_quote(value))
		got = result.map_ok(StrKit.bytes_of)
		if got != Ok(bytes) or !StrKit.holder_intact(held) {
			crash "from_quote of ${StrKit.kind_name(kind)} ${Str.inspect(bytes)} gave ${Str.inspect(got)}"
		}
		StrKit.check_budget("from_quote", StrKit.none, stats)
		Star.mark!(StrKit.kind_name(kind))
		result
	}
	if kept.map_ok(StrKit.bytes_of) != Ok(bytes) {
		crash "from_quote's result did not survive its source"
	}
}

## The assembler appends a value and a segment per value into one growing
## accumulator, so requests and requested bytes stay linear in `values` and `out`.
assemble_budget : U64, U64 -> StrKit.Budget
assemble_budget = |values, out| {
	calls = 4 * values + 2
	{ calls, bytes: 6 * out + 128 * values + 256, live: 1 }
}

check_interpolation! : List(List(U8)), List(List(U8)), List(U8) => List(U8)
check_interpolation! = |segment_bytes, value_bytes, shapes| {
	expected = model(segment_bytes, value_bytes)
	var $segments = []
	var $holders = []
	var $i = 0
	for bytes in segment_bytes {
		{ value, held } = StrKit.shape(bytes, shape_at(shapes, $i))
		$segments = $segments.append(value)
		$holders = $holders.append(held)
		$i = $i + 1
	}
	var $values = []
	for bytes in value_bytes {
		{ value, held } = StrKit.shape(bytes, shape_at(shapes, $i))
		$values = $values.append(value)
		$holders = $holders.append(held)
		$i = $i + 1
	}
	segments = $segments
	values = $values
	made = Star.measure!("from_interpolation", || from_interpolation(segments))
	assemble = match made.value {
		Ok(f) => f
		Err(InvalidInterpolation(problem)) => crash "from_interpolation rejected ${Str.inspect(segment_bytes)}: ${problem}"
	}
	iter = values.iter()
	{ value: result, stats } = Star.measure!("assemble", || assemble(iter))
	actual = StrKit.bytes_of(result)
	if verdict(expected, actual) != Same or !$holders.all(StrKit.holder_intact) {
		crash "interpolating ${Str.inspect(value_bytes)} into ${Str.inspect(segment_bytes)} gave ${Str.inspect(actual)}"
	}
	StrKit.check_budget("from_interpolation", { calls: 1, bytes: 24 * segment_bytes.len() + 64, live: 1 }, made.stats)
	StrKit.check_budget("assemble", assemble_budget(value_bytes.len(), expected.len()), stats)
	# The assembler is reusable: a second call with the same values agrees.
	again = assemble(values.iter())
	if StrKit.bytes_of(again) != expected {
		crash "a second assembly differed"
	}
	expected
}

## Source interpolation: the compiler writes all parts into one buffer.
check_syntax! : List(U8), List(U8), List(U8) => {}
check_syntax! = |a_bytes, b_bytes, c_bytes| {
	a = StrKit.fresh(a_bytes)
	b = StrKit.fresh(b_bytes)
	c = StrKit.fresh(c_bytes)
	expected = "<".to_utf8().concat(a_bytes).concat("|".to_utf8()).concat(b_bytes).concat(c_bytes).concat(">".to_utf8())
	{ value: result, stats } = Star.measure!("interpolation syntax", || "<${a}|${b}${c}>")
	if verdict(expected, StrKit.bytes_of(result)) != Same {
		crash "interpolation syntax gave ${Str.inspect(StrKit.bytes_of(result))}, expected ${Str.inspect(expected)}"
	}
	StrKit.check_budget("interpolation syntax", StrKit.copy(expected.len()), stats)
	only = Star.measure!("lone interpolation", || "${a}")
	if StrKit.bytes_of(only.value) != a_bytes {
		crash "a lone interpolation changed its value"
	}
	StrKit.check_budget("lone interpolation", StrKit.copy(a_bytes.len()), only.stats)
	if StrKit.bytes_of(a) != a_bytes or StrKit.bytes_of(b) != b_bytes or StrKit.bytes_of(c) != c_bytes {
		crash "interpolation changed a part"
	}
	if expected.len() >= 24 {
		Star.mark!("heap interpolation")
	}
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.segments.is_empty() or input.segments.len() > 8 or input.values.len() > 8 or input.segments.any(|s| s.len() > 256 or !StrKit.valid(s)) or input.values.any(|v| v.len() > 256 or !StrKit.valid(v)) {
		return Fuzz.reject
	}
	segments = input.segments
	# The compiler passes one value fewer than there are segments.
	var $values = []
	for i in (0.U64).until(segments.len() - 1) {
		$values = $values.append(input.values.get(i % (if (input.values.is_empty()) 1 else input.values.len())) ?? [])
	}
	values = $values
	expected = check_interpolation!(segments, values, input.shapes)
	StrKit.boundary!(expected.len())
	for bytes in segments.concat(values) {
		check_quote!(bytes, shape_at(input.shapes, bytes.len()))
	}
	check_syntax!(values.first() ?? [], segments.last() ?? [], values.last() ?? [])
	shape0 = shape_at(input.shapes, expected.len())
	check_noop_concat!(expected, shape0)
	check_guarded_match!(expected, values.len(), shape0)

	Star.mark!(if (values.is_empty()) "no values" else if (values.len() == 1) "one value" else "several values")
	if segments.any(List.is_empty) and values.len() >= 1 {
		Star.mark!("empty segment")
	}
	if values.len() >= 1 {
		# Defective assemblers: values before segments, last segment lost,
		# first segment lost.
		swapped = model(values, segments.drop_first(1))
		if swapped != expected {
			if verdict(expected, swapped) != Different {
				crash "swapped segments and values went undetected"
			}
			Star.mark!("mutant:value first")
		}
		if !(segments.last() ?? []).is_empty() {
			if verdict(expected, model(segments.drop_last(1), values)) != Different {
				crash "a lost last segment went undetected"
			}
			Star.mark!("mutant:lost last segment")
		}
		if !(segments.first() ?? []).is_empty() {
			if verdict(expected, model([[]].concat(segments.drop_first(1)), values)) != Different {
				crash "a lost first segment went undetected"
			}
			Star.mark!("mutant:lost first segment")
		}
	}
	StrKit.resource_controls!(StrKit.none, expected.len())
	Fuzz.keep
}

## Overlapping guarded string-pattern `match` against sequential `if`/`else` (#13425).
match_guarded : Str, U64 -> (Str, Str)
match_guarded = |s, tag| match s {
	"ab" if tag % 2 == 0 => ("exact-even", s.concat("!"))
	"a${mid}b" if mid.contains("x") => ("mid-x", mid.with_ascii_uppercased().concat("!"))
	"a${rest}" if rest.ends_with("b") => ("prefix-a-suf-b", rest.concat("!"))
	"${head}b" if !head.is_empty() => ("suffix-b", head.with_ascii_uppercased())
	"a${tail}" => ("prefix-a", tail.concat("?"))
	_ => ("other", s.concat("."))
}

seq_guarded : List(U8), U64 -> (Str, List(U8))
seq_guarded = |bytes, tag| {
	upper = |bs| bs.map(StrKit.upper_byte)
	n = bytes.len()
	starts_a = n >= 1 and bytes.get(0) == Ok('a')
	first_b = StrKit.first_index(bytes, ['b'])
	first_b_after_a = if (n >= 1) StrKit.first_index(bytes.drop_first(1), ['b']) else Err(NotFound)
	if bytes == ['a', 'b'] and tag % 2 == 0 {
		("exact-even", bytes.append('!'))
	} else if starts_a and n >= 2 and first_b_after_a == Ok(n - 2) and StrKit.first_index(bytes.sublist({ start: 1, len: n - 2 }), ['x']).is_ok() {
		mid = bytes.sublist({ start: 1, len: n - 2 })
		("mid-x", upper(mid).append('!'))
	} else if starts_a and n >= 2 and bytes.get(n - 1) == Ok('b') {
		rest = bytes.drop_first(1)
		("prefix-a-suf-b", rest.append('!'))
	} else if n >= 2 and first_b == Ok(n - 1) {
		head = bytes.take_first(n - 1)
		("suffix-b", upper(head))
	} else if starts_a {
		tail = bytes.drop_first(1)
		("prefix-a", tail.append('?'))
	} else {
		("other", bytes.append('.'))
	}
}

guarded_match_ok : (Str, List(U8)), (Str, List(U8)) -> Bool
guarded_match_ok = |got, want| got == want

check_guarded_match! : List(U8), U64, StrKit.Kind => {}
check_guarded_match! = |bytes, tag, kind| {
	{ value, held } = StrKit.shape(bytes, kind)
	(got_arm, got_out) = match_guarded(value, tag)
	(want_arm, want_bytes) = seq_guarded(bytes, tag)
	if !guarded_match_ok((got_arm, StrKit.bytes_of(got_out)), (want_arm, want_bytes)) or !StrKit.holder_intact(held) {
		crash "guarded string match on ${Str.inspect(bytes)} (tag ${tag.to_str()}) gave (${got_arm}, ${Str.inspect(StrKit.bytes_of(got_out))}), expected (${want_arm}, ${Str.inspect(want_bytes)})"
	}
	if bytes == ['a', 'b'] and tag % 2 == 1 {
		Star.mark!("guarded match fallthrough")
		if guarded_match_ok(("exact-even", StrKit.bytes_of(got_out)), (want_arm, want_bytes)) {
			crash "failed guard on literal pattern did not fall through"
		}
		Star.mark!("mutant:guarded match skips fallback")
	}
	if got_arm == "mid-x" or got_arm == "prefix-a-suf-b" {
		Star.mark!("guarded match capture")
	}
}

check_noop_concat! : List(U8), StrKit.Kind => {}
check_noop_concat! = |bytes, kind| {
	{ value, held } = StrKit.shape(bytes, kind)
	empty = StrKit.fresh([])
	right = value.concat(empty)
	left = empty.concat(value)
	mut_r = right.with_ascii_uppercased().concat("!")
	mut_l = left.with_ascii_lowercased().concat("?")
	want_r = bytes.map(StrKit.upper_byte).append('!')
	want_l = bytes.map(StrKit.lower_byte).append('?')
	if StrKit.bytes_of(mut_r) != want_r or StrKit.bytes_of(mut_l) != want_l or !StrKit.holder_intact(held) or StrKit.bytes_of(value) != bytes {
		crash "no-op concat \"\" on ${StrKit.kind_name(kind)} corrupted alias"
	}
	Star.mark!("noop concat alias")
}

## Escapes and multiline literals are processed before `from_quote`.
literals! : {} => {}
literals! = |{}| {
	escaped = "q\"b\\s\n\t\r\$\u(E9)\u(1F986)"
	expected = ['q', '"', 'b', '\\', 's', 10, 9, 13, '$', 0xC3, 0xA9, 0xF0, 0x9F, 0xA6, 0x86]
	if StrKit.bytes_of(escaped) != expected {
		crash "escapes gave ${Str.inspect(StrKit.bytes_of(escaped))}"
	}
	multiline =
		\\first line
		\\  second "quoted" line
	if StrKit.bytes_of(multiline) != "first line\n  second \"quoted\" line".to_utf8() {
		crash "multiline literal gave ${Str.inspect(StrKit.bytes_of(multiline))}"
	}
	long = "a literal long enough to live on the heap as static data"
	long_snap = StrKit.bytes_of(long)
	copy = Star.measure!("static literal", || from_quote(long))
	StrKit.check_budget("static literal", StrKit.none, copy.stats)
	if copy.value.map_ok(StrKit.bytes_of) != Ok(long_snap) {
		crash "from_quote changed a static literal"
	}
	lit_noop_r = long.concat("").with_ascii_uppercased().concat("!")
	lit_noop_l = "".concat(long).with_ascii_lowercased().concat("?")
	if StrKit.bytes_of(long) != long_snap or StrKit.bytes_of(lit_noop_r) != long_snap.map(StrKit.upper_byte).append('!') or StrKit.bytes_of(lit_noop_l) != long_snap.map(StrKit.lower_byte).append('?') {
		crash "no-op concat \"\" on static literal corrupted it"
	}
	for (sample, tag) in [("ab", 0.U64), ("ab", 1), ("axb", 1), ("ayb", 1), ("zb", 1), ("ac", 1), ("", 0)] {
		bytes = StrKit.bytes_of(sample)
		check_guarded_match!(bytes, tag, SharedSlice)
		check_guarded_match!(bytes, tag, Fresh)
	}
	Star.mark!("literal escapes")
}

property! : Input => Fuzz.Outcome
property! = |input| {
	outcome = test!(input)
	literals!({})
	outcome
}

ex : Str, List(Str), List(Str), List(U8) -> Fuzz.Example(Input)
ex = |name, segments, values, shapes| Fuzz.example({ name, revision: "1", make: || { segments: segments.map(Str.to_utf8), values: values.map(Str.to_utf8), shapes } })

property = Fuzz.target_with!({
	name: "strLiteral",
	generator: { segments: Fuzz.list(StrKit.text(3), 6), values: Fuzz.list(StrKit.text(4), 6), shapes: Fuzz.bytes }.Fuzz,
	examples: [
		ex("plain literal", ["Roc"], [], [0]),
		ex("empty literal", [""], [], [0]),
		ex("documented", ["a", "c"], ["b"], [0]),
		ex("only interpolation", ["", ""], ["value"], [1]),
		ex("adjacent interpolations", ["<", "", ">"], ["x", "y"], [2]),
		ex("heap pieces", ["a heap segment for interpolation", " and "], ["a heap value long enough for it"], [3, 4]),
		ex("shared slices", ["seg:", ":seg"], ["shared slice value on the heap"], [4]),
		ex("multibyte", ["é", "🦆", "世"], ["\u(0)", "界"], [2, 0]),
		ex("inline limit", ["abcdefghijk", "lmnopqrstuv"], ["w"], [0]),
		ex("heap boundary", ["abcdefghijk", "lmnopqrstuvw"], ["x"], [0]),
		ex("several values", ["1", "2", "3", "4", "5"], ["a", "b", "c", "d"], [0, 1, 2, 3, 4]),
	],
	test!: property!,
	show: Str.inspect,
}).with_goals(
	StrKit.boundary_goals.concat(StrKit.shape_goals).concat([
		"literal escapes",
		"noop concat alias",
		"guarded match fallthrough",
		"guarded match capture",
		"heap interpolation",
		"no values",
		"one value",
		"several values",
		"empty segment",
		"mutant:value first",
		"mutant:lost last segment",
		"mutant:lost first segment",
		"mutant:guarded match skips fallback",
		"mutant:extra copy",
	]),
)

target = Star.suite([
	property,
	Bench.workload({ name: "assemble many values", cases: [16, 32, 64, 128, 256, 512, 1024], setup: |n| (List.repeat(",", n + 1), List.repeat("ab", n)), run: |(segments, values)| (from_interpolation(segments) ?? |_| "")(values.iter()), max_growth: Linear }),
])
