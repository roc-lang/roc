app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import StrKit

## `Str.replace_each`, `Str.replace_first` and `Str.replace_last` against a
## byte scan: `replace_each` rewrites non-overlapping matches left to right,
## the other two rewrite the first or last match, and every form returns
## the source unchanged for an empty or missing delimiter. Sources, needles
## and replacements come from a small alphabet so that overlapping and
## adjacent matches are common; the source and the replacement each take
## any storage shape, and both stay intact.
##
## A missing delimiter costs `replace_first` and `replace_last` nothing:
## they return the source. A rewrite builds at most two buffers. The
## result survives the source.
replace_each : Str, Str, Str -> Str
replace_each = |source, delimiter, replacement| source.replace_each(delimiter, replacement)

replace_first : Str, Str, Str -> Str
replace_first = |source, delimiter, replacement| source.replace_first(delimiter, replacement)

replace_last : Str, Str, Str -> Str
replace_last = |source, delimiter, replacement| source.replace_last(delimiter, replacement)

Input : { text : List(U8), alt : List(U8), repl : List(U8), start : U8, len : U8, mode : U8, shape : U8, repl_shape : U8 }

model_each : List(U8), List(U8), List(U8) -> List(U8)
model_each = |bytes, needle, repl| {
	if needle.is_empty() {
		return bytes
	}
	var $out = []
	var $i = 0
	while $i < bytes.len() {
		if StrKit.matches(bytes, needle, $i) {
			$out = $out.concat(repl)
			$i = $i + needle.len()
		} else {
			$out = $out.append(bytes.get($i) ?? 0)
			$i = $i + 1
		}
	}
	$out
}

model_at : List(U8), List(U8), List(U8), Try(U64, [NotFound]) -> List(U8)
model_at = |bytes, needle, repl, found| match found {
	Ok(at) if !needle.is_empty() => bytes.take_first(at).concat(repl).concat(bytes.drop_first(at + needle.len()))
	_ => bytes
}

## Rewrites build the result once, possibly through one intermediate.
## Splitting into fields first is allowed one list of 24-byte fields.
each_budget : U64, U64 -> StrKit.Budget
each_budget = |fields, out| StrKit.plus({ calls: 1, bytes: 24 * fields + 16, live: 0 }, StrKit.copy(out))

one_budget : Bool, U64 -> StrKit.Budget
one_budget = |rewritten, out| if (!rewritten or out < 24) StrKit.none else { calls: 2, bytes: 4 * out + 144, live: 1 }

## One replacement on one source shape. Only the result leaves, so the
## caller reads it after the source and its parent are gone.
replace! : Str, (Str, Str, Str -> Str), List(U8), List(U8), List(U8), StrKit.Kind, StrKit.Kind, List(U8), StrKit.Budget => Str
replace! = |label, op, bytes, needle, repl, kind, repl_kind, expected, limit| {
	{ value, held } = StrKit.shape(bytes, kind)
	{ value: replacement, held: repl_held } = StrKit.shape(repl, repl_kind)
	delim_kind = if (kind == Fresh) Slice else if (kind == Slice) SharedSlice else kind
	{ value: delimiter, held: delim_held } = StrKit.shape(needle, delim_kind)
	{ value: result, stats } = Star.measure!(label, || op(value, delimiter, replacement))
	actual = StrKit.bytes_of(result)
	outcome = StrKit.judge(expected, actual, held, StrKit.bytes_of(held.holder))
	if outcome != Correct or !StrKit.holder_intact(repl_held) or !StrKit.holder_intact(delim_held) {
		crash "${label}(${Str.inspect(bytes)}, ${Str.inspect(needle)}, ${Str.inspect(repl)}) of ${StrKit.kind_name(kind)}: ${Str.inspect(outcome)}, got ${Str.inspect(actual)}, expected ${Str.inspect(expected)}"
	}
	grown = result.concat("!")
	if StrKit.bytes_of(grown) != expected.append('!') or !StrKit.holder_intact(held) or !StrKit.holder_intact(repl_held) or !StrKit.holder_intact(delim_held) {
		crash "${label}: growing the result changed it or an operand"
	}
	StrKit.check_budget(label, limit, stats)
	Star.mark!(StrKit.kind_name(kind))
	result
}

verdict : List(U8), List(U8) -> [Same, Different]
verdict = |expected, got| if (got == expected) Same else Different

## Count non-overlapping matches, as `replace_each` sees them.
occurrences : List(U8), List(U8) -> U64
occurrences = |bytes, needle| {
	if needle.is_empty() {
		return 0
	}
	var $count = 0
	var $i = 0
	while $i + needle.len() <= bytes.len() {
		if StrKit.matches(bytes, needle, $i) {
			$count = $count + 1
			$i = $i + needle.len()
		} else {
			$i = $i + 1
		}
	}
	$count
}

test! : Input => Fuzz.Outcome
test! = |input| {
	bytes = input.text
	repl = input.repl
	if bytes.len() > 1024 or input.alt.len() > 1024 or repl.len() > 1024 or !StrKit.valid(bytes) or !StrKit.valid(input.alt) or !StrKit.valid(repl) {
		return Fuzz.reject
	}
	needle = StrKit.cut_needle(bytes, input.alt, input.start, input.len, input.mode)
	if !StrKit.valid(needle) {
		return Fuzz.reject
	}
	n = bytes.len()
	StrKit.boundary!(n)
	kind = StrKit.kind_of(input.shape)
	repl_kind = StrKit.kind_of(input.repl_shape)
	first = StrKit.first_index(bytes, needle)
	last = StrKit.last_index(bytes, needle)
	count = occurrences(bytes, needle)
	expected_each = model_each(bytes, needle, repl)
	expected_first = model_at(bytes, needle, repl, first)
	expected_last = model_at(bytes, needle, repl, last)
	rewritten = !needle.is_empty() and count > 0

	each = replace!("replace_each", replace_each, bytes, needle, repl, kind, repl_kind, expected_each, each_budget(count + 1, expected_each.len()))
	one = replace!("replace_first", replace_first, bytes, needle, repl, kind, repl_kind, expected_first, one_budget(rewritten, expected_first.len()))
	other = replace!("replace_last", replace_last, bytes, needle, repl, kind, repl_kind, expected_last, one_budget(rewritten, expected_last.len()))
	if StrKit.bytes_of(each) != expected_each or StrKit.bytes_of(one) != expected_first or StrKit.bytes_of(other) != expected_last {
		crash "a replacement did not survive its source"
	}

	if needle.is_empty() {
		Star.mark!("empty delimiter")
		if !repl.is_empty() {
			if verdict(expected_each, repl.concat(bytes)) != Different or verdict(expected_first, repl.concat(bytes)) != Different or verdict(expected_last, bytes.concat(repl)) != Different {
				crash "inserting at an empty delimiter went undetected"
			}
			Star.mark!("mutant:insert at empty delimiter")
		}
	} else if count == 0 {
		Star.mark!("not found")
	} else {
		Star.mark!(if (count == 1) "one match" else "several matches")
		if !repl.is_empty() {
			# Deleting the match instead of replacing it.
			if verdict(expected_first, model_at(bytes, needle, [], first)) != Different {
				crash "a dropped replacement went undetected"
			}
			Star.mark!("mutant:drop replacement")
		}
		if count >= 2 and needle != repl {
			if verdict(expected_each, expected_first) != Different {
				crash "replacing only the first match went undetected"
			}
			Star.mark!("mutant:each replaces one")
		}
		if first != last and expected_first != expected_last {
			if verdict(expected_first, expected_last) != Different or verdict(expected_last, expected_first) != Different {
				crash "swapping first and last went undetected"
			}
			Star.mark!("mutant:first for last")
		}
	}
	if needle.len() >= 2 and count >= 1 {
		# Overlapping candidates rewrite differently from the left-to-right scan.
		at = first ?? 0
		if StrKit.matches(bytes, needle, at + 1) {
			Star.mark!("overlapping match")
		}
	}
	if expected_each.len() >= 24 and rewritten {
		Star.mark!("heap result")
	}
	if needle.len() > 16 {
		Star.mark!("two-way needle")
	}
	StrKit.resource_controls!(one_budget(rewritten, expected_first.len()), expected_first.len())
	Fuzz.keep
}

ex : Str, Str, Str, Str, U8 -> Fuzz.Example(Input)
ex = |name, text, needle, repl, shape| Fuzz.example({ name, revision: "1", make: || { text: text.to_utf8(), alt: needle.to_utf8(), repl: repl.to_utf8(), start: 0, len: 0, mode: 3, shape, repl_shape: shape + 2 } })

property = Fuzz.target_with!({
	name: "strReplace",
	generator: { text: StrKit.text_with(StrKit.narrow, 48), alt: StrKit.text_with(StrKit.narrow, 4), repl: StrKit.text_with(StrKit.narrow, 6), start: Fuzz.u8, len: Fuzz.u8, mode: Fuzz.u8, shape: Fuzz.u8, repl_shape: Fuzz.u8 }.Fuzz,
	examples: [
		ex("all empty", "", "", "", 0),
		ex("empty delimiter", "abc", "", "X", 0),
		ex("empty source", "", "a", "X", 1),
		ex("missing", "abc", "z", "X", 2),
		ex("documented each", "a,b,c", ",", " and ", 0),
		ex("documented first", "a,b,a", ",", " and ", 3),
		ex("documented last", "a,b,a", ",", " and ", 4),
		ex("overlapping", "aaa", "aa", "X", 0),
		ex("adjacent", ",,,,", ",,", "", 1),
		ex("whole source", "🦆", "🦆", "duck", 2),
		ex("same replacement", "abab", "ab", "ab", 0),
		ex("growing to heap", "a,b,c,d,e,f,g", ",", "-----", 3),
		ex("shrinking from heap", "a long source with some delimiters inside", " ", "", 4),
		ex("heap slice", "prefix: heap text with a match in the middle", "match", "MATCH", 2),
		ex("multibyte", "é🦆é🦆é", "é", "🦆", 1),
		ex("embedded NUL", "x\u(0)y\u(0)z", "\u(0)", "\u(0)\u(0)", 0),
		ex("inline limit", "abcdefghijklmnopqrstuv,", ",", "", 0),
		ex("heap boundary", "abcdefghijklmnopqrstuvw,", ",", "-", 3),
		ex("missing heap", "a long heap source that lacks the needle!", "zz", "Q", 3),
		ex("two-way 17B periodic", "abababababababababababababababababab", "ababababababababa", "Z", 0),
		ex("two-way 17B backward", "Xabababababababab-mid-Xabababababababab", "Xabababababababab", "Y", 2),
		ex("two-way 24B non-periodic", "head-0123456789abcdefghijklmn-tail", "0123456789abcdefghijklmn", "REPL", 3),
		ex("two-way 32B periodic", "0123456789abcdef0123456789abcdef-0123456789abcdef0123456789abcdef", "0123456789abcdef0123456789abcdef", "X", 4),
	],
	test!,
	show: Str.inspect,
}).with_goals(
	StrKit.boundary_goals.concat(StrKit.shape_goals).concat([
		"empty delimiter",
		"not found",
		"one match",
		"several matches",
		"overlapping match",
		"heap result",
		"two-way needle",
		"mutant:insert at empty delimiter",
		"mutant:drop replacement",
		"mutant:each replaces one",
		"mutant:first for last",
		"mutant:extra copy",
		"mutant:extra call",
	]),
)

target = Star.suite([
	property,
	Bench.workload({ name: "replace each dense", cases: StrKit.sizes, setup: |n| ",".repeat(n), run: |s| replace_each(s, ",", "ab"), max_growth: Linear }),
	Bench.workload({ name: "replace first at end", cases: StrKit.sizes, setup: |n| "a".repeat(n).concat(","), run: |s| replace_first(s, ",", "ab"), max_growth: Linear }),
	Bench.workload({ name: "replace last at start", cases: StrKit.sizes, setup: |n| ",".concat("a".repeat(n)), run: |s| replace_last(s, ",", "ab"), max_growth: Linear }),
	Bench.workload({ name: "two-way periodic replace_each", cases: StrKit.sizes, setup: |n| ("a".repeat(n), "a".repeat(n // 2).concat("b")), run: |(s, needle)| replace_each(s, needle, "ab"), max_growth: Linear }),
	Bench.workload({ name: "two-way periodic replace_first", cases: StrKit.sizes, setup: |n| ("a".repeat(n), "a".repeat(n // 2).concat("b")), run: |(s, needle)| replace_first(s, needle, "ab"), max_growth: Linear }),
	Bench.workload({ name: "two-way periodic replace_last", cases: StrKit.sizes, setup: |n| ("a".repeat(n), "b".concat("a".repeat(n // 2))), run: |(s, needle)| replace_last(s, needle, "ab"), max_growth: Linear }),
])
