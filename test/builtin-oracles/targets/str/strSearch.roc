app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import StrKit

## `Str.contains`, `Str.split_first` and `Str.split_last` against a scan
## that tries every byte offset, forwards for the first match and
## backwards for the last. The empty delimiter matches at offset 0 and at
## the end, so `split_first` gives `before: ""` and `split_last` gives
## `after: ""`. Texts use a small alphabet so that repeated, adjacent and
## overlapping matches are common.
##
## Searching allocates nothing. Both split parts are inline strings or
## slices of the source, for every storage shape; they survive the source
## and its parent, and growing them leaves a live parent intact.
contains : Str, Str -> Bool
contains = |haystack, needle| haystack.contains(needle)

split_first : Str, Str -> Try({ before : Str, after : Str }, [NotFound])
split_first = |source, delimiter| source.split_first(delimiter)

split_last : Str, Str -> Try({ before : Str, after : Str }, [NotFound])
split_last = |source, delimiter| source.split_last(delimiter)

Input : { text : List(U8), alt : List(U8), start : U8, len : U8, mode : U8, shape : U8 }

Parts : Try({ before : List(U8), after : List(U8) }, [NotFound])

model : List(U8), List(U8), Try(U64, [NotFound]) -> Parts
model = |bytes, needle, found| match found {
	Ok(at) => Ok({ before: bytes.take_first(at), after: bytes.drop_first(at + needle.len()) })
	Err(NotFound) => Err(NotFound)
}

observe : Try({ before : Str, after : Str }, [NotFound]) -> Parts
observe = |result| result.map_ok(|{ before, after }| { before: StrKit.bytes_of(before), after: StrKit.bytes_of(after) })

## Split one storage shape, check it while the source's alias or parent is
## alive, and return only the parts so the caller reads them afterwards.
split! : Str, (Str, Str -> Try({ before : Str, after : Str }, [NotFound])), List(U8), List(U8), StrKit.Kind, Parts => Try({ before : Str, after : Str }, [NotFound])
split! = |label, op, bytes, needle, kind, expected| {
	{ value, held } = StrKit.shape(bytes, kind)
	delim_kind = if (kind == Fresh) Slice else if (kind == Slice) SharedSlice else kind
	{ value: delimiter, held: delim_held } = StrKit.shape(needle, delim_kind)
	{ value: result, stats } = Star.measure!(label, || op(value, delimiter))
	got = observe(result)
	if got != expected or !StrKit.holder_intact(held) or !StrKit.holder_intact(delim_held) {
		crash "${label}(${Str.inspect(bytes)}, ${Str.inspect(needle)}) of ${StrKit.kind_name(kind)} gave ${Str.inspect(got)}, expected ${Str.inspect(expected)}"
	}
	match result {
		Ok({ before, after }) => {
			grown = (before.concat("<"), after.concat(">"))
			noop_mut = (before.concat("").with_ascii_uppercased().concat("<"), after.concat("").with_ascii_lowercased().concat(">"))
			want_before = StrKit.bytes_of(before)
			want_after = StrKit.bytes_of(after)
			if (StrKit.bytes_of(grown.0), StrKit.bytes_of(grown.1)) != (want_before.append('<'), want_after.append('>')) or (StrKit.bytes_of(noop_mut.0), StrKit.bytes_of(noop_mut.1)) != (want_before.map(StrKit.upper_byte).append('<'), want_after.map(StrKit.lower_byte).append('>')) or !StrKit.holder_intact(held) {
				crash "${label}: growing or mutating a part changed it or the source's parent"
			}
		}
		Err(NotFound) => {}
	}
	StrKit.check_budget(label, StrKit.none, stats)
	Star.mark!(StrKit.kind_name(kind))
	result
}

check_contains! : List(U8), List(U8), StrKit.Kind => Bool
check_contains! = |bytes, needle, kind| {
	expected = StrKit.first_index(bytes, needle).is_ok()
	{ value, held } = StrKit.shape(bytes, kind)
	delim_kind = if (kind == Fresh) SharedSlice else Slice
	{ value: delimiter, held: delim_held } = StrKit.shape(needle, delim_kind)
	{ value: got, stats } = Star.measure!("contains", || contains(value, delimiter))
	if got != expected or !StrKit.holder_intact(held) or !StrKit.holder_intact(delim_held) or StrKit.bytes_of(value) != bytes {
		crash "contains(${Str.inspect(bytes)}, ${Str.inspect(needle)}) gave ${Str.inspect(got)}"
	}
	StrKit.check_budget("contains", StrKit.none, stats)
	expected
}

## Count non-overlapping matches, to classify inputs.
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

verdict : Parts, Parts -> [Same, Different]
verdict = |expected, got| if (got == expected) Same else Different

test! : Input => Fuzz.Outcome
test! = |input| {
	bytes = input.text
	if bytes.len() > 1024 or input.alt.len() > 1024 or !StrKit.valid(bytes) or !StrKit.valid(input.alt) {
		return Fuzz.reject
	}
	needle = StrKit.cut_needle(input.text, input.alt, input.start, input.len, input.mode)
	if !StrKit.valid(needle) {
		return Fuzz.reject
	}
	n = bytes.len()
	StrKit.boundary!(n)
	kind = StrKit.kind_of(input.shape)
	first = StrKit.first_index(bytes, needle)
	last = StrKit.last_index(bytes, needle)
	expected_first = model(bytes, needle, first)
	expected_last = model(bytes, needle, last)

	found = check_contains!(bytes, needle, kind)
	head = split!("split_first", split_first, bytes, needle, kind, expected_first)
	tail = split!("split_last", split_last, bytes, needle, kind, expected_last)
	if observe(head) != expected_first or observe(tail) != expected_last {
		crash "split parts did not survive their source and parent"
	}
	if found != first.is_ok() or found != last.is_ok() {
		crash "contains disagrees with the splits"
	}
	# Rejoining either split restores the source.
	match (expected_first, expected_last) {
		(Ok(a), Ok(b)) => {
			if a.before.concat(needle).concat(a.after) != bytes or b.before.concat(needle).concat(b.after) != bytes {
				crash "split parts do not rejoin"
			}
		}
		_ => {}
	}

	count = occurrences(bytes, needle)
	if needle.is_empty() {
		Star.mark!("empty delimiter")
	} else if count == 0 {
		Star.mark!("not found")
		if verdict(expected_first, Ok({ before: bytes, after: [] })) != Different {
			crash "reporting a missing delimiter as found went undetected"
		}
		Star.mark!("mutant:found when missing")
	} else if count == 1 {
		Star.mark!("one match")
	} else {
		Star.mark!("several matches")
		# Distinct first and last matches tell the two splits apart.
		if verdict(expected_first, expected_last) != Different or verdict(expected_last, expected_first) != Different {
			crash "swapping first and last matches went undetected"
		}
		Star.mark!("mutant:first for last")
	}
	if !needle.is_empty() and first.is_ok() {
		at = first ?? 0
		if at + needle.len() < n {
			# Keeping the delimiter's final byte in `after`.
			wrong = Ok({ before: bytes.take_first(at), after: bytes.drop_first(at + needle.len() - 1) })
			if verdict(expected_first, wrong) != Different {
				crash "an off-by-one after part went undetected"
			}
			Star.mark!("mutant:after includes delimiter byte")
		}
		if (last ?? 0) + needle.len() == n {
			Star.mark!("match at end")
			if at + needle.len() < n {
				# A scan that stops one offset early misses a final match.
				if verdict(expected_last, model(bytes, needle, if (count > 1 or at > 0) Ok(at) else Err(NotFound))) != Different {
					crash "missing the final offset went undetected"
				}
				Star.mark!("mutant:skip final offset")
			}
		}
		if at == 0 {
			Star.mark!("match at start")
		}
	}
	if needle.len() >= 2 and StrKit.matches(needle, needle.take_first(1), needle.len() - 1) and count >= 1 and first != last {
		Star.mark!("overlapping candidates")
	}
	if n >= 24 and first.is_ok() and !needle.is_empty() and (kind == Slice or kind == SharedSlice) {
		Star.mark!("heap parts")
	}
	if needle.len() > 16 {
		Star.mark!("two-way needle")
	}
	StrKit.resource_controls!(StrKit.none, n)
	Fuzz.keep
}

ex : Str, Str, Str, U8 -> Fuzz.Example(Input)
ex = |name, text, needle, shape| Fuzz.example({ name, revision: "1", make: || { text: text.to_utf8(), alt: needle.to_utf8(), start: 0, len: 0, mode: 3, shape } })

property = Fuzz.target_with!({
	name: "strSearch",
	generator: { text: StrKit.text_with(StrKit.narrow, 64), alt: StrKit.text_with(StrKit.narrow, 4), start: Fuzz.u8, len: Fuzz.u8, mode: Fuzz.u8, shape: Fuzz.u8 }.Fuzz,
	examples: [
		ex("both empty", "", "", 0),
		ex("empty delimiter", "abc", "", 1),
		ex("empty text", "", ",", 0),
		ex("longer delimiter", "ab", "abc", 0),
		ex("whole text", "🦆", "🦆", 2),
		ex("overlapping", "aaa", "aa", 0),
		ex("overlapping heap", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "aaa", 2),
		ex("first and last", "a.b.c", ".", 3),
		ex("adjacent delimiters", ",,a,,", ",,", 4),
		ex("match at end", "xxxxxxxxxxxxxxxxxxxxxxxxxxxxxyz", "yz", 2),
		ex("match at start heap", "header: a value long enough for the heap", "header", 4),
		ex("multibyte", "λ🦆中🦆λ", "🦆", 1),
		ex("near miss", "ababababa", "abba", 0),
		ex("embedded NUL", "x\u(0)y\u(0)z", "\u(0)", 3),
		ex("inline limit", "abcdefghijklmnopqrstuv,", ",", 0),
		ex("heap boundary", "abcdefghijklmnopqrstuvw,", ",", 3),
		ex("missing heap", "a long haystack without the delimiter in it", "zz", 1),
		ex("two-way 17B periodic", "abababababababababababababababababab", "ababababababababa", 0),
		ex("two-way 17B backward", "Xabababababababab-mid-Xabababababababab", "Xabababababababab", 2),
		ex("two-way 24B non-periodic", "head-0123456789abcdefghijklmn-tail", "0123456789abcdefghijklmn", 3),
		ex("two-way 32B missing", "0123456789abcdef0123456789abcdeX0123456789abcdef", "0123456789abcdef0123456789abcdef", 4),
	],
	test!,
	show: Str.inspect,
}).with_goals(
	StrKit.boundary_goals.concat(StrKit.shape_goals).concat([
		"empty delimiter",
		"not found",
		"one match",
		"several matches",
		"match at end",
		"match at start",
		"overlapping candidates",
		"heap parts",
		"two-way needle",
		"mutant:found when missing",
		"mutant:first for last",
		"mutant:after includes delimiter byte",
		"mutant:skip final offset",
		"mutant:extra copy",
	]),
)

target = Star.suite([
	property,
	Bench.workload({ name: "contains missing", cases: StrKit.sizes, setup: |n| "a".repeat(n), run: |s| contains(s, "ab"), max_growth: Linear }),
	Bench.workload({ name: "split first at end", cases: [4096.U64, 8192, 16384, 32768, 65536, 131072], setup: |n| "a".repeat(n).concat("b"), run: |s| split_first(s, "ab"), max_growth: Linear }),
	Bench.workload({ name: "split last at start", cases: StrKit.sizes, setup: |n| "b".concat("a".repeat(n)), run: |s| split_last(s, "ba"), max_growth: Linear }),
	Bench.workload({ name: "two-way periodic contains", cases: StrKit.sizes, setup: |n| ("a".repeat(n), "a".repeat(n // 2).concat("b")), run: |(s, needle)| contains(s, needle), max_growth: Linear }),
	Bench.workload({ name: "two-way periodic split_first", cases: StrKit.sizes, setup: |n| ("a".repeat(n), "a".repeat(n // 2).concat("b")), run: |(s, needle)| split_first(s, needle), max_growth: Linear }),
	Bench.workload({ name: "two-way periodic split_last", cases: StrKit.sizes, setup: |n| ("a".repeat(n), "b".concat("a".repeat(n // 2))), run: |(s, needle)| split_last(s, needle), max_growth: Linear }),
])
