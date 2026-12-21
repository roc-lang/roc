app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import StrKit

## `Str.with_prefix`, `Str.drop_prefix`, `Str.drop_suffix` and
## `Str.drop_prefix_caseless_ascii` against byte-list models. The source is
## `head ++ tail`, and the affix is the head, the tail, a case-flipped head,
## one byte too long, a near miss or unrelated text.
##
## Dropping borrows: the result is inline or a slice of the source, so it
## allocates nothing for any storage shape, survives its source and parent,
## and growing it leaves a live parent intact. `with_prefix` is a
## concatenation onto the prefix and copies at most once.
with_prefix : Str, Str -> Str
with_prefix = |value, prefix| value.with_prefix(prefix)

drop_prefix : Str, Str -> Str
drop_prefix = |value, prefix| value.drop_prefix(prefix)

drop_suffix : Str, Str -> Str
drop_suffix = |value, suffix| value.drop_suffix(suffix)

drop_caseless : Str, Str -> Try(Str, [NotFound])
drop_caseless = |value, prefix| value.drop_prefix_caseless_ascii(prefix)

Input : { head : List(U8), tail : List(U8), alt : List(U8), flips : List(U8), mode : U8, shape : U8, affix_shape : U8 }

affix_of : Input -> List(U8)
affix_of = |input| match input.mode % 7 {
	0 => input.head
	1 => input.tail
	2 => StrKit.flipped(input.head, input.flips)
	3 => input.head.concat(input.tail).append('x')
	4 => StrKit.near_miss(input.head, input.flips.len())
	5 => StrKit.flipped(input.tail, input.flips)
	_ => input.alt
}

## Models. Each keeps or removes a byte range of the source.
starts : List(U8), List(U8) -> Bool
starts = |bytes, affix| StrKit.matches(bytes, affix, 0)

ends : List(U8), List(U8) -> Bool
ends = |bytes, affix| affix.len() <= bytes.len() and StrKit.matches(bytes, affix, bytes.len() - affix.len())

model_drop_prefix : List(U8), List(U8) -> List(U8)
model_drop_prefix = |bytes, affix| if (starts(bytes, affix)) bytes.drop_first(affix.len()) else bytes

model_drop_suffix : List(U8), List(U8) -> List(U8)
model_drop_suffix = |bytes, affix| if (ends(bytes, affix)) bytes.take_first(bytes.len() - affix.len()) else bytes

model_caseless : List(U8), List(U8) -> Try(List(U8), [NotFound])
model_caseless = |bytes, affix|
	if affix.len() <= bytes.len() and StrKit.caseless_bytes(bytes.take_first(affix.len()), affix) {
		Ok(bytes.drop_first(affix.len()))
	} else {
		Err(NotFound)
	}

## The result of one borrowing operation, checked while the source's alias
## or parent is alive. Only the result leaves this function, so the caller
## reads it after the source and its parent are gone.
borrow! : Str, (Str, Str -> Str), List(U8), List(U8), StrKit.Kind, List(U8) => Str
borrow! = |label, op, bytes, affix, kind, expected| {
	{ value, held } = StrKit.shape(bytes, kind)
	needle = StrKit.fresh(affix)
	{ value: result, stats } = Star.measure!(label, || op(value, needle))
	actual = StrKit.bytes_of(result)
	outcome = StrKit.judge(expected, actual, held, StrKit.bytes_of(held.holder))
	if outcome != Correct {
		crash "${label}(${Str.inspect(bytes)}, ${Str.inspect(affix)}) of ${StrKit.kind_name(kind)}: ${Str.inspect(outcome)}, got ${Str.inspect(actual)}, expected ${Str.inspect(expected)}"
	}
	# Growing a borrowed result copies it or reuses storage no one else sees.
	grown = result.concat("!")
	if StrKit.bytes_of(grown) != expected.append('!') or !StrKit.holder_intact(held) {
		crash "${label}: growing the result changed it or the source's parent"
	}
	StrKit.check_budget(label, StrKit.none, stats)
	Star.mark!(StrKit.kind_name(kind))
	result
}

check_caseless! : List(U8), List(U8), StrKit.Kind => Try(List(U8), [NotFound])
check_caseless! = |bytes, affix, kind| {
	expected = model_caseless(bytes, affix)
	kept = {
		{ value, held } = StrKit.shape(bytes, kind)
		needle = StrKit.fresh(affix)
		{ value: result, stats } = Star.measure!("drop_prefix_caseless_ascii", || drop_caseless(value, needle))
		got = result.map_ok(StrKit.bytes_of)
		if got != expected or !StrKit.holder_intact(held) {
			crash "drop_prefix_caseless_ascii(${Str.inspect(bytes)}, ${Str.inspect(affix)}) of ${StrKit.kind_name(kind)} gave ${Str.inspect(got)}, expected ${Str.inspect(expected)}"
		}
		StrKit.check_budget("drop_prefix_caseless_ascii", StrKit.none, stats)
		result
	}
	if kept.map_ok(StrKit.bytes_of) != expected {
		crash "drop_prefix_caseless_ascii result did not survive its source"
	}
	expected
}

check_with_prefix! : List(U8), List(U8), StrKit.Kind, StrKit.Kind => List(U8)
check_with_prefix! = |bytes, affix, kind, affix_kind| {
	expected = affix.concat(bytes)
	n = expected.len()
	{ value, held } = StrKit.shape(bytes, kind)
	{ value: prefix, held: prefix_held } = StrKit.shape(affix, affix_kind)
	{ value: result, stats } = Star.measure!("with_prefix", || with_prefix(value, prefix))
	actual = StrKit.bytes_of(result)
	outcome = StrKit.judge(expected, actual, held, StrKit.bytes_of(held.holder))
	if outcome != Correct or !StrKit.holder_intact(prefix_held) {
		crash "with_prefix(${Str.inspect(bytes)}, ${Str.inspect(affix)}): ${Str.inspect(outcome)}, got ${Str.inspect(actual)}"
	}
	# Concatenation onto the prefix: in place when it has room, otherwise one
	# new buffer of at most twice the result (64 bytes for the first step).
	limit = if (n < 24) StrKit.none else { calls: 1, bytes: if (n < 32) 72 else 2 * n + 8, live: 1 }
	StrKit.check_budget("with_prefix", limit, stats)
	if bytes.is_empty() and !affix.is_empty() {
		Star.mark!("prefix onto empty")
	}
	if !affix.is_empty() and !bytes.is_empty() and expected != bytes.concat(affix) {
		if StrKit.judge(expected, bytes.concat(affix), StrKit.unheld, []) == Correct {
			crash "appending instead of prepending went undetected"
		}
		Star.mark!("mutant:append instead")
	}
	if n >= 24 {
		StrKit.resource_controls!(limit, n)
	}
	actual
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.head.len() + input.tail.len() > 1024 or input.alt.len() > 1024 or !StrKit.valid(input.head) or !StrKit.valid(input.tail) or !StrKit.valid(input.alt) {
		return Fuzz.reject
	}
	bytes = input.head.concat(input.tail)
	affix = affix_of(input)
	n = bytes.len()
	StrKit.boundary!(n)
	kind = StrKit.kind_of(input.shape)
	affix_kind = StrKit.kind_of(input.affix_shape)

	after_prefix = model_drop_prefix(bytes, affix)
	after_suffix = model_drop_suffix(bytes, affix)
	dropped = borrow!("drop_prefix", drop_prefix, bytes, affix, kind, after_prefix)
	trimmed = borrow!("drop_suffix", drop_suffix, bytes, affix, kind, after_suffix)
	if StrKit.bytes_of(dropped) != after_prefix or StrKit.bytes_of(trimmed) != after_suffix {
		crash "a dropped result did not survive its source and parent"
	}
	caseless = check_caseless!(bytes, affix, kind)
	prefixed = check_with_prefix!(bytes, affix, kind, affix_kind)

	# Round trips through the inverse operation.
	if model_drop_prefix(prefixed, affix) != bytes {
		crash "dropping the prefix that was added did not restore the source"
	}

	matched = starts(bytes, affix)
	if matched {
		Star.mark!(if (affix.is_empty()) "empty affix" else if (affix == bytes) "whole source prefix" else "prefix found")
		if after_prefix.len() >= 24 and kind != Fresh and kind != Shared {
			Star.mark!("heap remainder")
		}
	} else {
		Star.mark!("prefix missing")
		if affix.len() <= n and !affix.is_empty() {
			# Removing the prefix's length without a match.
			wrong = bytes.drop_first(affix.len())
			if StrKit.judge(after_prefix, wrong, StrKit.unheld, []) == Correct {
				crash "dropping an unmatched prefix went undetected"
			}
			Star.mark!("mutant:drop without match")
		}
	}
	if ends(bytes, affix) and !affix.is_empty() {
		Star.mark!("suffix found")
		if !matched or affix.len() * 2 != n {
			wrong = bytes.drop_first(affix.len())
			if wrong != after_suffix {
				if StrKit.judge(after_suffix, wrong, StrKit.unheld, []) == Correct {
					crash "dropping the suffix from the front went undetected"
				}
				Star.mark!("mutant:wrong end")
			}
		}
	}
	match caseless {
		Ok(_) if !matched => {
			Star.mark!("caseless only")
			if decide_caseless(caseless, model_drop_prefix(bytes, affix), False) == Same {
				crash "a case-sensitive caseless drop went undetected"
			}
			Star.mark!("mutant:case-sensitive drop")
		}
		Ok(_) => Star.mark!("caseless exact")
		Err(NotFound) => {
			if affix.len() <= n and folded_equal(bytes.take_first(affix.len()), affix) {
				if decide_caseless(caseless, bytes.drop_first(affix.len()), True) == Same {
					crash "folding non-letters went undetected"
				}
				Star.mark!("mutant:fold every byte")
			}
		}
	}
	StrKit.resource_controls!(StrKit.none, n)
	Fuzz.keep
}

folded_equal : List(U8), List(U8) -> Bool
folded_equal = |a, b| a.len() == b.len() and a.map(|x| x.bitwise_or(0x20)) == b.map(|x| x.bitwise_or(0x20))

## Compare a defective drop's answer (`found` with `rest`) with the oracle's.
decide_caseless : Try(List(U8), [NotFound]), List(U8), Bool -> [Same, Different]
decide_caseless = |expected, rest, found| {
	got = if (found) Ok(rest) else Err(NotFound)
	if (got == expected) Same else Different
}

ex : Str, Str, Str, U8, U8 -> Fuzz.Example(Input)
ex = |name, head, tail, mode, shape| Fuzz.example({ name, revision: "1", make: || { head: head.to_utf8(), tail: tail.to_utf8(), alt: "zz".to_utf8(), flips: [1], mode, shape, affix_shape: shape + 1 } })

property = Fuzz.target_with!({
	name: "strAffix",
	generator: { head: StrKit.text(12), tail: StrKit.text(24), alt: StrKit.text(6), flips: Fuzz.bytes, mode: Fuzz.u8, shape: Fuzz.u8, affix_shape: Fuzz.u8 }.Fuzz,
	examples: [
		ex("both empty", "", "", 0, 0),
		ex("empty source", "", "", 6, 3),
		ex("empty affix", "", "source", 0, 0),
		ex("whole source", "whole", "", 0, 2),
		ex("prefix one too long", "pre", "fix", 3, 0),
		ex("suffix", "head-", "tail", 1, 0),
		ex("caseless header", "Cache-Control", ": max-age=0", 2, 0),
		ex("caseless accent", "CAFé", "!", 4, 0),
		ex("caseless near miss", "X-Api-Key", "=1", 4, 3),
		ex("inline limit remainder", "p", "abcdefghijklmnopqrstuvw", 0, 0),
		ex("heap remainder slice", "prefix:", "a remainder that is long enough for the heap", 0, 2),
		ex("heap remainder shared", "prefix:", "a remainder that is long enough for the heap", 0, 3),
		ex("heap remainder shared slice", "prefix:", "a remainder that is long enough for the heap", 0, 4),
		ex("spare heap suffix", "spare heap storage with a ", "suffix", 1, 1),
		ex("shared suffix", "a shared heap string with a long ", "suffix!", 1, 3),
		ex("palindrome halves", "abab", "abab", 1, 0),
		ex("multibyte cut", "世界", "🦆", 5, 2),
		ex("unrelated", "abc", "def", 6, 1),
		ex("NUL prefix", "\u(0)", "rest", 0, 4),
	],
	test!,
	show: Str.inspect,
}).with_goals(
	StrKit.boundary_goals.concat(StrKit.shape_goals).concat([
		"empty affix",
		"prefix onto empty",
		"whole source prefix",
		"prefix found",
		"prefix missing",
		"suffix found",
		"heap remainder",
		"caseless only",
		"caseless exact",
		"mutant:drop without match",
		"mutant:wrong end",
		"mutant:case-sensitive drop",
		"mutant:fold every byte",
		"mutant:append instead",
		"mutant:extra copy",
		"mutant:extra call",
	]),
)

target = Star.suite([
	property,
	Bench.workload({ name: "drop matching prefix", cases: StrKit.sizes, setup: |n| (StrKit.sample(n), StrKit.sample(n // 2)), run: |(s, p)| drop_prefix(s, p), max_growth: Linear }),
	Bench.workload({ name: "drop caseless prefix", cases: StrKit.sizes, setup: |n| (StrKit.sample(n), StrKit.sample(n // 2).with_ascii_uppercased()), run: |(s, p)| drop_caseless(s, p), max_growth: Linear }),
	Bench.workload({ name: "with prefix", cases: StrKit.sizes, setup: |n| (StrKit.sample(n), StrKit.sample(n)), run: |(s, p)| with_prefix(s, p), max_growth: Linear }),
])
