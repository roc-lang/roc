app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import StrKit

## `Str.is_eq`, `Str.to_hash` and `Str.inspect` across storage shapes.
##
## Equality is byte equality, whatever the storage: an inline string, short
## heap storage and a slice with the same bytes are equal. It allocates
## nothing. `Hasher` is opaque, so `to_hash` is observed through `Dict`
## and `Set`: a key built from a string in one shape must find the entry
## stored under an equal string in another shape, both for `Str` keys and
## for a key type whose own `to_hash` calls `Str.to_hash` and whose `is_eq`
## compares bytes independently. `inspect` quotes a string and puts a
## backslash before each `"` and `\`, and composite values render their
## strings that way inside list, record (fields sorted by name), tuple and
## tag syntax.
eq : Str, Str -> Bool
eq = |left, right| Str.is_eq(left, right)

hash : Str, Hasher -> Hasher
hash = |text, hasher| Str.to_hash(text, hasher)

inspect : Str -> Str
inspect = |value| Str.inspect(value)

## A key whose equality is an independent byte comparison and whose hash is
## exactly `Str.to_hash` of its text.
Key := { text : Str }.{
	is_eq : Key, Key -> Bool
	is_eq = |a, b| StrKit.bytes_of(a.text) == StrKit.bytes_of(b.text)

	to_hash = |key, hasher| hash(key.text, hasher)
}

## Unannotated custom `to_inspect` overrides using `Str.inspect` and literal
## conversion inside `List.map` (#13732), plus recursive nominal `is_eq`/`to_hash`
## held inside structural values (#13429).
InspectGrid := { rows : List(List(Bool)) }.{
	to_inspect = |grid| {
		lines = grid.rows.map(|line| Str.from_utf8(line.map(|pos| if (pos) '#' else '.')) ?? crash "unwrap")
		Str.join_with(lines, "\n")
	}
}

InspectCodes := { label : Str, items : List(Bool) }.{
	to_inspect = |codes| "${codes.label}:${Str.inspect(codes.items.map(|_| 65))}"
}

RecSym := [Leaf, Node(RecSym)].{
	is_eq : _
	to_hash : _
}

rec_tagged : U64 -> [TagR(RecSym)]
rec_tagged = |n| if (n % 2 == 0) TagR(RecSym.Leaf) else TagR(RecSym.Node(RecSym.Leaf))

RecKey :: { n : U64 }.{
	is_eq : RecKey, RecKey -> Bool
	is_eq = |a, b| a.n == b.n

	to_hash : RecKey, Hasher -> Hasher
	to_hash = |value, hasher| rec_tagged(value.n).to_hash(hasher)
}

Input : { text : List(U8), alt : List(U8), mode : U8, at : U8, shape : U8, other_shape : U8 }

other_bytes : Input -> List(U8)
other_bytes = |input| match input.mode % 5 {
	0 => input.text
	1 => StrKit.near_miss(input.text, input.at.to_u64())
	2 => StrKit.truncated(input.text)
	3 => input.alt
	_ => input.text.concat(input.alt)
}

## The rendering of a string.
quoted : List(U8) -> List(U8)
quoted = |bytes| {
	var $out = ['"']
	for byte in bytes {
		if byte == '"' or byte == '\\' {
			$out = $out.append('\\')
		}
		$out = $out.append(byte)
	}
	$out.append('"')
}

decimal : U64 -> List(U8)
decimal = |n| if (n < 10) [n.to_u8_wrap() + '0'] else decimal(n // 10).append((n % 10).to_u8_wrap() + '0')

decide : Bool, Bool -> [Right, Wrong]
decide = |expected, got| if (expected == got) Right else Wrong

check_eq! : List(U8), List(U8), StrKit.Kind, StrKit.Kind => Bool
check_eq! = |left, right, left_kind, right_kind| {
	expected = left == right
	{ value: a, held: a_held } = StrKit.shape(left, left_kind)
	{ value: b, held: b_held } = StrKit.shape(right, right_kind)
	forward = Star.measure!("is_eq", || eq(a, b))
	backward = Star.measure!("is_eq swapped", || eq(b, a))
	operators = Star.measure!("operators", || (a == b, a != b, a == a))
	if decide(expected, forward.value) != Right or decide(expected, backward.value) != Right or operators.value != (expected, !expected, True) {
		crash "is_eq(${Str.inspect(left)}, ${Str.inspect(right)}) of ${StrKit.kind_name(left_kind)} and ${StrKit.kind_name(right_kind)} gave ${Str.inspect((forward.value, backward.value, operators.value))}"
	}
	StrKit.check_budget("is_eq", StrKit.none, forward.stats)
	StrKit.check_budget("is_eq swapped", StrKit.none, backward.stats)
	StrKit.check_budget("operators", StrKit.none, operators.stats)
	if !StrKit.holder_intact(a_held) or !StrKit.holder_intact(b_held) {
		crash "comparison changed an operand's alias"
	}
	expected
}

## Hash-based lookups across shapes.
check_hash! : List(U8), List(U8), StrKit.Kind, StrKit.Kind => {}
check_hash! = |left, right, left_kind, right_kind| {
	expected = left == right
	{ value: a, held: _ } = StrKit.shape(left, left_kind)
	{ value: b, held: _ } = StrKit.shape(right, right_kind)
	keyed = Dict.empty().insert(Key.{ text: a }, 1.U64)
	plain = Dict.empty().insert(a, 1.U64)
	set = Set.empty().insert(a)
	probe = Key.{ text: b }
	# The key type's own equality copies bytes, so only the plain lookup,
	# which hashes and compares with the builtins alone, is measured.
	found = Star.measure!("lookup", || plain.get(b))
	if (found.value == Ok(1)) != expected or (keyed.get(probe) == Ok(1)) != expected or set.contains(b) != expected {
		crash "hash lookup of ${Str.inspect(right)} (${StrKit.kind_name(right_kind)}) in a table holding ${Str.inspect(left)} (${StrKit.kind_name(left_kind)}) disagrees with equality ${Str.inspect(expected)}"
	}
	StrKit.check_budget("lookup", StrKit.none, found.stats)
	both = keyed.insert(Key.{ text: b }, 2)
	if both.len() != (if (expected) 1 else 2) or both.get(Key.{ text: StrKit.fresh(right) }) != Ok(2) or both.get(Key.{ text: StrKit.fresh(left) }) != Ok(if (expected) 2 else 1) {
		crash "inserting ${Str.inspect(right)} after ${Str.inspect(left)} kept the wrong entries"
	}
}

check_inspect! : List(U8), List(U8), StrKit.Kind => {}
check_inspect! = |left, right, kind| {
	{ value, held } = StrKit.shape(left, kind)
	expected = quoted(left)
	{ value: shown, stats } = Star.measure!("inspect", || inspect(value))
	actual = StrKit.bytes_of(shown)
	if decide(True, actual == expected) != Right or !StrKit.holder_intact(held) {
		crash "inspect of ${Str.inspect(left)} gave ${Str.inspect(actual)}, expected ${Str.inspect(expected)}"
	}
	StrKit.check_budget("inspect", StrKit.copy(expected.len()), stats)
	if left.any(|b| b == '"' or b == '\\') {
		Star.mark!("escaped character")
		unescaped = ['"'].concat(left).append('"')
		if decide(True, unescaped == expected) != Wrong {
			crash "missing escapes went undetected"
		}
		Star.mark!("mutant:no escapes")
	}

	# Strings inside composite values.
	a = StrKit.fresh(left)
	b = StrKit.fresh(right)
	n = right.len()
	composites = [
		(Str.inspect([a, b]), ['['].concat(quoted(left)).concat(", ".to_utf8()).concat(quoted(right)).append(']')),
		(Str.inspect({ name: a, count: n }), "{ count: ".to_utf8().concat(decimal(n)).concat(", name: ".to_utf8()).concat(quoted(left)).concat(" }".to_utf8())),
		(Str.inspect((b, n, Bool.True)), ['('].concat(quoted(right)).concat(", ".to_utf8()).concat(decimal(n)).concat(", True)".to_utf8())),
		(Str.inspect(Ok(a)), "Ok(".to_utf8().concat(quoted(left)).append(')')),
		(Str.inspect([[a], []]), "[[".to_utf8().concat(quoted(left)).concat("], []]".to_utf8())),
	]
	for (text, model) in composites {
		if StrKit.bytes_of(text) != model {
			crash "inspect rendered ${Str.inspect(StrKit.bytes_of(text))}, expected ${Str.inspect(model)}"
		}
	}
	unsorted = "{ name: ".to_utf8().concat(quoted(left)).concat(", count: ".to_utf8()).concat(decimal(n)).concat(" }".to_utf8())
	if StrKit.bytes_of(Str.inspect({ name: a, count: n })) == unsorted {
		crash "unsorted record fields went undetected"
	}
	Star.mark!("mutant:unsorted fields")

	# Non-empty structural values and nominals never inspect as `"{}"` (RM+D #4),
	# and custom `to_inspect` via `Str.inspect` overrides composite rendering (#13732).
	flag = n % 2 == 0
	grid = InspectGrid.({ rows: [[flag, !flag], [!flag, flag]] })
	codes = InspectCodes.({ label: a, items: [flag] })
	expected_grid = if (flag) "#.\n.#" else ".#\n#."
	expected_codes = "${a}:[65.0]"
	if Str.inspect(grid) != expected_grid or Str.inspect(codes) != expected_codes {
		crash "custom to_inspect disagreed: grid=${Str.inspect(grid)}, codes=${Str.inspect(codes)}"
	}
	wrapped_inspect = Str.inspect({ c: codes, g: grid, z: {} })
	expected_wrapped = "{ c: ${expected_codes}, g: ${expected_grid}, z: {} }"
	if !record_inspect_ok(wrapped_inspect, expected_wrapped) {
		crash "composite custom to_inspect disagreed: ${wrapped_inspect}"
	}
	# Structural values holding recursive nominal `is_eq` and `to_hash` (#13429).
	rec_a = { id: if (flag) RecSym.Leaf else RecSym.Node(RecSym.Leaf) }
	rec_b = { id: if (!flag) RecSym.Leaf else RecSym.Node(RecSym.Leaf) }
	if rec_a == rec_b or rec_a != rec_a or rec_tagged(n) == rec_tagged(n + 1) or rec_tagged(n) != rec_tagged(n + 2) {
		crash "structural recursive nominal is_eq failed"
	}
	rec_set = Set.empty().insert(RecKey.{ n }).insert(RecKey.{ n: n + 1 }).insert(RecKey.{ n })
	if rec_set.len() != 2 or !rec_set.contains(RecKey.{ n }) {
		crash "structural recursive nominal to_hash failed"
	}
	for non_empty_shown in [wrapped_inspect, Str.inspect({ z: {} }), Str.inspect((a, {})), Str.inspect(rec_a)] {
		if non_empty_shown == "{}" {
			crash "non-empty structural value inspected as {}"
		}
	}
	if record_inspect_ok("{}", expected_wrapped) {
		crash "empty braces accepted for non-empty record"
	}
	Star.mark!("custom to_inspect")
	Star.mark!("mutant:non-empty inspect as empty braces")
	Star.mark!("structural recursive nominal eq")
}

record_inspect_ok : Str, Str -> Bool
record_inspect_ok = |got, expected| got == expected and got != "{}"

test! : Input => Fuzz.Outcome
test! = |input| {
	left = input.text
	if left.len() > 512 or input.alt.len() > 512 or !StrKit.valid(left) or !StrKit.valid(input.alt) {
		return Fuzz.reject
	}
	right = other_bytes(input)
	n = left.len()
	StrKit.boundary!(n)
	kind = StrKit.kind_of(input.shape)
	other_kind = StrKit.kind_of(input.other_shape)
	Star.mark!(StrKit.kind_name(kind))
	equal = check_eq!(left, right, kind, other_kind)
	check_hash!(left, right, kind, other_kind)
	check_inspect!(left, right, kind)

	if equal {
		Star.mark!(if (kind == other_kind) "equal, same shape" else "equal, different shapes")
		if n > 0 and n < 24 and StrKit.on_heap(kind, n) != StrKit.on_heap(other_kind, n) {
			Star.mark!("equal, inline and heap")
		}
	} else if left.len() == right.len() {
		Star.mark!("unequal, same length")
		# Comparing lengths only, or all but the last byte.
		if decide(equal, True) != Wrong {
			crash "comparing lengths only went undetected"
		}
		Star.mark!("mutant:length only")
		if left.drop_last(1) == right.drop_last(1) {
			Star.mark!("differs in last byte")
		}
	} else {
		Star.mark!("unequal lengths")
		if left.starts_with(right) or right.starts_with(left) {
			if decide(equal, True) != Wrong {
				crash "comparing a common prefix went undetected"
			}
			Star.mark!("mutant:prefix only")
		}
	}
	StrKit.resource_controls!(StrKit.none, n)
	Fuzz.keep
}

ex : Str, Str, Str, U8, U8, U8 -> Fuzz.Example(Input)
ex = |name, text, alt, mode, shape, other_shape| Fuzz.example({ name, revision: "1", make: || { text: text.to_utf8(), alt: alt.to_utf8(), mode, at: 255, shape, other_shape } })

property = Fuzz.target_with!({
	name: "strEqHash",
	generator: { text: StrKit.text(32), alt: StrKit.text(8), mode: Fuzz.u8, at: Fuzz.u8, shape: Fuzz.u8, other_shape: Fuzz.u8 }.Fuzz,
	examples: [
		ex("both empty", "", "", 0, 0, 1),
		ex("empty and nonempty", "", "x", 4, 0, 0),
		ex("inline and short heap", "short", "", 0, 0, 1),
		ex("inline and slice", "short", "", 0, 3, 2),
		ex("heap and slice", "a heap string with enough bytes", "", 0, 0, 2),
		ex("two slices", "a heap string with enough bytes", "", 0, 2, 2),
		ex("spare and shared slice", "a heap string with enough bytes", "", 0, 1, 4),
		ex("last byte differs", "a heap string with enough bytez", "", 1, 0, 2),
		ex("prefix", "prefix and more", "", 2, 1, 0),
		ex("inline limit", "abcdefghijklmnopqrstuvw", "", 0, 0, 1),
		ex("heap boundary", "abcdefghijklmnopqrstuvwx", "", 1, 3, 0),
		ex("escapes", "say \"hi\" \\ bye", "", 0, 0, 3),
		ex("multibyte near miss", "CAFé", "", 1, 2, 0),
		ex("embedded NUL", "a\u(0)b", "a\u(0)c", 3, 0, 0),
		ex("same length unrelated", "abc", "xyz", 3, 4, 1),
		ex("case differs", "Roc Lang", "roc lang", 3, 0, 1),
		ex("surrounding space", " padded\n", "padded", 3, 1, 0),
	],
	test!,
	show: Str.inspect,
}).with_goals(
	StrKit.boundary_goals.concat(StrKit.shape_goals).concat([
		"equal, same shape",
		"equal, different shapes",
		"equal, inline and heap",
		"unequal, same length",
		"differs in last byte",
		"unequal lengths",
		"escaped character",
		"mutant:no escapes",
		"mutant:unsorted fields",
		"mutant:length only",
		"mutant:prefix only",
		"mutant:extra copy",
		"custom to_inspect",
		"structural recursive nominal eq",
		"mutant:non-empty inspect as empty braces",
	]),
)

colliding : U64 -> (Dict(Key, U64), List(Key))
colliding = |n| {
	var $keys = []
	var $i = 0
	while $i < n {
		$keys = $keys.append(Key.{ text: "a shared prefix longer than any short hash window ${$i.to_str()}" })
		$i = $i + 1
	}
	keys = $keys
	(keys.fold(Dict.empty(), |d, k| d.insert(k, 1)), keys)
}

target = Star.suite([
	property,
	Bench.workload({ name: "equal heap strings", cases: StrKit.sizes, setup: |n| (StrKit.sample(n), StrKit.sample(n).concat("")), run: |(a, b)| eq(a, b), max_growth: Linear }),
	Bench.workload({ name: "inspect", cases: StrKit.sizes, setup: |n| "\"\\".repeat(n // 2), run: inspect, max_growth: Linear }),
	Bench.workload({ name: "dict lookup", cases: StrKit.sizes, setup: |n| (Dict.empty().insert(StrKit.sample(n), 1.U64), StrKit.sample(n)), run: |(d, k)| d.get(k), max_growth: Linear }),
	# Keys that share a long prefix and differ only at the end, hashed by
	# `hash`: one that looked at a prefix would make every lookup scan every
	# key.
	Bench.workload({ name: "colliding prefixes", cases: [16, 32, 64, 128, 256, 512, 1024], setup: |n| colliding(n), run: |(d, keys)| keys.fold(0, |sum, k| sum + (d.get(k) ?? 0)), max_growth: Linear }),
])
