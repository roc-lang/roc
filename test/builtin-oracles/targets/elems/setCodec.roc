app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star

## `Set.encoder_for` and `Set.parser_for`, the compiler-derived codec, driven
## through roc-star's binary format and JSON from an independent `keys` list.
## Each input is `keys : List(U8)` (no redundant encoded `Set` fields in
## the fuzzed wire input). The sets built from `keys` are round-tripped through
## `Json.to_str` / `Json.parse` (driving `Set.encoder_for` and `Set.parser_for`)
## and verified against `first_seen(keys)` and live hash-table lookups/inserts/
## removals. `Fuzz.encode` must also give equal sets built in the same order
## the same bytes, and the bytes must change when a member changes.
Input : List(U8)

Sets : { words : Set(Str), nested : Set(List(Str)), bytes : Set(U8) }

## Recursive nominal inside structural values (#13429) and unannotated custom
## `to_inspect` via `Str.inspect` (#13732).
RecElem := [Nil, Cons(U8, RecElem)].{
	is_eq : _
	to_hash : _
	encoder_for : _
	parser_for : _
}

ShownElem := { code : U8, flags : List(Bool) }.{
	is_eq : _
	to_hash : _
	to_inspect = |s| "Shown(${s.code.to_str()},${Str.inspect(s.flags.map(|_| 65))})"
}

text : U8 -> Str
text = |k| "k".repeat(24 + k.to_u64())

key_of : Str -> U8
key_of = |s| (s.count_utf8_bytes().minus_saturated(24)).to_u8_wrap()

nested : U8 -> List(Str)
nested = |k| [text(k), "nested ${k.to_str()}"]

first_seen : List(U8) -> List(U8)
first_seen = |keys| keys.fold([], |xs, k| if (xs.contains(k)) xs else xs.append(k))

describe : List(U8) -> Sets
describe = |keys| {
	words: keys.fold(Set.empty(), |set, k| set.insert(text(k))),
	nested: keys.fold(Set.empty(), |set, k| set.insert(nested(k))),
	bytes: keys.fold(Set.empty(), |set, k| set.insert(k)),
}

Verdict : [Correct, WrongMembers, WrongOrder, BrokenTable]

judge : List(U8), List(U8), Bool -> Verdict
judge = |expected, actual, table_ok| {
	if expected.len() != actual.len() or !expected.all(|k| actual.contains(k)) {
		return WrongMembers
	}
	if expected != actual {
		return WrongOrder
	}
	if !table_ok {
		return BrokenTable
	}
	Correct
}

## Lookups for every key, then an insert of an absent key and a removal of
## a present one on the decoded storage.
table_works : Set(item), List(U8), (U8 -> item), (item -> U8) -> Bool
	where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
table_works = |set, expected, make, token| {
	lookups = (0.U64).until(64).iter().map(U64.to_u8_wrap).fold(Bool.True, |ok, k| ok and set.contains(make(k)) == expected.contains(k))
	absent = (0.U64).until(64).iter().map(U64.to_u8_wrap).fold(200, |found, k| if (found == 200 and !expected.contains(k)) k else found)
	grown = set.insert(make(absent))
	inserted = absent == 200 or (grown.contains(make(absent)) and grown.to_list().map(token) == expected.append(absent))
	removed = match expected.first() {
		Ok(k) => {
			smaller = set.remove(make(k))
			!smaller.contains(make(k)) and smaller.len() + 1 == expected.len()
		}
		Err(_) => Bool.True
	}
	lookups and inserted and removed
}

check_set! : Str, Set(item), List(U8), (U8 -> item), (item -> U8) => {}
	where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
check_set! = |label, set, expected, make, token| {
	actual = set.to_list().map(token)
	verdict = judge(expected, actual, table_works(set, expected, make, token))
	if verdict != Correct {
		crash "decoded ${label}: ${Str.inspect(verdict)}, members ${Str.inspect(actual)}, expected ${Str.inspect(expected)}"
	}
	if expected.len() > 1 {
		if judge(expected, actual.rev(), Bool.True) != WrongOrder {
			crash "a reversed decoding went undetected"
		}
		Star.mark!("mutant:reversed decoding")
	}
	if !expected.is_empty() {
		if judge(expected, actual.drop_first(1), Bool.True) != WrongMembers {
			crash "a dropped member went undetected"
		}
		Star.mark!("mutant:dropped member")
		if judge(expected, actual, Bool.False) != BrokenTable {
			crash "a broken bucket table went undetected"
		}
		Star.mark!("mutant:broken table")
	}
	Star.mark!(label)
}

## Encoding is deterministic for equal sets built in the same order and
## distinguishes a set with one more member.
check_bytes! : List(U8) => {}
check_bytes! = |keys| {
	again = describe(keys)
	before = Star.live_alloc_count!()
	encoded = Star.measure!("encode", || Fuzz.encode(again.words))
	if Star.live_alloc_count!() > before + 1 {
		crash "Fuzz.encode of a Set kept more than its output alive"
	}
	if encoded.value != Fuzz.encode(describe(keys).words) {
		crash "equal sets built in the same order encoded differently"
	}
	extra = (0.U64).until(64).iter().map(U64.to_u8_wrap).fold(200, |found, k| if (found == 200 and !keys.contains(k)) k else found)
	if Fuzz.encode(again.words.insert(text(extra))) == encoded.value {
		crash "the encoding ignored an added member"
	}
}

check! : Input => {}
check! = |keys| {
	expected = first_seen(keys)
	built = describe(keys)
	parsed_words : Try(Set(Str), _)
	parsed_words = Json.parse(Json.to_str(built.words))
	words_set = parsed_words ?? crash "Set.parser_for (Str) failed on Json.to_str output"
	parsed_nested : Try(Set(List(Str)), _)
	parsed_nested = Json.parse(Json.to_str(built.nested))
	nested_set = parsed_nested ?? crash "Set.parser_for (List(Str)) failed on Json.to_str output"
	parsed_bytes : Try(Set(U8), _)
	parsed_bytes = Json.parse(Json.to_str(built.bytes))
	bytes_set = parsed_bytes ?? crash "Set.parser_for (U8) failed on Json.to_str output"
	check_set!("words", words_set, expected, text, key_of)
	check_set!("nested", nested_set, expected, nested, |xs| key_of(xs.first() ?? crash "empty member"))
	check_set!("bytes", bytes_set, expected, |k| k, |k| k)
	check_bytes!(keys)
	# Structural values holding recursive nominal (#13429) and custom `to_inspect` (#13732).
	base_n = keys.first() ?? 0
	r0 = if (base_n % 2 == 0) RecElem.Nil else RecElem.Cons(base_n, RecElem.Nil)
	r1 = RecElem.Cons(base_n.plus_wrap(1), r0)
	s_rec : Set({ tag : [Wrap(RecElem)] })
	s_rec = Set.empty().insert({ tag: Wrap(r0) }).insert({ tag: Wrap(r1) })
	s_rec_back : Try(Set({ tag : [Wrap(RecElem)] }), _)
	s_rec_back = Json.parse(Json.to_str(s_rec))
	if s_rec_back != Ok(s_rec) or !s_rec.contains({ tag: Wrap(r0) }) or s_rec.contains({ tag: Wrap(RecElem.Cons(250, r1)) }) {
		crash "Set structural recursive nominal failed: ${Str.inspect(s_rec_back)}"
	}
	code = keys.len().to_u8_wrap()
	s_shown = Set.single(ShownElem.{ code, flags: [Bool.True] })
	shown = Str.inspect(s_shown)
	expected_shown = "Set.from_list([Shown(${code.to_str()},[65.0])])"
	if !inspect_non_empty_ok(shown, expected_shown) or Str.inspect({ set: s_shown }) == "{}" {
		crash "Set custom to_inspect disagreed: ${shown}, expected ${expected_shown}"
	}
	if inspect_non_empty_ok("{}", expected_shown) {
		crash "empty braces accepted for non-empty Set inspect"
	}
	Star.mark!("custom to_inspect")
	Star.mark!("structural recursive nominal eq")
	Star.mark!("mutant:inspect set as empty braces")
	if expected.is_empty() {
		Star.mark!("empty")
	}
	if expected.len() < keys.len() {
		Star.mark!("duplicates")
	}
}

inspect_non_empty_ok : Str, Str -> Bool
inspect_non_empty_ok = |got, expected| got == expected and got != "{}"

cases : List((Str, List(U8)))
cases = [
	("empty", []),
	("single", [0]),
	("duplicates", [9, 4, 9, 9, 1, 4]),
	("highest", [63, 0, 62]),
	("many", List.from_iter((0.U64).until(48).iter().map(|i| (i * 5 % 48).to_u8_wrap()))),
]

property = Fuzz.target_with!({
	name: "elemsSetCodec",
	examples: cases.map(|(name, keys)| Fuzz.example({ name, revision: "1", make: || keys })),
	generator: Fuzz.list(Fuzz.u8_in(0, 63), 48),
	test!: |keys| {
		if keys.len() > 48 or keys.any(|k| k > 63) {
			return Fuzz.reject
		}
		Star.expect_no_leaks!(|| check!(keys))
		Fuzz.keep
	},
	show: Str.inspect,
}).with_goals(["words", "nested", "bytes", "encode", "empty", "duplicates", "custom to_inspect", "structural recursive nominal eq", "mutant:reversed decoding", "mutant:dropped member", "mutant:broken table", "mutant:inspect set as empty braces"])

target = Star.suite([
	property,
	Bench.workload({
		name: "encode a set",
		cases: [256.U64, 512, 1024, 2048, 4096, 8192],
		setup: |n| List.from_iter((0.U64).until(n).iter()).fold(Set.empty(), Set.insert),
		run: Fuzz.encode,
		max_growth: Linear,
	}),
])
