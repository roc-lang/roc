app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star

## `Set.encoder_for` and `Set.parser_for`, the compiler-derived codec, through
## roc-star's binary format. Every declared example is encoded with
## `encoder_for` when the target starts and decoded with `parser_for` before
## the property runs, so the property sees a decoded value. Each input
## carries the sets together with `keys`, an independent description of
## their contents: the decoded sets must hold exactly the first occurrence
## of each key, in order, and must still work as hash tables: lookups,
## inserts and removals on the decoded storage agree with the model.
## `Fuzz.encode` must also give equal sets built in the same order the same
## bytes, and the bytes must change when a member changes.
Input : { keys : List(U8), words : Set(Str), nested : Set(List(Str)), bytes : Set(U8) }

text : U8 -> Str
text = |k| "k".repeat(24 + k.to_u64())

key_of : Str -> U8
key_of = |s| (s.count_utf8_bytes() - 24).to_u8_wrap()

nested : U8 -> List(Str)
nested = |k| [text(k), "nested ${k.to_str()}"]

first_seen : List(U8) -> List(U8)
first_seen = |keys| keys.fold([], |xs, k| if (xs.contains(k)) xs else xs.append(k))

describe : List(U8) -> Input
describe = |keys| {
	keys,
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
check! = |input| {
	expected = first_seen(input.keys)
	check_set!("words", input.words, expected, text, key_of)
	check_set!("nested", input.nested, expected, nested, |xs| key_of(xs.first() ?? crash "empty member"))
	check_set!("bytes", input.bytes, expected, |k| k, |k| k)
	check_bytes!(input.keys)
	if expected.is_empty() {
		Star.mark!("empty")
	}
	if expected.len() < input.keys.len() {
		Star.mark!("duplicates")
	}
}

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
	examples: cases.map(|(name, keys)| Fuzz.example({ name, revision: "1", make: || describe(keys) })),
	generator: Fuzz.map(Fuzz.list(Fuzz.u8_in(0, 63), 48), describe),
	test!: |input| {
		if input.keys.len() > 48 or input.keys.any(|k| k > 63) {
			return Fuzz.reject
		}
		Star.expect_no_leaks!(|| check!(input))
		Fuzz.keep
	},
	show: Str.inspect,
}).with_goals(["words", "nested", "bytes", "encode", "empty", "duplicates", "mutant:reversed decoding", "mutant:dropped member", "mutant:broken table"])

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
