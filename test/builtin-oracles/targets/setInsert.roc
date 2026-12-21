app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import pf.Bench
import OraclePolicy

## A byte set has at most 256 distinct keys. Preserve first insertion order
## and check membership of absent keys as well as present ones. Every input
## runs with U8 members and with heap members built from each byte: Str,
## List(Str) and Dict(Str, List(Str)), shared with a prebuilt table.
generator : Fuzz.Generator(List(U8))
generator = Fuzz.map2(
	Fuzz.list(Fuzz.u8, 512),
	Fuzz.u8_in(0, 3),
	|values, mode| {
		match mode {
			0 => values.map(|v| v % 4)
			1 => values.map(|v| v % 32)
			_ => values
		}
	},
)

first_seen : List(U8) -> List(U8)
first_seen = |data| data.fold([], |xs, key| if (xs.contains(key)) xs else xs.append(key))

Failure : [Correct, WrongMembers, WrongOrder, WrongLength, WrongPresence, ExcessAllocs, ExcessBytes]

## `width` is the byte size of one member. U8 members keep the original
## budget of 128 bytes per key; wider members add four bytes per key per
## extra byte, room for geometric growth of the entry array.
judge : List(U8), List(U8), U64, Bool, Bool, U64, U64, U64, U64 -> Failure
judge = |expected, got, len, empty, membership_ok, n, allocations, bytes, width| {
	# The two backing arrays grow geometrically and stop at 256 keys.
	# Allow sixteen allocation or growth events per array.
	if allocations > 32 {
		return ExcessAllocs
	}
	if bytes > 1024 + (128 + 4 * (width - 1)) * U64.min(n, 256) {
		return ExcessBytes
	}
	if len != expected.len() or got.len() != len or empty != expected.is_empty() {
		return WrongLength
	}
	if !membership_ok {
		return WrongPresence
	}
	if got != expected {
		return if (got.all(|key| expected.contains(key)) and expected.all(|key| got.contains(key))) WrongOrder else WrongMembers
	}
	Correct
}

Shape(item) : { make : U8 -> item, token : item -> U8, width : U64 }

observe! : Set(item), Shape(item), List(U8), U64, Star.Stats => {}
	where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
observe! = |set, shape, expected, n, stats| {
	var $membership_ok = Bool.True
	for i in (0.U64).until(256) {
		key = i.to_u8_wrap()
		member = (shape.make)(key)
		if set.contains(member) != expected.contains(key) or set.subscript(member) != expected.contains(key) {
			$membership_ok = Bool.False
		}
	}
	got = set.to_list().map(shape.token)
	len = set.len()
	empty = set.is_empty()
	width = shape.width
	reason = judge(expected, got, len, empty, $membership_ok, n, OraclePolicy.measured_allocations(stats.allocs + stats.reallocs), OraclePolicy.measured_allocations(stats.requested_bytes), width)
	if reason != Correct {
		crash "byte set ${Str.inspect(reason)}: expected ${Str.inspect(expected)}, got ${Str.inspect(got)}, stats ${Str.inspect(stats)}"
	}
	if judge(expected, got, len, empty, Bool.False, n, 0, 0, width) != WrongPresence {
		crash "corrupted membership went undetected"
	}
	Star.mark!("mutant:incorrect membership")
	if len > 1 {
		if judge(expected, got.rev(), len, empty, Bool.True, n, 0, 0, width) != WrongOrder {
			crash "reversed insertion order went undetected"
		}
		Star.mark!("mutant:reverse order")
	}
	if len > 0 and len < n {
		if judge(expected, got, n, empty, Bool.True, n, 0, 0, width) != WrongLength {
			crash "counting duplicate keys went undetected"
		}
		Star.mark!("mutant:duplicate count")
	}
	if len == 256 {
		if judge(expected, got, len, empty, Bool.True, n, n, 0, width) != ExcessAllocs {
			crash "allocating on every insert went undetected"
		}
		Star.mark!("mutant:allocate every insert")
		if judge(expected, got, len, empty, Bool.True, n, 0, 16 * n * n, width) != ExcessBytes {
			crash "copying both backing arrays on each insert went undetected"
		}
		Star.mark!("mutant:copy every insert")
	}
}

build : List(item) -> Set(item)
	where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
build = |data| data.fold(Set.empty(), Set.insert)

## Live allocations right after a statement whose result is still alive.
Live : [Settled, Leaked, OverReleased]

settle : U64, U64 -> Live
settle = |expected, actual| if (actual > expected) Leaked else if (actual < expected) OverReleased else Settled

expect_live! : Str, U64 => {}
expect_live! = |statement, expected| {
	actual = Star.live_alloc_count!()
	verdict = settle(expected, actual)
	if verdict != Settled {
		crash "${statement}: ${Str.inspect(verdict)}, ${actual.to_str()} live allocations, expected ${expected.to_str()}"
	}
}

## Run one statement's scenario, then require every allocation it made,
## including its result, to be released.
balanced! : Str, (() => {}) => {}
balanced! = |statement, scenario!| {
	base = Star.live_alloc_count!()
	scenario!()
	# The label is a literal: building a message here would itself be a
	# live allocation at the read.
	left = Star.live_alloc_count!()
	if left != base {
		crash "${statement} after dropping its result: ${left.to_str()} live allocations, expected ${base.to_str()}"
	}
}

## Insert into an empty set. While the result is alive it owns at most its
## two backing arrays: the members are shared with the table and the
## consumed member list is released.
insert_statement! : List(U8), Shape(item), List(U8) => {}
	where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
insert_statement! = |data, shape, expected| {
	base = Star.live_alloc_count!()
	members = data.map(shape.make)
	built = Star.measure!("insert", || build(members))
	held = Star.live_alloc_count!()
	if held > base + 2 or (data.is_empty() and held != base) {
		crash "insert: the new set holds ${(held - base).to_str()} allocations"
	}
	observe!(built.value, shape, expected, data.len(), built.stats)
}

## Pre-sized insertion into a uniquely owned set allocates nothing; only
## the consumed member list is released.
reserved_statement! : List(U8), Shape(item), List(U8) => {}
	where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
reserved_statement! = |data, shape, expected| {
	start = Set.with_capacity(expected.len())
	members = data.map(shape.make)
	before = Star.live_alloc_count!()
	filled = Star.measure!("reserved insert", || members.fold(start, Set.insert))
	expect_live!("reserved insert", if (data.is_empty()) before else before - 1)
	if OraclePolicy.lss_violated(filled.stats.allocs + filled.stats.reallocs != 0) {
		crash "insertion into a reserved unique set allocated"
	}
	observe!(filled.value, shape, expected, data.len(), filled.stats)
}

## Removing every key from a unique set mutates it in place: no allocation
## and no change to the live count, since the table keeps the members alive.
unique_remove_statement! : List(U8), Shape(item), List(U8) => {}
	where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
unique_remove_statement! = |data, shape, expected| {
	set = build(data.map(shape.make))
	if set.len() != expected.len() {
		crash "unique remove: the set to empty has the wrong length"
	}
	keys = data.map(shape.make)
	before = Star.live_alloc_count!()
	removed = Star.measure!("unique remove", || keys.fold(set, Set.remove))
	expect_live!("unique remove", if (data.is_empty()) before else before - 1)
	if OraclePolicy.lss_violated(removed.stats.allocs + removed.stats.reallocs != 0) {
		crash "removal from a unique set allocated"
	}
	observe!(removed.value, shape, [], data.len(), removed.stats)
}

## Removing from a set whose earlier version stays alive copies its
## storage at most once, and the retained alias still enumerates every
## original member.
shared_remove_statement! : List(U8), Shape(item), List(U8) => {}
	where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
shared_remove_statement! = |data, shape, expected| {
	built = build(data.map(shape.make))
	keys = data.map(shape.make)
	before = Star.live_alloc_count!()
	removed = Star.measure!("remove", || keys.fold(built, Set.remove))
	held = Star.live_alloc_count!()
	copies = removed.stats.allocs + removed.stats.reallocs
	if held + (if (data.is_empty()) 0 else 1) < before or OraclePolicy.lss_violated(copies > 2 or held + (if (data.is_empty()) 0 else 1) != before + copies) {
		crash "remove from a retained set: ${copies.to_str()} allocations, ${held.to_str()} live against ${before.to_str()}"
	}
	observe!(removed.value, shape, [], data.len(), removed.stats)
	observe!(built, shape, expected, data.len(), { ..removed.stats, allocs: 0, reallocs: 0, requested_bytes: 0 })
}

check_shape! : List(U8), Shape(item) => {}
	where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
check_shape! = |data, shape| {
	expected = first_seen(data)
	balanced!("insert", || insert_statement!(data, shape, expected))
	balanced!("reserved insert", || reserved_statement!(data, shape, expected))
	balanced!("unique remove", || unique_remove_statement!(data, shape, expected))
	balanced!("remove", || shared_remove_statement!(data, shape, expected))
	# The shape's member table and the model are part of every baseline
	# above, so neither may die inside the last statement.
	if (shape.token)((shape.make)(0)) != 0 or expected.first() != data.first() {
		crash "the member table or the model changed"
	}
}

text : U8 -> Str
text = |k| "k".repeat(24 + k.to_u64())

key_of : Str -> U8
key_of = |s| (s.count_utf8_bytes() - 24).to_u8_wrap()

## Heap members for every byte, built from a runtime byte so the compiler
## cannot lift them into static storage.
table : U8, (U8 -> item) -> (U8 -> item)
table = |shift, fresh| {
	items = List.from_iter((0.U64).until(256).iter().map(|i| fresh(i.to_u8_wrap().plus_wrap(shift))))
	|key| items.get(key.minus_wrap(shift).to_u64()) ?? crash "missing member"
}

check! : List(U8) => {}
check! = |data| {
	shift = data.first() ?? 0
	check_shape!(data, { make: |k| k, token: |k| k, width: 1 })
	check_shape!(data, { make: table(shift, text), token: key_of, width: 24 })
	Star.mark!("shape Str")
	list_member = |k| [text(k), "v".repeat(24 + k.to_u64())]
	check_shape!(data, { make: table(shift, list_member), token: |xs| key_of(xs.first() ?? crash "empty member"), width: 24 })
	Star.mark!("shape List(Str)")
	dict_member = |k| Dict.single(text(k), [text(k)])
	check_shape!(data, { make: table(shift, dict_member), token: |d| d.fold(0, |_, key, _| key_of(key)), width: 64 })
	Star.mark!("shape Dict(Str, List(Str))")
	n = data.len()
	expected = first_seen(data)
	if n == 0 {
		Star.mark!("empty")
	}
	if expected.len() == 256 {
		Star.mark!("all bytes")
	}
	if expected.len() == 1 {
		Star.mark!("singleton")
	}
}

all_keys : List(U8)
all_keys = List.from_iter((0.U64).until(256).iter().map(U64.to_u8_wrap))

property = Fuzz.target_with!({
	examples: [
		("empty", []),
		("zero", [0]),
		("seed", [1, 2, 1, 3, 2, 5, 8, 13, 21, 34, 55]),
		("byte limits", [255, 0, 255, 1, 128, 0]),
		("duplicate run", List.repeat(42, 512)),
		("grow to all keys", all_keys),
		("full then reverse", all_keys.concat(all_keys.rev())),
	].map(|(name, values)| Fuzz.example({ name, revision: "1", make: || values })),
	name: "setInsert",
	generator,
	test!: |data| {
		if data.len() > 512 {
			return Fuzz.reject
		}
		snapshot = data.map(|b| b)
		Star.expect_no_leaks!(|| check!(data))
		if data != snapshot {
			crash "Set insertion changed its input list"
		}
		Fuzz.keep
	},
	show: Str.inspect,
}).with_goals(["insert", "reserved insert", "unique remove", "remove", "empty", "all bytes", "singleton", "shape Str", "shape List(Str)", "shape Dict(Str, List(Str))", "mutant:incorrect membership", "mutant:reverse order", "mutant:duplicate count", "mutant:allocate every insert", "mutant:copy every insert"])

target = Star.suite([
	property,
	Bench.workload({
		name: "insert distinct keys",
		cases: [256.U64, 512, 1024, 2048, 4096, 8192, 16384],
		setup: |n| List.from_iter((0.U64).until(n).iter()),
		run: |xs| xs.fold(Set.empty(), Set.insert),
		max_growth: Linear,
	}),
])
