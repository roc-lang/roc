app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star

import pf.Bench
import DictProbe
import OraclePolicy

## Filling a pre-sized, uniquely owned table allocates nothing; filling a
## table that a retained alias shares copies it once, leaves the alias
## unchanged, and grows only amortized afterwards. Both run for plain
## numbers and for heap keys with heap values: strings, lists of strings
## and dictionaries of lists. Keys and values are built before each
## measured region, and each statement leaves the live count at its
## baseline once its values are dropped.
Prepared(k, v) : { keys : List(k), values : List(v), extra_key : k, extra_value : v }

prepare : DictProbe.Shape(k, v), U64 -> Prepared(k, v)
prepare = |shape, n| {
	raws = List.from_iter((0.U64).until(n).iter())
	{
		keys: raws.map(|i| (shape.key)(i.to_u16_wrap())),
		values: raws.map(|i| (shape.value)(i.to_u8_wrap())),
		extra_key: (shape.key)(n.to_u16_wrap()),
		extra_value: (shape.value)(n.to_u8_wrap()),
	}
}

fill : Dict(k, v), List(k), List(v) -> Dict(k, v)
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
fill = |dict, keys, values| {
	var $d = dict
	for i in (0.U64).until(keys.len()) {
		k = keys.get(i) ?? crash "key missing"
		v = values.get(i) ?? crash "value missing"
		$d = $d.insert(k, v)
	}
	$d
}

model : U64 -> List((U16, U8))
model = |n| List.from_iter((0.U64).until(n).iter()).map(|i| (i.to_u16_wrap(), i.to_u8_wrap()))

decoded : DictProbe.Shape(k, v), Dict(k, v) -> Dict(U16, U8)
decoded = |shape, dict| dict.to_list().fold(Dict.empty(), |d, (k, v)| d.insert((shape.key_raw)(k), (shape.value_raw)(v)))

unique! : DictProbe.Shape(k, v), U64 => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
unique! = |shape, n| {
	{ keys, values, extra_key: _, extra_value: _ } = prepare(shape, n)
	start = Dict.with_capacity(n)
	unique = Star.measure!("unique", || fill(start, keys, values))
	if !DictProbe.no_traffic(unique.stats) {
		crash "pre-sized insertion (${shape.name}) allocated"
	}
	DictProbe.check!(decoded(shape, unique.value), model(n), |v| v.plus_wrap(1))
}

shared! : DictProbe.Shape(k, v), U64 => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
shared! = |shape, n| {
	{ keys, values, extra_key, extra_value } = prepare(shape, n)
	# The first write may copy the backing tables. Further writes should
	# reuse the detached storage. Allow amortized growth after the copy.
	# The byte bound scales with the entry size: 1024 + 256n bytes for the
	# four-byte (U16, U8) entries, proportionally more for wider entries.
	entry = entry_bytes!(extra_key, extra_value)
	base = Dict.with_capacity(n + 1).insert(extra_key, extra_value)
	shared = Star.measure!("shared", || fill(base, keys, values))
	if OraclePolicy.lss_violated(shared.stats.requested_bytes > 1024 + 64 * entry * n) {
		crash "shared inserts (${shape.name}) copied too much: ${Str.inspect(shared.stats)} for ${n.to_str()} entries of ${entry.to_str()} bytes"
	}
	extra = (n.to_u16_wrap(), n.to_u8_wrap())
	if DictProbe.inspect(decoded(shape, shared.value), model(n).append(extra)) != Valid {
		crash "wrong shared result (${shape.name})"
	}
	if DictProbe.inspect(decoded(shape, base), [extra]) != Valid {
		crash "the retained dictionary (${shape.name}) changed"
	}
	if n > 0 {
		if DictProbe.inspect(decoded(shape, shared.value), [extra]) != Count {
			crash "alias mutation survived"
		}
		Star.mark!("mutant:write through alias")
	}
}

## The size of one stored (key, value) entry, from the bytes two list
## buffers of different capacities request.
entry_bytes! : k, v => U64
entry_bytes! = |key, value| {
	small = Star.measure!("entry size", || typed_list(key, value, 32)).stats.requested_bytes
	large = Star.measure!("entry size", || typed_list(key, value, 64)).stats.requested_bytes
	(large - small) // 32
}

typed_list : k, v, U64 -> List((k, v))
typed_list = |_, _, capacity| List.with_capacity(capacity)

## One insert into a shared table with room makes at most one copy of the
## entry list and bucket table, and leaves the alias unchanged.
single_copy! : DictProbe.Shape(k, v), U64 => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
single_copy! = |shape, n| {
	{ keys, values, extra_key, extra_value } = prepare(shape, n)
	table = fill(Dict.with_capacity(n + 1), keys, values)
	alias = table
	copied = Star.measure!("single copy", || table.insert(extra_key, extra_value))
	if OraclePolicy.lss_violated(copied.stats.allocs + copied.stats.reallocs > 2) {
		crash "one insert into a shared table (${shape.name}) copied more than once: ${Str.inspect(copied.stats)}"
	}
	if DictProbe.inspect(decoded(shape, alias), model(n)) != Valid {
		crash "one insert into a shared table (${shape.name}) changed the alias"
	}
	if DictProbe.inspect(decoded(shape, copied.value), model(n).append((n.to_u16_wrap(), n.to_u8_wrap()))) != Valid {
		crash "one insert into a shared table (${shape.name}) gave the wrong result"
	}
}

run! : DictProbe.Shape(k, v), U64 => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
run! = |shape, n| {
	before = Star.live_alloc_count!()
	unique!(shape, n)
	DictProbe.settled!("unique fill", shape.name, before)
	shared!(shape, n)
	DictProbe.settled!("shared fill", shape.name, before)
	single_copy!(shape, n)
	DictProbe.settled!("single copy", shape.name, before)
	Star.mark!(shape.name)
}

test! : U64 => Fuzz.Outcome
test! = |n| {
	if n > 512 {
		return Fuzz.reject
	}
	run!(DictProbe.numbers, n)
	run!(DictProbe.strings, n)
	run!(DictProbe.lists, n)
	run!(DictProbe.nested, n)
	DictProbe.check_growth!(n)
	Fuzz.keep
}

property = Fuzz.target_with!({
	name: "dictInsertUniqueness",
	examples: DictProbe.counts,
	generator: Fuzz.u64_in(0, 512),
	test!,
	show: Str.inspect,
}).with_goals(DictProbe.goals.concat(["unique", "shared", "single copy", "numbers", "strings", "lists", "nested", "mutant:write through alias"]))

bench_fill : Dict(U64, U64), U64 -> Dict(U64, U64)
bench_fill = |dict, n| {
	var $d = dict
	for i in (0.U64).until(n) {
		$d = $d.insert(i, i)
	}
	$d
}

target = Star.suite([
	property,
	Bench.in_place({
		name: "fill pre-sized table",
		cases: DictProbe.sizes,
		setup: |n| { dict: Dict.with_capacity(n), n },
		update: |{ dict, n }| { dict: bench_fill(dict, n), n },
		max_growth: Linear,
	}),
])
