app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star

import pf.Bench
import DictProbe
import OraclePolicy

## Inserting into a pre-sized, uniquely owned table and overwriting every
## key allocate nothing, for plain numbers and for heap keys with heap
## values: strings, lists of strings and dictionaries of lists. Keys and
## values are built before each measured region. The overwrite must free
## exactly the values it replaces, and each statement leaves the live count
## at its baseline once its values are dropped.
Prepared(k, v) : { keys : List(k), first : List(v), second : List(v) }

prepare : DictProbe.Shape(k, v), U64 -> Prepared(k, v)
prepare = |shape, n| {
	raws = List.from_iter((0.U64).until(n).iter())
	{
		keys: raws.map(|i| (shape.key)(i.to_u16_wrap())),
		first: raws.map(|i| (shape.value)(i.to_u8_wrap())),
		second: raws.map(|i| (shape.value)((i + 1).to_u8_wrap())),
	}
}

write : Dict(k, v), List(k), List(v) -> Dict(k, v)
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
write = |dict, keys, values| {
	var $dict = dict
	for i in (0.U64).until(keys.len()) {
		k = keys.get(i) ?? crash "key missing"
		v = values.get(i) ?? crash "value missing"
		$dict = $dict.insert(k, v)
	}
	$dict
}

model : U64, U8 -> List((U16, U8))
model = |n, increment| List.from_iter((0.U64).until(n).iter()).map(|i| (i.to_u16_wrap(), i.to_u8_wrap().plus_wrap(increment)))

decoded : DictProbe.Shape(k, v), Dict(k, v) -> Dict(U16, U8)
decoded = |shape, dict| dict.to_list().fold(Dict.empty(), |d, (k, v)| d.insert((shape.key_raw)(k), (shape.value_raw)(v)))

insert! : DictProbe.Shape(k, v), U64 => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
insert! = |shape, n| {
	{ keys, first, second: _ } = prepare(shape, n)
	empty = Dict.with_capacity(n)
	inserted = Star.measure!("insert", || write(empty, keys, first))
	if OraclePolicy.lss_violated(!DictProbe.no_traffic(inserted.stats)) {
		crash "inserting into reserved storage (${shape.name}) allocated"
	}
	DictProbe.check!(decoded(shape, inserted.value), model(n, 0), |v| v.plus_wrap(1))
}

overwrite! : DictProbe.Shape(k, v), U64, U64 => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
overwrite! = |shape, n, owned| {
	{ keys, first, second } = prepare(shape, n)
	# The table becomes the only owner of the first values.
	table = write(Dict.with_capacity(n), keys, first)
	result = Star.measure!("overwrite", || write(table, keys, second))
	stats = DictProbe.unbox_stats(result.stats)
	match DictProbe.released(stats, n * owned) {
		Exact => {}
		reason => crash "overwriting existing keys (${shape.name}) ${Str.inspect(reason)}: ${Str.inspect(stats)}"
	}
	if owned > 0 and n > 0 {
		Star.mark!("released exactly once")
		if DictProbe.released({ ..stats, exit_live_allocs: stats.exit_live_allocs + 1 }, n * owned) != Leaked {
			crash "a retained replaced value went undetected"
		}
		Star.mark!("mutant:retained value")
	}
	DictProbe.check!(decoded(shape, result.value), model(n, 1), |v| v - 1)
	# Reading the prepared lists here keeps them alive past the region, so
	# the region frees only the replaced values the table owned.
	for i in (0.U64).until(n) {
		if result.value.get(keys.get(i) ?? crash "key missing") != Ok(second.get(i) ?? crash "value missing") {
			crash "overwriting existing keys (${shape.name}) stored the wrong value"
		}
	}
}

run! : DictProbe.Shape(k, v), U64 => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
run! = |shape, n| {
	raw = n.to_u8_wrap()
	owned = DictProbe.owned!(|| (shape.value)(raw))
	before = Star.live_alloc_count!()
	insert!(shape, n)
	DictProbe.settled!("insert", shape.name, before)
	overwrite!(shape, n, owned)
	DictProbe.settled!("overwrite", shape.name, before)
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
	name: "dictInsertOverwrite",
	examples: DictProbe.counts,
	generator: Fuzz.u64_in(0, 512),
	test!,
	show: Str.inspect,
}).with_goals(DictProbe.goals.concat(["insert", "overwrite", "numbers", "strings", "lists", "nested", "released exactly once", "mutant:retained value"]))

bench_write : Dict(U64, U64), U64, U64 -> Dict(U64, U64)
bench_write = |dict, n, increment| {
	var $dict = dict
	for i in (0.U64).until(n) {
		$dict = $dict.insert(i, i + increment)
	}
	$dict
}

target = Star.suite([
	property,
	Bench.in_place({
		name: "overwrite all entries",
		cases: DictProbe.sizes,
		setup: |n| bench_write(Dict.with_capacity(n), n, 0),
		update: |dict| bench_write(dict, dict.len(), 1),
		max_growth: Linear,
	}),
])
