app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star

import pf.Bench
import DictProbe
import OraclePolicy

## Pre-build heap keys and refcounted values so the measured loop isolates
## replacement of existing entries. The read-only control must also be free.
## Values are byte lists, strings, lists of strings and dictionaries of
## lists. The overwrite frees exactly the keys and values it replaces, and each
## statement leaves the live count at its baseline once its values drop.
make_key : U64 -> Str
make_key = |n| "roc-star-dict-refcount-key-${U64.to_str(n)}"

bytelists : DictProbe.Shape(Str, List(U8))
bytelists = {
	name: "byte lists",
	key: |r| make_key(r.to_u64()),
	value: |r| [r, 9],
	key_raw: |s| U16.from_str(s.drop_prefix("roc-star-dict-refcount-key-")) ?? crash "a key lost its shape",
	value_raw: |v| match v {
		[r, 9] => r
		_ => crash "a byte list lost its shape"
	},
}

Input(k, v) : { dict : Dict(k, v), keys : List(k), vals : List(v) }

prepare : DictProbe.Shape(k, v), U64 -> Input(k, v)
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
prepare = |shape, n| {
	var $d = Dict.with_capacity(n)
	var $keys = List.with_capacity(n)
	var $vals = List.with_capacity(n)
	var $i = 0
	while $i < n {
		raw = U64.to_u16_wrap($i)
		$d = Dict.insert($d, (shape.key)(raw), (shape.value)(U64.to_u8_wrap($i)))
		$keys = List.append($keys, (shape.key)(raw))
		$vals = List.append($vals, (shape.value)(U64.to_u8_wrap($i + 1)))
		$i = $i + 1
	}

	{ dict: $d, keys: $keys, vals: $vals }
}

overwrite : Input(k, v) -> Dict(k, v)
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
overwrite = |{ dict, keys, vals }| {
	var $d = dict
	for i in (0.U64).until(keys.len()) {
		k = keys.get(i) ?? crash "key missing"
		v = vals.get(i) ?? crash "value missing"
		$d = $d.insert(k, v)
	}
	$d
}

decoded : DictProbe.Shape(k, v), Dict(k, v) -> Dict(U16, U8)
decoded = |shape, dict| dict.to_list().fold(Dict.empty(), |d, (k, v)| d.insert((shape.key_raw)(k), (shape.value_raw)(v)))

check! : DictProbe.Shape(k, v), U64, U64 => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
check! = |shape, n, owned| {
	{ dict, keys, vals } = prepare(shape, n)
	reads = Star.start_measure!("reads")
	var $sink = 0.U64
	for i in (0.U64).until(n) {
		k = keys.get(i) ?? crash "key missing"
		v = vals.get(i) ?? crash "value missing"
		$sink = $sink + (shape.key_raw)(k).to_u64() + (shape.value_raw)(v).to_u64() + 1
	}
	if OraclePolicy.lss_violated(!DictProbe.no_traffic(reads.finish!())) or (n != 0 and $sink == 0) {
		crash "unexpected read cost"
	}
	# The table is the only owner of its original keys and values; insert
	# stores the passed key, so each overwrite replaces both.
	result = Star.measure!("overwrite", || overwrite({ dict, keys, vals }))
	stats = DictProbe.unbox_stats(result.stats)
	match DictProbe.released(stats, n * owned) {
		Exact => {}
		reason => crash "refcounted overwrite (${shape.name}) ${Str.inspect(reason)}: ${Str.inspect(stats)}"
	}
	if n > 0 {
		Star.mark!("released exactly once")
		if DictProbe.released({ ..stats, exit_live_allocs: stats.exit_live_allocs - 1 }, n * owned) != OverReleased {
			crash "a double release went undetected"
		}
		Star.mark!("mutant:double release")
	}
	# Reading the prepared lists here keeps them alive past the region, so
	# the region frees only the replaced keys and values the table owned.
	for i in (0.U64).until(n) {
		if result.value.get(keys.get(i) ?? crash "key missing") != Ok(vals.get(i) ?? crash "value missing") {
			crash "refcounted overwrite (${shape.name}) stored the wrong value"
		}
	}
	model = List.from_iter((0.U64).until(n).iter()).map(|i| (i.to_u16_wrap(), (i + 1).to_u8_wrap()))
	DictProbe.check!(decoded(shape, result.value), model, |v| v - 1)
	if keys.len() != vals.len() {
		crash "the prepared lists changed length"
	}
}

run! : DictProbe.Shape(k, v), U64 => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
run! = |shape, n| {
	raw = n.to_u8_wrap()
	owned = DictProbe.owned!(|| (shape.value)(raw)) + DictProbe.owned!(|| (shape.key)(raw.to_u16()))
	before = Star.live_alloc_count!()
	check!(shape, n, owned)
	DictProbe.settled!("refcounted overwrite", shape.name, before)
	Star.mark!(shape.name)
}

test! : U64 => Fuzz.Outcome
test! = |n| {
	if n > 512 {
		return Fuzz.reject
	}
	run!(bytelists, n)
	run!(DictProbe.strings, n)
	run!(DictProbe.lists, n)
	run!(DictProbe.nested, n)
	DictProbe.check_growth!(n)
	Fuzz.keep
}

property = Fuzz.target_with!({
	name: "dictInsertOverwriteRefcounted",
	examples: DictProbe.counts,
	generator: Fuzz.u64_in(0, 512),
	test!,
	show: Str.inspect,
}).with_goals(DictProbe.goals.concat(["reads", "overwrite", "byte lists", "strings", "lists", "nested", "released exactly once", "mutant:double release"]))

overwrite_in_place : Input(k, v) -> Input(k, v)
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
overwrite_in_place = |{ dict, keys, vals }| {
	dict: overwrite({ dict, keys, vals }),
	keys,
	vals,
}

target = Star.suite([
	property,
	Bench.in_place({
		name: "overwrite heap entries",
		cases: DictProbe.sizes,
		setup: |n| prepare(bytelists, n),
		update: overwrite_in_place,
		max_growth: Linear,
	}),
])
