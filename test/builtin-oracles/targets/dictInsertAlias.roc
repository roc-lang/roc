app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import DictProbe
import pf.Bench

## Persistence checker for `Dict.insert`'s Robin Hood write paths.
##
## `Dict.insert` mutates its entry list and bucket table in place when the
## backing store is uniquely owned (roc-lang/roc: "Preserve Dict backing
## uniqueness during insert"). That optimisation is only sound while the
## dict really is unique, so this target deliberately keeps *older* copies of
## the dict alive across later inserts and re-checks them afterwards. A
## uniqueness bug shows up as an alias whose contents drifted, and the
## rewritten iterative `dict_place_and_shift_up` shows up as a lost or
## duplicated bucket under collision pressure.
##
## Keys are U16-wide and insert counts run into the hundreds so the table
## crosses several grow thresholds and builds long probe chains, which is
## where in-place bucket shifting is most fragile. The same steps run over
## the four `DictProbe` storage shapes, from plain numbers to heap keys with
## nested dictionary values, so every write also moves or releases
## refcounted payloads.
Step : [
	Put(U16, U8),
	Snapshot,
	Reserve(U8),
	DropOldestAlias,
]

key_gen : Fuzz.Generator(U16)
key_gen = Fuzz.map(Fuzz.u64_in(0, 511), |n| U64.to_u16_wrap(n))

value_gen : Fuzz.Generator(U8)
value_gen = Fuzz.u8

step_gen : Fuzz.Generator(Step)
step_gen = |state0| {
	{ value: kind, state: state1 } = state0.u64_in_inclusive_range(0, 9)
	match kind {
		# Weight inserts heavily -- they are the operation under test.
		8 => { value: Snapshot, state: state1 }
		9 => {
			{ value: extra, state: s1 } = Fuzz.u8_in(0, 64)(state1)
			{ value: Reserve(extra), state: s1 }
		}
		7 => { value: DropOldestAlias, state: state1 }
		_ => {
			{ value: k, state: s1 } = key_gen(state1)
			{ value: v, state: s2 } = value_gen(s1)
			{ value: Put(k, v), state: s2 }
		}
	}
}

steps_gen : Fuzz.Generator(List(Step))
steps_gen = Fuzz.list(step_gen, 400)

## An alias is a retained dict plus the sorted pair list it must still equal.
Alias(k, v) : { dict : Dict(k, v), expected : List((U16, U8)) }

sort_pairs : List((U16, U8)) -> List((U16, U8))
sort_pairs = |pairs|
	List.sort_with(
		pairs,
		|(k1, _), (k2, _)|
			if k1 < k2 {
				Before
			} else if k1 > k2 {
				After
			} else {
				Same
			},
	)

raw_pairs : DictProbe.Shape(k, v), Dict(k, v) -> List((U16, U8))
raw_pairs = |shape, dict| Dict.to_list(dict).map(|(k, v)| ((shape.key_raw)(k), (shape.value_raw)(v)))

shaped : DictProbe.Shape(k, v), List((U16, U8)) -> List((k, v))
shaped = |shape, pairs| pairs.map(|(k, v)| ((shape.key)(k), (shape.value)(v)))

check_aliases : DictProbe.Shape(k, v), List(Alias(k, v)) -> {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
check_aliases = |shape, aliases| {
	for alias in aliases {
		if Dict.len(alias.dict) != List.len(alias.expected) {
			crash "a retained Dict alias (${shape.name}) changed length after later inserts"
		}
		if sort_pairs(raw_pairs(shape, alias.dict)) != alias.expected {
			crash "a retained Dict alias (${shape.name}) changed contents after later inserts"
		}
		for (k, v) in alias.expected {
			if Dict.get(alias.dict, (shape.key)(k)) != Ok((shape.value)(v)) {
				crash "a retained Dict alias (${shape.name}) lost a key after later inserts"
			}
		}
	}
	{}
}

State(k, v) : { dict : Dict(k, v), model : List((U16, U8)), aliases : List(Alias(k, v)) }

model_put : List((U16, U8)), U16, U8 -> List((U16, U8))
model_put = |model, key, value| {
	without = List.drop_if(model, |(k, _)| k == key)
	if List.len(without) == List.len(model) {
		List.concat(model, [(key, value)])
	} else {
		List.map(
			model,
			|(k, v)| if k == key {
				(k, value)
			} else {
				(k, v)
			},
		)
	}
}

apply! : DictProbe.Shape(k, v), State(k, v), Step => State(k, v)
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
apply! = |shape, state, step|
	match step {
		Put(k, v) => {
			key = (shape.key)(k)
			value = (shape.value)(v)
			{
				dict: DictProbe.written!("insert", Bool.True, state.dict, |d| Dict.insert(d, key, value)),
				model: model_put(state.model, k, v),
				aliases: state.aliases,
			}
		}
		Reserve(extra) => {
			dict: Dict.reserve(state.dict, U8.to_u64(extra)),
			model: state.model,
			aliases: state.aliases,
		}
		Snapshot => {
			# Retaining the dict here makes the *next* insert operate on a
			# shared backing store. Cap the retained set so long inputs stay
			# bounded in memory.
			kept = if List.len(state.aliases) >= 8 {
				List.drop_first(state.aliases, 1)
			} else {
				state.aliases
			}
			{
				dict: state.dict,
				model: state.model,
				aliases: List.concat(kept, [{ dict: state.dict, expected: sort_pairs(state.model) }]),
			}
		}
		DropOldestAlias => {
			dict: state.dict,
			model: state.model,
			aliases: if List.is_empty(state.aliases) {
				state.aliases
			} else {
				List.drop_first(state.aliases, 1)
			},
		}
	}

assert_live : DictProbe.Shape(k, v), State(k, v) -> {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
assert_live = |shape, state| {
	if Dict.len(state.dict) != List.len(state.model) {
		crash "Dict.len (${shape.name}) disagreed with the reference model"
	}
	if sort_pairs(raw_pairs(shape, state.dict)) != sort_pairs(state.model) {
		crash "Dict.to_list (${shape.name}) disagreed with the reference model"
	}
	for (k, v) in state.model {
		if Dict.get(state.dict, (shape.key)(k)) != Ok((shape.value)(v)) {
			crash "Dict.get (${shape.name}) lost a key that the reference model still holds"
		}
	}
	if Dict.capacity(state.dict) < Dict.len(state.dict) {
		crash "Dict.capacity (${shape.name}) reported less room than the dictionary's own length"
	}
	{}
}

## A pre-sized unique overwrite must allocate nothing and free exactly the
## keys and values it replaces (insert stores the passed key, so a key built
## separately replaces the stored one). A retained snapshot must stay intact when the next
## insert changes the live value. Keys and values are built beforehand, and
## the live count returns to its baseline once the statement's values drop.
check_alloc_invariants! : DictProbe.Shape(k, v), U64 => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
check_alloc_invariants! = |shape, count| {
	if count > 0 {
		raw = count.to_u8_wrap()
		owned = DictProbe.owned!(|| (shape.value)(raw)) + DictProbe.owned!(|| (shape.key)(count.to_u16_wrap()))
		before = Star.live_alloc_count!()
		unique_overwrites!(shape, count, owned)
		DictProbe.settled!("unique overwrites", shape.name, before)
	} else {
		_ = Star.measure!("empty check", || Dict.insert(Dict.empty(), (shape.key)(0), (shape.value)(0)))
		{}
	}
	{}
}

unique_overwrites! : DictProbe.Shape(k, v), U64, U64 => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
unique_overwrites! = |shape, count, owned| {
	raws = List.from_iter((0.U64).until(count).iter())
	keys = raws.map(|i| (shape.key)(i.to_u16_wrap()))
	news = raws.map(|i| (shape.value)((i + 1).to_u8_wrap()))
	var $ad = Dict.with_capacity(count)
	for i in raws {
		$ad = Dict.insert($ad, (shape.key)(i.to_u16_wrap()), (shape.value)(i.to_u8_wrap()))
	}

	measurement = Star.start_measure!("unique overwrites")
	var $bi = 0
	while $bi < count {
		k = keys.get($bi) ?? crash "missing key"
		v = news.get($bi) ?? crash "missing value"
		$ad = Dict.insert($ad, k, v)
		$bi = $bi + 1
	}
	stats = measurement.finish!()
	match DictProbe.released(stats, count * owned) {
		Exact => {}
		reason => crash "a pre-sized overwrite (${shape.name}) ${Str.inspect(reason)}: ${Str.inspect(stats)}"
	}
	# Reading the prepared lists here keeps them alive past the region, so
	# the region frees only the replaced keys and values the table owned.
	for i in (0.U64).until(count) {
		if $ad.get(keys.get(i) ?? crash "missing key") != Ok(news.get(i) ?? crash "missing value") {
			crash "a pre-sized overwrite (${shape.name}) stored the wrong value"
		}
	}
	# Alias the dict, then confirm the next insert copies instead of
	# mutating the shared backing store.
	alias = $ad
	$ad = Dict.insert($ad, (shape.key)(0), (shape.value)(255))
	if alias.get((shape.key)(0)) != Ok((shape.value)(1)) or $ad.get((shape.key)(0)) != Ok((shape.value)(255)) {
		crash "the overwrite (${shape.name}) corrupted a retained value"
	}
	if keys.len() != news.len() {
		crash "the prepared lists changed length"
	}
}

Input : { initial : U16, ops : List(Step) }

run! : DictProbe.Shape(k, v), List(Step) => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
run! = |shape, steps| {
	var $state = { dict: Dict.empty(), model: [], aliases: [] }
	for step in steps {
		next = apply!(shape, $state, step)
		check_aliases(shape, next.aliases)
		$state = next
	}
	final = $state

	assert_live(shape, final)
	check_aliases(shape, final.aliases)

	# One last stress: insert every model key again into a dict that is still
	# aliased by the retained snapshots, then re-verify every alias.
	reinserted = List.fold(final.model, final.dict, |d, (k, v)| Dict.insert(d, (shape.key)(k), (shape.value)(v.plus_wrap(1))))
	bumped = final.model.map(|(k, v)| (k, v.plus_wrap(1)))
	if DictProbe.inspect(reinserted, shaped(shape, bumped)) != Valid {
		crash "re-inserting existing keys (${shape.name}) lost a key or kept a stale value"
	}
	check_aliases(shape, final.aliases)
	if !final.model.is_empty() {
		if DictProbe.inspect(final.dict, shaped(shape, bumped)) != Value {
			crash "ignored re-inserts survived"
		}
		Star.mark!("mutant:ignored reinsert")
	}

	# Replay with a reserve that loses the oldest entry. The final comparison
	# must notice whenever no later write restores that key.
	var $lossy = { dict: Dict.empty(), model: [], aliases: [] }
	for step in steps {
		first = $lossy.model.first()
		next = apply!(shape, $lossy, step)
		$lossy = match (step, first) {
			(Reserve(_), Ok((k, _))) => { ..next, dict: Dict.remove(next.dict, (shape.key)(k)) }
			_ => next
		}
	}
	lossy = $lossy
	if DictProbe.inspect(lossy.dict, shaped(shape, final.model)) != Valid {
		Star.mark!("mutant:reserve lost entry")
	}

	check_alloc_invariants!(shape, U64.min(64, steps.len()))
	DictProbe.check!(final.dict, shaped(shape, final.model), |v| (shape.value)((shape.value_raw)(v).plus_wrap(1)))
	rebuilt = Dict.from_list(Dict.to_list(final.dict))
	if !Dict.is_eq(final.dict, rebuilt) or !Dict.is_eq(rebuilt, final.dict) {
		crash "Dict.from_list(to_list) (${shape.name}) failed bidirectional equality"
	}
	check_match_get_then_insert!(shape, final.dict, final.model)
	if !final.aliases.is_empty() {
		Star.mark!("retained")
	}
	if final.model.len() > 128 {
		Star.mark!("growth")
	}
	Star.mark!(shape.name)
}

## `#13968`: `match d.get(k) { Ok(_) => ... ; Err(_) => d.insert(...) }` must
## preserve the caller alias across all `DictProbe` shapes.
check_match_get_then_insert! : DictProbe.Shape(k, v), Dict(k, v), List((U16, U8)) => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
check_match_get_then_insert! = |shape, dict, model| {
	caller_alias = dict
	(probe_raw, new_val) = match model.first() {
		Ok((k, v)) => (k, v.plus_wrap(5))
		Err(_) => (0, 5)
	}
	probe_key = (shape.key)(probe_raw)
	hit_branch = match dict.get(probe_key) {
		Ok(v) => dict.insert(probe_key, (shape.value)((shape.value_raw)(v).plus_wrap(5)))
		Err(_) => dict.insert(probe_key, (shape.value)(new_val))
	}
	absent_key = (shape.key)(600)
	miss_branch = match dict.get(absent_key) {
		Ok(_) => dict
		Err(_) => dict.insert(absent_key, (shape.value)(77))
	}
	if DictProbe.inspect(caller_alias, shaped(shape, model)) != Valid {
		crash "MatchGetThenInsert (${shape.name}) mutated caller alias"
	}
	if Dict.get(hit_branch, probe_key) != Ok((shape.value)(new_val)) or Dict.get(miss_branch, absent_key) != Ok((shape.value)(77)) {
		crash "MatchGetThenInsert (${shape.name}) dropped updated entry"
	}
	Star.mark!("match get then insert")
}

## `#13722` & `#13748`: dead-binding / live-alias shared mutation with
## `List(U64)` keys plus ZST `Dict({}, {})`.
check_list_u64_keys! : U16 => {}
check_list_u64_keys! = |initial| {
	d0 : Dict(List(U64), U8)
	d0 = Dict.empty().insert([1, 2], 10).insert([3, 4], 20)
	_dead_binding = d0
	d1 = d0.insert([1, 2], 88).insert([initial.to_u64() + 10, 99], 55).remove([3, 4])
	if d1.get([1, 2]) != Ok(88) or d1.get([3, 4]) != Err(KeyNotFound) or Dict.from_list(d1.to_list()) != d1 {
		crash "List(U64)-keyed Dict dead-binding mutation failed"
	}
	k_live = [initial.to_u64() + 5, 6]
	d_live = Dict.empty().insert(k_live, 1.U8).insert([initial.to_u64() + 7, 8], 2)
	kept = d_live
	d_next = d_live.insert(k_live, 42)
	if kept.get(k_live) != Ok(1) or d_next.get(k_live) != Ok(42) or kept == d_next {
		crash "List(U64)-keyed Dict live-alias check failed"
	}
	z : Dict({}, {})
	z = if (initial % 2 == 0) Dict.single({}, {}) else Dict.empty().insert({}, {})
	if z.len() != 1 or z.get({}) != Ok({}) {
		crash "ZST Dict({}, {}) check failed"
	}
	Star.mark!("list u64 keys")
}

test! : Input => Fuzz.Outcome
test! = |{ initial, ops }| {
	if initial > 256 or ops.len() > 400 {
		return Fuzz.reject
	}
	# A typed count keeps the growth example compact. Build a table at
	# runtime, then interleave generated snapshots, writes and reserves.
	steps = List.repeat(0.U8, initial.to_u64()).map_with_index(|_, i| Put(i.to_u16_wrap(), i.to_u8_wrap())).concat(ops)
	run!(DictProbe.numbers, steps)
	run!(DictProbe.strings, steps)
	run!(DictProbe.lists, steps)
	run!(DictProbe.nested, steps)
	check_list_u64_keys!(initial)
	DictProbe.check_growth!(steps.len())
	for step in steps {
		match step {
			Reserve(_) => Star.mark!("reserve")
			DropOldestAlias => Star.mark!("release")
			_ => {}
		}
	}
	Fuzz.keep
}

cases : List((Str, U16, List(Step)))
cases = [
	("empty", 0, []),
	("issue-13031", 0, [Put(256, 9), Snapshot, Put(1, 0)]),
	("shared-overwrite", 0, [Put(0, 1), Snapshot, Reserve(24), Put(0, 9), Snapshot, Put(0, 3), DropOldestAlias]),
	("presized", 64, []),
	("growth", 256, [Snapshot, Put(256, 9)]),
	("reserve-keeps", 0, [Put(0, 1), Put(300, 2), Reserve(24), Snapshot, Put(5, 5)]),
]

property = Fuzz.target_with!({
	examples: cases.map(|(name, initial, ops)| Fuzz.example({ name, revision: "1", make: || { initial, ops } })),
	name: "dictInsertAlias",
	generator: { initial: Fuzz.u16_in(0, 256), ops: steps_gen }.Fuzz,
	test!,
	show: Str.inspect,
}).with_goals(DictProbe.goals.concat(["unique overwrites", "retained", "growth", "reserve", "release", "numbers", "strings", "lists", "nested", "match get then insert", "list u64 keys", "mutant:ignored reinsert", "mutant:reserve lost entry", "mutant:rebuilt table", "mutant:grew with room"]))

target = Star.suite([
	property,
	Bench.workload({
		name: "insert into shared table",
		cases: DictProbe.sizes,
		setup: |n| List.repeat(0.U64, n).map_with_index(|_, i| (i.to_u16_wrap(), i.to_u8_wrap())).fold(Dict.empty(), |d, (k, v)| d.insert(k, v)),
		run: |table| (table, table.insert(0, 100)),
		max_growth: Linear,
	}),
])
