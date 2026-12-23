app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import DictProbe
import pf.Bench

## Differential model checker for the Dict builtin surface, including the
## new `subscript`/`fold_until` (roc-lang/roc#10735). A bounded sequence of
## operations is decoded from the fuzzer bytes and applied to both a real
## `Dict` and a reference model -- an insertion-order, last-write-wins
## `List((U8, U8))` maintained entirely in this file. After every operation
## the two are checked for agreement. The same sequence runs over four
## storage shapes from `DictProbe`: plain bytes, heap string keys with heap
## string values, heap list values, and nested dictionary values, so every
## write, overwrite and removal also moves or releases refcounted payloads.
##
## The `Snapshot` op additionally retains an older copy of the dict, so the
## operations that follow it run against a *shared* backing store. `Dict.insert`
## mutates its entries and Robin Hood buckets in place when it owns them
## uniquely, so a retained snapshot that drifts is how a lost-uniqueness bug
## surfaces here.
Op : [
	Insert(U8, U8),
	Remove(U8),
	Clear,
	KeepIfGe(U8),
	DropIfGe(U8),
	MapAddWrap(U8),
	InsertAll(List((U8, U8))),
	RemoveAllKeys(List(U8)),
	KeepSharedWith(List((U8, U8))),
	Snapshot,
	Reserve(U8),
]

key_gen : Fuzz.Generator(U8)
key_gen = Fuzz.u8_in(0, 63)

value_gen : Fuzz.Generator(U8)
value_gen = Fuzz.u8

pair_gen : Fuzz.Generator((U8, U8))
pair_gen = Fuzz.map2(key_gen, value_gen, |k, v| (k, v))

pairs_gen : Fuzz.Generator(List((U8, U8)))
pairs_gen = Fuzz.list(pair_gen, 5)

keys_gen : Fuzz.Generator(List(U8))
keys_gen = Fuzz.list(key_gen, 5)

op_gen : Fuzz.Generator(Op)
op_gen = |state0| {
	{ value: kind, state: state1 } = state0.u64_in_inclusive_range(0, 10)
	match kind {
		0 => {
			{ value: k, state: s1 } = key_gen(state1)
			{ value: v, state: s2 } = value_gen(s1)
			{ value: Insert(k, v), state: s2 }
		}
		1 => {
			{ value: k, state: s1 } = key_gen(state1)
			{ value: Remove(k), state: s1 }
		}
		2 => { value: Clear, state: state1 }
		3 => {
			{ value: t, state: s1 } = value_gen(state1)
			{ value: KeepIfGe(t), state: s1 }
		}
		4 => {
			{ value: t, state: s1 } = value_gen(state1)
			{ value: DropIfGe(t), state: s1 }
		}
		5 => {
			{ value: c, state: s1 } = value_gen(state1)
			{ value: MapAddWrap(c), state: s1 }
		}
		6 => {
			{ value: pairs, state: s1 } = pairs_gen(state1)
			{ value: InsertAll(pairs), state: s1 }
		}
		7 => {
			{ value: keys, state: s1 } = keys_gen(state1)
			{ value: RemoveAllKeys(keys), state: s1 }
		}
		8 => {
			{ value: pairs, state: s1 } = pairs_gen(state1)
			{ value: KeepSharedWith(pairs), state: s1 }
		}
		9 => { value: Snapshot, state: state1 }
		_ => {
			{ value: extra, state: s1 } = value_gen(state1)
			{ value: Reserve(extra), state: s1 }
		}
	}
}

ops_gen : Fuzz.Generator(List(Op))
ops_gen = Fuzz.list(op_gen, 40)

model_get : List((U8, U8)), U8 -> Try(U8, [KeyNotFound])
model_get = |model, key|
	match List.find_first(model, |(k, _)| k == key) {
		Ok((_, v)) => Ok(v)
		Err(_) => Err(KeyNotFound)
	}

model_contains : List((U8, U8)), U8 -> Bool
model_contains = |model, key|
	match model_get(model, key) {
		Ok(_) => Bool.True
		Err(_) => Bool.False
	}

model_insert : List((U8, U8)), U8, U8 -> List((U8, U8))
model_insert = |model, key, value|
	if model_contains(model, key) {
		List.map(
			model,
			|(k, v)| if k == key {
				(k, value)
			} else {
				(k, v)
			},
		)
	} else {
		List.concat(model, [(key, value)])
	}

model_remove : List((U8, U8)), U8 -> List((U8, U8))
model_remove = |model, key| List.drop_if(model, |(k, _)| k == key)

model_insert_all : List((U8, U8)), List((U8, U8)) -> List((U8, U8))
model_insert_all = |model, pairs| List.fold(pairs, model, |m, (k, v)| model_insert(m, k, v))

model_remove_all_keys : List((U8, U8)), List(U8) -> List((U8, U8))
model_remove_all_keys = |model, keys| List.fold(keys, model, |m, k| model_remove(m, k))

model_keep_shared : List((U8, U8)), List((U8, U8)) -> List((U8, U8))
model_keep_shared = |model, pairs| {
	# `Dict.keep_shared` compares against `Dict.from_list(pairs)`, which
	# resolves duplicate keys to the last value -- not the first match.
	other = model_insert_all([], pairs)
	List.keep_if(
		model,
		|(k, v)|
			match model_get(other, k) {
				Ok(ov) => ov == v
				Err(_) => Bool.False
			},
	)
}

sort_pairs : List((U8, U8)) -> List((U8, U8))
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

## The same operation sequence runs over plain bytes, heap string keys with
## heap string values, heap list values, and nested dictionary values.
key_of : DictProbe.Shape(k, v), U8 -> k
key_of = |shape, raw| (shape.key)(raw.to_u16())

raw_pair : DictProbe.Shape(k, v), (k, v) -> (U8, U8)
raw_pair = |shape, (k, v)| ((shape.key_raw)(k).to_u8_wrap(), (shape.value_raw)(v))

shaped : DictProbe.Shape(k, v), List((U8, U8)) -> List((k, v))
shaped = |shape, pairs| pairs.map(|(k, v)| (key_of(shape, k), (shape.value)(v)))

assert_agree : DictProbe.Shape(k, v), Dict(k, v), List((U8, U8)) -> {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
assert_agree = |shape, dict, model| {
	if Dict.len(dict) != List.len(model) {
		crash "Dict.len (${shape.name}) disagreed with the reference model"
	}
	if Dict.is_empty(dict) != List.is_empty(model) {
		crash "Dict.is_empty (${shape.name}) disagreed with the reference model"
	}
	if sort_pairs(Dict.to_list(dict).map(|pair| raw_pair(shape, pair))) != sort_pairs(model) {
		crash "Dict.to_list (${shape.name}) disagreed with the reference model"
	}

	var $key = 0
	while $key <= 63 {
		raw = U64.to_u8_wrap($key)
		k = key_of(shape, raw)
		if Dict.contains(dict, k) != model_contains(model, raw) {
			crash "Dict.contains (${shape.name}) disagreed with the reference model"
		}
		got = match Dict.get(dict, k) {
			Ok(v) => Ok((shape.value_raw)(v))
			Err(KeyNotFound) => Err(KeyNotFound)
		}
		if got != model_get(model, raw) {
			crash "Dict.get (${shape.name}) disagreed with the reference model"
		}
		if Dict.subscript(dict, k) != Dict.get(dict, k) {
			crash "Dict.subscript (${shape.name}) disagreed with Dict.get"
		}
		$key = $key + 1
	}

	fold_sum = Dict.fold(dict, 0.U8, |acc, _k, v| acc.plus_wrap((shape.value_raw)(v)))
	fold_until_sum = Dict.fold_until(dict, 0.U8, |acc, _k, v| Continue(acc.plus_wrap((shape.value_raw)(v))))
	if fold_sum != fold_until_sum {
		crash "Dict.fold and Dict.fold_until (never breaking) (${shape.name}) disagreed"
	}
	if Dict.fold_until(dict, 0.U64, break_halfway(Dict.len(dict))) != expected_break(Dict.len(dict)) {
		crash "Dict.fold_until (${shape.name}) did not stop at its first Break"
	}

	rebuilt = Dict.from_list(Dict.to_list(dict))
	if !Dict.is_eq(dict, rebuilt) or !Dict.is_eq(rebuilt, dict) {
		crash "Dict.is_eq (${shape.name}) was not symmetric/reflexive against a structurally rebuilt copy"
	}
	match model.first() {
		Ok((k, v)) => {
			# Same length, one different value or one different key.
			if Dict.is_eq(dict, rebuilt.insert(key_of(shape, k), (shape.value)(v.plus_wrap(1)))) or Dict.is_eq(dict, rebuilt.remove(key_of(shape, k)).insert(key_of(shape, 64), (shape.value)(v))) {
				crash "Dict.is_eq (${shape.name}) accepted a dictionary with a different entry"
			}
		}
		Err(_) => {}
	}

	if Dict.capacity(dict) < Dict.len(dict) {
		crash "Dict.capacity (${shape.name}) reported less room than the dictionary's own length"
	}

	{}
}

## Count visited entries and break, with a distinct result, once half have
## been seen. Ignoring the Break would keep counting past it.
break_halfway : U64 -> (U64, k, v -> [Continue(U64), Break(U64)])
break_halfway = |len| |n, _k, _v| if (n == len // 2) Break(n + 1000) else Continue(n + 1)

expected_break : U64 -> U64
expected_break = |len| if (len == 0) 0 else len // 2 + 1000

Snapshot_(k, v) : { dict : Dict(k, v), expected : List((U8, U8)) }

## Re-check every retained copy of the dict. These were captured before later
## mutations ran, so any drift means an operation wrote through a shared
## backing store instead of copying it.
assert_snapshots : DictProbe.Shape(k, v), List(Snapshot_(k, v)) -> {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
assert_snapshots = |shape, snapshots| {
	for snapshot in snapshots {
		if Dict.len(snapshot.dict) != List.len(snapshot.expected) {
			crash "a retained Dict snapshot (${shape.name}) changed length after later operations"
		}
		if sort_pairs(Dict.to_list(snapshot.dict).map(|pair| raw_pair(shape, pair))) != snapshot.expected {
			crash "a retained Dict snapshot (${shape.name}) changed contents after later operations"
		}
		for (k, v) in snapshot.expected {
			if Dict.get(snapshot.dict, key_of(shape, k)) != Ok((shape.value)(v)) {
				crash "a retained Dict snapshot (${shape.name}) lost a key after later operations"
			}
		}
	}
	{}
}

State(k, v) : { dict : Dict(k, v), model : List((U8, U8)), snapshots : List(Snapshot_(k, v)) }

apply_op! : DictProbe.Shape(k, v), State(k, v), Op => State(k, v)
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
apply_op! = |shape, state, op|
	match op {
		Insert(k, v) => {
			key = key_of(shape, k)
			value = (shape.value)(v)
			{ dict: DictProbe.written!("insert", Bool.True, state.dict, |d| Dict.insert(d, key, value)), model: model_insert(state.model, k, v), snapshots: state.snapshots }
		}
		Remove(k) => {
			key = key_of(shape, k)
			{ dict: DictProbe.written!("remove", Bool.False, state.dict, |d| Dict.remove(d, key)), model: model_remove(state.model, k), snapshots: state.snapshots }
		}
		Clear => { dict: DictProbe.cleared!(state.dict), model: [], snapshots: state.snapshots }
		KeepIfGe(t) => {
			dict: Dict.keep_if(state.dict, |(_, v)| (shape.value_raw)(v) >= t),
			model: List.keep_if(state.model, |(_, v)| v >= t),
			snapshots: state.snapshots,
		}
		DropIfGe(t) => {
			dict: Dict.drop_if(state.dict, |(_, v)| (shape.value_raw)(v) >= t),
			model: List.drop_if(state.model, |(_, v)| v >= t),
			snapshots: state.snapshots,
		}
		MapAddWrap(c) => {
			dict: Dict.map(state.dict, |_k, v| (shape.value)((shape.value_raw)(v).plus_wrap(c))),
			model: List.map(state.model, |(k, v)| (k, v.plus_wrap(c))),
			snapshots: state.snapshots,
		}
		InsertAll(pairs) => {
			dict: Dict.insert_all(state.dict, Dict.from_list(shaped(shape, pairs))),
			model: model_insert_all(state.model, pairs),
			snapshots: state.snapshots,
		}
		RemoveAllKeys(keys) => {
			dict: Dict.remove_all(state.dict, Dict.from_list(List.map(keys, |k| (key_of(shape, k), 0)))),
			model: model_remove_all_keys(state.model, keys),
			snapshots: state.snapshots,
		}
		KeepSharedWith(pairs) => {
			dict: Dict.keep_shared(state.dict, Dict.from_list(shaped(shape, pairs))),
			model: model_keep_shared(state.model, pairs),
			snapshots: state.snapshots,
		}
		Reserve(extra) => {
			dict: Dict.reserve(state.dict, U8.to_u64(extra)),
			model: state.model,
			snapshots: state.snapshots,
		}
		Snapshot => {
			# Retaining the dict here makes the next mutating op run against a
			# shared backing store. Bound the retained set so long inputs stay
			# bounded in memory.
			kept = if List.len(state.snapshots) >= 8 {
				List.drop_first(state.snapshots, 1)
			} else {
				state.snapshots
			}
			{
				dict: state.dict,
				model: state.model,
				snapshots: List.concat(kept, [{ dict: state.dict, expected: sort_pairs(state.model) }]),
			}
		}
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
		owned = DictProbe.owned!(|| (shape.value)(raw)) + DictProbe.owned!(|| key_of(shape, raw))
		before = Star.live_alloc_count!()
		unique_overwrites!(shape, count, owned)
		DictProbe.settled!("unique overwrites", shape.name, before)
	} else {
		_ = Star.measure!("empty check", || Dict.insert(Dict.empty(), key_of(shape, 0), (shape.value)(0)))
		{}
	}
	{}
}

unique_overwrites! : DictProbe.Shape(k, v), U64, U64 => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
unique_overwrites! = |shape, count, owned| {
	raws = List.from_iter((0.U64).until(count).iter()).map(U64.to_u8_wrap)
	keys = raws.map(|r| key_of(shape, r))
	news = raws.map(|r| (shape.value)(r.plus_wrap(1)))
	var $ad = Dict.with_capacity(count)
	for r in raws {
		$ad = Dict.insert($ad, key_of(shape, r), (shape.value)(r))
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
	$ad = Dict.insert($ad, key_of(shape, 0), (shape.value)(255))
	if alias.get(key_of(shape, 0)) != Ok((shape.value)(1)) or $ad.get(key_of(shape, 0)) != Ok((shape.value)(255)) {
		crash "the overwrite (${shape.name}) corrupted a retained value"
	}
	if keys.len() != news.len() {
		crash "the prepared lists changed length"
	}
}

run! : DictProbe.Shape(k, v), List(Op) => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
run! = |shape, ops| {
	var $state = { dict: Dict.empty(), model: [], snapshots: [] }
	for op in ops {
		next = apply_op!(shape, $state, op)
		assert_agree(shape, next.dict, next.model)
		assert_snapshots(shape, next.snapshots)
		match op {
			Reserve(extra) => {
				if Dict.capacity(next.dict) < Dict.len(next.dict) + extra.to_u64() {
					crash "Dict.reserve (${shape.name}) left less room than it was asked for"
				}
			}
			_ => {}
		}
		$state = next
	}
	final = $state

	assert_agree(shape, final.dict, final.model)
	assert_snapshots(shape, final.snapshots)

	check_alloc_invariants!(shape, U64.min(64, ops.len()))
	DictProbe.check!(final.dict, shaped(shape, final.model), |v| (shape.value)((shape.value_raw)(v).plus_wrap(1)))
	len = Dict.len(final.dict)
	# A fold that ignores Break keeps counting after the halfway entry.
	if len >= 3 {
		ignored = Dict.fold(
			final.dict,
			0.U64,
			|n, k, v| match break_halfway(len)(n, k, v) {
				Continue(next) | Break(next) => next
			},
		)
		if ignored == expected_break(len) {
			crash "an ignored Break survived"
		}
		Star.mark!("mutant:ignored break")
	}
	match final.model.first() {
		Ok((k, v)) => {
			# A comparison of lengths alone would call these equal.
			changed = final.dict.insert(key_of(shape, k), (shape.value)(v.plus_wrap(1)))
			if Dict.len(changed) != len or Dict.is_eq(final.dict, changed) {
				crash "a length-only equality survived"
			}
			Star.mark!("mutant:length-only equality")
		}
		Err(_) => {}
	}
	if !final.snapshots.is_empty() {
		Star.mark!("retained")
	}
	check_match_get_then_insert!(shape, final.dict, final.model)
	Star.mark!(shape.name)
}

## `#13968`: `match d.get(k) { Ok(_) => ... ; Err(_) => d.insert(...) }` must not
## mutate `caller_alias` when `d.get` borrows `d`.
check_match_get_then_insert! : DictProbe.Shape(k, v), Dict(k, v), List((U8, U8)) => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
check_match_get_then_insert! = |shape, dict, model| {
	caller_alias = dict
	(probe_raw, new_val) = match model.first() {
		Ok((k, v)) => (k, v.plus_wrap(7))
		Err(_) => (0, 7)
	}
	probe_key = key_of(shape, probe_raw)
	after_hit = match dict.get(probe_key) {
		Ok(v) => dict.insert(probe_key, (shape.value)((shape.value_raw)(v).plus_wrap(7)))
		Err(_) => dict.insert(probe_key, (shape.value)(new_val))
	}
	absent_key = key_of(shape, 64)
	after_miss = match dict.get(absent_key) {
		Ok(_) => dict
		Err(_) => dict.insert(absent_key, (shape.value)(42))
	}
	assert_agree(shape, caller_alias, model)
	if Dict.get(after_hit, probe_key) != Ok((shape.value)(new_val)) or Dict.get(after_miss, absent_key) != Ok((shape.value)(42)) {
		crash "MatchGetThenInsert (${shape.name}) failed to update target entry"
	}
	if Dict.is_eq(caller_alias, after_miss) {
		crash "MatchGetThenInsert alias preservation check failed"
	}
	Star.mark!("match get then insert")
}

static_seed_dict : Dict(U8, U8)
static_seed_dict = Dict.from_list([(10, 100), (11, 101), (12, 102), (13, 103), (14, 104), (15, 105), (16, 106), (17, 107)])

check_extra_hardening! : U8 => {}
check_extra_hardening! = |seed| {
	# `#13722`: dead-binding and live-alias shared-dict mutation with `List(U64)` keys.
	d_list0 : Dict(List(U64), U8)
	d_list0 = Dict.empty().insert([1, 2], 10).insert([3, 4], 20)
	_dead_alias = d_list0
	d_list1 = d_list0.insert([1, 2], 99).insert([seed.to_u64() + 5, 6], 30).remove([3, 4])
	if d_list1.get([1, 2]) != Ok(99) or d_list1.get([3, 4]) != Err(KeyNotFound) or Dict.from_list(d_list1.to_list()) != d_list1 {
		crash "List(U64)-keyed Dict dead-binding mutation failed"
	}
	k_live = [seed.to_u64() + 10, 20]
	d_live = Dict.empty().insert(k_live, 1.U8).insert([30, 40], 2)
	kept_alias = d_live
	d_live_next = d_live.insert(k_live, 55)
	if kept_alias.get(k_live) != Ok(1) or d_live_next.get(k_live) != Ok(55) {
		crash "List(U64)-keyed Dict live-alias mutation drifted"
	}
	if kept_alias == d_live_next {
		crash "List(U64)-keyed Dict mutation went undetected"
	}

	# `#13748`: ZST `Dict({}, {})`.
	z0 : Dict({}, {})
	z0 = if (seed % 2 == 0) Dict.single({}, {}) else Dict.empty()
	z1 = z0.insert({}, {})
	if z1.len() != 1 or z1.get({}) != Ok({}) or z1.remove({}).len() != 0 {
		crash "ZST Dict({}, {}) failed"
	}

	# `RM+D` #3: >6-entry seed-0 static `Dict` constant branched into runtime churn.
	k_rt = 10 + (seed % 8)
	d_seeded = static_seed_dict.insert(20 + (seed % 4), seed).remove(k_rt).insert(k_rt, 240)
	if static_seed_dict.len() != 8 or static_seed_dict.get(k_rt) != Ok(100 + (seed % 8)) or Dict.from_list(d_seeded.to_list()) != d_seeded {
		crash "static seed-0 Dict constant failed runtime churn"
	}

	# `RM+D` #3: `Dict.with_capacity(24)` -> `remove_all`/`drop_if` -> `insert_all(d, d)`.
	d_cap : Dict(U64, U64)
	d_cap = Dict.with_capacity(24 + (seed % 4).to_u64()).insert(1, 10).insert(2, 20)
	d_ra = d_cap.remove_all(d_cap)
	d_di = d_cap.drop_if(|_| Bool.True)
	if !Dict.insert_all(d_ra, d_ra).is_empty() or !Dict.insert_all(d_di, d_di).is_empty() {
		crash "empty self insert_all after with_capacity(24) produced entries"
	}
	Star.mark!("list u64 keys")
	Star.mark!("zst dict")
	Star.mark!("static seed dict")
	Star.mark!("empty self insert_all")
}

test! : List(Op) => Fuzz.Outcome
test! = |ops| {
	if ops.len() > 40 {
		return Fuzz.reject
	}
	for op in ops {
		match op {
			InsertAll(pairs) | KeepSharedWith(pairs) if pairs.len() > 5 => return Fuzz.reject
			RemoveAllKeys(keys) if keys.len() > 5 => return Fuzz.reject
			_ => {}
		}
	}
	run!(DictProbe.numbers, ops)
	run!(DictProbe.strings, ops)
	run!(DictProbe.lists, ops)
	run!(DictProbe.nested, ops)
	check_extra_hardening!(ops.len().to_u8_wrap())
	DictProbe.check_growth!(ops.len() * 2)
	# Replay each operation against the state it started from.
	var $before = { dict: Dict.empty(), model: [], snapshots: [] }
	for op in ops {
		match op {
			Reserve(extra) => {
				if Dict.capacity($before.dict) < Dict.len($before.dict) + extra.to_u64() {
					Star.mark!("mutant:ignored reserve")
				}
			}
			# An exclusive cutoff keeps or drops a different set of entries.
			KeepIfGe(t) | DropIfGe(t) => {
				if $before.model.keep_if(|(_, v)| v > t).len() != $before.model.keep_if(|(_, v)| v >= t).len() {
					Star.mark!("mutant:exclusive cutoff")
				}
			}
			KeepSharedWith(pairs) if pairs.is_empty() and !$before.model.is_empty() => Star.mark!("mutant:empty intersection")
			_ => {}
		}
		if $before.model.any(|(k, _)| k == 63) {
			Star.mark!("highest key")
		}
		$before = { ..apply_op!(DictProbe.numbers, $before, op), snapshots: [] }
	}
	for op in ops {
		match op {
			InsertAll(_) => Star.mark!("union")
			KeepSharedWith(_) => Star.mark!("intersection")
			RemoveAllKeys(_) => Star.mark!("difference")
			MapAddWrap(_) => Star.mark!("map")
			KeepIfGe(_) | DropIfGe(_) => Star.mark!("filter")
			Clear => Star.mark!("clear")
			_ => {}
		}
	}
	Fuzz.keep
}

cases : List((Str, List(Op)))
cases = [
	("empty", []),
	("overwrite", [Insert(1, 2), Snapshot, Insert(1, 3), Reserve(8), Insert(2, 4), Remove(2)]),
	("combine", [Insert(1, 0), InsertAll([(1, 7), (1, 8), (2, 9), (3, 10)]), Snapshot, KeepSharedWith([(1, 8), (2, 0), (3, 10)]), RemoveAllKeys([3])]),
	("map-filter", [Insert(1, 255), Insert(2, 9), MapAddWrap(2), KeepIfGe(1), Snapshot, DropIfGe(10), Clear]),
	("growth", List.repeat(0.U8, 32).map_with_index(|_, i| Insert(i.to_u8_wrap(), i.to_u8_wrap()))),
	("remove-neighbors", [Insert(1, 1), Insert(2, 2), Insert(3, 3), Remove(2), Reserve(0), Insert(4, 4), RemoveAllKeys([1, 4]), Reserve(200)]),
	("keep-last", [Insert(1, 200), Insert(2, 3), KeepIfGe(100), Insert(3, 50), DropIfGe(100)]),
	("boundaries", [Insert(63, 7), Insert(0, 9), DropIfGe(9), KeepSharedWith([])]),
]

property = Fuzz.target_with!({
	examples: cases.map(|(name, values)| Fuzz.example({ name, revision: "1", make: || values })),
	name: "dictOps",
	generator: ops_gen,
	test!,
	show: Str.inspect,
}).with_goals(DictProbe.goals.concat(["unique overwrites", "retained", "union", "intersection", "difference", "map", "filter", "clear", "highest key", "match get then insert", "list u64 keys", "zst dict", "static seed dict", "empty self insert_all", "mutant:ignored break", "mutant:length-only equality", "mutant:ignored reserve", "mutant:exclusive cutoff", "mutant:empty intersection", "mutant:rebuilt table", "mutant:grew with room"]))

target = Star.suite([
	property,
	Bench.workload({
		name: "map across values",
		cases: DictProbe.sizes,
		setup: |n| List.repeat(0.U64, n).map_with_index(|_, i| (i, i)).fold(Dict.empty(), |d, (k, v)| d.insert(k, v)),
		run: |table| table.map(|_, v| v.plus_wrap(1)),
		max_growth: Linear,
	}),
	Bench.in_place({
		name: "remove drain",
		cases: DictProbe.sizes,
		setup: |n| List.from_iter((0.U64).until(n).iter()).fold(Dict.with_capacity(n), |d, i| d.insert(i, i)),
		update: |table| {
			n = table.len()
			var $d = table
			for i in (0.U64).until(n) {
				$d = $d.remove(i)
			}
			$d
		},
		max_growth: Linear,
	}),
	Bench.workload({
		name: "from_list",
		cases: DictProbe.sizes,
		setup: |n| List.from_iter((0.U64).until(n).iter()).map(|i| (i, i)),
		run: Dict.from_list,
		max_growth: Linear,
	}),
	Bench.workload({
		name: "insert_all",
		cases: DictProbe.sizes,
		setup: |n| {
			half = n // 2
			left = List.from_iter((0.U64).until(half).iter()).fold(Dict.with_capacity(half), |d, i| d.insert(i, i))
			right = List.from_iter(half.until(n).iter()).fold(Dict.with_capacity(n - half), |d, i| d.insert(i, i))
			(left, right)
		},
		run: |(left, right)| left.insert_all(right),
		max_growth: Linear,
	}),
	Bench.workload({
		name: "keep_shared",
		cases: DictProbe.sizes,
		setup: |n| {
			left = List.from_iter((0.U64).until(n).iter()).fold(Dict.with_capacity(n), |d, i| d.insert(i, i))
			right = List.from_iter((0.U64).until(n // 2).iter()).fold(Dict.with_capacity(n // 2), |d, i| d.insert(i * 2, i))
			(left, right)
		},
		run: |(left, right)| left.keep_shared(right),
		max_growth: Linear,
	}),
	Bench.workload({
		name: "remove_all",
		cases: DictProbe.sizes,
		setup: |n| {
			left = List.from_iter((0.U64).until(n).iter()).fold(Dict.with_capacity(n), |d, i| d.insert(i, i))
			right = List.from_iter((0.U64).until(n // 2).iter()).fold(Dict.with_capacity(n // 2), |d, i| d.insert(i * 2, i))
			(left, right)
		},
		run: |(left, right)| left.remove_all(right),
		max_growth: Linear,
	}),
])
