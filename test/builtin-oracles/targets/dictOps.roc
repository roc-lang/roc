app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import DictProbe
import pf.Bench

## Differential model checker for the Dict builtin surface, including the
## new `subscript`/`fold_until` (roc-lang/roc#10735). A bounded sequence of
## operations is decoded from the fuzzer bytes and applied to both a real
## `Dict` and a reference model -- an insertion-order, last-write-wins
## `List((U8, U8))` maintained entirely in this file. After every operation
## the two are checked for agreement.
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

assert_agree : Dict(U8, U8), List((U8, U8)) -> {}
assert_agree = |dict, model| {
	if Dict.len(dict) != List.len(model) {
		crash "Dict.len disagreed with the reference model"
	}
	if Dict.is_empty(dict) != List.is_empty(model) {
		crash "Dict.is_empty disagreed with the reference model"
	}
	if sort_pairs(Dict.to_list(dict)) != sort_pairs(model) {
		crash "Dict.to_list disagreed with the reference model"
	}

	var $key = 0
	while $key <= 63 {
		k = U64.to_u8_wrap($key)
		if Dict.contains(dict, k) != model_contains(model, k) {
			crash "Dict.contains disagreed with the reference model"
		}
		if Dict.get(dict, k) != model_get(model, k) {
			crash "Dict.get disagreed with the reference model"
		}
		if Dict.subscript(dict, k) != Dict.get(dict, k) {
			crash "Dict.subscript disagreed with Dict.get"
		}
		$key = $key + 1
	}

	fold_sum = Dict.fold(dict, 0.U8, |acc, _k, v| acc.plus_wrap(v))
	fold_until_sum = Dict.fold_until(dict, 0.U8, |acc, _k, v| Continue(acc.plus_wrap(v)))
	if fold_sum != fold_until_sum {
		crash "Dict.fold and Dict.fold_until (never breaking) disagreed"
	}
	if Dict.fold_until(dict, 0.U64, break_halfway(Dict.len(dict))) != expected_break(Dict.len(dict)) {
		crash "Dict.fold_until did not stop at its first Break"
	}

	rebuilt = Dict.from_list(Dict.to_list(dict))
	if !Dict.is_eq(dict, rebuilt) {
		crash "Dict.is_eq was not reflexive against a structurally rebuilt copy"
	}
	match model.first() {
		Ok((k, v)) => {
			# Same length, one different value or one different key.
			if Dict.is_eq(dict, rebuilt.insert(k, v.plus_wrap(1))) or Dict.is_eq(dict, rebuilt.remove(k).insert(64, v)) {
				crash "Dict.is_eq accepted a dictionary with a different entry"
			}
		}
		Err(_) => {}
	}

	if Dict.capacity(dict) < Dict.len(dict) {
		crash "Dict.capacity reported less room than the dictionary's own length"
	}

	{}
}

## Count visited entries and break, with a distinct result, once half have
## been seen. Ignoring the Break would keep counting past it.
break_halfway : U64 -> (U64, U8, U8 -> [Continue(U64), Break(U64)])
break_halfway = |len| |n, _k, _v| if n == len // 2 Break(n + 1000) else Continue(n + 1)

expected_break : U64 -> U64
expected_break = |len| if len == 0 0 else len // 2 + 1000

Snapshot_ : { dict : Dict(U8, U8), expected : List((U8, U8)) }

## Re-check every retained copy of the dict. These were captured before later
## mutations ran, so any drift means an operation wrote through a shared
## backing store instead of copying it.
assert_snapshots : List(Snapshot_) -> {}
assert_snapshots = |snapshots| {
	for snapshot in snapshots {
		if Dict.len(snapshot.dict) != List.len(snapshot.expected) {
			crash "a retained Dict snapshot changed length after later operations"
		}
		if sort_pairs(Dict.to_list(snapshot.dict)) != snapshot.expected {
			crash "a retained Dict snapshot changed contents after later operations"
		}
		for (k, v) in snapshot.expected {
			if Dict.get(snapshot.dict, k) != Ok(v) {
				crash "a retained Dict snapshot lost a key after later operations"
			}
		}
	}
	{}
}

State : { dict : Dict(U8, U8), model : List((U8, U8)), snapshots : List(Snapshot_) }

apply_op : State, Op -> State
apply_op = |state, op|
	match op {
		Insert(k, v) => { dict: Dict.insert(state.dict, k, v), model: model_insert(state.model, k, v), snapshots: state.snapshots }
		Remove(k) => { dict: Dict.remove(state.dict, k), model: model_remove(state.model, k), snapshots: state.snapshots }
		Clear => { dict: Dict.clear(state.dict), model: [], snapshots: state.snapshots }
		KeepIfGe(t) => {
			dict: Dict.keep_if(state.dict, |(_, v)| v >= t),
			model: List.keep_if(state.model, |(_, v)| v >= t),
			snapshots: state.snapshots,
		}
		DropIfGe(t) => {
			dict: Dict.drop_if(state.dict, |(_, v)| v >= t),
			model: List.drop_if(state.model, |(_, v)| v >= t),
			snapshots: state.snapshots,
		}
		MapAddWrap(c) => {
			dict: Dict.map(state.dict, |_k, v| v.plus_wrap(c)),
			model: List.map(state.model, |(k, v)| (k, v.plus_wrap(c))),
			snapshots: state.snapshots,
		}
		InsertAll(pairs) => {
			dict: Dict.insert_all(state.dict, Dict.from_list(pairs)),
			model: model_insert_all(state.model, pairs),
			snapshots: state.snapshots,
		}
		RemoveAllKeys(keys) => {
			dict: Dict.remove_all(state.dict, Dict.from_list(List.map(keys, |k| (k, 0)))),
			model: model_remove_all_keys(state.model, keys),
			snapshots: state.snapshots,
		}
		KeepSharedWith(pairs) => {
			dict: Dict.keep_shared(state.dict, Dict.from_list(pairs)),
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

## A pre-sized unique overwrite must allocate nothing. A retained
## snapshot must stay intact when the next insert changes the live value.
check_alloc_invariants! : U64 => {}
check_alloc_invariants! = |count| {
	if count > 0 {
		var $ad = Dict.with_capacity(count)
		var $ai = 0
		while $ai < count {
			$ad = Dict.insert($ad, U64.to_u8_wrap($ai), U64.to_u8_wrap($ai))
			$ai = $ai + 1
		}

		measurement = Star.start_measure!("unique overwrites")
		var $bi = 0
		while $bi < count {
			$ad = Dict.insert($ad, U64.to_u8_wrap($bi), U64.to_u8_wrap($bi + 1))
			$bi = $bi + 1
		}
		if !DictProbe.no_traffic(measurement.finish!()) {
			crash "a pre-sized overwrite allocated"
		}
		# Alias the dict, then confirm the next insert copies instead of
		# mutating the shared backing store.
		alias = $ad
		$ad = Dict.insert($ad, 0.U8, 255)
		if alias.get(0.U8) != Ok(1) or $ad.get(0.U8) != Ok(255) {
			crash "the overwrite corrupted a retained value"
		}
	}
	{}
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
	final = List.fold(
		ops,
		{ dict: Dict.empty(), model: [], snapshots: [] },
		|state, op| {
			next = apply_op(state, op)
			assert_agree(next.dict, next.model)
			assert_snapshots(next.snapshots)
			match op {
				Reserve(extra) => {
					if Dict.capacity(next.dict) < Dict.len(next.dict) + extra.to_u64() {
						crash "Dict.reserve left less room than it was asked for"
					}
				}
				_ => {}
			}
			next
		},
	)

	assert_agree(final.dict, final.model)
	assert_snapshots(final.snapshots)

	check_alloc_invariants!(U64.min(64, ops.len()))
	DictProbe.check_growth!(ops.len() * 2)
	DictProbe.check!(final.dict, final.model, |v| v.plus_wrap(1))
	len = Dict.len(final.dict)
	# A fold that ignores Break keeps counting after the halfway entry.
	if len >= 2 {
		ignored = Dict.fold(final.dict, 0.U64, |n, k, v| match break_halfway(len)(n, k, v) {
			Continue(next) | Break(next) => next
		})
		if ignored == expected_break(len) {
			crash "an ignored Break survived"
		}
		Star.mark!("mutant:ignored break")
	}
	match final.model.first() {
		Ok((k, v)) => {
			# A comparison of lengths alone would call these equal.
			changed = final.dict.insert(k, v.plus_wrap(1))
			if Dict.len(changed) != len or Dict.is_eq(final.dict, changed) {
				crash "a length-only equality survived"
			}
			Star.mark!("mutant:length-only equality")
		}
		Err(_) => {}
	}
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
		$before = { ..apply_op($before, op), snapshots: [] }
	}
	if !final.snapshots.is_empty() {
		Star.mark!("retained")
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
}).with_goals(DictProbe.goals.concat(["unique overwrites", "retained", "union", "intersection", "difference", "map", "filter", "clear", "highest key", "mutant:ignored break", "mutant:length-only equality", "mutant:ignored reserve", "mutant:exclusive cutoff", "mutant:empty intersection"]))

target = Star.suite([
	property,
	Bench.workload({
		name: "map across values",
		cases: DictProbe.sizes,
		setup: |n| List.repeat(0.U64, n).map_with_index(|_, i| (i, i)).fold(Dict.empty(), |d, (k, v)| d.insert(k, v)),
		run: |table| table.map(|_, v| v.plus_wrap(1)),
		max_growth: Linear,
	}),
])
