app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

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
## where in-place bucket shifting is most fragile.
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
Alias : { dict : Dict(U16, U8), expected : List((U16, U8)) }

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

check_aliases : List(Alias) -> {}
check_aliases = |aliases| {
	for alias in aliases {
		if Dict.len(alias.dict) != List.len(alias.expected) {
			crash "a retained Dict alias changed length after later inserts"
		}
		if sort_pairs(Dict.to_list(alias.dict)) != alias.expected {
			crash "a retained Dict alias changed contents after later inserts"
		}
		for (k, v) in alias.expected {
			if Dict.get(alias.dict, k) != Ok(v) {
				crash "a retained Dict alias lost a key after later inserts"
			}
		}
	}
	{}
}

State : { dict : Dict(U16, U8), model : List((U16, U8)), aliases : List(Alias) }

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

apply : State, Step -> State
apply = |state, step|
	match step {
		Put(k, v) => {
			dict: Dict.insert(state.dict, k, v),
			model: model_put(state.model, k, v),
			aliases: state.aliases,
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

assert_live : State -> {}
assert_live = |state| {
	if Dict.len(state.dict) != List.len(state.model) {
		crash "Dict.len disagreed with the reference model"
	}
	if sort_pairs(Dict.to_list(state.dict)) != sort_pairs(state.model) {
		crash "Dict.to_list disagreed with the reference model"
	}
	for (k, v) in state.model {
		if Dict.get(state.dict, k) != Ok(v) {
			crash "Dict.get lost a key that the reference model still holds"
		}
	}
	if Dict.capacity(state.dict) < Dict.len(state.dict) {
		crash "Dict.capacity reported less room than the dictionary's own length"
	}
	{}
}

## A pre-sized unique overwrite must allocate nothing. A retained
## snapshot must stay intact when the next insert changes the live value.
check_alloc_invariants! : U64 => {}
check_alloc_invariants! = |count| {
	if count > 0 {
		var $ad = Dict.with_capacity(count)
		var $ai = 0
		while $ai < count {
			$ad = Dict.insert($ad, U64.to_u16_wrap($ai), U64.to_u8_wrap($ai))
			$ai = $ai + 1
		}

		measurement = Star.start_measure!("unique overwrites")
		var $bi = 0
		while $bi < count {
			$ad = Dict.insert($ad, U64.to_u16_wrap($bi), U64.to_u8_wrap($bi + 1))
			$bi = $bi + 1
		}
		if !DictProbe.no_traffic(measurement.finish!()) {
			crash "a pre-sized overwrite allocated"
		}
		# Alias the dict, then confirm the next insert copies instead of
		# mutating the shared backing store.
		alias = $ad
		$ad = Dict.insert($ad, 0.U16, 255)
		if alias.get(0.U16) != Ok(1) or $ad.get(0.U16) != Ok(255) {
			crash "the overwrite corrupted a retained value"
		}
	}
	{}
}

Input : { initial : U16, ops : List(Step) }

test! : Input => Fuzz.Outcome
test! = |{ initial, ops }| {
	if initial > 256 or ops.len() > 400 {
		return Fuzz.reject
	}
	# A typed count keeps the growth example compact. Build a table at
	# runtime, then interleave generated snapshots, writes and reserves.
	steps = List.repeat(0.U8, initial.to_u64()).map_with_index(|_, i| Put(i.to_u16_wrap(), i.to_u8_wrap())).concat(ops)
	final = List.fold(
		steps,
		{ dict: Dict.empty(), model: [], aliases: [] },
		|state, step| {
			next = apply(state, step)
			check_aliases(next.aliases)
			next
		},
	)

	assert_live(final)
	check_aliases(final.aliases)

	# One last stress: insert every model key again into a dict that is still
	# aliased by the retained snapshots, then re-verify every alias.
	reinserted = List.fold(final.model, final.dict, |d, (k, v)| Dict.insert(d, k, v.plus_wrap(1)))
	bumped = final.model.map(|(k, v)| (k, v.plus_wrap(1)))
	if DictProbe.inspect(reinserted, bumped) != Valid {
		crash "re-inserting existing keys lost a key or kept a stale value"
	}
	check_aliases(final.aliases)
	if !final.model.is_empty() {
		if DictProbe.inspect(final.dict, bumped) != Value {
			crash "ignored re-inserts survived"
		}
		Star.mark!("mutant:ignored reinsert")
	}

	# Replay with a reserve that loses the oldest entry. The final comparison
	# must notice whenever no later write restores that key.
	lossy = List.fold(
		steps,
		{ dict: Dict.empty(), model: [], aliases: [] },
		|state, step| {
			next = apply(state, step)
			match (step, state.model.first()) {
				(Reserve(_), Ok((k, _))) => { ..next, dict: Dict.remove(next.dict, k) }
				_ => next
			}
		},
	)
	if DictProbe.inspect(lossy.dict, final.model) != Valid {
		Star.mark!("mutant:reserve lost entry")
	}

	check_alloc_invariants!(U64.min(64, steps.len()))
	DictProbe.check_growth!(steps.len())
	DictProbe.check!(final.dict, final.model, |v| v.plus_wrap(1))
	if !final.aliases.is_empty() {
		Star.mark!("retained")
	}
	if final.model.len() > 128 {
		Star.mark!("growth")
	}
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
}).with_goals(DictProbe.goals.concat(["unique overwrites", "retained", "growth", "reserve", "release", "mutant:ignored reinsert", "mutant:reserve lost entry"]))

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
