app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star

## Deliberate hash-collision oracle for `Dict`: every key hashes to 0 while
## equality compares `raw % 32`, forcing long Robin Hood probe chains across
## inserts, overwrites, backward-shift removals, `update`, `reserve`,
## `release_excess_capacity`, `clear`, and bulk operations with refcounted
## keys and values.

Key := { raw : U8, payload : Str, nested : List(Str) }.{
	is_eq : Key, Key -> Bool
	is_eq = |a, b| a.raw % 32 == b.raw % 32

	to_hash : Key, Hasher -> Hasher
	to_hash = |_, hasher| Hasher.write_u64(hasher, 0)
}

Val : { tag : U8, text : Str, items : List(Str) }

make_key : U8 -> Key
make_key = |raw| {
	payload = "dict-collision-key-${raw.to_str()}-padded-past-small"
	Key.{ raw, payload, nested: [payload, "extra-${raw.to_str()}-padded-past-small"] }
}

make_val : U8 -> Val
make_val = |tag| {
	text = "dict-collision-val-${tag.to_str()}-padded-past-small"
	{ tag, text, items: [text, "item-${tag.to_str()}-padded-past-small"] }
}

check_key : Key -> [Corrupt, Ok]
check_key = |k| {
	expected = "dict-collision-key-${k.raw.to_str()}-padded-past-small"
	if k.payload != expected or k.nested != [expected, "extra-${k.raw.to_str()}-padded-past-small"] {
		Corrupt
	} else {
		Ok
	}
}

check_val : Val -> [Corrupt, Ok]
check_val = |v| {
	expected = "dict-collision-val-${v.tag.to_str()}-padded-past-small"
	if v.text != expected or v.items != [expected, "item-${v.tag.to_str()}-padded-past-small"] {
		Corrupt
	} else {
		Ok
	}
}

Op : [Insert(U8, U8), Remove(U8), Update(U8, U8), Reserve(U64), Release, Clear, KeepBelow(U8), DropBelow(U8)]

Input : { initial : List((U8, U8)), capacity : U64, shared : Bool, ops : List(Op) }

op_gen : Fuzz.Generator(Op)
op_gen = Fuzz.map(
	{ kind: Fuzz.u8_in(0, 7), k: Fuzz.u8, v: Fuzz.u8, cap: Fuzz.u64_in(0, 80) }.Fuzz,
	|{ kind, k, v, cap }| match kind {
		0 => Insert(k, v)
		1 => Remove(k)
		2 => Update(k, v)
		3 => Reserve(cap)
		4 => Release
		5 => Clear
		6 => KeepBelow(k % 33)
		_ => DropBelow(k % 33)
	},
)

generator : Fuzz.Generator(Input)
generator = {
	initial: Fuzz.list(Fuzz.map2(Fuzz.u8, Fuzz.u8, |k, v| (k, v)), 48),
	capacity: Fuzz.u64_in(0, 80),
	shared: Fuzz.map(Fuzz.u8_in(0, 1), |b| b == 1),
	ops: Fuzz.list(op_gen, 24),
}.Fuzz

valid : Input -> Bool
valid = |input|
	input.initial.len() <= 48 and input.capacity <= 80 and input.ops.len() <= 24 and input.ops.all(
		|op| match op {
			Reserve(c) => c <= 80
			_ => Bool.True
		},
	)

Model : List((U8, U8))

model_find : Model, U8 -> Try(U8, [Missing])
model_find = |m, k|
	m.fold(Err(Missing), |acc, (mk, mv)| if (mk % 32 == k % 32) Ok(mv) else acc)

model_insert : Model, U8, U8 -> Model
model_insert = |m, k, v| {
	var $found = Bool.False
	var $out = []
	for (mk, mv) in m {
		if mk % 32 == k % 32 {
			$out = $out.append((k, v))
			$found = Bool.True
		} else {
			$out = $out.append((mk, mv))
		}
	}
	if ($found) $out else $out.append((k, v))
}

model_remove : Model, U8 -> Model
model_remove = |m, k| m.keep_if(|(mk, _)| mk % 32 != k % 32)

model_step : Model, Op -> Model
model_step = |m, op| match op {
	Insert(k, v) => model_insert(m, k, v)
	Remove(k) => model_remove(m, k)
	Update(k, v) => match model_find(m, k) {
		Ok(_) => model_insert(m, k, v)
		Err(_) => m
	}
	Reserve(_) | Release => m
	Clear => []
	KeepBelow(cut) => m.keep_if(|(mk, _)| mk % 32 < cut)
	DropBelow(cut) => m.drop_if(|(mk, _)| mk % 32 < cut)
}

Verdict : [Correct, WrongLen, WrongLookup, CorruptData, WrongOrder, CapacityTooSmall, CapacityRetained]

verify : Dict(Key, Val), Model -> Verdict
verify = |d, m| {
	if d.len() != m.len() or d.is_empty() != m.is_empty() {
		return WrongLen
	}
	if d.capacity() < d.len() {
		return CapacityTooSmall
	}
	for i in (0.U64).until(32) {
		k = i.to_u8_wrap()
		probe = make_key(k + 32)
		want = model_find(m, k)
		got = d.get(probe)
		if d.contains(probe) != want.is_ok() {
			return WrongLookup
		}
		match (want, got) {
			(Err(_), Err(_)) => {}
			(Ok(wv), Ok(gv)) => {
				if check_val(gv) != Ok {
					return CorruptData
				}
				if gv.tag != wv {
					return WrongLookup
				}
				if d.subscript(probe) != Ok(gv) {
					return WrongLookup
				}
			}
			_ => return WrongLookup
		}
	}
	entries = d.to_list()
	if entries.any(|(ek, ev)| check_key(ek) != Ok or check_val(ev) != Ok) {
		return CorruptData
	}
	if d.keys() != entries.map(|(ek, _)| ek) or d.values() != entries.map(|(_, ev)| ev) {
		return WrongOrder
	}
	if List.from_iter(d.iter()) != entries or List.from_iter(d.iter_rev()) != entries.rev() {
		return WrongOrder
	}
	if d.fold([], |acc, ek, ev| acc.append((ek, ev))) != entries {
		return WrongOrder
	}
	if d.fold_until([], |acc, ek, ev| Continue(acc.append((ek, ev)))) != entries {
		return WrongOrder
	}
	if m.len() > 0 {
		first_pair = d.fold_until([], |_, ek, ev| Break([(ek, ev)]))
		if first_pair != entries.take_first(1) {
			return WrongOrder
		}
	}
	Correct
}

run_op! : Dict(Key, Val), Model, Op, Bool => (Dict(Key, Val), Model)
run_op! = |dict, model, op, shared| {
	prev = if (shared) dict else Dict.empty()
	cap_before = dict.capacity()
	next_model = model_step(model, op)
	measured = Star.measure!(
		"op",
		|| match op {
			Insert(k, v) => dict.insert(make_key(k), make_val(v))
			Remove(k) => dict.remove(make_key(k.plus_wrap(32)))
			Update(k, v) => dict.update(make_key(k.plus_wrap(64)), |found| found.map_ok(|_| make_val(v)))
			Reserve(extra) => dict.reserve(extra)
			Release => dict.release_excess_capacity()
			Clear => dict.clear()
			KeepBelow(cut) => dict.keep_if(|(ek, _)| ek.raw % 32 < cut)
			DropBelow(cut) => dict.drop_if(|(ek, _)| ek.raw % 32 < cut)
		},
	)
	if measured.stats.exit_live_allocs > measured.stats.entry_live_allocs + 8 * next_model.len() + 64 {
		crash "dictCollisions op leaked allocations: ${Str.inspect(measured.stats)}"
	}
	if verify(measured.value, next_model) != Correct {
		crash "dictCollisions op ${Str.inspect(op)} failed verify: ${Str.inspect(verify(measured.value, next_model))}"
	}
	match op {
		Reserve(extra) => {
			if measured.value.capacity() < next_model.len() + extra or (!shared and measured.value.capacity() < cap_before) {
				crash "dictCollisions reserve shrank or fell short"
			}
			Star.mark!("reserve")
		}
		Release => {
			if measured.value.capacity() > cap_before or (next_model.is_empty() and measured.value.capacity() != 0) {
				crash "dictCollisions release_excess_capacity retained excess"
			}
			Star.mark!("release")
		}
		Clear => {
			if measured.value.capacity() != (if (shared) 0 else cap_before) {
				crash "dictCollisions clear unexpected capacity"
			}
			Star.mark!("clear")
		}
		Insert(_, _) => Star.mark!("insert")
		Remove(_) => Star.mark!("remove")
		Update(_, _) => Star.mark!("update")
		KeepBelow(_) => Star.mark!("keep_if")
		DropBelow(_) => Star.mark!("drop_if")
	}
	if shared {
		if verify(prev, model) != Correct {
			crash "dictCollisions op ${Str.inspect(op)} mutated retained alias"
		}
		Star.mark!("shared")
	} else {
		Star.mark!("unique")
	}
	(measured.value, next_model)
}

check_bulk! : Dict(Key, Val), Model => {}
check_bulk! = |dict, model| {
	from_iter = Dict.from_iter(dict.iter())
	from_list = Dict.from_list(dict.to_list())
	if from_iter != dict or dict != from_iter or from_list != dict or dict != from_list {
		crash "from_iter / from_list disagreed on collision dict"
	}
	# `#13968`: MatchGetThenInsert under hash collisions must leave `dict` unmutated.
	probe_k = make_key(5)
	mg = match dict.get(probe_k) {
		Ok(v) => dict.insert(probe_k, make_val(v.tag.plus_wrap(3)))
		Err(_) => dict.insert(probe_k, make_val(3))
	}
	if verify(dict, model) != Correct or mg.get(probe_k).is_err() {
		crash "MatchGetThenInsert corrupted collision dict or alias"
	}
	mapped = dict.map(|_, v| make_val(v.tag.plus_wrap(1)))
	if verify(mapped, model.map(|(k, v)| (k, v.plus_wrap(1)))) != Correct {
		crash "map corrupted collision dict"
	}
	extra = Dict.single(make_key(31), make_val(99))
	combined = dict.insert_all(extra)
	if verify(combined, model_insert(model, 31, 99)) != Correct {
		crash "insert_all corrupted collision dict"
	}
	kept = combined.keep_shared(extra)
	if verify(kept, [(31, 99)]) != Correct {
		crash "keep_shared corrupted collision dict"
	}
	removed = combined.remove_all(extra)
	if verify(removed, model_remove(model, 31)) != Correct {
		crash "remove_all corrupted collision dict"
	}
	joined = dict.join_map(|k, v| if (k.raw % 2 == 0) Dict.single(k, v) else Dict.empty())
	if verify(joined, model.keep_if(|(k, _)| k % 2 == 0)) != Correct {
		crash "join_map corrupted collision dict"
	}
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if !valid(input) {
		return Fuzz.reject
	}
	Star.expect_no_leaks!(
		|| {
			init_measured = Star.measure!(
				"initial",
				|| {
					var $d0 = Dict.with_capacity(input.capacity)
					for (k, v) in input.initial {
						$d0 = $d0.insert(make_key(k), make_val(v))
					}
					$d0
				},
			)
			var $dict = init_measured.value
			var $model = []
			for (k, v) in input.initial {
				$model = model_insert($model, k, v)
			}
			if $model.len() >= 8 {
				Star.mark!("long chain")
			}
			if $model.is_empty() {
				Star.mark!("empty")
			}
			if verify($dict, $model) != Correct {
				crash "initial dictCollisions failed verify"
			}
			for op in input.ops {
				($dict, $model) = run_op!($dict, $model, op, input.shared)
			}
			check_bulk!($dict, $model)
			check_coll_key_churn!(input.capacity % 3)
			match $model.first() {
				Ok((k, v)) => {
					key = make_key(k)
					corrupt_key = Key.{ raw: key.raw, payload: key.payload, nested: key.nested.drop_last(1) }
					if check_key(corrupt_key) != Corrupt {
						crash "corrupt key went undetected"
					}
					Star.mark!("mutant:lost payload")
					if verify($dict, model_insert($model, k, v.plus_wrap(1))) != WrongLookup {
						crash "wrong value went undetected"
					}
					Star.mark!("mutant:wrong value")
					if verify($dict.remove(key), $model) != WrongLen {
						crash "broken probe chain went undetected"
					}
					Star.mark!("mutant:broken probe chain")
					if input.shared and verify($dict.insert(key, make_val(v.plus_wrap(2))), $model) != WrongLookup {
						crash "mutated alias went undetected"
					}
					if input.shared {
						Star.mark!("mutant:changed alias")
					}
				}
				Err(_) => {}
			}
		},
	)
	Fuzz.keep
}

example : Str, Input -> Fuzz.Example(Input)
example = |name, input| Fuzz.example({ name, revision: "1", make: || input })

chain : List((U8, U8))
chain = List.from_iter((0.U64).until(32).iter().map(|i| (i.to_u8_wrap(), (i * 3).to_u8_wrap())))

property = Fuzz.target_with!({
	name: "dictCollisions",
	generator,
	examples: [
		example("empty", { initial: [], capacity: 0, shared: Bool.False, ops: [Insert(1, 2), Remove(1), Clear] }),
		example("overwrite and remove chain", { initial: chain, capacity: 0, shared: Bool.False, ops: [Insert(33, 99), Remove(0), Remove(16), Update(35, 77), Reserve(64), Release] }),
		example("shared chain", { initial: chain, capacity: 40, shared: Bool.True, ops: [Insert(64, 5), Remove(32), Update(33, 8), KeepBelow(16), DropBelow(4), Clear, Insert(7, 42)] }),
	],
	test!,
	show: Str.inspect,
}).with_goals([
	"empty",
	"long chain",
	"shared",
	"unique",
	"insert",
	"remove",
	"update",
	"reserve",
	"release",
	"clear",
	"keep_if",
	"drop_if",
	"mutant:lost payload",
	"mutant:wrong value",
	"mutant:broken probe chain",
	"mutant:changed alias",
	"collkey list u64 churn",
	"mutant:collkey wrong value",
])

## `RM+D` #3: Colliding custom key (`id % 3`) with `List(U64)` values under
## delete/reinsert churn and bidirectional `from_list`/`to_list` parity.
CollKey := { id : U64 }.{
	is_eq : CollKey, CollKey -> Bool
	is_eq = |a, b| a.id == b.id

	to_hash : CollKey, Hasher -> Hasher
	to_hash = |k, hasher| Hasher.write_u64(hasher, k.id % 3)
}

check_coll_key_churn! : U64 => {}
check_coll_key_churn! = |offset| {
	val_of = |id, step| [id + offset, step, id * 7 + step]
	var $d = Dict.single(CollKey.{ id: 0 }, val_of(0, 1))
	for i in (1.U64).until(12) {
		$d = $d.insert(CollKey.{ id: i }, val_of(i, 1))
	}
	# Delete every even key, forcing Robin Hood backward-shifts inside each % 3 chain.
	for i in (0.U64).until(6) {
		$d = $d.remove(CollKey.{ id: i * 2 })
	}
	# Reinsert half the deleted keys and overwrite surviving odd keys.
	$d = $d.insert(CollKey.{ id: 0 }, val_of(0, 2)).insert(CollKey.{ id: 4 }, val_of(4, 2)).insert(CollKey.{ id: 3 }, val_of(3, 2))
	alias = $d
	after_alias = $d.insert(CollKey.{ id: 5 }, val_of(5, 9)).remove(CollKey.{ id: 7 })
	if alias.get(CollKey.{ id: 5 }) != Ok(val_of(5, 1)) or alias.get(CollKey.{ id: 7 }) != Ok(val_of(7, 1)) {
		crash "CollKey churn mutated retained alias"
	}
	if after_alias.get(CollKey.{ id: 0 }) != Ok(val_of(0, 2)) or after_alias.get(CollKey.{ id: 4 }) != Ok(val_of(4, 2)) or after_alias.get(CollKey.{ id: 3 }) != Ok(val_of(3, 2)) or after_alias.get(CollKey.{ id: 5 }) != Ok(val_of(5, 9)) or after_alias.get(CollKey.{ id: 7 }) != Err(KeyNotFound) {
		crash "CollKey delete/reinsert churn lost or corrupted List(U64) value"
	}
	rebuilt = Dict.from_list(after_alias.to_list())
	if rebuilt != after_alias or after_alias != rebuilt {
		crash "CollKey Dict failed bidirectional from_list(to_list()) equality"
	}
	if rebuilt.insert(CollKey.{ id: 0 }, [999]) == after_alias {
		crash "CollKey wrong value went undetected"
	}
	Star.mark!("collkey list u64 churn")
	Star.mark!("mutant:collkey wrong value")
}

BenchKey := { id : U64 }.{
	is_eq : BenchKey, BenchKey -> Bool
	is_eq = |a, b| a.id == b.id

	to_hash : BenchKey, Hasher -> Hasher
	to_hash = |k, hasher| Hasher.write_u64(hasher, k.id // 8)
}

target = Star.suite([
	property,
	Bench.workload({
		name: "clustered collision inserts",
		cases: [128.U64, 256, 512, 1024, 2048, 4096],
		setup: |n| List.from_iter((0.U64).until(n).iter().map(|id| (BenchKey.{ id }, id))),
		run: |pairs| pairs.fold(Dict.empty(), |d, (k, v)| d.insert(k, v)),
		max_growth: Linear,
	}),
	Bench.in_place({
		name: "clustered collision remove drain",
		cases: [128.U64, 256, 512, 1024, 2048, 4096],
		setup: |n| List.from_iter((0.U64).until(n).iter()).fold(Dict.with_capacity(n), |d, id| d.insert(BenchKey.{ id }, id)),
		update: |d| {
			n = d.len()
			var $out = d
			for id in (0.U64).until(n) {
				$out = $out.remove(BenchKey.{ id })
			}
			$out
		},
		max_growth: Linear,
	}),
])
