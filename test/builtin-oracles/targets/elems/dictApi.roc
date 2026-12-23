app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import DictModel
import OraclePolicy

## Differential checker for the whole `Dict` surface over three storage
## shapes: `Dict(U8, U8)`, `Dict(Str, List(Str))` and
## `Dict(Str, Dict(Str, List(Str)))`. One generated operation sequence runs
## against every shape and against the linear reference in `DictModel`.
##
## After every operation the checker compares the exact entry order through
## `to_list`, `keys`, `values`, `iter`, `iter_rev`, `fold` and `fold_until`;
## membership through `get`, `subscript` and `contains`; equality and hash
## consistency with a copy built in reverse order; and `to_inspect` against
## an independent rendering. A shared run retains the previous version and
## rechecks it. Each operation is also replayed on a freshly built table,
## unique or shared, where the live allocation count must return to its
## baseline once the statement's values are dropped, and where an insert,
## remove or update of a uniquely owned table with room allocates nothing
## and frees exactly the entry it replaces.
Alter : [Put(U8), Erase, Bump, Default(U8)]

Op : [
	Insert(U8, U8),
	Remove(U8),
	Update(U8, Alter),
	Clear,
	Reserve(U8),
	Release,
	KeepIfGe(U8),
	DropIfGe(U8),
	MapAdd(U8),
	JoinMap(U8),
	InsertAll(List((U8, U8))),
	KeepShared(List((U8, U8))),
	RemoveAll(List(U8)),
	FromList(List((U8, U8)), U8),
	FromIter(List((U8, U8)), U8),
	Single(U8, U8),
	WithCapacity(U8),
	Empty,
]

Input : { initial : List((U8, U8)), shared : Bool, stop : U8, ops : List(Op) }

key_gen : Fuzz.Generator(U8)
key_gen = Fuzz.u8_in(0, 31)

pair_gen : Fuzz.Generator((U8, U8))
pair_gen = Fuzz.map2(key_gen, Fuzz.u8, |k, v| (k, v))

pairs_gen : Fuzz.Generator(List((U8, U8)))
pairs_gen = Fuzz.list(pair_gen, 8)

alter_gen : Fuzz.Generator(Alter)
alter_gen = Fuzz.map2(
	Fuzz.u8_in(0, 3),
	Fuzz.u8,
	|kind, v|
		match kind {
			0 => Put(v)
			1 => Erase
			2 => Bump
			_ => Default(v)
		},
)

op_gen : Fuzz.Generator(Op)
op_gen = |state0| {
	{ value: kind, state: s0 } = state0.u64_in_inclusive_range(0, 21)
	{ value: k, state: s1 } = key_gen(s0)
	{ value: v, state: s2 } = Fuzz.u8(s1)
	match kind {
		0 | 1 | 2 => { value: Insert(k, v), state: s2 }
		3 | 4 => { value: Remove(k), state: s2 }
		5 | 6 | 7 => {
			{ value: alter, state: s3 } = alter_gen(s2)
			{ value: Update(k, alter), state: s3 }
		}
		8 => { value: Clear, state: s2 }
		9 => { value: Reserve(v), state: s2 }
		10 => { value: Release, state: s2 }
		11 => { value: KeepIfGe(v), state: s2 }
		12 => { value: DropIfGe(v), state: s2 }
		13 => { value: MapAdd(v), state: s2 }
		14 => { value: JoinMap(v), state: s2 }
		15 | 16 | 17 => {
			{ value: pairs, state: s3 } = pairs_gen(s2)
			op = match kind {
				15 => InsertAll(pairs)
				16 => KeepShared(pairs)
				_ => FromList(pairs, v)
			}
			{ value: op, state: s3 }
		}
		18 => {
			{ value: keys, state: s3 } = Fuzz.list(key_gen, 8)(s2)
			{ value: RemoveAll(keys), state: s3 }
		}
		19 => {
			{ value: pairs, state: s3 } = pairs_gen(s2)
			{ value: FromIter(pairs, v % 33), state: s3 }
		}
		20 => { value: Single(k, v), state: s2 }
		_ => { value: if (v % 4 == 0) Empty else WithCapacity(v), state: s2 }
	}
}

generator : Fuzz.Generator(Input)
generator = {
	initial: pairs_gen,
	shared: Fuzz.map(Fuzz.u8_in(0, 1), |n| n == 1),
	stop: Fuzz.u8,
	ops: Fuzz.list(op_gen, 24),
}.Fuzz

valid : Input -> Bool
valid = |input|
	input.initial.len() <= 32 and input.ops.len() <= 32 and input.ops.all(
		|op| match op {
			InsertAll(pairs) | KeepShared(pairs) | FromList(pairs, _) | FromIter(pairs, _) => pairs.len() <= 32 and pairs.all(|(k, _)| k < 32)
			RemoveAll(keys) => keys.len() <= 32 and keys.all(|k| k < 32)
			Insert(k, _) | Remove(k) | Update(k, _) | Single(k, _) => k < 32
			_ => Bool.True
		},
	) and input.initial.all(|(k, _)| k < 32)

label : Op -> Str
label = |op|
	match op {
		Insert(_, _) => "insert"
		Remove(_) => "remove"
		Update(_, _) => "update"
		Clear => "clear"
		Reserve(_) => "reserve"
		Release => "release"
		KeepIfGe(_) => "keep_if"
		DropIfGe(_) => "drop_if"
		MapAdd(_) => "map"
		JoinMap(_) => "join_map"
		InsertAll(_) => "insert_all"
		KeepShared(_) => "keep_shared"
		RemoveAll(_) => "remove_all"
		FromList(_, _) => "from_list"
		FromIter(_, _) => "from_iter"
		Single(_, _) => "single"
		WithCapacity(_) => "with_capacity"
		Empty => "empty"
	}

## The reference result of each operation, from the linear model alone.
reference : DictModel.Model, Op -> DictModel.Model
reference = |m, op|
	match op {
		Insert(k, v) => DictModel.insert(m, k, v)
		Remove(k) => DictModel.remove(m, k)
		Update(k, alter) =>
			match (DictModel.find(m, k), alter) {
				(Ok(_), Put(v)) => DictModel.insert(m, k, v)
				(Ok(_), Erase) => DictModel.remove(m, k)
				(Ok(x), Bump) => DictModel.insert(m, k, x.plus_wrap(1))
				(Ok(_), Default(_)) => m
				(Err(_), Put(v)) => m.append((k, v))
				(Err(_), Default(v)) => m.append((k, v))
				(Err(_), Erase) => m
				(Err(_), Bump) => m
			}
		Clear | Empty | WithCapacity(_) => []
		Reserve(_) | Release => m
		KeepIfGe(t) => m.keep_if(|(_, v)| v >= t)
		DropIfGe(t) => m.drop_if(|(_, v)| v >= t)
		MapAdd(c) => m.map(|(k, v)| (k, v.plus_wrap(c).plus_wrap(k)))
		JoinMap(c) =>
			m.fold(
				[],
				|acc, (k, v)|
					if k % 3 == c % 3 {
						acc
					} else {
						DictModel.insert(DictModel.insert(acc, k, v), (k + (c % 32)) % 32, v.plus_wrap(1))
					},
			)
		InsertAll(pairs) => DictModel.from_pairs(pairs).fold(m, |acc, (k, v)| DictModel.insert(acc, k, v))
		KeepShared(pairs) => {
			other = DictModel.from_pairs(pairs)
			m.keep_if(|(k, v)| DictModel.find(other, k) == Ok(v))
		}
		RemoveAll(keys) => DictModel.distinct(keys).fold(m, DictModel.remove)
		FromList(pairs, _) => DictModel.from_pairs(pairs)
		FromIter(pairs, cutoff) => DictModel.from_pairs(pairs.keep_if(|(k, _)| k < cutoff))
		Single(k, v) => [(k, v)]
	}

## Every key and value an operation needs, built before its measured
## region. `held` reads every field before and after the region, so each
## stays alive through it, the region frees only what the operation itself
## releases, and an operation that writes through a shared argument shows.
Prepared(k, v) : { key : k, value : v, other : Dict(k, v), keys : Dict(k, {}), pairs : List((k, v)), alias : List((k, v)) }

## Store prepared pairs as a unique list, a list shared with a retained
## alias, a seamless slice with a nonzero offset, or a list with spare
## capacity.
stored : List((k, v)), (k, v), U8 -> { pairs : List((k, v)), alias : List((k, v)) }
stored = |pairs, filler, storage|
	match storage % 4 {
		0 => { pairs, alias: [] }
		1 => { pairs, alias: pairs }
		2 => { pairs: [filler].concat(pairs).drop_first(1), alias: [] }
		_ => { pairs: pairs.fold(List.with_capacity(pairs.len() + 8), |acc, pair| acc.append(pair)), alias: [] }
	}

prepare : DictModel.Shape(k, v), Op -> Prepared(k, v)
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
prepare = |shape, op| {
	pair = |(k, v)| ((shape.key)(k), (shape.value)(v))
	base = |k, v| { key: (shape.key)(k), value: (shape.value)(v), other: Dict.empty(), keys: Dict.empty(), pairs: [], alias: [] }
	match op {
		Insert(k, v) | Single(k, v) => base(k, v)
		Remove(k) => base(k, 0)
		Update(k, Put(v)) | Update(k, Default(v)) => base(k, v)
		Update(k, _) => base(k, 0)
		InsertAll(pairs) | KeepShared(pairs) => { ..base(0, 0), other: Dict.from_list(pairs.map(pair)) }
		RemoveAll(keys) => { ..base(0, 0), keys: Dict.from_list(keys.map(|k| ((shape.key)(k), {}))) }
		FromList(pairs, storage) => {
			{ pairs: list, alias } = stored(pairs.map(pair), pair((31, 0)), storage)
			{ ..base(0, 0), pairs: list, alias }
		}
		FromIter(pairs, _) => { ..base(0, 0), pairs: pairs.map(pair) }
		_ => base(0, 0)
	}
}

held : DictModel.Shape(k, v), Prepared(k, v) -> U64
held = |shape, p| (shape.key_raw)(p.key).to_u64() + (shape.value_raw)(p.value).to_u64() + p.other.len() + p.keys.len() + p.pairs.len() + p.alias.len()

## The alteration `Dict.update` receives. `Bump` derives its result from
## the current value, so calling it twice is visible; it crashes when it
## sees a value other than the one the model holds.
alterer : DictModel.Shape(k, v), Prepared(k, v), Alter, Try(U8, [KeyNotFound]) -> (Try(v, [Missing]) -> Try(v, [Missing]))
alterer = |shape, p, alter, current|
	match alter {
		Put(_) => |_| Ok(p.value)
		Erase => |_| Err(Missing)
		Bump => |found|
			match (found, current) {
				(Ok(x), Ok(raw)) if (shape.value_raw)(x) == raw => Ok((shape.value)(raw.plus_wrap(1)))
				(Err(Missing), Err(_)) => Err(Missing)
				_ => crash "Dict.update passed the alteration the wrong current value"
			}
		Default(_) => |found|
			match found {
				Ok(x) => Ok(x)
				Err(Missing) => Ok(p.value)
			}
	}

apply : DictModel.Shape(k, v), DictModel.Model, Dict(k, v), Prepared(k, v), Op -> Dict(k, v)
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool]
apply = |shape, model, dict, p, op|
	match op {
		Insert(_, _) => dict.insert(p.key, p.value)
		Remove(_) => dict.remove(p.key)
		Update(k, alter) => dict.update(p.key, alterer(shape, p, alter, DictModel.find(model, k)))
		Clear => dict.clear()
		Reserve(n) => dict.reserve(n.to_u64())
		Release => dict.release_excess_capacity()
		KeepIfGe(t) => dict.keep_if(|(_, v)| (shape.value_raw)(v) >= t)
		DropIfGe(t) => dict.drop_if(|(_, v)| (shape.value_raw)(v) >= t)
		MapAdd(c) => dict.map(|k, v| (shape.value)((shape.value_raw)(v).plus_wrap(c).plus_wrap((shape.key_raw)(k))))
		JoinMap(c) =>
			dict.join_map(
				|k, v| {
					rk = (shape.key_raw)(k)
					if rk % 3 == c % 3 {
						Dict.empty()
					} else {
						Dict.from_list([(k, v), ((shape.key)((rk + (c % 32)) % 32), (shape.value)((shape.value_raw)(v).plus_wrap(1)))])
					}
				},
			)
		InsertAll(_) => dict.insert_all(p.other)
		KeepShared(_) => dict.keep_shared(p.other)
		RemoveAll(_) => dict.remove_all(p.keys)
		FromList(_, _) => Dict.from_list(p.pairs)
		FromIter(_, cutoff) => Dict.from_iter(p.pairs.iter().keep_if(|(k, _)| (shape.key_raw)(k) < cutoff))
		Single(_, _) => Dict.single(p.key, p.value)
		WithCapacity(n) => Dict.with_capacity(n.to_u64())
		Empty => Dict.empty()
	}

Capacity : [Correct, TooSmall, Grew, Retained, LostCapacity]

## A reserve on a unique table keeps the room it had; a reserve that has to
## copy a shared table sizes the copy for what was asked, as `List.reserve`
## does, so only the request bounds it.
check_capacity : Op, Bool, U64, U64, U64 -> Capacity
check_capacity = |op, shared, before, after, len| {
	if after < len {
		return TooSmall
	}
	match op {
		Reserve(extra) if after < len + extra.to_u64() or (!shared and after < before) => TooSmall
		WithCapacity(n) if after < n.to_u64() => TooSmall
		Release if after > before => Grew
		Release if len == 0 and after != 0 => Retained
		Clear if after != cleared_capacity(shared, before) => LostCapacity
		_ => Correct
	}
}

## Linear allocation and byte ceilings for an operation over `work`
## entries, which may build new values in callbacks. An operation that
## changes nothing must not allocate at all.
Cost : [Correct, OverBudget, Copied]

cost : U64, U64, Star.Stats, Bool -> Cost
cost = |work, reserved, stats, no_change|
	if no_change and (stats.allocs + stats.reallocs > 0 or stats.requested_bytes > 0) {
		Copied
	} else if stats.allocs + stats.reallocs > 16 * work + 32 or stats.requested_bytes > 4096 + 1024 * (work + reserved) {
		OverBudget
	} else {
		Correct
	}

## The operations whose argument key is absent and whose result is the
## unchanged input. They must not allocate, unique or shared.
unchanged : DictModel.Model, Op -> Bool
unchanged = |m, op|
	match op {
		Remove(k) => !DictModel.present(m, k)
		Update(k, Erase) | Update(k, Bump) => !DictModel.present(m, k)
		_ => Bool.False
	}

verify! : DictModel.Shape(k, v), Dict(k, v), DictModel.Model, U8 => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool, v.to_hash : v, Hasher -> Hasher]
verify! = |shape, dict, model, stop| {
	n = model.len()
	if dict.len() != n or dict.is_empty() != model.is_empty() {
		crash "Dict.len or Dict.is_empty (${shape.name}) disagreed with the model"
	}
	if dict.capacity() < n {
		crash "Dict.capacity (${shape.name}) is below the length"
	}
	actual = DictModel.observe(shape, dict)
	keys = dict.keys().map(shape.key_raw)
	values = dict.values().map(shape.value_raw)
	reason = DictModel.judge(model, actual, keys, values)
	if reason != Correct {
		crash "Dict (${shape.name}) ${Str.inspect(reason)}: expected ${Str.inspect(model)}, to_list ${Str.inspect(actual)}, keys ${Str.inspect(keys)}, values ${Str.inspect(values)}"
	}
	forward = List.from_iter(dict.iter()).map(|(k, v)| ((shape.key_raw)(k), (shape.value_raw)(v)))
	backward = List.from_iter(dict.iter_rev()).map(|(k, v)| ((shape.key_raw)(k), (shape.value_raw)(v)))
	if forward != model or backward != DictModel.rev(model) {
		crash "Dict.iter or Dict.iter_rev (${shape.name}) changed the order"
	}
	if dict.iter().len_if_known() != Ok(n) or dict.iter_rev().len_if_known() != Ok(n) {
		crash "Dict.iter (${shape.name}) length hint is not exact"
	}
	var $probe = 0.U8
	while $probe <= 32 {
		key = (shape.key)($probe)
		expected = DictModel.find(model, $probe)
		got = match dict.get(key) {
			Ok(v) => Ok((shape.value_raw)(v))
			Err(KeyNotFound) => Err(KeyNotFound)
		}
		subscripted = match dict.subscript(key) {
			Ok(v) => Ok((shape.value_raw)(v))
			Err(KeyNotFound) => Err(KeyNotFound)
		}
		if got != expected or subscripted != expected or dict.contains(key) != DictModel.present(model, $probe) {
			crash "Dict.get, subscript or contains (${shape.name}) disagreed for key ${$probe.to_str()}"
		}
		$probe = $probe + 1
	}
	folded = dict.fold([], |acc, k, v| acc.append(((shape.key_raw)(k), (shape.value_raw)(v))))
	continued = dict.fold_until([], |acc, k, v| Continue(acc.append(((shape.key_raw)(k), (shape.value_raw)(v)))))
	if folded != model or continued != model {
		crash "Dict.fold or Dict.fold_until (${shape.name}) changed the order"
	}
	limit = stop.to_u64() % (n + 2)
	stopped = dict.fold_until(
		[],
		|acc, k, v| {
			if acc.len() > limit {
				crash "Dict.fold_until (${shape.name}) called its step after Break"
			}
			next = acc.append(((shape.key_raw)(k), (shape.value_raw)(v)))
			if (acc.len() == limit) Break(next) else Continue(next)
		},
	)
	if stopped != model.take_first(limit + 1) {
		crash "Dict.fold_until (${shape.name}) did not stop at its Break"
	}
	# Equality and hashing must ignore insertion order, and round-tripping
	# through `to_list`/`from_list` must agree in both directions.
	reversed = DictModel.build(shape, DictModel.rev(model), 0)
	rebuilt = Dict.from_list(dict.to_list())
	if !(dict == reversed) or !(reversed == dict) or !Dict.is_eq(dict, reversed) or !(rebuilt == dict) or !(dict == rebuilt) {
		crash "Dict.is_eq (${shape.name}) depends on insertion order or failed from_list/to_list round-trip"
	}
	if !Set.single(dict).contains(reversed) {
		crash "equal dictionaries (${shape.name}) have different hashes"
	}
	match model.first() {
		Ok((k, v)) => {
			stale = dict.insert((shape.key)(k), (shape.value)(v.plus_wrap(1)))
			absent = key_space.find_first(|key| !DictModel.present(model, key)) ?? 32
			moved = dict.remove((shape.key)(k)).insert((shape.key)(absent), (shape.value)(v))
			if stale.len() != n or dict == stale or moved.len() != n or dict == moved {
				crash "Dict.is_eq (${shape.name}) accepted a dictionary with a different entry"
			}
			Star.mark!("mutant:length-only equality")
		}
		Err(_) => {}
	}
	rendered = DictModel.render(model, shape.show_key, shape.show_value)
	if Dict.to_inspect(dict) != rendered or Str.inspect(dict) != rendered {
		crash "Dict.to_inspect (${shape.name}) rendered ${Dict.to_inspect(dict)}, expected ${rendered}"
	}
	# Realistic defects the same checks must reject.
	if n > 0 {
		if DictModel.judge(model, actual.drop_last(1), keys, values) != WrongCount {
			crash "a lost entry went undetected"
		}
		Star.mark!("mutant:lost entry")
		bumped = actual.map_with_index(|(k, v), i| if (i == 0) (k, v.plus_wrap(1)) else (k, v))
		if DictModel.judge(model, bumped, keys, values) != WrongValue {
			crash "a stale value went undetected"
		}
		Star.mark!("mutant:stale value")
	}
	if n > 1 {
		if DictModel.judge(model, DictModel.rev(actual), DictModel.rev(keys), DictModel.rev(values)) != WrongOrder {
			crash "reversed iteration order went undetected"
		}
		Star.mark!("mutant:reversed order")
		if DictModel.render(DictModel.rev(model), shape.show_key, shape.show_value) == rendered {
			crash "a reversed rendering went undetected"
		}
		Star.mark!("mutant:reversed rendering")
		if values != DictModel.rev(values) {
			if DictModel.judge(model, actual, keys, DictModel.rev(values)) != Misaligned {
				crash "values misaligned with keys went undetected"
			}
			Star.mark!("mutant:misaligned values")
		}
	}
	if limit + 1 < n {
		if model.take_first(limit + 1) == continued {
			crash "ignoring Break went undetected"
		}
		Star.mark!("mutant:ignored break")
	}
	{}
}

## Signed difference of two live counts.
delta : U64, U64 -> I64
delta = |before, after| after.to_i64_wrap() - before.to_i64_wrap()

## How many stored keys and values an in-place operation on a uniquely
## owned table replaces or removes. `Err` marks operations outside the
## in-place contract.
replaced : DictModel.Model, Op -> Try({ keys : U64, values : U64 }, [NotInPlace])
replaced = |m, op| {
	hit = |k| if (DictModel.present(m, k)) 1 else 0
	match op {
		Insert(k, _) | Remove(k) | Update(k, Put(_)) | Update(k, Erase) => Ok({ keys: hit(k), values: hit(k) })
		Update(k, Default(_)) => Ok({ keys: hit(k), values: 0 })
		_ => Err(NotInPlace)
	}
}

Owned : { key : U64, value : U64, tables : U64 }

## Replay one operation on a freshly built table and require the live
## count to return to its baseline once the statement's values are gone.
isolated! : DictModel.Shape(k, v), DictModel.Model, Op, Bool, Owned => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool, v.to_hash : v, Hasher -> Hasher]
isolated! = |shape, model, op, shared, owned| {
	before = Star.live_alloc_count!()
	isolate!(shape, model, op, shared, owned)
	after = Star.live_alloc_count!()
	if after != before {
		crash "Dict.${label(op)} (${shape.name}, shared ${Str.inspect(shared)}) left the live count at ${after.to_str()} instead of ${before.to_str()}"
	}
	Star.mark!(if (shared) "balanced shared" else "balanced unique")
}

isolate! : DictModel.Shape(k, v), DictModel.Model, Op, Bool, Owned => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool, v.to_hash : v, Hasher -> Hasher]
isolate! = |shape, model, op, shared, owned| {
	dict = DictModel.build(shape, model, 1)
	alias = if (shared) dict else Dict.empty()
	prepared = prepare(shape, op)
	inputs = held(shape, prepared)
	room = dict.capacity()
	out = Star.measure!("isolated", || apply(shape, model, dict, prepared, op))
	expected = reference(model, op)
	if DictModel.observe(shape, out.value) != expected {
		crash "Dict.${label(op)} (${shape.name}) differed from the model on a fresh table"
	}
	if shared and DictModel.observe(shape, alias) != model {
		crash "Dict.${label(op)} (${shape.name}) changed a retained alias"
	}
	if held(shape, prepared) != inputs {
		crash "Dict.${label(op)} (${shape.name}) changed one of its prepared arguments"
	}
	stats = DictModel.unbox_stats(out.stats)
	match replaced(model, op) {
		Ok(gone) =>
			if shared {
				# At most one copy of the entry list and bucket table.
				if OraclePolicy.lss_violated(stats.allocs + stats.reallocs > 2 or stats.requested_bytes > 2 * owned.tables + 64) {
					crash "Dict.${label(op)} (${shape.name}) copied a shared table more than once: ${Str.inspect(stats)}"
				}
				Star.mark!("copy on write")
			} else {
				if OraclePolicy.lss_violated(stats.allocs + stats.reallocs > 0 or stats.requested_bytes > 0) {
					crash "Dict.${label(op)} (${shape.name}) allocated on a uniquely owned table with room: ${Str.inspect(stats)}"
				}
				freed = gone.keys * owned.key + gone.values * owned.value
				if delta(stats.entry_live_allocs, stats.exit_live_allocs) != 0 - freed.to_i64_wrap() {
					crash "Dict.${label(op)} (${shape.name}) released ${Str.inspect(delta(stats.entry_live_allocs, stats.exit_live_allocs))} allocations, expected exactly -${freed.to_str()}"
				}
				Star.mark!("in place")
				if freed > 0 {
					Star.mark!("released exactly once")
				}
			}
		Err(NotInPlace) => {}
	}
	match op {
		Clear => {
			# A unique table is cleared in place, keeping its capacity and
			# releasing exactly its entries. A shared one clears to an empty
			# table with a capacity of 0, leaving the alias's entries alone.
			# Neither allocates.
			if OraclePolicy.lss_violated(stats.allocs + stats.reallocs > 0 or stats.requested_bytes > 0) {
				crash "Dict.clear (${shape.name}, shared ${Str.inspect(shared)}) allocated: ${Str.inspect(stats)}"
			}
			if out.value.capacity() != cleared_capacity(shared, room) {
				crash "Dict.clear (${shape.name}, shared ${Str.inspect(shared)}) left capacity ${out.value.capacity().to_str()} from ${room.to_str()}"
			}
			freed = if (shared) 0 else model.len() * (owned.key + owned.value)
			if delta(stats.entry_live_allocs, stats.exit_live_allocs) != 0 - freed.to_i64_wrap() {
				crash "Dict.clear (${shape.name}, shared ${Str.inspect(shared)}) released ${Str.inspect(delta(stats.entry_live_allocs, stats.exit_live_allocs))} allocations, expected exactly -${freed.to_str()}"
			}
			if room > 0 and cleared_capacity(!shared, room) == cleared_capacity(shared, room) {
				crash "a clear that confused shared and unique tables went undetected"
			}
			Star.mark!(if (shared) "shared clear" else "unique clear")
		}
		_ => {}
	}
}

## The capacity `Dict.clear` leaves: a unique table keeps its room, a
## shared one has none.
cleared_capacity : Bool, U64 -> U64
cleared_capacity = |shared, room| if (shared) 0 else room

typed : DictModel.Shape(k, v), U64 -> Dict(k, v)
typed = |_, n| Dict.with_capacity(n)

run! : DictModel.Shape(k, v), Input => {}
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher, v.is_eq : v, v -> Bool, v.to_hash : v, Hasher -> Hasher]
run! = |shape, input| {
	start = DictModel.from_pairs(input.initial)
	raw = input.stop
	owned_key = DictModel.owned!("calibrate key", || (shape.key)(raw % 32))
	owned_value = DictModel.owned!("calibrate value", || (shape.value)(raw))
	var $dict = DictModel.build(shape, start, 0)
	var $model = start
	verify!(shape, $dict, $model, input.stop)
	first = if (input.shared) $dict else Dict.empty()
	for op in input.ops {
		before_model = $model
		before_capacity = $dict.capacity()
		previous = if (input.shared) $dict else Dict.empty()
		prepared = prepare(shape, op)
		dict = $dict
		observed = Star.measure!("operation", || apply(shape, before_model, dict, prepared, op))
		work = before_model.len() + 8
		reserve_arg = match op {
			Reserve(extra) => extra.to_u64()
			WithCapacity(cap) => cap.to_u64()
			_ => 0
		}
		no_change = unchanged(before_model, op)
		checked_cost = cost(work, before_capacity + reserve_arg, observed.stats, no_change)
		OraclePolicy.check_lss!(
			|{}| match checked_cost {
				Correct => {}
				reason => crash "Dict.${label(op)} (${shape.name}) ${Str.inspect(reason)}: ${Str.inspect(observed.stats)}"
			},
		)
		$dict = observed.value
		$model = reference(before_model, op)
		match check_capacity(op, input.shared, before_capacity, $dict.capacity(), $model.len()) {
			Correct => {}
			reason => crash "Dict.${label(op)} (${shape.name}) capacity ${Str.inspect(reason)}"
		}
		verify!(shape, $dict, $model, input.stop)
		match op {
			FromList(pairs, storage) if !pairs.is_empty() => {
				if prepared.alias.map(|(k, v)| ((shape.key_raw)(k), (shape.value_raw)(v))) != (if (storage % 4 == 1) pairs else []) {
					crash "Dict.from_list (${shape.name}) changed a retained alias of its input"
				}
				Star.mark!(
					match storage % 4 {
						0 => "unique input"
						1 => "shared input"
						2 => "sliced input"
						_ => "spare input"
					},
				)
			}
			_ => {}
		}
		Star.mark!(label(op))
		if input.shared {
			verify!(shape, previous, before_model, input.stop)
			if previous.capacity() != before_capacity {
				crash "Dict.${label(op)} (${shape.name}) changed a retained snapshot's capacity"
			}
			Star.mark!("shared")
			if before_model != $model {
				if DictModel.judge(before_model, $model, $model.map(|(k, _)| k), $model.map(|(_, v)| v)) == Correct {
					crash "a snapshot observing the new entries went undetected"
				}
				Star.mark!("mutant:changed snapshot")
			}
		} else {
			Star.mark!("unique")
		}
		# One copy of a table with room for one more entry bounds what a
		# shared table may allocate to detach.
		tables = Star.measure!("calibrate copy", || typed(shape, before_model.len() + 1)).stats.requested_bytes
		owned = { key: owned_key, value: owned_value, tables }
		isolated!(shape, before_model, op, Bool.False, owned)
		isolated!(shape, before_model, op, Bool.True, owned)
		if no_change {
			if cost(work, before_capacity, { ..observed.stats, allocs: 1 }, no_change) != Copied {
				crash "a copy on an unchanged result went undetected"
			}
			Star.mark!("mutant:copy unchanged")
		}
		match op {
			Update(k, Bump) if DictModel.present(before_model, k) => {
				twice = DictModel.insert(before_model, k, (DictModel.find(before_model, k) ?? 0).plus_wrap(2))
				if DictModel.judge($model, twice, twice.map(|(key, _)| key), twice.map(|(_, v)| v)) != WrongValue {
					crash "an alteration applied twice went undetected"
				}
				Star.mark!("mutant:altered twice")
			}
			InsertAll(pairs) => {
				# The left operand winning a shared key gives a different table.
				left_wins = DictModel.from_pairs(pairs).fold(before_model, |acc, (k, v)| if (DictModel.present(acc, k)) acc else acc.append((k, v)))
				if left_wins != $model {
					if DictModel.judge($model, left_wins, left_wins.map(|(key, _)| key), left_wins.map(|(_, v)| v)) == Correct {
						crash "a left-biased union went undetected"
					}
					Star.mark!("mutant:left-biased union")
				}
			}
			Reserve(extra) if extra > 0 => {
				if check_capacity(op, input.shared, before_capacity, $model.len() + extra.to_u64() - 1, $model.len()) != TooSmall {
					crash "a short reservation went undetected"
				}
				Star.mark!("mutant:short reserve")
			}
			_ => {}
		}
	}
	if input.shared {
		verify!(shape, first, start, input.stop)
		Star.mark!("long-lived snapshot")
	}
	if $model.len() >= 16 {
		Star.mark!("large table")
	}
}

## `#13587`: `Dict.update` on a uniquely owned dictionary moves each present
## `List(Str)` value into the callback uniquely so `append` and `set` mutate the
## inner list in place with zero allocations.
check_update_inner_list_zero_alloc! : U8 => {}
check_update_inner_list_zero_alloc! = |seed| {
	keys = List.from_iter((0.U64).until(4).iter()).map(|i| "u-${seed.to_str()}-${i.to_str()}-padded-beyond-small")
	var $d = Dict.with_capacity(8)
	for i in (0.U64).until(4) {
		k = keys.get(i) ?? crash "missing key"
		$d = $d.insert(k, List.with_capacity(4).append("v-${seed.to_str()}-${i.to_str()}"))
	}
	k0 = keys.get(0) ?? crash "missing k0"
	k1 = keys.get(1) ?? crash "missing k1"
	v0_init = "v-${seed.to_str()}-0"
	v1_init = "v-${seed.to_str()}-1"
	measurement = Star.start_measure!("update inner list")
	$d = $d.update(
		k0,
		|r| match r {
			Ok(xs) => Ok(xs.append("next"))
			Err(Missing) => Err(Missing)
		},
	)
	$d = $d.update(
		k1,
		|r| match r {
			Ok(xs) => Ok(xs.set(0, "edit") ?? xs)
			Err(Missing) => Err(Missing)
		},
	)
	stats = measurement.finish!()
	if OraclePolicy.lss_violated(stats.allocs + stats.reallocs > 0 or stats.requested_bytes > 0) {
		crash "Dict.update inner List(Str) allocated: ${Str.inspect(stats)}"
	}
	if $d.get(k0) != Ok([v0_init, "next"]) or $d.get(k1) != Ok(["edit"]) {
		crash "Dict.update inner List(Str) produced the wrong value"
	}
	# Alias check: a shared dictionary must copy rather than mutating the alias.
	alias = $d
	mutated = $d.update(
		k0,
		|r| match r {
			Ok(xs) => Ok(xs.append("extra"))
			Err(Missing) => Err(Missing)
		},
	)
	if alias.get(k0) != Ok([v0_init, "next"]) or mutated.get(k0) != Ok([v0_init, "next", "extra"]) or v1_init == "" {
		crash "Dict.update inner List(Str) mutated a shared alias"
	}
	if cost(1, 8, { ..stats, allocs: 1 }, Bool.True) != Copied {
		crash "a copy during inner list update went undetected"
	}
	if keys.len() != 4 {
		crash "prepared keys changed length"
	}
	Star.mark!("update inner list in place")
	Star.mark!("mutant:update inner list copied")
}

zst_dict_ok : U64, U64 -> Bool
zst_dict_ok = |got_len, want_len| got_len == want_len

match_insert_alias_ok : Dict(Str, List(Str)), Str, List(Str) -> Bool
match_insert_alias_ok = |d, k, want| d.len() == 1 and d.get(k) == Ok(want)

list_key_alias_ok : Dict(List(U64), U8), List(U64), U8 -> Bool
list_key_alias_ok = |d, k, want| d.len() == 2 and d.get(k) == Ok(want)

table_folded_ok : U64, Star.Stats, U64 -> Bool
table_folded_ok = |got, stats, want| got == want and !OraclePolicy.lss_violated(stats.allocs + stats.reallocs != 0)

## `#13748`: Zero-sized `Dict({}, {})` built dynamically from runtime state.
check_zst_dict! : U8 => {}
check_zst_dict! = |seed| {
	use_single = seed % 2 == 0
	d0 : Dict({}, {})
	d0 = if (use_single) Dict.single({}, {}) else Dict.empty()
	d1 = d0.insert({}, {})
	d2 = Dict.from_list([({}, {}), ({}, {})])
	d3 = d1.update({}, |r| if (r.is_ok()) Ok({}) else Err(Missing))
	d4 = d1.remove({})
	d5 = d1.clear()
	if !zst_dict_ok(d1.len(), 1) or d1.is_empty() or d1 != d2 or d1.get({}) != Ok({}) or !d1.contains({}) {
		crash "ZST Dict({}, {}) membership or equality failed"
	}
	if d1.to_list() != [({}, {})] or d1.keys() != [{}] or d1.values() != [{}] or d1.fold(0.U64, |acc, _, _| acc + 1) != 1 {
		crash "ZST Dict({}, {}) iteration or fold failed"
	}
	if d3 != d1 or !zst_dict_ok(d4.len(), 0) or !d4.is_empty() or d4.get({}) != Err(KeyNotFound) or !d5.is_empty() {
		crash "ZST Dict({}, {}) update, remove, or clear failed"
	}
	if Dict.to_inspect(d1) != "Dict.from_list([({}, {})])" {
		crash "ZST Dict({}, {}) to_inspect disagreed"
	}
	if zst_dict_ok(d4.len(), 1) {
		crash "ZST Dict len failure went undetected"
	}
	Star.mark!("zst dict")
	Star.mark!("mutant:zst dict len")
}

## `#13968`: `match d.get(k) { Ok(_) => ... ; Err(_) => d.insert(...) }` must not
## mutate or drop a caller alias when the match borrows `d`.
check_match_get_then_insert! : U8 => {}
check_match_get_then_insert! = |seed| {
	k_present = "mg-present-${seed.to_str()}-padded-beyond-small"
	k_absent = "mg-absent-${seed.to_str()}-padded-beyond-small"
	d0 = Dict.with_capacity(8).insert(k_present, ["v0"])
	caller_alias = d0
	hit_res = match d0.get(k_present) {
		Ok(v) => d0.insert(k_present, v.append("v1"))
		Err(_) => d0.insert(k_present, ["bad"])
	}
	miss_res = match d0.get(k_absent) {
		Ok(v) => d0.insert(k_absent, v)
		Err(_) => d0.insert(k_absent, ["new"])
	}
	if !match_insert_alias_ok(caller_alias, k_present, ["v0"]) or caller_alias.get(k_absent) != Err(KeyNotFound) {
		crash "MatchGetThenInsert mutated caller alias"
	}
	if hit_res.get(k_present) != Ok(["v0", "v1"]) or miss_res.get(k_absent) != Ok(["new"]) or miss_res.len() != 2 {
		crash "MatchGetThenInsert produced wrong dictionary"
	}
	# Unique receiver path: `d_uniq` has no caller alias.
	d_uniq = Dict.with_capacity(4).insert(k_present, ["u0"])
	uniq_miss = match d_uniq.get(k_absent) {
		Ok(_) => d_uniq
		Err(_) => d_uniq.insert(k_absent, ["u1"])
	}
	if uniq_miss.len() != 2 or uniq_miss.get(k_absent) != Ok(["u1"]) {
		crash "unique MatchGetThenInsert produced wrong dictionary"
	}
	if match_insert_alias_ok(hit_res, k_present, ["v0"]) {
		crash "MatchGetThenInsert alias drift went undetected"
	}
	Star.mark!("match get then insert")
	Star.mark!("mutant:match get then insert alias")
}

## `#13722`: Dead-binding and live-alias shared-dict mutation with `List(U64)` keys.
check_list_u64_keys! : U8 => {}
check_list_u64_keys! = |seed| {
	base = DictModel.build(DictModel.list_keys, [(0, 10), (1, 20), (2, 30)], 2)
	_dead_binding = base
	mutated = base.insert([1.U64, 101], 99).insert([seed.to_u64() + 3, seed.to_u64() + 103], 77).remove([0.U64, 100])
	if mutated.get([1.U64, 101]) != Ok(99) or mutated.get([0.U64, 100]) != Err(KeyNotFound) {
		crash "List(U64)-keyed Dict dead-binding mutation failed"
	}
	if Dict.from_list(mutated.to_list()) != mutated or mutated != Dict.from_list(mutated.to_list()) {
		crash "List(U64)-keyed Dict failed from_list/to_list round-trip"
	}
	k0 = seed % 8
	k1 = ((seed % 8) + 1) % 8
	d_live = DictModel.build(DictModel.list_keys, [(k0, 10), (k1, 20)], 2)
	kept = d_live
	after_cow = d_live.insert((DictModel.list_keys.key)(k1), 88).insert([9.U64, 109], 44)
	if !list_key_alias_ok(kept, (DictModel.list_keys.key)(k1), 20) or after_cow.get((DictModel.list_keys.key)(k1)) != Ok(88) {
		crash "List(U64)-keyed Dict shared mutation corrupted kept alias"
	}
	if list_key_alias_ok(after_cow, (DictModel.list_keys.key)(k1), 20) {
		crash "List(U64)-keyed Dict drift went undetected"
	}
	Star.mark!("list u64 keys")
	Star.mark!("mutant:list u64 key drift")
}

## `RM+D` #3: >6-entry seed-0 static `Dict` constant branched into runtime churn,
## plus `Dict.with_capacity(24)` -> `remove_all`/`drop_if` -> `insert_all(d, d)`.
check_static_seed_and_self_insert_all! : U8 => {}
check_static_seed_and_self_insert_all! = |seed| {
	k_rt = 10 + (seed % 8)
	d_churn = DictModel.static_seed_dict
		.insert(20 + (seed % 5), seed)
		.remove(k_rt)
		.insert(k_rt, 250)
		.keep_if(|(k, _)| k != 12)
		.drop_if(|(k, _)| k == 13)
		.reserve(8)
	if DictModel.static_seed_dict.len() != 8 or DictModel.static_seed_dict.get(k_rt) != Ok(100 + (seed % 8)) {
		crash "static seed-0 Dict constant was mutated by runtime churn"
	}
	if Dict.from_list(d_churn.to_list()) != d_churn or d_churn != Dict.from_list(d_churn.to_list()) {
		crash "static seed-0 Dict runtime churn failed from_list/to_list round-trip"
	}
	d_cap24 : Dict(U64, U64)
	d_cap24 = Dict.with_capacity(24 + (seed % 4).to_u64())
	d_wc_self = Dict.insert_all(d_cap24, d_cap24)
	d_pop = d_cap24.insert(1, 10).insert(2, 20)
	d_ra = d_pop.remove_all(d_pop)
	d_ra_self = Dict.insert_all(d_ra, d_ra)
	d_di = d_pop.drop_if(|_| Bool.True)
	d_di_self = Dict.insert_all(d_di, d_di)
	if !d_wc_self.is_empty() or !d_ra_self.is_empty() or !d_di_self.is_empty() {
		crash "empty self insert_all after with_capacity(24)/remove_all/drop_if produced entries"
	}
	Star.mark!("static seed dict")
	Star.mark!("empty self insert_all")
}

## `#14071` canary (`--specialize=no`) & 0-alloc `List.fold` + `Dict.get` guard:
## reading a `Table(k, v)` inside `List.fold` allocates 0 copies of `rows`.
Table(k, v) := { rows : Dict(k, { row : v, serial : U64 }) }.{
	serial_of : Table(k, v), k -> U64 where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
	serial_of = |{ rows }, key|
		match rows.get(key) {
			Ok({ serial, .. }) => serial
			Err(_) => 0
		}

	folded : Table(k, v), List(k) -> U64 where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
	folded = |tbl, keys| keys.fold(0, |sum, key| sum.plus_wrap(tbl.serial_of(key)))
}

check_table_folded! : U8 => {}
check_table_folded! = |seed| {
	n = 4 + (seed % 4).to_u64()
	pairs = List.from_iter((0.U64).until(n).iter()).map(|i| ("tbl-key-${i.to_str()}-padded-beyond-small", (["row-${i.to_str()}-heap"], i + seed.to_u64() + 1)))
	rows = pairs.fold(Dict.with_capacity(n), |d, (k, (row, serial))| d.insert(k, { row, serial }))
	tbl = Table.{ rows }
	lookup_keys = [
		"tbl-key-0-padded-beyond-small",
		"tbl-key-${(n - 1).to_str()}-padded-beyond-small",
		"tbl-key-missing-padded-beyond-small",
		"tbl-key-${(n // 2).to_str()}-padded-beyond-small",
	]
	var $expected_sum = 0.U64
	for key in lookup_keys {
		for (pk, (_, serial)) in pairs {
			if pk == key {
				$expected_sum = $expected_sum.plus_wrap(serial)
			}
		}
	}
	res = Star.measure!("table folded", || tbl.folded(lookup_keys))
	if !table_folded_ok(res.value, res.stats, $expected_sum) {
		crash "Table.folded failed: got=${res.value.to_str()}, expected=${$expected_sum.to_str()}, stats=${Str.inspect(res.stats)}"
	}
	if table_folded_ok(res.value.plus_wrap(1), res.stats, $expected_sum) {
		crash "mutant:table folded went undetected"
	}
	Star.mark!("table folded")
	Star.mark!("mutant:table folded")
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if !valid(input) {
		return Fuzz.reject
	}
	Star.expect_no_leaks!(|| run!(DictModel.bytes, input))
	Star.expect_no_leaks!(|| run!(DictModel.heap, input))
	Star.expect_no_leaks!(|| run!(DictModel.nested, input))
	Star.expect_no_leaks!(|| check_update_inner_list_zero_alloc!(input.stop))
	Star.expect_no_leaks!(|| check_zst_dict!(input.stop))
	Star.expect_no_leaks!(|| check_match_get_then_insert!(input.stop))
	Star.expect_no_leaks!(|| check_list_u64_keys!(input.stop))
	Star.expect_no_leaks!(|| check_static_seed_and_self_insert_all!(input.stop))
	Star.expect_no_leaks!(|| check_table_folded!(input.stop))
	Fuzz.keep
}

key_space : List(U8)
key_space = List.from_iter((0.U8).until(32).iter())

## Values 0, 8, .., 248: the filter thresholds 64 and 200 fall on entries.
spread : List((U8, U8))
spread = key_space.map(|k| (k, k * 8))

all_keys : List((U8, U8))
all_keys = key_space.map(|k| (k, k.plus_wrap(100)))

cases : List((Str, Input))
cases = [
	("empty", { initial: [], shared: Bool.False, stop: 0, ops: [] }),
	("single", { initial: [], shared: Bool.True, stop: 1, ops: [Single(7, 200), Insert(7, 255), Remove(7), Empty] }),
	("overwrite chain", { initial: [(1, 1), (2, 2)], shared: Bool.False, stop: 0, ops: [Insert(1, 9), Insert(1, 10), Insert(3, 3), Insert(2, 0)] }),
	("swap remove", { initial: [(1, 1), (2, 2), (3, 3), (4, 4)], shared: Bool.True, stop: 2, ops: [Remove(2), Remove(4), Remove(9), Remove(1), Remove(3)] }),
	("update present", { initial: [(1, 1), (2, 2), (3, 3)], shared: Bool.False, stop: 1, ops: [Update(1, Put(50)), Update(2, Bump), Update(3, Default(9)), Update(1, Erase)] }),
	("update absent", { initial: [(1, 1)], shared: Bool.True, stop: 0, ops: [Update(5, Put(50)), Update(6, Bump), Update(7, Default(9)), Update(8, Erase)] }),
	("update wraps", { initial: [(0, 255)], shared: Bool.False, stop: 0, ops: [Update(0, Bump), Update(0, Bump)] }),
	("algebra", { initial: [(1, 1), (2, 2), (3, 3), (4, 4)], shared: Bool.True, stop: 3, ops: [InsertAll([(1, 9), (5, 5), (5, 6)]), KeepShared([(5, 6), (2, 2), (1, 9), (7, 7), (3, 0)]), RemoveAll([9, 1, 1]), InsertAll([(6, 6), (7, 7)]), RemoveAll([5, 5, 9]), InsertAll([]), KeepShared([])] }),
	("transform", { initial: spread, shared: Bool.False, stop: 31, ops: [KeepIfGe(64), DropIfGe(200), MapAdd(1), JoinMap(1), JoinMap(0), KeepIfGe(128), MapAdd(255)] }),
	("capacity", { initial: [(1, 1), (2, 2), (3, 3)], shared: Bool.True, stop: 0, ops: [Reserve(4), Reserve(0), Reserve(255), Clear, Release, WithCapacity(0), WithCapacity(7), WithCapacity(205), WithCapacity(255), Insert(2, 2), Release] }),
	("from list storage", { initial: [], shared: Bool.False, stop: 2, ops: [FromList([(1, 1), (2, 2), (1, 3)], 0), FromList([(1, 1), (2, 2), (1, 3)], 1), FromList([(3, 1), (2, 2), (3, 3)], 2), FromList([(4, 1), (4, 2)], 3), FromList([], 1)] }),
	("from iter skips", { initial: [(9, 9)], shared: Bool.True, stop: 1, ops: [FromIter([(31, 1), (1, 9), (9, 2), (2, 34), (1, 7), (30, 3)], 4), FromIter([(1, 2)], 0), FromIter(all_keys, 32)] }),
	("full table", { initial: all_keys, shared: Bool.True, stop: 16, ops: key_space.map(|k| Remove(31 - k)) }),
	("grow from full", { initial: all_keys, shared: Bool.False, stop: 5, ops: [Release, Insert(0, 1), Update(31, Put(1)), Remove(0), Insert(0, 0)] }),
]

property = Fuzz.target_with!({
	examples: cases.map(|(name, input)| Fuzz.example({ name, revision: "1", make: || input })),
	name: "elemsDictApi",
	generator,
	test!,
	show: Str.inspect,
}).with_goals([
	"insert",
	"remove",
	"update",
	"clear",
	"reserve",
	"release",
	"keep_if",
	"drop_if",
	"map",
	"join_map",
	"insert_all",
	"keep_shared",
	"remove_all",
	"from_list",
	"from_iter",
	"single",
	"with_capacity",
	"empty",
	"unique",
	"shared",
	"long-lived snapshot",
	"large table",
	"balanced unique",
	"balanced shared",
	"in place",
	"released exactly once",
	"copy on write",
	"shared clear",
	"unique clear",
	"unique input",
	"shared input",
	"sliced input",
	"spare input",
	"mutant:length-only equality",
	"mutant:lost entry",
	"mutant:stale value",
	"mutant:reversed order",
	"mutant:reversed rendering",
	"mutant:misaligned values",
	"mutant:ignored break",
	"mutant:changed snapshot",
	"mutant:copy unchanged",
	"mutant:altered twice",
	"mutant:left-biased union",
	"mutant:short reserve",
	"update inner list in place",
	"mutant:update inner list copied",
	"zst dict",
	"mutant:zst dict len",
	"match get then insert",
	"mutant:match get then insert alias",
	"list u64 keys",
	"mutant:list u64 key drift",
	"static seed dict",
	"empty self insert_all",
	"table folded",
	"mutant:table folded",
])

sizes : List(U64)
sizes = [128, 256, 512, 1024, 2048, 4096, 8192]

extend : Try(List(Str), [Missing]) -> Try(List(Str), [Missing])
extend = |found|
	match found {
		Ok(v) => Ok(v.append("x"))
		Err(Missing) => Err(Missing)
	}

table : U64 -> Dict(Str, List(Str))
table = |n| List.from_iter((0.U64).until(n).iter()).fold(Dict.with_capacity(n), |d, i| d.insert("key-${i.to_str()}-padded-beyond-small", ["v${i.to_str()}"]))

target = Star.suite([
	property,
	Bench.in_place({
		name: "update every key",
		cases: sizes,
		setup: |n| { dict: table(n), keys: List.from_iter((0.U64).until(n).iter()).map(|i| "key-${i.to_str()}-padded-beyond-small") },
		update: |{ dict, keys }| { dict: keys.fold(dict, |acc, k| acc.update(k, extend)), keys },
		max_growth: Linear,
	}),
	Bench.workload({
		name: "keys and values",
		cases: sizes,
		setup: table,
		run: |d| (d.keys(), d.values()),
		max_growth: Linear,
	}),
	Bench.workload({
		name: "get and contains",
		cases: sizes,
		setup: |n| (table(n), List.from_iter((0.U64).until(n).iter()).map(|i| "key-${i.to_str()}-padded-beyond-small")),
		run: |(d, keys)| keys.fold(0.U64, |hits, k| hits + (if (d.contains(k) and d.get(k).is_ok()) 1 else 0)),
		max_growth: Linear,
	}),
	Bench.workload({
		name: "table folded lookup against table size",
		cases: sizes,
		setup: |n| {
			rows = List.from_iter((0.U64).until(n).iter()).fold(
				Dict.with_capacity(n),
				|d, i| d.insert("key-${i.to_str()}-padded-beyond-small", { row: ["v${i.to_str()}"], serial: i + 1 }),
			)
			keys = List.from_iter((0.U64).until(n).iter()).map(|i| "key-${i.to_str()}-padded-beyond-small")
			(Table.{ rows }, keys)
		},
		run: |(tbl, keys)| tbl.folded(keys),
		max_growth: Linear,
	}),
])
