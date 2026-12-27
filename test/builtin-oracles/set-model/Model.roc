Model :: {}.{
	# Raw bytes are representatives; only their low five bits determine equality.
	# This linear-list oracle never uses Set/Dict membership or insertion.
	Op : [Insert(U8), Remove(U8), Reserve(U64), Release, Clear, Keep(U8), Drop(U8), Union(List(U8)), Intersection(List(U8)), Difference(List(U8)), Map(U8), JoinMap(U8), FromIter(List(U8), U8)]
	Input : { initial : List(U8), capacity : U64, stop : U64, shared : Bool, ops : List(Op) }

	## Resource domain shared by encoded source values and entropy generation.
	valid : Input -> Bool
	valid = |input|
		input.initial.len() <= 64 and input.capacity <= 100 and input.stop <= 35 and input.ops.len() <= 32 and input.ops.all(
			|op| match op {
				Reserve(capacity) => capacity <= 100
				Union(items) | Intersection(items) | Difference(items) | FromIter(items, _) => items.len() <= 32
				_ => Bool.True
			},
		)

	operation : U8, U8, U64, List(U8) -> Op
	operation = |kind, value, capacity, items| match kind {
		0 => Insert(value)
		1 => Remove(value)
		2 => Reserve(capacity)
		3 => Release
		4 => Clear
		5 => Keep(value % 33)
		6 => Drop(value % 33)
		7 => Union(items)
		8 => Intersection(items)
		9 => Difference(items)
		10 => Map(value)
		11 => JoinMap(value)
		_ => FromIter(items, value % 33)
	}

	contains : List(U8), U8 -> Bool
	contains = |xs, raw| xs.any(|x| x % 32 == raw % 32)

	insert : List(U8), U8 -> List(U8)
	insert = |xs, raw| if (contains(xs, raw)) xs else xs.append(raw)

	from_list : List(U8) -> List(U8)
	from_list = |xs| xs.fold([], insert)

	remove : List(U8), U8 -> List(U8)
	remove = |xs, raw| {
		if !contains(xs, raw) {
			return xs
		}
		last = match xs.last() {
			Ok(value) => value
			Err(_) => crash "Model.remove: non-empty model lost last element"
		}
		prefix = xs.take_first(xs.len() - 1)
		prefix.map(|x| if (x % 32 == raw % 32) last else x)
	}

	keys : List(U8)
	keys = List.from_iter((0.U64).until(32).iter().map(U64.to_u8_wrap))

	examples : List((Str, Input))
	examples = [
		("empty", { initial: [], capacity: 0, stop: 0, shared: Bool.False, ops: [] }),
		("first representative", { initial: [1, 33, 2, 3], capacity: 0, stop: 0, shared: Bool.True, ops: [Insert(65), Remove(34), Remove(34), Insert(34)] }),
		("reserve and release", { initial: [31, 1], capacity: 3, stop: 1, shared: Bool.False, ops: [Reserve(100), Insert(2), Release, Clear, Release, Insert(7)] }),
		("backing aliases", { initial: keys, capacity: 100, stop: 16, shared: Bool.True, ops: [Remove(0), Remove(16), Remove(31), Reserve(99), Clear, Release] }),
		("algebra", { initial: [1, 2, 3, 4], capacity: 0, stop: 2, shared: Bool.True, ops: [Union([33, 5, 5, 7]), Intersection([34, 3, 4, 7, 8]), Difference([35, 9]), Keep(4), Drop(7)] }),
		("transform", { initial: keys, capacity: 0, stop: 32, shared: Bool.False, ops: [Map(7), JoinMap(1), JoinMap(255), Map(0)] }),
		("iterator skips", { initial: [], capacity: 0, stop: 1, shared: Bool.True, ops: [FromIter([31, 1, 9, 2, 34, 30, 3], 4), FromIter([1, 2], 0), FromIter(keys, 32)] }),
		("long cluster", { initial: keys.concat(keys.rev()), capacity: 0, stop: 35, shared: Bool.True, ops: keys.map(|k| Remove(k + 32)) }),
		("operand order", { initial: [1, 2, 3, 4], capacity: 0, stop: 0, shared: Bool.False, ops: [Intersection([36, 3, 34, 9])] }),
		("cutoff boundaries", { initial: keys, capacity: 0, stop: 3, shared: Bool.True, ops: [Drop(32), Keep(32), FromIter([4, 36, 5, 3], 4), Drop(0)] }),
	]

	label : Op -> Str
	label = |op| match op {
		Insert(_) => "insert"
		Remove(_) => "remove"
		Reserve(_) => "reserve"
		Release => "release"
		Clear => "clear"
		Keep(_) => "keep"
		Drop(_) => "drop"
		Union(_) => "union"
		Intersection(_) => "intersection"
		Difference(_) => "difference"
		Map(_) => "map"
		JoinMap(_) => "join map"
		FromIter(_, _) => "from iter"
	}

	goals : List(Str)
	goals = [
		"initialize",
		"operation",
		"unique",
		"shared",
		"long-lived snapshot",
		"full cluster",
		"insert",
		"remove",
		"reserve",
		"release",
		"clear",
		"keep",
		"drop",
		"union",
		"intersection",
		"difference",
		"map",
		"join map",
		"from iter",
		"mutant:copy duplicate",
		"mutant:lost member",
		"mutant:wrong order",
		"mutant:ignore break",
		"mutant:changed snapshot",
		"mutant:short reserve",
		"mutant:repeated copying",
		"mutant:swapped operands",
		"mutant:length-only equality",
		"balanced",
		"exact unique insert",
		"exact shared insert",
		"exact unique remove",
		"exact shared remove",
		"mutant:retained argument",
		"mutant:double release",
		"mutant:second copy",
	]

	## Reference operations work on the original raw bytes. Each keeps the
	## first representative even when equality ignores its high bits.
	reference : List(U8), Op -> List(U8)
	reference = |xs, op| match op {
		Insert(raw) => insert(xs, raw)
		Remove(raw) => remove(xs, raw)
		Reserve(_) | Release => xs
		Clear => []
		Keep(cutoff) => xs.keep_if(|raw| raw % 32 >= cutoff)
		Drop(cutoff) => xs.drop_if(|raw| raw % 32 >= cutoff)
		Union(raws) => raws.fold(xs, insert)
		Intersection(raws) => xs.keep_if(|raw| contains(raws, raw))
		Difference(raws) => xs.drop_if(|raw| contains(raws, raw))
		Map(offset) => xs.fold([], |out, raw| insert(out, (raw % 32 % (offset % 32 + 1)).plus_wrap(offset)))
		JoinMap(offset) => xs.fold(
			[],
			|out, raw| {
				k = raw % 32
				if (k % 3 == offset % 3) out else insert(insert(out, k), k.plus_wrap(offset))
			},
		)
		FromIter(raws, cutoff) => raws.fold([], |out, raw| if (raw % 32 < cutoff) insert(out, raw) else out)
	}

	## Precompute the right-hand set for binary operations outside the
	## measured region. The reference uses the original bytes directly.
	rhs : Op, (U8 -> item) -> Set(item)
		where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
	rhs = |op, make| match op {
		Union(raws) | Intersection(raws) | Difference(raws) => Set.from_list(raws.map(make))
		_ => Set.empty()
	}

	apply : Set(item), Set(item), Op, (U8 -> item), (item -> U8) -> Set(item)
		where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
	apply = |set, other, op, make, raw| match op {
		Insert(k) => set.insert(make(k))
		Remove(k) => set.remove(make(k))
		Reserve(extra) => set.reserve(extra)
		Release => set.release_excess_capacity()
		Clear => set.clear()
		Keep(cutoff) => set.keep_if(|k| raw(k) % 32 >= cutoff)
		Drop(cutoff) => set.drop_if(|k| raw(k) % 32 >= cutoff)
		Union(_) => set.union(other)
		Intersection(_) => set.intersection(other)
		Difference(_) => set.difference(other)
		Map(offset) => set.map(|k| make((raw(k) % 32 % (offset % 32 + 1)).plus_wrap(offset)))
		JoinMap(offset) => set.join_map(
			|item| {
				k = raw(item) % 32
				if (k % 3 == offset % 3) Set.empty() else Set.from_list([make(k), make(k.plus_wrap(offset))])
			},
		)
		FromIter(raws, cutoff) => Set.from_iter(raws.iter().keep_if(|k| k % 32 < cutoff).map(make))
	}

	Failure : [Correct, WrongCount, WrongOrder, WrongRepresentative, WrongFold, OverBudget, Copied, TooSmall, Grew, Retained, LostCapacity]

	judge : List(U8), List(U8), U64, List(U8) -> Failure
	judge = |expected, actual, limit, folded| {
		if expected.len() != actual.len() {
			return WrongCount
		}
		if expected != actual {
			same_keys = expected.map(|v| v % 32) == actual.map(|v| v % 32)
			return if (same_keys) WrongRepresentative else WrongOrder
		}
		if (folded == expected.take_first(limit + 1)) Correct else WrongFold
	}

	## A reserve on a unique set keeps the room it had; one that has to copy
	## a shared set sizes the copy for what was asked, as `List.reserve`
	## does. A clear keeps a unique set's capacity and leaves a shared one
	## with none, as `List.clear` does.
	check_capacity : Op, Bool, U64, U64, U64 -> Failure
	check_capacity = |op, shared, before, after, len| {
		if after < len {
			return TooSmall
		}
		match op {
			Reserve(extra) if after < len + extra or (!shared and after < before) => TooSmall
			Release if after > before => Grew
			Release if len == 0 and after != 0 => Retained
			Clear if after != (if (shared) 0 else before) => LostCapacity
			_ => Correct
		}
	}

	verify! : Set(item), List(U8), (U8 -> item), (item -> U8), (U8 -> U8), U64, (Str => {}) => {}
		where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
	verify! = |set, model, make, token, canonical, stop, mark!| {
		expected = model.map(canonical)
		actual = set.to_list().map(token)
		if set.len() != model.len() or set.is_empty() != model.is_empty() {
			crash "Set length differs from model"
		}
		if set.capacity() < set.len() {
			crash "Set capacity below length"
		}
		for key in keys {
			present = contains(model, key)
			if set.contains(make(key)) != present or set.subscript(make(key)) != present {
				crash "Set membership for ${key.to_str()} differs from ${Str.inspect(expected)}"
			}
		}
		if List.from_iter(set.iter().map(token)) != expected {
			crash "Set.iter changed order"
		}
		if List.from_iter(set.iter_rev().map(token)) != expected.fold([], |acc, x| acc.prepend(x)) {
			crash "Set.iter_rev changed order"
		}
		if set.iter().len_if_known() != Ok(set.len()) or set.iter_rev().len_if_known() != Ok(set.len()) {
			crash "Set iterator length hint is not exact"
		}
		if set.fold([], |acc, item| acc.append(token(item))) != expected {
			crash "Set.fold changed order"
		}
		if set.fold_until([], |acc, item| Continue(acc.append(token(item)))) != expected {
			crash "Set.fold_until Continue changed order"
		}
		limit = stop % 34
		folded = set.fold_until(
			[],
			|acc, item| {
				if acc.len() > limit {
					crash "Set.fold_until called step after Break"
				}
				next = acc.append(token(item))
				if (acc.len() == limit) Break(next) else Continue(next)
			},
		)
		reason = judge(expected, actual, limit, folded)
		if reason != Correct {
			crash "Set ${Str.inspect(reason)}: expected ${Str.inspect(expected)}, got ${Str.inspect(actual)}, fold ${Str.inspect(folded)}"
		}
		if !expected.is_empty() {
			if judge(expected, actual.drop_last(1), limit, folded) != WrongCount {
				crash "lost member went undetected"
			}
			mark!("mutant:lost member")
		}
		if expected.len() > 1 {
			if judge(expected, actual.rev(), limit, folded) != WrongOrder {
				crash "insertion order reversal went undetected"
			}
			mark!("mutant:wrong order")
		}
		if expected.len() > limit + 1 {
			if judge(expected, actual, limit, actual) != WrongFold {
				crash "ignoring Break went undetected"
			}
			mark!("mutant:ignore break")
		}
		if expected.len() == 32 {
			mark!("full cluster")
		}
		rebuilt = Set.from_iter(set.iter())
		reversed = Set.from_iter(set.iter_rev())
		if set != rebuilt or set != reversed {
			crash "Set equality depends on order or capacity"
		}
		if !Set.single(set).contains(reversed) {
			crash "Equal sets have incompatible hashes"
		}
		# Replace one member with an absent key: same length, different set.
		match (model.first(), keys.find_first(|key| !contains(model, key))) {
			(Ok(present), Ok(absent)) => {
				changed = set.remove(make(present)).insert(make(absent))
				if changed.len() != set.len() or set == changed {
					crash "Set equality accepted a set with a different member"
				}
				mark!("mutant:length-only equality")
			}
			_ => {}
		}
		{}
	}

	Cost(item) : { value : Set(item), allocs : U64, bytes : U64 }

	## Allow a pair of growing arrays, per-key temporaries for join_map,
	## and copying pre-reserved storage when a live alias forces it.
	resource : U64, U64, U64, U64, Bool -> Failure
	resource = |work, reserved, allocations, bytes, no_change|
		if no_change and (allocations > 0 or bytes > 0) {
			Copied
		} else {
			if (allocations > 8 * work + 32 or bytes > 2048 + 1024 * work + 192 * reserved) OverBudget else Correct
		}

	OwnershipJudge : U64, U64, U64, U64, Bool, Bool, Bool, U64, U64 -> Ownership

	strict_ownership : OwnershipJudge
	strict_ownership = |expected, after, copies, limit, _, _, _, _, _| ownership(expected, after, copies, limit)

	relaxed_ownership : OwnershipJudge
	relaxed_ownership = |expected, after, _, limit, shared, present, removing, before, arg_cost|
		if shared and (!present or removing) {
			min_expected = if (removing) before - arg_cost else before
			if (after < min_expected) OverReleased else if (after > min_expected + 2) Leaked else Exact
		} else {
			ownership(expected, after, 0, limit)
		}

	run! : Input, (U8 -> item), (U8 -> item), (item -> U8), (item -> U8), (U8 -> U8), (Str, (() -> Set(item)) => Cost(item)), (() => U64), (Str => {}) => {}
		where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
	run! = |input, make, fresh, raw, token, canonical, measure!, live!, mark!|
		run_checked!(|bad, msg| if (bad) crash msg else {}, strict_ownership, input, make, fresh, raw, token, canonical, measure!, live!, mark!)

	run_relaxed! : Input, (U8 -> item), (U8 -> item), (item -> U8), (item -> U8), (U8 -> U8), (Str, (() -> Set(item)) => Cost(item)), (() => U64), (Str => {}) => {}
		where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
	run_relaxed! = |input, make, fresh, raw, token, canonical, measure!, live!, mark!|
		run_checked!(|_, _| {}, relaxed_ownership, input, make, fresh, raw, token, canonical, measure!, live!, mark!)

	run_checked! : (Bool, Str -> {}), OwnershipJudge, Input, (U8 -> item), (U8 -> item), (item -> U8), (item -> U8), (U8 -> U8), (Str, (() -> Set(item)) => Cost(item)), (() => U64), (Str => {}) => {}
		where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
	run_checked! = |require_budget, judge_ownership, input, make, fresh, raw, token, canonical, measure!, live!, mark!| {
		initial = Set.with_capacity(input.capacity)
		if initial.capacity() < input.capacity or !initial.is_empty() {
			crash "Set.with_capacity violated request"
		}
		values = input.initial.map(make)
		first = measure!("initialize", || values.fold(initial, Set.insert))
		n = values.len()
		require_budget(resource(n, input.capacity, first.allocs, first.bytes, Bool.False) != Correct, "initial Set exceeded its allocation or byte budget")
		start = if (input.shared) first.value else Set.empty()
		start_capacity = start.capacity()
		var $set = first.value
		var $model = from_list(input.initial)
		verify!($set, $model, make, token, canonical, input.stop, mark!)
		if n == 64 {
			if resource(n, input.capacity, n, 32 * n * n, Bool.False) != OverBudget {
				crash "repeated array copying went undetected"
			}
			mark!("mutant:repeated copying")
		}
		for op in input.ops {
			previous = if (input.shared) $set else Set.empty()
			before_model = $model
			before_capacity = $set.capacity()
			other = rhs(op, make)
			extra_work = match op {
				Union(items) | Intersection(items) | Difference(items) | FromIter(items, _) => items.len()
				Reserve(extra) => extra
				_ => 1
			}
			work = before_model.len() + extra_work
			before_set = $set
			observed = measure!("operation", || apply(before_set, other, op, make, raw))
			no_change = match op {
				Insert(k) => contains(before_model, k)
				Remove(k) => !contains(before_model, k)
				_ => Bool.False
			}
			require_budget(resource(work, before_capacity, observed.allocs, observed.bytes, no_change) != Correct, "Set.${label(op)}: ${observed.allocs.to_str()} allocations, ${observed.bytes.to_str()} bytes for ${work.to_str()} work items")
			$set = observed.value
			$model = reference(before_model, op)
			cap = check_capacity(op, input.shared, before_capacity, $set.capacity(), $model.len())
			if cap != Correct {
				crash "Set.${label(op)} capacity: ${Str.inspect(cap)}"
			}
			match op {
				Clear => {
					require_budget(observed.allocs > 0 or observed.bytes > 0, "Set.clear allocated: ${observed.allocs.to_str()} allocations, ${observed.bytes.to_str()} bytes")
					confused = if (input.shared) before_capacity else 0
					if before_capacity > 0 and check_capacity(op, input.shared, before_capacity, confused, 0) != LostCapacity {
						crash "a clear that confused shared and unique sets went undetected"
					}
				}
				_ => {}
			}
			verify!($set, $model, make, token, canonical, input.stop, mark!)
			mark!(label(op))
			replay!(judge_ownership, before_model, op, make, fresh, raw, token, canonical, input.stop, measure!, live!, mark!)
			if input.shared {
				verify!(previous, before_model, make, token, canonical, input.stop, mark!)
				if previous.capacity() != before_capacity {
					crash "Set operation changed the capacity of a retained snapshot"
				}
				mark!("shared")
				if before_model.len() != $model.len() {
					old = before_model.map(canonical)
					current = $set.to_list().map(token)
					if judge(old, current, input.stop, current) != WrongCount {
						crash "a snapshot observing the new members went undetected"
					}
					mark!("mutant:changed snapshot")
				}
			} else {
				mark!("unique")
			}
			match op {
				Insert(_) if no_change => {
					if resource(work, before_capacity, 1, 64, no_change) != Copied {
						crash "copy on duplicate insertion went undetected"
					}
					mark!("mutant:copy duplicate")
				}
				_ => {}
			}
			match op {
				Reserve(extra) if extra > 0 => {
					if check_capacity(op, input.shared, before_capacity, $model.len() + extra - 1, $model.len()) != TooSmall {
						crash "insufficient reservation went undetected"
					}
					mark!("mutant:short reserve")
				}
				Intersection(raws) => {
					# The members in the right operand's order and with its
					# representatives, as an intersection driven by the wrong
					# operand returns them.
					swapped = from_list(raws).keep_if(|r| contains(before_model, r)).map(canonical)
					if swapped != $model.map(canonical) {
						reason = judge($model.map(canonical), swapped, input.stop, swapped)
						if reason != WrongOrder and reason != WrongRepresentative {
							crash "an intersection in the right operand's order went undetected"
						}
						mark!("mutant:swapped operands")
					}
				}
				Insert(k) if canonical(k) == k and k >= 32 and contains(before_model, k) => {
					expected = before_model.map(canonical)
					current = $set.to_list().map(token)
					replaced = current.map(|v| if (v % 32 == k % 32) k else v)
					if current != replaced {
						if judge(expected, replaced, input.stop, current) != WrongRepresentative {
							crash "replacing an equal representative went undetected"
						}
						mark!("mutant:replace representative")
					}
				}
				_ => {}
			}
		}
		if input.shared {
			# Also keep one snapshot across the entire sequence, including
			# insertions and removals that reuse the same slot repeatedly.
			verify!(start, from_list(input.initial), make, token, canonical, input.stop, mark!)
			if start.capacity() != start_capacity {
				crash "the first snapshot changed capacity"
			}
			if input.ops.len() > 1 {
				mark!("long-lived snapshot")
			}
		}
	}

	## Live allocations at the end of a statement against the count its
	## ownership contract predicts, and a ceiling on the copies it made.
	Ownership : [Exact, Leaked, OverReleased, Copied]

	ownership : U64, U64, U64, U64 -> Ownership
	ownership = |expected, actual, allocations, limit|
		if allocations > limit {
			Copied
		} else if actual > expected {
			Leaked
		} else if actual < expected {
			OverReleased
		} else {
			Exact
		}

	## Allocations a freshly constructed representative owns, observed by
	## building one and keeping it alive until after the count.
	item_cost! : U8, (U8 -> item), (item -> U8), (U8 -> U8), (() => U64) => U64
	item_cost! = |r, fresh, token, canonical, live!| {
		before = live!()
		item = fresh(r)
		after = live!()
		if token(item) != canonical(r) {
			crash "a fresh Set representative did not round-trip its key"
		}
		after - before
	}

	## Independent storage for a replay: every representative is built
	## fresh, so the set owns it uniquely, with room for one more member.
	build_fresh : List(U8), (U8 -> item), U64 -> Set(item)
		where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
	build_fresh = |model, fresh, extra| model.fold(Set.with_capacity(model.len() + extra), |set, r| set.insert(fresh(r)))

	## Replay one operation on independently built storage, once on a unique
	## set and once on a set whose previous version stays alive. Each replay
	## drops its result and must return the live count to its baseline.
	replay! : OwnershipJudge, List(U8), Op, (U8 -> item), (U8 -> item), (item -> U8), (item -> U8), (U8 -> U8), U64, (Str, (() -> Set(item)) => Cost(item)), (() => U64), (Str => {}) => {}
		where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
	replay! = |judge_ownership, model, op, make, fresh, raw, token, canonical, stop, measure!, live!, mark!| {
		for shared in [Bool.False, Bool.True] {
			base = live!()
			match op {
				Insert(k) | Remove(k) => replay_point!(judge_ownership, model, op, k, shared, make, fresh, token, canonical, stop, measure!, live!, mark!)
				_ => replay_bulk!(model, op, shared, make, fresh, raw, token, canonical, stop, measure!, mark!)
			}
			left = live!()
			if left != base {
				crash "Set.${label(op)} replay (shared: ${Str.inspect(shared)}) left ${left.to_str()} live allocations against a baseline of ${base.to_str()}"
			}
			mark!("balanced")
		}
	}

	## Insert and remove have exact ownership contracts. A rejected or
	## borrowed argument is released at once, a removed member is released
	## by a unique set, and a unique set with room allocates nothing. A set
	## whose previous version is alive copies its storage at most once.
	replay_point! : OwnershipJudge, List(U8), Op, U8, Bool, (U8 -> item), (U8 -> item), (item -> U8), (U8 -> U8), U64, (Str, (() -> Set(item)) => Cost(item)), (() => U64), (Str => {}) => {}
		where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
	replay_point! = |judge_ownership, model, op, k, shared, make, fresh, token, canonical, stop, measure!, live!, mark!| {
		present = contains(model, k)
		removing = match op {
			Remove(_) => Bool.True
			_ => Bool.False
		}
		member_cost = match model.find_first(|r| r % 32 == k % 32) {
			Ok(r) => item_cost!(r, fresh, token, canonical, live!)
			Err(_) => 0
		}
		set = build_fresh(model, fresh, 1)
		previous = if (shared) set else Set.empty()
		start = live!()
		arg = fresh(k)
		arg_cost = live!() - start
		before = live!()
		observed = if (removing) measure!("replay", || set.remove(arg)) else measure!("replay", || set.insert(arg))
		after = live!()
		copies = observed.allocs
		{ expected, limit } =
			if removing {
				if !present {
					{ expected: before - arg_cost, limit: 0 }
				} else if shared {
					{ expected: before + copies - arg_cost, limit: 2 }
				} else {
					{ expected: before - arg_cost - member_cost, limit: 0 }
				}
			} else if present {
				{ expected: before - arg_cost, limit: 0 }
			} else if shared {
				{ expected: before + copies, limit: 2 }
			} else {
				{ expected: before, limit: 0 }
			}
		verdict = judge_ownership(expected, after, copies, limit, shared, present, removing, before, arg_cost)
		if verdict != Exact {
			crash "Set.${label(op)} ownership (shared: ${Str.inspect(shared)}, present: ${Str.inspect(present)}): ${Str.inspect(verdict)}, ${after.to_str()} live against ${expected.to_str()}, ${copies.to_str()} allocations"
		}
		verify!(observed.value, reference(model, op), make, token, canonical, stop, mark!)
		if shared {
			verify!(previous, model, make, token, canonical, stop, mark!)
		}
		mode = if (shared) "shared" else "unique"
		mark!("exact ${mode} ${label(op)}")
		if arg_cost > 0 and (present or removing) {
			if ownership(expected, expected + arg_cost, 0, 0) != Leaked {
				crash "a retained argument went undetected"
			}
			mark!("mutant:retained argument")
		}
		if removing and present and !shared and member_cost > 0 {
			if ownership(expected, expected - 1, 0, 0) != OverReleased {
				crash "a double release went undetected"
			}
			mark!("mutant:double release")
		}
		if shared and !present and !removing {
			if ownership(expected, expected, limit + 1, limit) != Copied {
				crash "a second copy went undetected"
			}
			mark!("mutant:second copy")
		}
	}

	## Other operations: correct results on fresh unique or retained
	## storage, with the right operand retained in the shared replay.
	replay_bulk! : List(U8), Op, Bool, (U8 -> item), (U8 -> item), (item -> U8), (item -> U8), (U8 -> U8), U64, (Str, (() -> Set(item)) => Cost(item)), (Str => {}) => {}
		where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
	replay_bulk! = |model, op, shared, make, fresh, raw, token, canonical, stop, measure!, mark!| {
		raws = match op {
			Union(items) | Intersection(items) | Difference(items) => items
			_ => []
		}
		set = build_fresh(model, fresh, 0)
		previous = if (shared) set else Set.empty()
		other = Set.from_list(raws.map(fresh))
		kept = if (shared) other else Set.empty()
		observed = measure!("replay", || apply(set, other, op, make, raw))
		verify!(observed.value, reference(model, op), make, token, canonical, stop, mark!)
		if shared {
			verify!(previous, model, make, token, canonical, stop, mark!)
			if kept.to_list().map(token) != from_list(raws).map(canonical) {
				crash "Set.${label(op)} changed its retained right operand"
			}
		}
	}

	sizes : List(U64)
	sizes = [256, 512, 1024, 2048, 4096, 8192, 16384]

	inputs : U64, (U8 -> item) -> List(item)
	inputs = |n, make| List.from_iter((0.U64).until(n).iter().map(|i| make(i.to_u8_wrap())))
}
