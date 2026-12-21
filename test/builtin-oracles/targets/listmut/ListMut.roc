import pf.Fuzz
import pf.Star
import OraclePolicy

ListMut :: {}.{
	# Storage shapes, element kinds, a reference model and the ownership and
	# allocation contract shared by the targets of the List operations that
	# mutate in place under a runtime uniqueness check.
	#
	# A case is a list of model values (U64) and a sequence of steps. Before
	# each step the current model is materialized in the storage shape the
	# step names, the operation runs inside `Star.measure!`, and the result
	# becomes the next model (and, for `Carried`, the next input as it is).
	# Every case runs once per element kind: plain U64, one heap string per
	# element, a nested List(Str) of heap strings, and the zero-sized `{}`,
	# so refcounted, nested refcounted and allocation-free elements see the
	# same steps.

	## How an operation's input list is stored. Logically equal inputs differ
	## only in this.
	##
	## * `Exact`: unique, capacity equal to the length.
	## * `Spare(k)`: unique, `k` spare slots.
	## * `Shared`: a second reference stays alive and is compared with an
	##   independent snapshot afterwards.
	## * `SharedSpare(k)`: the same with `k` spare slots, so even an empty
	##   list owns an allocation that the other reference keeps.
	## * `Slice(k)`: a unique seamless slice that starts `k` elements into its
	##   allocation; the elements before the window are still alive.
	## * `SharedSlice(k)`: the same slice while its whole owner stays alive.
	## * `Carried`: the previous step's result, as that step left it.
	Shape : [Exact, Spare(U8), Shared, SharedSpare(U8), Slice(U8), SharedSlice(U8), Carried]

	shape_gen : Fuzz.Generator(Shape)
	shape_gen = |state0| {
		{ value: kind, state: state1 } = state0.u64_in_inclusive_range(0, 6)
		{ value: amount, state: state2 } = state1.u64_in_inclusive_range(1, 20)
		k = amount.to_u8_wrap()
		shape = match kind {
			0 => Exact
			1 => Spare(k)
			2 => Shared
			3 => SharedSpare(k)
			4 => Slice(k)
			5 => SharedSlice(k)
			_ => Carried
		}
		{ value: shape, state: state2 }
	}

	## An index relative to the length of the list it is used on, so the
	## first, last, one-past-the-end and largest indices come up often.
	Pos : [Front(U8), Back(U8), Past(U8), Huge(U8)]

	pos_gen : Fuzz.Generator(Pos)
	pos_gen = |state0| {
		{ value: kind, state: state1 } = state0.u64_in_inclusive_range(0, 7)
		{ value: amount, state: state2 } = state1.u64_in_inclusive_range(0, 5)
		k = amount.to_u8_wrap()
		pos = match kind {
			0 | 1 | 2 => Front(k)
			3 | 4 => Back(k)
			5 | 6 => Past(k)
			_ => Huge(k)
		}
		{ value: pos, state: state2 }
	}

	## `Back(k)` past the front of a short list wraps to an index past its end.
	resolve : Pos, U64 -> U64
	resolve = |pos, len| match pos {
		Front(k) => k.to_u64()
		Back(k) => if (k.to_u64() < len) len - 1 - k.to_u64() else len + k.to_u64()
		Past(k) => len + k.to_u64()
		Huge(k) => U64.highest - k.to_u64()
	}

	values_gen : Fuzz.Generator(List(U64))
	values_gen = Fuzz.list(Fuzz.u64_in(0, 99), 24)

	## One element type: how to make an element from a model value, how many
	## live allocations a freshly made element owns, and whether the type is
	## zero-sized (its lists never allocate).
	Kind(a) : { make : U64 -> a, weight : U64 -> U64, unit : Bool }

	## A heap string: always longer than the 23-byte inline limit.
	text : U64 -> Str
	text = |n| "listmut element ${n.to_str()} lives on the heap"

	## A nested list of zero, one or two heap strings. The empty one owns no
	## allocation.
	nested : U64 -> List(Str)
	nested = |n| match n % 3 {
		0 => []
		1 => [text(n)]
		_ => [text(n), text(n.plus_wrap(1))]
	}

	plain_kind : Kind(U64)
	plain_kind = { make: |n| n, weight: |_| 0, unit: False }

	text_kind : Kind(Str)
	text_kind = { make: text, weight: |_| 1, unit: False }

	nested_kind : Kind(List(Str))
	nested_kind = {
		make: nested,
		weight: |n| match n % 3 {
			0 => 0
			1 => 2
			_ => 3
		},
		unit: False,
	}

	unit_kind : Kind({})
	unit_kind = { make: |_| {}, weight: |_| 0, unit: True }

	## The live allocations a run of freshly made elements owns.
	weigh : List(U64), (U64 -> U64) -> U64
	weigh = |values, weight| {
		var $total = 0
		for v in values {
			$total = $total + weight(v)
		}
		$total
	}

	## Independent reference helpers. They use only literals, `sublist`,
	## `concat` and iteration, never an operation these targets test.
	take : List(U64), U64 -> List(U64)
	take = |values, n| values.sublist({ start: 0, len: n })

	skip : List(U64), U64 -> List(U64)
	skip = |values, n| values.sublist({ start: n, len: values.len() })

	at : List(U64), U64 -> Try(U64, [OutOfBounds])
	at = |values, index| {
		var $i = 0
		for v in values {
			if $i == index {
				return Ok(v)
			}
			$i = $i + 1
		}
		Err(OutOfBounds)
	}

	at_or_crash : List(U64), U64 -> U64
	at_or_crash = |values, index| match at(values, index) {
		Ok(v) => v
		Err(_) => crash "reference read past the end of the model"
	}

	## `count` consecutive values starting at `base`.
	run_of : U64, U64 -> List(U64)
	run_of = |base, count| {
		var $out = []
		var $i = 0
		while $i < count {
			$out = $out.concat([base + $i])
			$i = $i + 1
		}
		$out
	}

	## Build a fresh list of freshly made elements with `extra` spare slots.
	build : List(U64), Kind(a), U64 -> List(a)
	build = |values, kind, extra| {
		var $out = List.with_capacity(values.len() + extra)
		for v in values {
			$out = $out.append((kind.make)(v))
		}
		$out
	}

	## How the live-allocation balance of an operation on this input is
	## predicted.
	##
	## * `Whole`: a unique list that owns its whole allocation. The balance is
	##   exact.
	## * `Window({ hidden, before })`: a unique seamless slice whose
	##   allocation also holds elements of total weight `hidden` before the
	##   window, the last of them of weight `before`. Either the allocation
	##   survives (exact balance with the hidden elements alive) or it is
	##   released with them (exact balance with them gone).
	## * `Unknown`: a carried result whose allocation may hold hidden
	##   elements. Only an upper bound applies: nothing beyond the result may
	##   stay alive.
	## * `Aliased`: another reference keeps the input and its elements alive,
	##   so nothing of the input may be freed.
	Storage : [Whole, Window({ hidden : U64, before : U64 }), Unknown, Aliased]

	## `spare` is capacity minus length; `had_block` whether the input owns
	## an allocation; `unit` whether its elements are zero-sized.
	Info : { storage : Storage, spare : U64, had_block : Bool, unit : Bool }

	Prepared(a) : { list : List(a), keep : List(a), keep_values : List(U64), info : Info }

	junk : List(U64), U8 -> List(U64)
	junk = |values, k| run_of(1000 + values.len(), k.to_u64())

	## Materialize `values` in the storage `shape` names. `carried` is the
	## previous result, used only by `Carried`.
	prepare : Shape, List(U64), List(a), Kind(a) -> Prepared(a)
	prepare = |shape, values, carried, kind| {
		n = values.len()
		owns = |b| b and !kind.unit
		match shape {
			Exact => {
				list = build(values, kind, 0)
				{ list, keep: [], keep_values: [], info: { storage: Whole, spare: 0, had_block: owns(n > 0), unit: kind.unit } }
			}
			Spare(k) => {
				list = build(values, kind, k.to_u64())
				{ list, keep: [], keep_values: [], info: { storage: Whole, spare: k.to_u64(), had_block: owns(list.capacity() > 0), unit: kind.unit } }
			}
			Shared => {
				list = build(values, kind, 0)
				{ list, keep: list, keep_values: values, info: { storage: Aliased, spare: 0, had_block: owns(n > 0), unit: kind.unit } }
			}
			SharedSpare(k) => {
				list = build(values, kind, k.to_u64())
				{ list, keep: list, keep_values: values, info: { storage: Aliased, spare: k.to_u64(), had_block: owns(list.capacity() > 0), unit: kind.unit } }
			}
			Slice(k) => {
				prefix = junk(values, k)
				owner = build(prefix.concat(values), kind, 0)
				list = owner.drop_first(k.to_u64())
				if k == 0 or n == 0 or kind.unit {
					# A unique list cut to nothing keeps its allocation and
					# releases every element. Zero-sized elements own nothing.
					{ list, keep: [], keep_values: [], info: { storage: Whole, spare: list.capacity() - n, had_block: owns(list.capacity() > 0), unit: kind.unit } }
				} else {
					hidden = weigh(prefix, kind.weight)
					before = (kind.weight)(at_or_crash(prefix, k.to_u64() - 1))
					{ list, keep: [], keep_values: [], info: { storage: Window({ hidden, before }), spare: 0, had_block: True, unit: kind.unit } }
				}
			}
			SharedSlice(k) => {
				if k == 0 {
					list = build(values, kind, 0)
					{ list, keep: list, keep_values: values, info: { storage: Aliased, spare: 0, had_block: owns(n > 0), unit: kind.unit } }
				} else {
					prefix = junk(values, k)
					all = prefix.concat(values)
					owner = build(all, kind, 0)
					list = owner.drop_first(k.to_u64())
					{ list, keep: owner, keep_values: all, info: { storage: Aliased, spare: 0, had_block: owns(n > 0), unit: kind.unit } }
				}
			}
			Carried => {
				spare = carried.capacity() - carried.len()
				had_block = owns(carried.capacity() > 0)
				{ list: carried, keep: [], keep_values: [], info: { storage: Unknown, spare, had_block, unit: kind.unit } }
			}
		}
	}

	shape_goal : Shape -> Str
	shape_goal = |shape| match shape {
		Exact => "shape exact"
		Spare(_) => "shape spare"
		Shared => "shape shared"
		SharedSpare(_) => "shape shared spare"
		Slice(_) => "shape slice"
		SharedSlice(_) => "shape shared slice"
		Carried => "shape carried"
	}

	shape_goals : List(Str)
	shape_goals = ["shape exact", "shape spare", "shape shared", "shape shared spare", "shape slice", "shape shared slice", "shape carried"]

	## What an operation may allocate and must release.
	##
	## * `calls`: the most allocation requests (allocations plus
	##   reallocations) it may make. Zero-sized elements allow none.
	## * `released`: the weight of input elements that leave the list and
	##   that the result does not hold. A unique input frees them before the
	##   statement ends; an aliased one must keep them.
	## * `discarded`: the weight of new values the result does not hold,
	##   freed whatever the input's storage.
	## * `out_block`: whether the result list owns an allocation.
	## * `lingering`: the weight of dropped elements that a seamless slice
	##   result may keep alive outside its window, released with the list.
	Contract : { calls : U64, released : U64, discarded : U64, out_block : Bool, lingering : U64 }

	Fault : [Correct, ExtraCalls, ReallocShared, Leaked, OverFreed, FreedRetained]

	ones : Bool -> U64
	ones = |b| if (b) 1 else 0

	## Judge one measured statement against the contract.
	footprint : Info, Contract, Star.Stats -> Fault
	footprint = |info, contract, stats| {
		if stats.allocs + stats.reallocs > (if (info.unit) 0 else contract.calls) {
			return ExtraCalls
		}
		ownership(info, contract, stats)
	}

	## Relaxing a call ceiling must never hide a simultaneous ownership fault.
	ownership : Info, Contract, Star.Stats -> Fault
	ownership = |info, contract, stats| {
		drop = contract.released + contract.discarded
		out = ones(contract.out_block and !info.unit)
		lingering = contract.lingering
		# Balances are compared as sums so nothing is subtracted below zero:
		# exit + in + drop == entry + out.
		got = stats.exit_live_allocs + ones(info.had_block) + drop
		match info.storage {
			Whole => {
				want = stats.entry_live_allocs + out
				if got == want or (lingering > 0 and got == want + lingering) {
					Correct
				} else if got > want + lingering {
					Leaked
				} else {
					OverFreed
				}
			}
			Window({ hidden, .. }) => {
				kept = stats.entry_live_allocs + 1
				# Released with its hidden elements, the old allocation leaves
				# only the result's fresh allocation, if any.
				replaced = stats.entry_live_allocs + stats.allocs + 1
				if got == kept or (lingering > 0 and got == kept + lingering) or got + 1 + hidden == replaced {
					Correct
				} else if got > kept + lingering {
					Leaked
				} else {
					OverFreed
				}
			}
			Unknown => {
				if got <= stats.entry_live_allocs + out + lingering {
					Correct
				} else {
					Leaked
				}
			}
			Aliased => {
				if stats.reallocs > 0 {
					ReallocShared
				} else if stats.deallocs > contract.discarded {
					FreedRetained
				} else if stats.deallocs < contract.discarded {
					Leaked
				} else {
					Correct
				}
			}
		}
	}

	## An operation that rejects its arguments consumes the input and returns
	## no list.
	rejected : List(U64), Kind(a), U64 -> Contract
	rejected = |values, kind, discarded| { calls: 0, released: weigh(values, kind.weight), discarded, out_block: False, lingering: 0 }

	## A read leaves the input alive and allocates nothing.
	read : Info -> Contract
	read = |info| { calls: 0, released: 0, discarded: 0, out_block: info.had_block, lingering: 0 }

	## The model and the actual list after a step.
	Next(a) : { values : List(U64), list : List(a) }

	## Run every step of a case on one element kind.
	run! : List(U64), List(step), (step, List(U64), List(a), Kind(a) => Next(a)), Kind(a) => {} where [a.is_eq : a, a -> Bool]
	run! = |start, steps, step!, kind| {
		var $values = start
		var $list = build(start, kind, 0)
		for s in steps {
			{ values, list } = step!(s, $values, $list, kind)
			$values = values
			$list = list
		}
		check_content($list, $values, kind, "final list")
	}

	## A model element with the identity of the element that holds it, for
	## operations that make several positions refer to one element. Fresh
	## storage gives every position its own element.
	Cell : { value : U64, id : U64 }

	fresh_cells : List(U64) -> List(Cell)
	fresh_cells = |values| {
		var $out = []
		var $i = 0
		for v in values {
			$out = $out.concat([{ value: v, id: $i }])
			$i = $i + 1
		}
		$out
	}

	cell_values : List(Cell) -> List(U64)
	cell_values = |cells| {
		var $out = []
		for c in cells {
			$out = $out.concat([c.value])
		}
		$out
	}

	holds : List(Cell), U64 -> Bool
	holds = |cells, id| {
		for c in cells {
			if c.id == id {
				return True
			}
		}
		False
	}

	## An identity no cell of `cells` uses.
	next_id : List(Cell) -> U64
	next_id = |cells| {
		var $top = 0
		for c in cells {
			if c.id >= $top {
				$top = c.id + 1
			}
		}
		$top
	}

	## The weight of the distinct elements of `before` that `after` no longer
	## holds.
	released_cells : List(Cell), List(Cell), (U64 -> U64) -> U64
	released_cells = |before, after, weight| {
		var $seen = []
		var $total = 0
		for c in before {
			if !holds($seen, c.id) and !holds(after, c.id) {
				$total = $total + weight(c.value)
			}
			$seen = $seen.concat([c])
		}
		$total
	}

	## The weight of the distinct elements of `cells`.
	weigh_cells : List(Cell), (U64 -> U64) -> U64
	weigh_cells = |cells, weight| released_cells(cells, [], weight)

	## The model (with identities) and the actual list after a step.
	CellNext(a) : { cells : List(Cell), list : List(a) }

	## Run every step of a case on one element kind, tracking identities.
	run_cells! : List(U64), List(step), (step, List(Cell), List(a), Kind(a) => CellNext(a)), Kind(a) => {} where [a.is_eq : a, a -> Bool]
	run_cells! = |start, steps, step!, kind| {
		var $cells = fresh_cells(start)
		var $list = build(start, kind, 0)
		for s in steps {
			{ cells, list } = step!(s, $cells, $list, kind)
			$cells = cells
			$list = list
		}
		check_content($list, cell_values($cells), kind, "final list")
	}

	## Every storage shape once, ending with the carried result.
	every_shape : List(Shape)
	every_shape = [Exact, Spare(2), Shared, SharedSpare(2), Slice(3), SharedSlice(1), Carried]

	valid_shape : Shape -> Bool
	valid_shape = |shape| match shape {
		Slice(k) | SharedSlice(k) => k > 0
		_ => Bool.True
	}

	require : Fault, Str, Star.Stats -> {}
	require = |fault, label, stats| {
		if fault != Correct {
			crash "${label}: ${Str.inspect(fault)} with ${Str.inspect(stats)}"
		}
	}

	## Boxy allocates the measurement closure before the window and frees
	## it inside. Remove that contribution before judging ownership, not
	## in response to a failed check: a leak could cancel out the free.
	operation_stats : Star.Stats -> Star.Stats
	operation_stats = |stats| {
		closure = OraclePolicy.when_boxy(1.U64, 0)
		{ ..stats, entry_live_allocs: stats.entry_live_allocs - closure, deallocs: stats.deallocs - closure }
	}

	footprint_for_policy : Info, Contract, Star.Stats -> Fault
	footprint_for_policy = |info, contract, raw_stats| direct_footprint(info, contract, operation_stats(raw_stats))

	## A direct measurement with no closure around the subject.
	direct_footprint : Info, Contract, Star.Stats -> Fault
	direct_footprint = |info, contract, stats|
		OraclePolicy.when_lss(footprint(info, contract, stats), ownership(info, contract, stats))

	## Compare a list with fresh elements made from model values.
	Content : [Same, WrongLength, WrongItem]

	content : List(a), List(U64), Kind(a) -> Content where [a.is_eq : a, a -> Bool]
	content = |actual, values, kind| {
		if actual.len() != values.len() {
			return WrongLength
		}
		var $i = 0
		for item in actual {
			if item != (kind.make)(at_or_crash(values, $i)) {
				return WrongItem
			}
			$i = $i + 1
		}
		Same
	}

	## Whether two model values make unequal elements. Distinct values can
	## make equal elements (every `{}`, every empty nested list), so a mutant
	## witness is only meaningful when the elements differ.
	differ : Kind(a), U64, U64 -> Bool where [a.is_eq : a, a -> Bool]
	differ = |kind, x, y| (kind.make)(x) != (kind.make)(y)

	## Whether two models make unequal lists.
	distinguishable : Kind(a), List(U64), List(U64) -> Bool where [a.is_eq : a, a -> Bool]
	distinguishable = |kind, xs, ys| content(build(xs, kind, 0), ys, kind) != Same

	## The retained reference must still hold its snapshot.
	check_keep : List(a), List(U64), Kind(a), Str -> {} where [a.is_eq : a, a -> Bool]
	check_keep = |keep, values, kind, label| {
		if content(keep, values, kind) != Same {
			crash "${label}: the operation changed a list another reference still holds"
		}
	}

	check_content : List(a), List(U64), Kind(a), Str -> {} where [a.is_eq : a, a -> Bool]
	check_content = |actual, values, kind, label| {
		verdict = content(actual, values, kind)
		if verdict != Same {
			crash "${label}: ${Str.inspect(verdict)}, expected ${Str.inspect(values)} (${actual.len().to_str()} items)"
		}
	}

	## A write through the retained reference must be caught by the snapshot
	## comparison.
	alias_mutant! : List(a), List(U64), Kind(a) => {} where [a.is_eq : a, a -> Bool]
	alias_mutant! = |keep, values, kind| {
		if !values.is_empty() and differ(kind, at_or_crash(values, 0), 999) {
			if content(keep.set(0, (kind.make)(999)) ?? crash "nonempty", values, kind) != WrongItem {
				crash "a write through a retained reference went undetected"
			}
			Star.mark!("mutant:alias write")
		}
	}

	## Realistic defects applied to a correct measurement: the deterministic
	## mutant witnesses each target requires of `footprint`.
	extra_copy : Star.Stats -> Star.Stats
	extra_copy = |stats| { ..stats, allocs: stats.allocs + 1, exit_live_allocs: stats.exit_live_allocs + 1 }

	kept_alive : Star.Stats -> Star.Stats
	kept_alive = |stats| { ..stats, exit_live_allocs: stats.exit_live_allocs + 1, deallocs: stats.deallocs - 1 }

	freed_early : Star.Stats -> Star.Stats
	freed_early = |stats| { ..stats, exit_live_allocs: stats.exit_live_allocs - 1, deallocs: stats.deallocs + 1 }

	## Exercise the footprint mutants on one real, accepted measurement.
	footprint_mutants! : Info, Contract, Star.Stats => {}
	footprint_mutants! = |info, contract, raw_stats| direct_mutants!(info, contract, operation_stats(raw_stats))

	direct_mutants! : Info, Contract, Star.Stats => {}
	direct_mutants! = |info, contract, stats| {
		match info.storage {
			Whole => {
				if contract.calls == 0 or info.unit {
					if footprint(info, contract, extra_copy(stats)) != ExtraCalls {
						crash "a copy of a unique list went undetected"
					}
					Star.mark!("mutant:copied unique")
				}
				if contract.released > 0 and contract.lingering == 0 and stats.deallocs > 0 {
					if ownership(info, contract, kept_alive(stats)) != Leaked {
						crash "a released element kept alive went undetected"
					}
					Star.mark!("mutant:kept released element")
				}
			}
			Aliased if !info.unit and stats.exit_live_allocs > 0 => {
				both = { ..stats, reallocs: contract.calls + 1 }
				if direct_footprint(info, contract, both) != OraclePolicy.when_lss(ExtraCalls, ReallocShared) {
					crash "a shared reallocation over budget went undetected"
				}
				if ownership(info, contract, freed_early(stats)) != FreedRetained {
					crash "freeing an element another reference holds went undetected"
				}
				Star.mark!("mutant:freed retained element")
			}
			_ => {}
		}
	}

	footprint_goals : List(Str)
	footprint_goals = ["mutant:copied unique", "mutant:kept released element", "mutant:freed retained element", "mutant:alias write"]
}
