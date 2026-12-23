app [target] { model: "../../set-model/main.roc", pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import pf.Bench
import model.Model
import OraclePolicy

generator : Fuzz.Generator(Model.Input)
generator = {
	initial: Fuzz.list(Fuzz.u8, 64),
	capacity: Fuzz.u64_in(0, 100),
	stop: Fuzz.u64_in(0, 35),
	shared: Fuzz.map(Fuzz.u8_in(0, 1), |n| n == 1),
	ops: Fuzz.list(Fuzz.map({ kind: Fuzz.u8_in(0, 12), value: Fuzz.u8, capacity: Fuzz.u64_in(0, 100), items: Fuzz.list(Fuzz.u8, 32) }.Fuzz, |op| Model.operation(op.kind, op.value, op.capacity, op.items)), 32),
}.Fuzz

make : U8 -> U8
make = |raw| raw % 32

## Heap text for key `k`: past the 24-byte small-string limit, with the key
## recoverable from its length alone.
text : U8 -> Str
text = |k| "k".repeat(24 + k.to_u64())

other_text : U8 -> Str
other_text = |k| "v".repeat(24 + k.to_u64())

key_of : Str -> U8
key_of = |s| (s.count_utf8_bytes() - 24).to_u8_wrap()

fresh_str : U8 -> Str
fresh_str = |raw| text(raw % 32)

fresh_list : U8 -> List(Str)
fresh_list = |raw| [text(raw % 32), other_text(raw % 32)]

fresh_dict : U8 -> Dict(Str, List(Str))
fresh_dict = |raw| Dict.single(text(raw % 32), [other_text(raw % 32), text(raw % 32)])

list_key : List(Str) -> U8
list_key = |items| key_of(items.first() ?? crash "an empty List(Str) Set member")

dict_key : Dict(Str, List(Str)) -> U8
dict_key = |dict| dict.fold(0, |_, key, _| key_of(key))

## The 32 representatives, built from a runtime byte so the compiler cannot
## lift the refcounted members into static storage. Lookups share them.
table : U8, (U8 -> item) -> (U8 -> item)
table = |shift, fresh| {
	items = Model.inputs(32, |i| fresh(i.plus_wrap(shift)))
	|raw| items.get((raw.minus_wrap(shift) % 32).to_u64()) ?? crash "missing representative"
}

static_seed_set : Set(U8)
static_seed_set = Set.from_list([10, 11, 12, 13, 14, 15, 16, 17])

check_hardening! : U8 => {}
check_hardening! = |shift| {
	# `#14056`: `Set.reserve` -> `ReserveAgain` list-header uniqueness check.
	s0 = Set.with_capacity(4).insert(fresh_str(shift)).insert(fresh_str(shift.plus_wrap(1)))
	s1 = s0.reserve(8)
	alias = s1
	s2 = s1.reserve(24)
	if s2.capacity() < s2.len() + 24 or alias.len() != 2 or !alias.contains(fresh_str(shift)) or s2 != alias {
		crash "Set.reserve ReserveAgain failed uniqueness or capacity"
	}
	s_uniq = Set.with_capacity(4).insert(fresh_str(shift.plus_wrap(2))).reserve(8).reserve(24)
	if s_uniq.capacity() < 25 or !s_uniq.contains(fresh_str(shift.plus_wrap(2))) {
		crash "unique Set.reserve ReserveAgain failed"
	}

	# `#13748`: ZST `Set({})`.
	z0 : Set({})
	z0 = if (shift % 2 == 0) Set.single({}) else Set.empty()
	z1 = z0.insert({})
	z_union = z1.union(Set.single({}))
	z_inter = z1.intersection(Set.single({}))
	z_diff = z1.difference(Set.single({}))
	if z_union.len() != 1 or z_inter.len() != 1 or !z_diff.is_empty() or !z1.remove({}).is_empty() or !z1.clear().is_empty() {
		crash "ZST Set({}) ops failed"
	}

	# `RM+D` #3: >6-entry seed-0 static `Set` constant branched into runtime churn.
	k_rt = 10 + (shift % 8)
	s_churn = static_seed_set.insert(20 + (shift % 5)).remove(k_rt).union(Set.single(30)).difference(Set.single(12))
	if static_seed_set.len() != 8 or !static_seed_set.contains(k_rt) {
		crash "static seed-0 Set constant mutated under runtime churn"
	}
	if Set.from_list(s_churn.to_list()) != s_churn or s_churn != Set.from_list(s_churn.to_list()) {
		crash "static seed-0 Set runtime churn failed bidirectional from_list/to_list"
	}
	if static_seed_set == s_churn {
		crash "static seed mutation went undetected"
	}
	Star.mark!("reserve again")
	Star.mark!("zst set")
	Star.mark!("static seed set")
	Star.mark!("mutant:static seed mutated")
}

## Each item shape runs the whole model: shared table members through the
## operation sequence, and freshly built unique members in every replay.
check! : Model.Input => {}
check! = |input| {
	shift = input.initial.first() ?? input.capacity.to_u8_wrap()
	run_shape! = |budget, build_item, build_fresh, key_read, key_canon|
		OraclePolicy.branch_lss!(
			|{}| Star.expect_allocs_at_most!(budget, || Model.run!(input, build_item, build_fresh, key_read, key_canon, make, measure!, Star.live_alloc_count!, Star.mark!)),
			|{}| Model.run_relaxed!(input, build_item, build_fresh, key_read, key_canon, make, measure!, Star.live_alloc_count!, Star.mark!),
		)
	run_shape!(20000, make, make, |k| k, |k| k)
	Star.mark!("shape U8")
	run_shape!(60000, table(shift, fresh_str), fresh_str, key_of, key_of)
	Star.mark!("shape Str")
	run_shape!(80000, table(shift, fresh_list), fresh_list, list_key, list_key)
	Star.mark!("shape List(Str)")
	run_shape!(120000, table(shift, fresh_dict), fresh_dict, dict_key, dict_key)
	Star.mark!("shape Dict(Str, List(Str))")
	check_hardening!(shift)
}

measure! : Str, (() -> Set(item)) => Model.Cost(item)
measure! = |label, action| {
	{ value, stats } = Star.measure!(label, || action())
	{ value, allocs: stats.allocs + stats.reallocs, bytes: stats.requested_bytes }
}

property = Fuzz.target_with!({
	examples: Model.examples.map(|(name, input)| Fuzz.example({ name, revision: "1", make: || input })),
	name: "setOps",
	generator,
	test!: |input| {
		if !Model.valid(input) {
			return Fuzz.reject
		}
		Star.expect_no_leaks!(|| check!(input))
		Fuzz.keep
	},
	show: Str.inspect,
}).with_goals(Model.goals.concat(["shape U8", "shape Str", "shape List(Str)", "shape Dict(Str, List(Str))", "reserve again", "zst set", "static seed set", "mutant:static seed mutated"]))

target = Star.suite([
	property,
	Bench.workload({
		name: "setOps distinct keys",
		cases: Model.sizes,
		setup: |n| List.from_iter((0.U64).until(n).iter()),
		run: |xs| xs.fold(Set.empty(), Set.insert),
		max_growth: Linear,
	}),
	Bench.in_place({
		name: "remove drain",
		cases: Model.sizes,
		setup: |n| List.from_iter((0.U64).until(n).iter()).fold(Set.with_capacity(n), Set.insert),
		update: |set| {
			n = set.len()
			var $s = set
			for i in (0.U64).until(n) {
				$s = $s.remove(i)
			}
			$s
		},
		max_growth: Linear,
	}),
	Bench.workload({
		name: "union",
		cases: Model.sizes,
		setup: |n| (
			List.from_iter((0.U64).until(n).iter()).fold(Set.with_capacity(n), Set.insert),
			List.from_iter((n // 2).until(n + n // 2).iter()).fold(Set.with_capacity(n), Set.insert),
		),
		run: |(a, b)| a.union(b),
		max_growth: Linear,
	}),
	Bench.workload({
		name: "intersection",
		cases: Model.sizes,
		setup: |n| (
			List.from_iter((0.U64).until(n).iter()).fold(Set.with_capacity(n), Set.insert),
			List.from_iter((n // 2).until(n + n // 2).iter()).fold(Set.with_capacity(n), Set.insert),
		),
		run: |(a, b)| a.intersection(b),
		max_growth: Linear,
	}),
	Bench.workload({
		name: "difference",
		cases: Model.sizes,
		setup: |n| (
			List.from_iter((0.U64).until(n).iter()).fold(Set.with_capacity(n), Set.insert),
			List.from_iter((n // 2).until(n + n // 2).iter()).fold(Set.with_capacity(n), Set.insert),
		),
		run: |(a, b)| a.difference(b),
		max_growth: Linear,
	}),
	Bench.workload({
		name: "to_hash",
		cases: Model.sizes,
		setup: |n| List.from_iter((0.U64).until(n).iter()).fold(Set.with_capacity(n), Set.insert),
		run: |s| Set.empty().insert(s).len(),
		max_growth: Linear,
	}),
])
