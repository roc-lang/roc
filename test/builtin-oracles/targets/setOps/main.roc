app [target] { model: "../../set-model/main.roc", pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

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
}).with_goals(Model.goals.concat(["shape U8", "shape Str", "shape List(Str)", "shape Dict(Str, List(Str))"]))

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
