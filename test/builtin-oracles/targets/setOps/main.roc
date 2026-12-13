app [target] { model: "../../set-model/main.roc", pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import pf.Bench
import model.Model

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

check! : Model.Input => {}
check! = |input| {
	Model.run!(input, make, |k| k, |k| k, make, measure!, Star.mark!)
}

measure! : Str, (() -> Set(U8)) => Model.Cost(U8)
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
		# Keep the original whole-property guard in addition to the
		# operation-level measurements used for regression detection.
		Star.expect_no_leaks!(|| Star.expect_allocs_at_most!(20000, || check!(input)))
		Fuzz.keep
	},
	show: Str.inspect,
}).with_goals(Model.goals)

target = Star.suite([
	property,
	Bench.workload({
		name: "setOps bounded keys",
		cases: Model.sizes,
		setup: |n| Model.inputs(n, make),
		run: |xs| xs.fold(Set.empty(), Set.insert),
		max_growth: Linear,
	}),
])
