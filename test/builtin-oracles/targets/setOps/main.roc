app [target] { model: "../../set-model/main.roc", pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import model.Model

generator : Fuzz.Generator(Model.Input)
generator = {
	initial: Fuzz.list(Fuzz.u8, 64),
	capacity: Fuzz.u64_in(0, 100),
	stop: Fuzz.u64_in(0, 35),
	shared: Fuzz.map(Fuzz.u8_in(0, 1), |n| n == 1),
	ops: Fuzz.list(Fuzz.map({ kind: Fuzz.u8_in(0, 12), value: Fuzz.u8, capacity: Fuzz.u64_in(0, 100), items: Fuzz.list(Fuzz.u8, 32) }.Fuzz, |op| Model.operation(op.kind, op.value, op.capacity, op.items)), 32),
}.Fuzz

## The generator caps the initial list at 64 items and the operation sequence at
## 32 steps, with at most 32 items in each nested operation. Keep the complete
## model comparison within a fixed allocation budget for that bounded input.
## Observed fuzz inputs remain well below this conservative ceiling.
target = Fuzz.target_with!({
	examples: [],
	name: "setOps",
	generator,
	test!: |input| {
		if !Model.valid(input) {
			return Fuzz.reject
		}

		Star.expect_allocs_at_most!(20000, || Model.run(input, |raw| raw % 32, |item| item))
		Fuzz.keep
	},
	show: Str.inspect,
})
