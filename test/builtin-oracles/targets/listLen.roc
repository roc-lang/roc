app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import OraclePolicy

Input : { n : U64, offset : U8, spare : U8 }

## Compute the count from the construction parameters. Neither capacity
## nor the length of the parent is the number of visible items.
verify : U64, U64 -> Bool
verify = |expected, actual| actual == expected

test! : Input => Fuzz.Outcome
test! = |{ n, offset, spare }| {
	if n > 2048 {
		return Fuzz.reject
	}
	start = offset.to_u64()
	parent = List.repeat(offset, n + start).reserve(spare.to_u64())
	view = parent.drop_first(start)
	{ value: actual, stats } = Star.measure!("len", || view.len())
	if OraclePolicy.lss_violated(stats.allocs != 0 or stats.reallocs != 0 or stats.requested_bytes != 0) {
		crash "unexpected allocation while measuring list length"
	}
	if !verify(n, actual) or parent.len() != n + start {
		crash "wrong visible length"
	}
	if n == 0 {
		Star.mark!("empty")
	}
	if n > 255 {
		Star.mark!("wide count")
	}
	if n > 0 and start > 0 {
		Star.mark!("slice")
		if verify(n, parent.len()) {
			crash "parent length survived"
		}
		Star.mark!("mutant:parent length")
	}
	if spare > 0 and start == 0 and n > 0 {
		if verify(n, parent.capacity()) {
			crash "capacity survived"
		}
		Star.mark!("mutant:capacity")
	}
	if n >= 256 {
		if verify(n, actual.to_u8_wrap().to_u64()) {
			crash "narrowed length survived"
		}
		Star.mark!("mutant:truncation")
	}
	Fuzz.keep
}

cases : List(Input)
cases = [
	{ n: 0, offset: 0, spare: 0 },
	{ n: 0, offset: 5, spare: 10 },
	{ n: 1, offset: 0, spare: 32 },
	{ n: 255, offset: 7, spare: 0 },
	{ n: 256, offset: 1, spare: 4 },
	{ n: 2048, offset: 255, spare: 255 },
]

property = Fuzz.target_with!({
	name: "listLen",
	examples: cases.map_with_index(|input, i| Fuzz.example({ name: "view-${i.to_str()}", revision: "1", make: || input })),
	generator: { n: Fuzz.u64_in(0, 2048), offset: Fuzz.u8, spare: Fuzz.u8 }.Fuzz,
	test!,
	show: Str.inspect,
}).with_goals(["empty", "wide count", "slice", "mutant:parent length", "mutant:capacity", "mutant:truncation"])

target = Star.suite([
	property,
	Bench.workload({
		name: "length of a slice",
		cases: [16, 64, 256, 1024, 4096, 16384],
		setup: |n| List.repeat(1.U8, n + 1).drop_first(1),
		run: |items| items.len(),
		max_growth: Constant,
	}),
])
