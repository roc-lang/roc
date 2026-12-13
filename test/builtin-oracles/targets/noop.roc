app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star

## Both counters must detect a real allocation. Keeping the runtime-sized
## buffer through the measurement boundary prevents dead-code elimination.
no_traffic : Star.Stats -> Bool
no_traffic = |stats| stats.allocs == 0 and stats.reallocs == 0 and stats.requested_bytes == 0

test! : U8 => Fuzz.Outcome
test! = |size| {
	before = Star.alloc_count!()
	idle = Star.measure!("idle", || {})
	if Star.alloc_count!() != before or !no_traffic(idle.stats) {
		crash "noop allocated"
	}

	n = size.to_u64() + 1
	active = Star.measure!("allocate", || List.repeat(size, n))
	if active.value.len() != n or active.value.last() != Ok(size) {
		crash "allocation control produced the wrong value"
	}
	if no_traffic(active.stats) or active.stats.allocs != 1 or active.stats.requested_bytes < n or Star.alloc_count!() <= before {
		crash "allocation control missed the runtime buffer"
	}
	Star.mark!("mutant:allocated")
	Fuzz.keep
}

target = Fuzz.target_with!({
	name: "noop",
	examples: [0.U8, 31, 255].map(|size| Fuzz.example({ name: size.to_str(), revision: "1", make: || size })),
	generator: Fuzz.u8,
	test!,
	show: Str.inspect,
}).with_goals(["idle", "allocate", "mutant:allocated"])
