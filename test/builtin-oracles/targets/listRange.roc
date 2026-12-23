app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import OraclePolicy

Input : { start : U8, end : U8, inclusive : Bool }

materialize : Input -> List(U8)
materialize = |{ start, end, inclusive }| {
	range = if (inclusive) U8.range_inclusive_to(start, end) else U8.range_exclusive_to(start, end)
	List.from_iter(range.iter())
}

## Widen before computing the one-past-the-end value. 0..=255 has 256 items.
verify : Input, List(U8) -> [Correct, WrongCount, WrongItem]
verify = |input, items| {
	start = input.start.to_u64()
	stop = input.end.to_u64() + (if (input.inclusive) 1 else 0)
	count = if (stop > start) stop - start else 0
	if items.len() != count {
		return WrongCount
	}
	var $i = 0
	while $i < count {
		if items.get($i) != Ok((start + $i).to_u8_wrap()) {
			return WrongItem
		}
		$i = $i + 1
	}
	Correct
}

test! : Input => Fuzz.Outcome
test! = |input| {
	measured = Star.measure!("materialize", || materialize(input))
	values = measured.value
	if verify(input, values) != Correct {
		crash "range differs from widened arithmetic"
	}
	# The exact size hint permits a single byte buffer plus its header.
	if OraclePolicy.lss_violated(measured.stats.allocs + measured.stats.reallocs > 1 or measured.stats.requested_bytes > 64 + values.len()) {
		crash "range allocated more than one exact-sized buffer"
	}
	if input.start > input.end {
		Star.mark!("descending")
	}
	if values.len() == 256 {
		Star.mark!("full domain")
	}
	if input.start == input.end {
		if input.inclusive {
			Star.mark!("singleton")
		} else {
			Star.mark!("empty")
		}
	}
	if input.start <= input.end {
		if verify({ start: input.start, end: input.end, inclusive: !input.inclusive }, values) != WrongCount {
			crash "wrong endpoint survived"
		}
		Star.mark!("mutant:endpoint")
	}
	if values.len() >= 2 {
		if verify(input, values.rev()) != WrongItem {
			crash "reversed range survived"
		}
		Star.mark!("mutant:reversal")
	}
	Fuzz.keep
}

cases : List(Input)
cases = [
	{ start: 0, end: 255, inclusive: True },
	{ start: 0, end: 255, inclusive: False },
	{ start: 255, end: 255, inclusive: True },
	{ start: 42, end: 42, inclusive: False },
	{ start: 1, end: 0, inclusive: True },
	{ start: 254, end: 255, inclusive: False },
]

property = Fuzz.target_with!({
	name: "listRange",
	examples: cases.map_with_index(|input, i| Fuzz.example({ name: "bounds-${i.to_str()}", revision: "1", make: || input })),
	generator: { start: Fuzz.u8, end: Fuzz.u8, inclusive: Fuzz.map(Fuzz.u8, |x| x % 2 == 0) }.Fuzz,
	test!,
	show: Str.inspect,
}).with_goals(["materialize", "descending", "singleton", "empty", "full domain", "mutant:endpoint", "mutant:reversal"])

target = Star.suite([
	property,
	Bench.workload({
		name: "collect U8 range",
		cases: [8, 16, 32, 64, 128, 256],
		setup: |n| { start: 0.U8, end: (n - 1).to_u8_wrap(), inclusive: True },
		run: materialize,
		max_growth: Linear,
	}),
	Bench.workload({
		name: "collect U64 range",
		cases: [1024.U64, 2048, 4096, 8192, 16384, 32768, 65536],
		setup: |n| (0.U64).until(n),
		run: List.from_iter,
		max_growth: Linear,
	}),
])
