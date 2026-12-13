app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star

import pf.Bench
import DictProbe

Input : { dict : Dict(U64, U64), n : U64 }

write : Input, U64 -> Dict(U64, U64)
write = |{ dict, n }, increment| {
	var $dict = dict
	for i in (0.U64).until(n) {
		$dict = $dict.insert(i, i + increment)
	}
	$dict
}

test! : U64 => Fuzz.Outcome
test! = |n| {
	if n > 512 {
		return Fuzz.reject
	}
	empty = Dict.with_capacity(n)
	inserted = Star.measure!("insert", || write({ dict: empty, n }, 0))
	if !DictProbe.no_traffic(inserted.stats) {
		crash "inserting into reserved storage allocated"
	}
	result = Star.measure!("overwrite", || write({ dict: inserted.value, n }, 1))
	if !DictProbe.no_traffic(result.stats) {
		crash "overwriting an existing key allocated"
	}
	model = List.repeat(0.U64, n).map_with_index(|_, i| (i, i + 1))
	DictProbe.check!(result.value, model, |v| v - 1)
	DictProbe.check_growth!(n)
	Fuzz.keep
}

property = Fuzz.target_with!({
	name: "dictInsertOverwrite",
	examples: DictProbe.counts,
	generator: Fuzz.u64_in(0, 512),
	test!,
	show: Str.inspect,
}).with_goals(DictProbe.goals.concat(["insert", "overwrite"]))

target = Star.suite([
	property,
	Bench.workload({
		name: "overwrite all entries",
		cases: DictProbe.sizes,
		setup: |n| { dict: write({ dict: Dict.with_capacity(n), n }, 0), n },
		run: |input| write(input, 1),
		max_growth: Linear,
	}),
])
