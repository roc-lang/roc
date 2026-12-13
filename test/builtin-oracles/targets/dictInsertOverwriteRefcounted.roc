app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star

import pf.Bench
import DictProbe

## Pre-build heap keys and list values so the measured loop isolates
## replacement of existing entries. The read-only control must also be free.
make_key : U64 -> Str
make_key = |n| "roc-star-dict-refcount-key-${U64.to_str(n)}"

Input : { dict : Dict(Str, List(U8)), keys : List(Str), vals : List(List(U8)) }

prepare : U64 -> Input
prepare = |n| {
	var $d = Dict.with_capacity(n)
	var $keys = List.with_capacity(n)
	var $vals = List.with_capacity(n)
	var $i = 0
	while $i < n {
		$d = Dict.insert($d, make_key($i), [U64.to_u8_wrap($i)])
		$keys = List.append($keys, make_key($i))
		$vals = List.append($vals, [U64.to_u8_wrap($i), 9])
		$i = $i + 1
	}

	{ dict: $d, keys: $keys, vals: $vals }
}

overwrite : Input -> Dict(Str, List(U8))
overwrite = |{ dict, keys, vals }| {
	var $d = dict
	for i in (0.U64).until(keys.len()) {
		k = keys.get(i) ?? crash "key missing"
		v = vals.get(i) ?? crash "value missing"
		$d = $d.insert(k, v)
	}
	$d
}

test! : U64 => Fuzz.Outcome
test! = |n| {
	if n > 512 {
		return Fuzz.reject
	}
	input = prepare(n)
	reads = Star.start_measure!("reads")
	var $sink = 0.U64
	for i in (0.U64).until(n) {
		k = input.keys.get(i) ?? crash "key missing"
		v = input.vals.get(i) ?? crash "value missing"
		$sink = $sink + k.count_utf8_bytes() + v.len()
	}
	if !DictProbe.no_traffic(reads.finish!()) or (n != 0 and $sink == 0) {
		crash "unexpected read cost"
	}
	result = Star.measure!("overwrite", || overwrite(input))
	if !DictProbe.no_traffic(result.stats) {
		crash "refcounted overwrite allocated"
	}
	model = List.repeat(0.U8, n).map_with_index(|_, i| (make_key(i), [i.to_u8_wrap(), 9]))
	DictProbe.check!(result.value, model, |v| v.drop_last(1))
	DictProbe.check_growth!(n)
	Fuzz.keep
}

property = Fuzz.target_with!({
	name: "dictInsertOverwriteRefcounted",
	examples: DictProbe.counts,
	generator: Fuzz.u64_in(0, 512),
	test!,
	show: Str.inspect,
}).with_goals(DictProbe.goals.concat(["reads", "overwrite"]))

target = Star.suite([
	property,
	Bench.workload({
		name: "overwrite heap entries",
		cases: DictProbe.sizes,
		setup: prepare,
		run: overwrite,
		max_growth: Linear,
	}),
])
