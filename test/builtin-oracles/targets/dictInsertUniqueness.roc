app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star

import pf.Bench
import DictProbe

fill : Dict(U64, U64), U64 -> Dict(U64, U64)
fill = |dict, n| {
	var $d = dict
	for i in (0.U64).until(n) {
		$d = $d.insert(i, i)
	}
	$d
}

test! : U64 => Fuzz.Outcome
test! = |n| {
	if n > 512 {
		return Fuzz.reject
	}
	start = Dict.with_capacity(n)
	unique = Star.measure!("unique", || fill(start, n))
	if !DictProbe.no_traffic(unique.stats) {
		crash "pre-sized insertion allocated"
	}

	# The first write may copy the backing tables. Further writes should
	# reuse the detached storage. Allow amortized growth after the copy.
	base = Dict.with_capacity(n + 1).insert(n, n)
	shared = Star.measure!("shared", || fill(base, n))
	if shared.stats.requested_bytes > 1024 + 256 * n {
		crash "shared inserts copied too much"
	}
	model = List.repeat(0.U64, n).map_with_index(|_, i| (i, i))
	DictProbe.check!(unique.value, model, |v| v.plus_wrap(1))
	if DictProbe.inspect(shared.value, model.append((n, n))) != Valid {
		crash "wrong shared result"
	}
	if DictProbe.inspect(base, [(n, n)]) != Valid {
		crash "the retained dictionary changed"
	}
	if n > 0 {
		if DictProbe.inspect(shared.value, [(n, n)]) != Count {
			crash "alias mutation survived"
		}
		Star.mark!("mutant:write through alias")
	}
	DictProbe.check_growth!(n)
	Fuzz.keep
}

property = Fuzz.target_with!({
	name: "dictInsertUniqueness",
	examples: DictProbe.counts,
	generator: Fuzz.u64_in(0, 512),
	test!,
	show: Str.inspect,
}).with_goals(DictProbe.goals.concat(["unique", "shared", "mutant:write through alias"]))

target = Star.suite([
	property,
	Bench.workload({
		name: "fill pre-sized table",
		cases: DictProbe.sizes,
		setup: |n| (Dict.with_capacity(n), n),
		run: |(d, n)| fill(d, n),
		max_growth: Linear,
	}),
])
