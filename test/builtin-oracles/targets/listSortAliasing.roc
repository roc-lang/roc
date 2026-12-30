app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import SortNumbers
import SortProbe

Input : { values : List(U64), start : U8, len : U8 }

unchanged : List(U64), List(U64) -> Bool
unchanged = |snapshot, live| snapshot == live

test! : Input => Fuzz.Outcome
test! = |input| {
	base = input.values
	n = base.len()
	if n > 300 {
		return Fuzz.reject
	}
	Star.expect_no_leaks!(|| run_test!(input))
	Fuzz.keep
}

run_test! : Input => {}
run_test! = |input| {
	base = input.values
	n = base.len()
	SortProbe.boundary!(n)
	snapshot = base.map(|value| value)
	expected = SortNumbers.reference(snapshot, False)
	shared = Star.measure!("shared sort", || base.sort())
	SortProbe.check_budget!(n, Shared(8), shared.stats)
	if !unchanged(snapshot, base) {
		crash "sorting a shared list changed the retained alias"
	}
	SortNumbers.check!(expected, shared.value)
	if n >= 2 {
		Star.mark!("shared")
		if snapshot != expected {
			if unchanged(snapshot, shared.value) {
				crash "a write through the alias went undetected"
			}
			Star.mark!("mutant:sorted alias")
		}
	}

	# Build the expected window from indexed reads. Check the whole base
	# after sorting the window so writes inside it are observable too.
	start = input.start.to_u64()
	width = input.len.to_u64()
	var $window = []
	var $i = start
	while $i < start + width and $i < n {
		$window = $window.append(snapshot.get($i) ?? crash "snapshot length")
		$i = $i + 1
	}
	slice = base.sublist({ start, len: width })
	sliced = Star.measure!("slice", || slice.sort())
	SortProbe.check_budget!($window.len(), Shared(8), sliced.stats)
	SortNumbers.check!(SortNumbers.reference($window, False), sliced.value)
	if !unchanged(snapshot, base) {
		crash "sorting a slice changed its backing list"
	}
	if start > 0 and $window.len() >= 2 {
		Star.mark!("interior slice")
		if start + width > n {
			Star.mark!("clamped slice")
		}
	}

	spare = base.map(|item| item).reserve(128)
	unique = Star.measure!("reserved sort", || spare.sort())
	SortProbe.check_budget!(n, Direct(8), unique.stats)
	SortNumbers.check!(expected, unique.value)
	if n >= 32 {
		Star.mark!("spare capacity")
	}

	# Refcounted List(Str) aliasing (shared, slice, spare).
	str_base = snapshot.map(|x| "sort-str-${(x % 97).to_str()}-padded-past-small")
	str_snap = str_base.map(|s| s)
	str_shared = str_base.sort_with(|a, b| a.count_utf8_bytes().order_relative_to(b.count_utf8_bytes()))
	if str_base != str_snap or str_shared.len() != n {
		crash "refcounted shared sort mutated alias"
	}
	str_slice = str_base.sublist({ start, len: width }).sort_with(|a, b| a.count_utf8_bytes().order_relative_to(b.count_utf8_bytes()))
	if str_base != str_snap or str_slice.len() != $window.len() {
		crash "refcounted slice sort mutated backing list"
	}
	str_spare = str_base.map(|s| s).reserve(64).sort_with(|a, b| a.count_utf8_bytes().order_relative_to(b.count_utf8_bytes()))
	if str_spare != str_shared {
		crash "refcounted spare sort disagreed with shared sort"
	}
	Star.mark!("refcounted aliasing")
}

property = Fuzz.target_with!({
	examples: SortProbe.examples(|n| { values: SortProbe.sample(n), start: 1, len: 180 }).append(Fuzz.example({ name: "unsorted slice", revision: "1", make: || { values: [9, 3, 2, 1, 8], start: 1, len: 3 } })),
	name: "listSortAliasing",
	generator: Fuzz.map2(
		Fuzz.list(Fuzz.u64, 300),
		Fuzz.map2(Fuzz.u8, Fuzz.u8, |start, len| { start, len }),
		|values, bounds| { values, start: bounds.start, len: bounds.len },
	),
	test!,
	show: Str.inspect,
}).with_goals(SortNumbers.goals.concat(["shared", "interior slice", "clamped slice", "spare capacity", "refcounted aliasing", "mutant:sorted alias"]))

target = Star.suite([
	property,
	Bench.workload({ name: "shared", cases: SortProbe.sizes, setup: SortProbe.sample, run: List.sort, max_growth: NLogN }),
	Bench.workload({ name: "slice", cases: SortProbe.sizes, setup: |n| SortProbe.sample(n + 1).drop_first(1), run: List.sort, max_growth: NLogN }),
])
