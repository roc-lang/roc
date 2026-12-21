app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import SortProbe
import SortIndexed
import pf.Fuzz
import pf.Star

Order : [Before, Same, After]

## An element of exactly 96 bytes, the largest the sort builtin copies through
## the direct sorting path.
Narrow : {
	key : U64,
	position : U64,
	p1 : U64,
	p2 : U64,
	p3 : U64,
	p4 : U64,
	p5 : U64,
	p6 : U64,
	p7 : U64,
	p8 : U64,
	p9 : U64,
	p10 : U64,
}

## An element of 104 bytes, one field past that buffer, which makes the sort
## builtin order indices and then permute elements in place.
Wide : {
	key : U64,
	position : U64,
	p1 : U64,
	p2 : U64,
	p3 : U64,
	p4 : U64,
	p5 : U64,
	p6 : U64,
	p7 : U64,
	p8 : U64,
	p9 : U64,
	p10 : U64,
	p11 : U64,
}

WideRef : {
	key : U64,
	position : U64,
	label : Str,
	extra : Str,
	p1 : U64,
	p2 : U64,
	p3 : U64,
	p4 : U64,
	p5 : U64,
	p6 : U64,
	p7 : U64,
	p8 : U64,
}

wide_ref : U64, U64, U8 -> WideRef
wide_ref = |value, i, modulus| {
	key: value % modulus.to_u64(),
	position: i,
	label: "wide-label-${value.to_str()}-padded-past-small",
	extra: "wide-extra-${i.to_str()}-padded-past-small",
	p1: value,
	p2: i + 11,
	p3: i + 22,
	p4: i + 33,
	p5: i + 44,
	p6: i + 55,
	p7: i + 66,
	p8: i + 77,
}

sort_wide_ref : List(WideRef) -> List(WideRef)
sort_wide_ref = |data| data.sort_with(|a, b| order(a.key, b.key))

Input : { values : List(U64), modulus : U8, wide : Bool }

# Each payload field is distinct so a stride error or field swap is
# visible even within a group of equal keys.
narrow : U64, U64, U8 -> Narrow
narrow = |value, i, modulus| {
	key: value % modulus.to_u64(),
	position: i,
	p1: value,
	p2: i + 11,
	p3: i + 22,
	p4: i + 33,
	p5: i + 44,
	p6: i + 55,
	p7: i + 66,
	p8: i + 77,
	p9: i + 88,
	p10: i + 99,
}

wide : U64, U64, U8 -> Wide
wide = |value, i, modulus| {
	key: value % modulus.to_u64(),
	position: i,
	p1: value,
	p2: i + 11,
	p3: i + 22,
	p4: i + 33,
	p5: i + 44,
	p6: i + 55,
	p7: i + 66,
	p8: i + 77,
	p9: i + 88,
	p10: i + 99,
	p11: i + 110,
}

order : U64, U64 -> Order
order = |a, b| {
	if a < b {
		Before
	} else if a > b {
		After
	} else {
		Same
	}
}

original_order : U64, U64 -> SortIndexed.Order
original_order = |a, b| {
	if a == b {
		Same
	} else if a > b {
		After
	} else {
		Before
	}
}

sort_narrow : List(Narrow) -> List(Narrow)
sort_narrow = |data| data.sort_with(|a, b| order(a.key, b.key))

sort_wide : List(Wide) -> List(Wide)
sort_wide = |data| data.sort_with(|a, b| order(a.key, b.key))

test! : Input => Fuzz.Outcome
test! = |input| {
	n = input.values.len()
	if input.modulus == 0 or n > 300 {
		return Fuzz.reject
	}
	Star.expect_no_leaks!(|| run_test!(input))
	Fuzz.keep
}

run_test! : Input => {}
run_test! = |input| {
	n = input.values.len()
	SortProbe.boundary!(n)
	if input.wide {
		items = input.values.map_with_index(|v, i| wide(v, i, input.modulus))
		{ value, stats } = Star.measure!("indirect", || sort_wide(items))
		SortProbe.check_budget!(n, Indirect, stats)
		SortIndexed.check!(
			{
				length: n,
				original: |i| wide(input.values.get(i) ?? crash "missing wide item", i, input.modulus),
				position: |item| item.position,
				reindex: |item, position| { ..item, position },
				damage: |item| { ..item, p11: 0 },
				order: |a, b| original_order(a.key, b.key),
			},
			value,
		)
		ref_items = input.values.map_with_index(|v, i| wide_ref(v, i, input.modulus))
		ref_sorted = sort_wide_ref(ref_items)
		SortIndexed.check!(
			{
				length: n,
				original: |i| wide_ref(input.values.get(i) ?? crash "missing wide ref item", i, input.modulus),
				position: |item| item.position,
				reindex: |item, position| { ..item, position },
				damage: |item| { ..item, label: item.label.concat("!") },
				order: |a, b| original_order(a.key, b.key),
			},
			ref_sorted,
		)
		if n >= 132 {
			Star.mark!("104 bytes")
		}
	} else {
		items = input.values.map_with_index(|v, i| narrow(v, i, input.modulus))
		{ value, stats } = Star.measure!("direct", || sort_narrow(items))
		SortProbe.check_budget!(n, Direct(96), stats)
		SortIndexed.check!(
			{
				length: n,
				original: |i| narrow(input.values.get(i) ?? crash "missing narrow item", i, input.modulus),
				position: |item| item.position,
				reindex: |item, position| { ..item, position },
				damage: |item| { ..item, p10: 0 },
				order: |a, b| original_order(a.key, b.key),
			},
			value,
		)
		if n >= 132 {
			Star.mark!("96 bytes")
		}
	}
}

property = Fuzz.target_with!({
	examples: [False, True].join_map(
		|is_wide| SortProbe.lengths.map(
			|n|
				Fuzz.example({
					name: "${if (is_wide) "wide" else "narrow"}-${n.to_str()}",
					revision: "1",
					make: || { values: SortProbe.sample(n), modulus: 13, wide: is_wide },
				}),
		),
	),
	name: "listSortWideElements",
	generator: Fuzz.map2(
		Fuzz.map2(Fuzz.list(Fuzz.u64, 300), Fuzz.u8_in(1, 64), |values, modulus| { values, modulus }),
		Fuzz.u8_in(0, 1),
		|partial, kind| { values: partial.values, modulus: partial.modulus, wide: kind == 1 },
	),
	test!,
	show: Str.inspect,
}).with_goals(SortProbe.boundaries.concat(SortIndexed.stable_goals).concat(["96 bytes", "104 bytes"]))

target = Star.suite([
	property,
	Bench.in_place({ name: "direct", cases: SortProbe.sizes, setup: |n| SortProbe.sample(n).map_with_index(|v, i| narrow(v, i, 13)), update: sort_narrow, max_growth: NLogN }),
	Bench.in_place({ name: "indirect", cases: SortProbe.sizes, setup: |n| SortProbe.sample(n).map_with_index(|v, i| wide(v, i, 13)), update: sort_wide, max_growth: NLogN }),
])
