app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# A checked update that hands its list back on failure, used as
# `update(xs, ..) ?? xs`, works in place on a uniquely owned list, so these
# loops allocate nothing. That holds however the update returns: `List.update`
# on a list of numbers returns its success and its failure through separate
# branches, and `add_at` returns early on failure.
add_at : List(U64), U64, U64 -> Try(List(U64), [OutOfBounds, TooBig])
add_at = |xs, index, amount| {
	if amount > 1000000 {
		return Err(TooBig)
	}
	if index >= xs.len() {
		return Err(OutOfBounds)
	}
	Ok(List.set(xs, index, amount) ?? [])
}

Point : { x : U64, y : U64 }

replace_first : List(Point), Point -> Try(List(Point), [Empty, Origin])
replace_first = |points, point| {
	if point.x + point.y == 0 {
		return Err(Origin)
	}
	if List.is_empty(points) {
		Err(Empty)
	} else {
		Ok(points.set(0, point) ?? [])
	}
}

run! : Str => Str
run! = |input| {
	# Derived from the runtime input so compile-time evaluation cannot remove
	# the work being measured.
	count = 1000 + Str.count_utf8_bytes(input)

	var $numbers = List.repeat(0, count)
	update_before = Host.alloc_count!()
	var $i = 0
	while $i < count {
		$numbers = $numbers.update($i, |x| x + 1) ?? $numbers
		$i = $i + 1
	}
	update_allocs = Host.alloc_count!() - update_before

	var $sums = List.repeat(0, count)
	add_before = Host.alloc_count!()
	var $j = 0
	while $j < count {
		$sums = add_at($sums, $j, 2) ?? $sums
		$j = $j + 1
	}
	add_allocs = Host.alloc_count!() - add_before

	var $points = List.repeat({ x: 0, y: 0 }, count)
	replace_before = Host.alloc_count!()
	var $k = 0
	while $k < count {
		$points = replace_first($points, { x: $k, y: 1 }) ?? $points
		$k = $k + 1
	}
	replace_allocs = Host.alloc_count!() - replace_before

	number_sum = $numbers.sum()
	sum_sum = $sums.sum()

	expect number_sum == count
	expect sum_sum == 2 * count
	expect $points.get(0) == Ok({ x: count - 1, y: 1 })

	"sums: ${number_sum.to_str()} ${sum_sum.to_str()}, update allocations: ${update_allocs.to_str()}, early return allocations: ${add_allocs.to_str()}, replace allocations: ${replace_allocs.to_str()}"
}
