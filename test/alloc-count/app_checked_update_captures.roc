app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# A checked update that hands its list back on failure works in place on a
# uniquely owned list whatever else the call is passed. Here the updates are
# closures, so each call builds a record of their captures after its list
# argument, and `move_point` is passed a record built at the call.
Point : { x : U64, y : U64 }

run! : Str => Str
run! = |input| {
	# Derived from the runtime input so compile-time evaluation cannot remove
	# the work being measured.
	count = 1000 + Str.count_utf8_bytes(input)
	limit = count + Str.count_utf8_bytes(input)

	set_below : List(U64), U64 -> Try(List(U64), [OutOfBounds, TooBig])
	set_below = |xs, index| {
		if index > limit {
			return Err(TooBig)
		}
		if index >= xs.len() {
			return Err(OutOfBounds)
		}
		Ok(List.set(xs, index, count) ?? [])
	}

	move_point : List(Point), Point -> Try(List(Point), [Empty, TooBig])
	move_point = |points, by| {
		if by.x > limit {
			return Err(TooBig)
		}
		if List.is_empty(points) {
			return Err(Empty)
		}
		Ok(points.set(0, { x: by.x + count, y: by.y }) ?? [])
	}

	var $numbers = List.repeat(0, count)
	set_before = Host.alloc_count!()
	var $i = 0
	while $i < count {
		$numbers = set_below($numbers, $i) ?? $numbers
		$i = $i + 1
	}
	set_allocs = Host.alloc_count!() - set_before

	var $points = List.repeat({ x: 0, y: 0 }, count)
	move_before = Host.alloc_count!()
	var $j = 0
	while $j < count {
		$points = move_point($points, { x: $j, y: 1 }) ?? $points
		$j = $j + 1
	}
	move_allocs = Host.alloc_count!() - move_before

	number_sum = $numbers.sum()

	expect number_sum == count * count
	expect $points.get(0) == Ok({ x: 2 * count - 1, y: 1 })

	"sum: ${number_sum.to_str()}, set allocations: ${set_allocs.to_str()}, move allocations: ${move_allocs.to_str()}"
}
