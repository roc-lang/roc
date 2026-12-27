app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Each update below consumes every list of its argument when it succeeds and
# leaves the argument alone when it fails, so `update(x, ..) ?? x` on a uniquely
# owned argument allocates nothing on either outcome. Each one calls itself, so
# no build inlines it, and gets the lists out of its argument another way: from
# a field, from a field of a nested record, and from the payload of a tag.
Queue : { items : List(U64), used : U64 }

push : Queue, U64, U64 -> Try(Queue, [Full])
push = |queue, item, turns| if turns > 0 {
	push(queue, item + turns, turns - 1)
} else if item % 5 == 0 {
	Err(Full)
} else {
	Ok({ items: queue.items.append(item), used: queue.used + 1 })
}

Pair : { inner : { left : List(U64), right : List(U64) }, used : U64 }

push_both : Pair, U64, U64 -> Try(Pair, [Full])
push_both = |pair, item, turns| if turns > 0 {
	push_both(pair, item + turns, turns - 1)
} else if item % 5 == 0 {
	Err(Full)
} else {
	left = pair.inner.left.append(item)
	right = pair.inner.right.append(item + 1)
	Ok({ inner: { left, right }, used: pair.used + 1 })
}

Shape : [Empty, Lists(List(U64), List(U64))]

push_shape : Shape, U64, U64 -> Try(Shape, [Full])
push_shape = |shape, item, turns| if turns > 0 {
	push_shape(shape, item + turns, turns - 1)
} else if item % 5 == 0 {
	Err(Full)
} else {
	match shape {
		Empty => Err(Full)
		Lists(left, right) => Ok(Lists(left.append(item), right.append(item + 1)))
	}
}

run! : Str => Str
run! = |input| {
	# Derived from the runtime input so compile-time evaluation cannot remove
	# the work being measured.
	count = 1000 + Str.count_utf8_bytes(input)

	var $queue = { items: List.with_capacity(count), used: 0 }
	queue_before = Host.alloc_count!()
	var $i = 0
	while $i < count {
		$queue = push($queue, $i, $i % 3) ?? $queue
		$i = $i + 1
	}
	queue_allocs = Host.alloc_count!() - queue_before

	var $pair = { inner: { left: List.with_capacity(count), right: List.with_capacity(count) }, used: 0 }
	pair_before = Host.alloc_count!()
	var $j = 0
	while $j < count {
		$pair = push_both($pair, $j, $j % 3) ?? $pair
		$j = $j + 1
	}
	pair_allocs = Host.alloc_count!() - pair_before

	var $shape = if count > 0 Lists(List.with_capacity(count), List.with_capacity(count)) else Empty
	shape_before = Host.alloc_count!()
	var $k = 0
	while $k < count {
		$shape = push_shape($shape, $k, $k % 3) ?? $shape
		$k = $k + 1
	}
	shape_allocs = Host.alloc_count!() - shape_before

	shape_len = match $shape {
		Empty => 0
		Lists(left, right) => left.len() + right.len()
	}

	"lengths: ${$queue.items.len().to_str()} ${$pair.inner.left.len().to_str()} ${$pair.inner.right.len().to_str()} ${shape_len.to_str()}, allocations: ${queue_allocs.to_str()} ${pair_allocs.to_str()} ${shape_allocs.to_str()}"
}
