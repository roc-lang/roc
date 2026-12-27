app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# `push_item` takes the list out of its record argument and rebuilds the record
# on success, and leaves the record alone on failure. So `push_item(q, x) ?? q`
# on a uniquely owned record appends in place and allocates nothing.
Queue : { items : List(U64), used : U64 }

push_item : Queue, U64 -> Try(Queue, [Full])
push_item = |queue, item| if queue.used > 1000000 {
	Err(Full)
} else {
	Ok({ items: queue.items.append(item), used: queue.used + 1 })
}

run! : Str => Str
run! = |input| {
	# Derived from the runtime input so compile-time evaluation cannot remove
	# the work being measured.
	count = 1000 + Str.count_utf8_bytes(input)

	var $queue = { items: List.with_capacity(count), used: 0 }
	before = Host.alloc_count!()
	var $i = 0
	while $i < count {
		$queue = push_item($queue, 3) ?? $queue
		$i = $i + 1
	}
	allocs = Host.alloc_count!() - before
	sum = $queue.items.sum()

	expect sum == 3 * count

	"sum: ${sum.to_str()}, allocations: ${allocs.to_str()}"
}
