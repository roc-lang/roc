app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Dict.keep_if, and the Dict and Set filters built on it, compact a uniquely
# owned dictionary in place: neither its entries nor its bucket table is
# allocated again, and it keeps its capacity. A shared dictionary comes back as
# it is when every entry is kept; otherwise its result gets one list for the
# entries and one bucket table sized for the entries it kept, however much room
# the original reserved. A result with no entries has no bucket table.
#
# A table for 1,000 entries has 2,048 buckets of 8 bytes each.
build : U64, U64 -> Dict(U64, U64)
build = |room, count| {
	var $dict = Dict.with_capacity(room)
	var $i = 0
	while $i < count {
		$dict = $dict.insert($i, $i * 10)
		$i = $i + 1
	}
	$dict
}

Cost : { allocs : U64, bytes : U64 }

measure! : (() => Dict(U64, U64)) => (Dict(U64, U64), Cost)
measure! = |run_filter!| {
	allocs = Host.alloc_count!()
	bytes = Host.alloc_bytes!()
	result = run_filter!()
	(result, { allocs: Host.alloc_count!() - allocs, bytes: Host.alloc_bytes!() - bytes })
}

show : Str, Dict(U64, U64), Cost -> Str
show = |name, dict, cost| {
	# Looking up every key, including the missing ones, reads the whole table.
	var $found = 0
	var $key = 0
	while $key < 20 {
		$found = $found + dict.get($key).ok_or(0)
		$key = $key + 1
	}
	"${name}: allocs ${cost.allocs.to_str()}, bytes ${cost.bytes.to_str()}, len ${dict.len().to_str()}, sum ${$found.to_str()}, capacity ${dict.capacity().to_str()};"
}

run! : Str => Str
run! = |input| {
	count = Str.count_utf8_bytes(input)

	unique_some = build(1000, count)
	allocs_0 = Host.alloc_count!()
	bytes_0 = Host.alloc_bytes!()
	unique_some_kept = unique_some.keep_if(|(key, _)| key % 2 == 0)
	unique_some_cost = { allocs: Host.alloc_count!() - allocs_0, bytes: Host.alloc_bytes!() - bytes_0 }

	unique_none = build(1000, count)
	allocs_1 = Host.alloc_count!()
	bytes_1 = Host.alloc_bytes!()
	unique_none_kept = unique_none.drop_if(|(key, _)| key < count)
	unique_none_cost = { allocs: Host.alloc_count!() - allocs_1, bytes: Host.alloc_bytes!() - bytes_1 }

	shared = build(1000, count)
	(shared_some, shared_some_cost) = measure!(|| shared.keep_if(|(key, _)| key % 2 == 0))
	(shared_all, shared_all_cost) = measure!(|| shared.keep_if(|(key, _)| key < count))
	(shared_none, shared_none_cost) = measure!(|| shared.keep_if(|(key, _)| key >= count))
	(shared_again, shared_again_cost) = measure!(|| shared_none.keep_if(|(key, _)| key >= count))

	# The mapped dictionary has its own entries and shares the original's table.
	mapped = shared.map(|_, value| value + 1)
	(cleared, cleared_cost) = measure!(|| mapped.clear())

	lines = [
		show("unique some", unique_some_kept, unique_some_cost),
		show("unique none", unique_none_kept, unique_none_cost),
		show("shared some", shared_some, shared_some_cost),
		show("shared all", shared_all, shared_all_cost),
		show("shared none", shared_none, shared_none_cost),
		show("shared again", shared_again, shared_again_cost),
		show("cleared shared table", cleared, cleared_cost),
		show("refilled", shared_none.insert(3, 30).insert(4, 40), { allocs: 0, bytes: 0 }),
		show("original", shared, { allocs: 0, bytes: 0 }),
	]
	Str.join_with(lines, "\n")
}
