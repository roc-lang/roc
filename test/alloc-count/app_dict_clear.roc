app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Dict.clear never allocates for a dictionary built at runtime. Storage nothing
# else refers to is emptied in place and keeps its room. The entries and the
# bucket table are shared separately: overwriting or mapping values gives a
# dictionary its own entries while its table still belongs to the original too.
# When either one is shared, the cleared dictionary has no capacity.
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

sum : Dict(U64, U64) -> U64
sum = |dict| {
	# Looking up every key, including the missing ones, reads the whole table.
	var $found = 0
	var $key = 0
	while $key < 20 {
		$found = $found + dict.get($key).ok_or(0)
		$key = $key + 1
	}
	$found
}

show : Str, Dict(U64, U64), Cost -> Str
show = |name, dict, cost| {
	capacity = dict.capacity()
	refilled = dict.insert(3, 30).insert(4, 40)
	"${name}: allocs ${cost.allocs.to_str()}, bytes ${cost.bytes.to_str()}, len ${dict.len().to_str()}, capacity ${capacity.to_str()}, refilled sum ${sum(refilled).to_str()};"
}

run! : Str => Str
run! = |input| {
	count = Str.count_utf8_bytes(input)

	unique = build(1000, count)
	allocs_0 = Host.alloc_count!()
	bytes_0 = Host.alloc_bytes!()
	unique_cleared = unique.clear()
	unique_cost = { allocs: Host.alloc_count!() - allocs_0, bytes: Host.alloc_bytes!() - bytes_0 }

	# Once its original is gone, a mapped dictionary owns a table with room for
	# far more entries than its own entry list has.
	owner = build(1000, count).map(|_, value| value + 1)
	allocs_1 = Host.alloc_count!()
	bytes_1 = Host.alloc_bytes!()
	owner_cleared = owner.clear()
	owner_cost = { allocs: Host.alloc_count!() - allocs_1, bytes: Host.alloc_bytes!() - bytes_1 }

	filtered = build(1000, count).map(|_, value| value + 1)
	allocs_2 = Host.alloc_count!()
	bytes_2 = Host.alloc_bytes!()
	filtered_kept = filtered.keep_if(|(key, _)| key % 2 == 0)
	filtered_cost = { allocs: Host.alloc_count!() - allocs_2, bytes: Host.alloc_bytes!() - bytes_2 }

	original = build(1000, count)
	overwritten = original.insert(0, 5)
	allocs_3 = Host.alloc_count!()
	bytes_3 = Host.alloc_bytes!()
	overwritten_cleared = overwritten.clear()
	overwritten_cost = { allocs: Host.alloc_count!() - allocs_3, bytes: Host.alloc_bytes!() - bytes_3 }

	mapped = original.map(|_, value| value + 1)
	allocs_4 = Host.alloc_count!()
	bytes_4 = Host.alloc_bytes!()
	mapped_cleared = mapped.clear()
	mapped_cost = { allocs: Host.alloc_count!() - allocs_4, bytes: Host.alloc_bytes!() - bytes_4 }

	allocs_5 = Host.alloc_count!()
	bytes_5 = Host.alloc_bytes!()
	shared_cleared = original.clear()
	shared_cost = { allocs: Host.alloc_count!() - allocs_5, bytes: Host.alloc_bytes!() - bytes_5 }

	lines = [
		show("unique", unique_cleared, unique_cost),
		show("own oversized table", owner_cleared, owner_cost),
		"own oversized table filtered: allocs ${filtered_cost.allocs.to_str()}, bytes ${filtered_cost.bytes.to_str()}, len ${filtered_kept.len().to_str()}, sum ${sum(filtered_kept).to_str()};",
		show("overwritten copy", overwritten_cleared, overwritten_cost),
		show("mapped copy", mapped_cleared, mapped_cost),
		show("shared", shared_cleared, shared_cost),
		"original: len ${original.len().to_str()}, sum ${sum(original).to_str()}, capacity ${original.capacity().to_str()};",
	]
	Str.join_with(lines, "\n")
}
