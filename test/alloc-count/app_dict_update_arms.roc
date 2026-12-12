app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# `Dict.update` moves a present entry out of a uniquely owned dictionary's
# entries list while the callback runs. Every arm must leave the dictionary
# exactly as the copying path would: a replaced value, a removed last entry, a
# removed entry the last one moves into, an inserted key, and an unchanged
# dictionary. The keys are long enough to live on the heap and the values are
# lists, so both halves of each entry are refcounted. A dictionary that is
# also held elsewhere must keep its own entries unchanged. Updating present
# keys of the unique dictionary allocates nothing.
key : U64 -> Str
key = |n| "a key long enough to be stored on the heap, number ${n.to_str()}"

build : U64 -> Dict(Str, List(U64))
build = |count| {
	var $dict = Dict.with_capacity(count)
	var $index = 0
	while $index < count {
		$dict = Dict.insert($dict, key($index), List.with_capacity(4).append($index))
		$index = $index + 1
	}
	$dict
}

append_one : Dict(Str, List(U64)), U64 -> Dict(Str, List(U64))
append_one = |dict, n|
	Dict.update(
		dict,
		key(n),
		|r| match r {
			Ok(xs) => Ok(xs.append(n + 100))
			Err(Missing) => Ok([n + 200])
		},
	)

remove_one : Dict(Str, List(U64)), U64 -> Dict(Str, List(U64))
remove_one = |dict, n| Dict.update(dict, key(n), |_| Err(Missing))

run! : Str => Str
run! = |input| {
	# Derived from the runtime input so compile-time evaluation cannot remove
	# the work being measured.
	count = 8 + Str.count_utf8_bytes(input)

	# Present key, replaced value.
	replaced = append_one(build(count), 3)
	expect Dict.get(replaced, key(3)) == Ok([3, 103])
	expect Dict.len(replaced) == count

	# Present key, removed: the last entry, then one the last entry moves into.
	without_last = remove_one(replaced, count - 1)
	expect Dict.len(without_last) == count - 1
	expect Dict.get(without_last, key(count - 1)) == Err(KeyNotFound)
	without_middle = remove_one(without_last, 2)
	expect Dict.len(without_middle) == count - 2
	expect Dict.get(without_middle, key(2)) == Err(KeyNotFound)
	expect Dict.get(without_middle, key(count - 2)) == Ok([count - 2])
	expect Dict.get(without_middle, key(3)) == Ok([3, 103])

	# Missing key, inserted; missing key, left out.
	inserted = append_one(without_middle, count + 5)
	expect Dict.get(inserted, key(count + 5)) == Ok([count + 205])
	unchanged = remove_one(inserted, count + 6)
	expect Dict.len(unchanged) == count - 1

	# Every remaining key is still found after the removals moved entries.
	var $found = 0
	var $index = 0
	while $index < count - 2 {
		if $index != 2 and Dict.contains(unchanged, key($index)) {
			$found = $found + 1
		}
		$index = $index + 1
	}
	expect $found == count - 3

	# A dictionary that is also held elsewhere keeps its own entries.
	shared = build(count)
	shared_replaced = append_one(shared, 1)
	shared_removed = remove_one(shared, 1)
	shared_removed_middle = remove_one(shared, 0)
	expect Dict.get(shared, key(1)) == Ok([1])
	expect Dict.get(shared_replaced, key(1)) == Ok([1, 101])
	expect Dict.get(shared_removed, key(1)) == Err(KeyNotFound)
	expect Dict.get(shared_removed_middle, key(0)) == Err(KeyNotFound)
	expect Dict.get(shared_removed_middle, key(count - 1)) == Ok([count - 1])
	expect Dict.len(shared) == count

	# Updating present keys of a unique dictionary allocates nothing. The keys
	# are built before counting, since building one allocates.
	var $dict = build(count)
	var $keys = List.with_capacity(count)
	var $built = 0
	while $built < count {
		$keys = $keys.append(key($built))
		$built = $built + 1
	}
	update_before = Host.alloc_count!()
	var $again = 0
	while $again < count {
		$dict = Dict.update(
			$dict,
			$keys.get($again) ?? "",
			|r| match r {
				Ok(xs) => Ok(xs.append(100))
				Err(Missing) => Ok([200])
			},
		)
		$again = $again + 1
	}
	update_allocs = Host.alloc_count!() - update_before
	expect Dict.get($dict, key(0)) == Ok([0, 100])
	expect Dict.get($dict, key(count - 1)) == Ok([count - 1, 100])
	expect update_allocs == 0

	"arms: ${Dict.len(unchanged).to_str()} ${Dict.len(shared).to_str()}, update allocations: ${update_allocs.to_str()}"
}
