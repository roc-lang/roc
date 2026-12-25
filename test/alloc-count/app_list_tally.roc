app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# List.tally updates the counts of items it has already seen in place, so its
# allocations depend on how many distinct items there are, not on the length of
# the list. A tally that copied the Dict for each item would still return the
# right counts, so the allocation counts are checked alongside the results.
numbers : U64, U64 -> List(U64)
numbers = |count, offset| {
	var $list = List.with_capacity(count)
	var $i = 0
	while $i < count {
		$list = List.append($list, offset + $i % 4)
		$i = $i + 1
	}
	$list
}

words : U64, U64 -> List(Str)
words = |count, offset| {
	var $list = List.with_capacity(count)
	var $i = 0
	while $i < count {
		$list = List.append($list, Str.repeat("a word long enough for the heap", offset + $i % 4))
		$i = $i + 1
	}
	$list
}

run! : Str => Str
run! = |input| {
	# Derived from the runtime input so compile-time evaluation cannot remove
	# the work being measured.
	offset = 1 + Str.count_utf8_bytes(input)
	count = 1000 + offset

	short = numbers(4, offset)
	short_before = Host.alloc_count!()
	short_counts = List.tally(short)
	short_allocs = Host.alloc_count!() - short_before
	expect short_counts.len() == 4

	long = numbers(count, offset)
	long_before = Host.alloc_count!()
	long_counts = List.tally(long)
	long_allocs = Host.alloc_count!() - long_before
	expect long_counts.len() == 4
	expect List.sum(long_counts.values()) == count

	strs = words(count, offset)
	strs_before = Host.alloc_count!()
	strs_counts = List.tally(strs)
	strs_allocs = Host.alloc_count!() - strs_before
	expect strs_counts.len() == 4
	expect List.sum(strs_counts.values()) == count

	shared = numbers(count, offset)
	shared_before = Host.alloc_count!()
	shared_counts = List.tally(shared)
	shared_allocs = Host.alloc_count!() - shared_before
	expect shared_counts == long_counts

	# --opt=speed drops expects, so the output reads `shared` after tally to keep
	# it shared there too.
	"tally allocations: short ${short_allocs.to_str()}, long ${long_allocs.to_str()}, strings ${strs_allocs.to_str()}, shared ${shared_allocs.to_str()}\ncounts: ${Str.inspect(long_counts.values())} ${strs_counts.len().to_str()}, shared input sum: ${List.sum(shared).to_str()}"
}
