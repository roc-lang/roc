app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Repro for issue 14079. `List.set(list, index, value) ?? list` on a uniquely
# owned list must update it in place when the items are refcounted too, so that
# both the list and the new item carry refcounted state into `List.set`. A loop
# of such writes allocates nothing no matter how many writes it makes.
set_str : List(Str), U64, Str -> List(Str)
set_str = |strs, index, fresh| List.set(strs, index, fresh) ?? strs

run! : Str => Str
run! = |input| {
	n = Str.count_utf8_bytes(input) * 2
	old = "original-long-heap-string-${n.to_str()}"
	fresh = "replacement-long-heap-string-${n.to_str()}"
	var $strs = List.repeat(old, n)

	before = Host.alloc_count!()
	var $i = 0
	while $i < n {
		$strs = set_str($strs, $i, fresh)
		$i = $i + 1
	}
	allocs = Host.alloc_count!() - before

	# A list still read after the write must be copied, not changed.
	shared = List.repeat(old, n)
	changed = set_str(shared, 0, fresh)
	expect List.count_if(shared, |str| str == fresh) == 0
	expect List.count_if(changed, |str| str == fresh) == 1

	set_count = List.count_if($strs, |str| str == fresh)
	"${n.to_str()} writes set ${set_count.to_str()} strings, allocations: ${allocs.to_str()}"
}
