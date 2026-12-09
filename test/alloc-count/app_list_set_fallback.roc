app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Repro for issue 13214. `List.set(list, index, value) ?? list` on a uniquely
# owned list must update it in place, so a loop of such writes allocates
# nothing no matter how many writes it makes. The element type matters: a
# `Bool` argument carries no refcounted state, unlike the list it is written
# into.
set_true : List(Bool), U64 -> List(Bool)
set_true = |bits, index| List.set(bits, index, Bool.True) ?? bits

run! : Str => Str
run! = |input| {
	n = Str.count_utf8_bytes(input) * 2
	var $bits = List.repeat(Bool.False, n)

	before = Host.alloc_count!()
	var $i = 0
	while $i < n {
		$bits = set_true($bits, $i)
		$i = $i + 1
	}
	allocs = Host.alloc_count!() - before

	# A list still read after the write must be copied, not changed.
	shared = List.repeat(Bool.False, n)
	changed = set_true(shared, 0)
	expect List.count_if(shared, |bit| bit) == 0
	expect List.count_if(changed, |bit| bit) == 1

	set_count = List.count_if($bits, |bit| bit)
	"${n.to_str()} writes set ${set_count.to_str()} bits, allocations: ${allocs.to_str()}"
}
