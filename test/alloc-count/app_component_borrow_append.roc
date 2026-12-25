app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# An element read out of a uniquely owned list stays live across an append to
# that list. Only the element is read after the append, so the outer list is
# still uniquely owned at the append and grows in place: a pre-sized list
# appended to this way allocates nothing.
step_list_of_lists : List(List(U64)), List(U64) -> (List(List(U64)), U64)
step_list_of_lists = |xs, item|
	match xs {
		[elem, ..] => {
			next = xs.append(item)
			v = elem.get(next.len() % 8) ?? 0
			(next, v)
		}
		[] => (xs, 0)
	}

step_list_of_strs : List(Str), Str -> (List(Str), Bool)
step_list_of_strs = |xs, item|
	match xs {
		[elem, ..] => {
			next = xs.append(item)
			same = elem == (next.get(next.len() - 1) ?? "")
			(next, same)
		}
		[] => (xs, Bool.False)
	}

run! : Str => Str
run! = |input| {
	count = 1000 + Str.count_utf8_bytes(input)
	seed = Str.count_utf8_bytes(input).to_u64()
	inner = [seed, 1, 2, 3, 4, 5, 6, 7]
	text = Str.repeat("x", 40 + Str.count_utf8_bytes(input))

	var $lists = List.with_capacity(count + 1).append(inner)
	var $strs = List.with_capacity(count + 1).append(text)
	var $sum = 0
	var $matches = 0.U64

	before_lists = Host.alloc_count!()
	var $i = 0
	while $i < count {
		(next_lists, v) = step_list_of_lists($lists, inner)
		$lists = next_lists
		$sum = $sum + v
		$i = $i + 1
	}
	list_allocs = Host.alloc_count!() - before_lists

	before_strs = Host.alloc_count!()
	var $j = 0
	while $j < count {
		(next_strs, same) = step_list_of_strs($strs, text)
		$strs = next_strs
		$matches = if same $matches + 1 else $matches
		$j = $j + 1
	}
	str_allocs = Host.alloc_count!() - before_strs

	"lengths: ${$lists.len().to_str()} ${$strs.len().to_str()}, matches: ${$matches.to_str()}, allocations: ${list_allocs.to_str()} ${str_allocs.to_str()}"
}
