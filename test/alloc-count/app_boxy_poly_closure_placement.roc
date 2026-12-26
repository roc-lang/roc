app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# repro for https://github.com/roc-lang/roc/issues/13588
#
# A polymorphic function that builds a closure capturing a value of its own
# type variable, and hands it to `List.update`, cannot know when it is
# compiled whether the capture holds reference-counted data. Under
# `--specialize=no` the closure is placed when it is built: in the frame
# when the capture holds none, so `bump` with `a = U64` allocates nothing;
# on the heap otherwise, so `List.update` can hand it to its body with the
# captures unshared. With `a = Str` that is one allocation per call, the
# closure itself: appending the captured string only retains it.
bump : List(List(a)), a -> List(List(a))
bump = |xs, x| xs.update(0, |inner| inner.append(x)) ?? xs

# The closure's body consumes a captured list. Handed over unshared, the
# closure gives its captures to the body, so `ys` is appended in place and
# the closure is the call's one allocation.
refill : List(List(a)), List(a), a -> List(List(a))
refill = |xs, ys, y| xs.update(0, |_| ys.append(y)) ?? xs

run! : Str => Str
run! = |input| {
	# Derived from the runtime input so compile-time evaluation cannot remove
	# the work being measured.
	count = 1000 + Str.count_utf8_bytes(input)

	var $scalars = [List.with_capacity(count)]
	scalar_before = Host.alloc_count!()
	var $i = 0
	while $i < count {
		$scalars = bump($scalars, $i)
		$i = $i + 1
	}
	scalar_allocs = Host.alloc_count!() - scalar_before

	# Long enough not to be a small string, and shared with `input`'s
	# derivation, so appending it only retains it.
	word = Str.concat("a string too long to be stored inline: ", input)
	var $strs = [List.with_capacity(count)]
	str_before = Host.alloc_count!()
	var $j = 0
	while $j < count {
		$strs = bump($strs, word)
		$j = $j + 1
	}
	str_allocs = Host.alloc_count!() - str_before

	var $lists = [List.with_capacity(count)]
	list_before = Host.alloc_count!()
	var $k = 0
	while $k < count {
		# Moving the inner list out of `$lists` leaves `ys` unshared.
		ys = $lists.get(0) ?? []
		$lists = refill($lists.set(0, []) ?? $lists, ys, $k)
		$k = $k + 1
	}
	list_allocs = Host.alloc_count!() - list_before

	scalar_len = $scalars.get(0).map_ok(List.len) ?? 0
	str_len = $strs.get(0).map_ok(List.len) ?? 0
	list_len = $lists.get(0).map_ok(List.len) ?? 0

	expect scalar_len == count
	expect str_len == count
	expect scalar_allocs == 0
	expect str_allocs == count
	expect list_len == count
	expect list_allocs == count

	"scalar capture: ${scalar_len.to_str()} items, ${scalar_allocs.to_str()} allocations; string capture: ${str_len.to_str()} items, ${str_allocs.to_str()} allocations; list capture: ${list_len.to_str()} items, ${list_allocs.to_str()} allocations"
}
