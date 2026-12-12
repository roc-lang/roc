app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# repro for https://github.com/roc-lang/roc/issues/13588
#
# `List.update(xs, i, f) ?? xs` and `List.set(xs, i, v) ?? xs` on a uniquely
# owned list with spare capacity update it in place, so neither the outer list
# nor the element being updated is copied, and the loops allocate nothing. This
# holds for lists whose element type is not an integer, which the polymorphic
# `List.update`/`List.set` workers handle under `--specialize=no`.
run! : Str => Str
run! = |input| {
	# Derived from the runtime input so compile-time evaluation cannot remove
	# the work being measured.
	count = 1000 + Str.count_utf8_bytes(input)

	var $outer = [List.with_capacity(count)]
	update_before = Host.alloc_count!()
	var $i = 0
	while $i < count {
		$outer = $outer.update(0, |inner| inner.append($i)) ?? $outer
		$i = $i + 1
	}
	update_allocs = Host.alloc_count!() - update_before

	var $strs = [input, input]
	set_before = Host.alloc_count!()
	var $j = 0
	while $j < count {
		$strs = $strs.set(0, "c") ?? $strs
		$j = $j + 1
	}
	set_allocs = Host.alloc_count!() - set_before

	inner_len = $outer.get(0).map_ok(List.len) ?? 0

	expect inner_len == count
	expect $strs == ["c", input]
	expect update_allocs == 0
	expect set_allocs == 0

	"inner length: ${inner_len.to_str()}, update allocations: ${update_allocs.to_str()}, set allocations: ${set_allocs.to_str()}"
}
