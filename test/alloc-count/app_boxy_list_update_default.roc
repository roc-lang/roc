app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# repro for https://github.com/roc-lang/roc/issues/13588
#
# `List.update(xs, i, f) ?? xs` and `List.set(xs, i, v) ?? xs` on a uniquely
# owned list with spare capacity update it in place, so neither the outer list
# nor the element being updated is copied, and the loops allocate nothing. This
# holds for lists whose element type is not an integer, which the polymorphic
# `List.update`/`List.set` workers handle under `--specialize=no`, and for a
# caller that is itself polymorphic, which matches the `Try` it gets back
# without knowing its layout.
update_first : List(a), (a -> a) -> List(a)
update_first = |xs, f| xs.update(0, f) ?? xs

run! : Str => Str
run! = |input| {
	# Derived from the runtime input so compile-time evaluation cannot remove
	# the work being measured.
	count = 1000 + Str.count_utf8_bytes(input)

	var $outer = [List.with_capacity(count)]
	update_before = Host.alloc_count!()
	var $i = 0
	while $i < count {
		i = $i
		$outer = $outer.update(0, |inner| inner.append(i)) ?? $outer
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

	var $nested = [List.with_capacity(count)]
	poly_before = Host.alloc_count!()
	var $k = 0
	while $k < count {
		k = $k
		$nested = update_first($nested, |inner| inner.append(k))
		$k = $k + 1
	}
	poly_allocs = Host.alloc_count!() - poly_before

	inner_len = $outer.get(0).map_ok(List.len) ?? 0
	nested_len = $nested.get(0).map_ok(List.len) ?? 0

	expect inner_len == count
	expect nested_len == count
	expect $strs == ["c", input]
	expect update_allocs == 0
	expect set_allocs == 0
	expect poly_allocs == 0

	"inner length: ${inner_len.to_str()}, update allocations: ${update_allocs.to_str()}, set allocations: ${set_allocs.to_str()}, polymorphic caller: ${nested_len.to_str()} items, ${poly_allocs.to_str()} allocations"
}
