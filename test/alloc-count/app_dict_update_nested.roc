app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# repro for https://github.com/roc-lang/roc/issues/13587
#
# `Dict.update` on a uniquely owned dictionary whose values are themselves
# refcounted lists hands each present value to the callback uniquely, so the
# callback's `List.append` and `List.set` mutate the inner list in place and
# no update allocates. Every inner list is created with spare capacity, so an
# in-place append does not need to grow it. A copying update would still
# return the correct dictionary, so the allocation counts are asserted
# alongside the results.
run! : Str => Str
run! = |input| {
	# Derived from the runtime input so compile-time evaluation cannot remove
	# the work being measured.
	count = 1000 + Str.count_utf8_bytes(input)

	var $appended = Dict.with_capacity(count)
	var $set = Dict.with_capacity(count)

	# Populate: every key is absent, so this takes the in-place path.
	var $index = 0
	while $index < count {
		$appended = Dict.insert($appended, $index, List.with_capacity(4).append($index))
		$set = Dict.insert($set, $index, List.with_capacity(4).append($index))
		$index = $index + 1
	}

	# Update with an inner append: every key is present, and every inner list
	# has room for the appended element.
	append_before = Host.alloc_count!()
	var $again = 0
	while $again < count {
		again = $again
		$appended = Dict.update(
			$appended,
			again,
			|r| match r {
				Ok(xs) => Ok(xs.append(again + 1))
				Err(Missing) => Ok([again])
			},
		)
		$again = $again + 1
	}
	append_allocs = Host.alloc_count!() - append_before

	# Update with an inner set: every key is present.
	set_before = Host.alloc_count!()
	var $setting = 0
	while $setting < count {
		setting = $setting
		$set = Dict.update(
			$set,
			setting,
			|r| match r {
				Ok(xs) => Ok(xs.set(0, setting + 1) ?? xs)
				Err(Missing) => Ok([setting])
			},
		)
		$setting = $setting + 1
	}
	set_allocs = Host.alloc_count!() - set_before

	expect Dict.len($appended) == count
	expect Dict.get($appended, count - 1) == Ok([count - 1, count])
	expect Dict.len($set) == count
	expect Dict.get($set, count - 1) == Ok([count])
	expect append_allocs == 0
	expect set_allocs == 0

	"entries: ${Dict.len($appended).to_str()} ${Dict.len($set).to_str()}, update allocations: ${append_allocs.to_str()} ${set_allocs.to_str()}"
}
