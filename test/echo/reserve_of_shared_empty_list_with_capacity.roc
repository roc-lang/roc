# `List.reserve` copies a list another reference holds. An empty list from
# `List.with_capacity` owns an allocation but no items, so its copy for a
# reserve of nothing has neither items nor capacity: the empty list, which
# holds no allocation. A reserve of more gives exactly that room. The
# original stays alive past both reserves, through the append that ends
# each line, and the capacity comes from the argument count so no stage
# can fold it.

main! = |args| {
	n = if List.len(args) > 100 0 else 4

	numbers : List(U64)
	numbers = List.with_capacity(n)
	none = numbers.reserve(0)
	some = numbers.reserve(3)
	echo!("numbers ${Str.inspect(none)} ${none.capacity().to_str()} ${Str.inspect(some)} ${some.capacity().to_str()} ${Str.inspect(numbers.append(7))}\n")

	strs : List(Str)
	strs = List.with_capacity(n)
	no_strs = strs.reserve(0)
	some_strs = strs.reserve(3)
	echo!("strs ${Str.inspect(no_strs)} ${no_strs.capacity().to_str()} ${Str.inspect(some_strs)} ${some_strs.capacity().to_str()} ${Str.inspect(strs.append("a heap string that outlives the reserves"))}\n")
	Ok({})
}
