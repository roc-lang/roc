# A copy-on-write list op whose arguments ask for no change (a swap of one
# index with itself, a copy of a range onto itself, an append of nothing)
# still claims a unique result, so an optimized build lets the `set` that
# follows write in place with no check. Each op must therefore copy a list
# another reference holds instead of handing it back. `drop_swap` of the last
# index swaps it with itself and then releases the dropped element in place,
# which frees an element the alias still holds unless the swap copied.
# The lists are built from the argument count so no stage can fold them.

numbers : U64 -> List(U64)
numbers = |n| {
	var $out = List.with_capacity(n)
	for i in (0.U64).until(n) {
		$out = $out.append(i)
	}
	$out
}

swap_then_set : List(U64) -> List(U64)
swap_then_set = |list| (list.swap(1, 1) ?? []).set(0, 99) ?? []

copy_then_set : List(U64) -> List(U64)
copy_then_set = |list| (list.copy_range_within(1, 1, 1) ?? []).set(0, 77) ?? []

append_then_set : List(U64) -> List(U64)
append_then_set = |list| list.append_sublist([5, 6], { start: 0, len: 0 }).set(0, 55) ?? []

append_bytes_then_set : List(U8) -> List(U8)
append_bytes_then_set = |list| (0x1234.U64.append_le_bytes_to(list, 0) ?? []).set(0, 44) ?? []

main! = |args| {
	n = if List.len(args) > 100 0 else 4

	a = numbers(n)
	swapped = swap_then_set(a)
	echo!("swap ${Str.inspect(a)} ${Str.inspect(swapped)}\n")

	b = numbers(n)
	copied = copy_then_set(b)
	echo!("copy ${Str.inspect(b)} ${Str.inspect(copied)}\n")

	c = numbers(n)
	appended = append_then_set(c)
	echo!("append ${Str.inspect(c)} ${Str.inspect(appended)}\n")

	d = numbers(n).map(|i| i.to_u8_wrap())
	appended_bytes = append_bytes_then_set(d)
	echo!("bytes ${Str.inspect(d)} ${Str.inspect(appended_bytes)}\n")

	strs = numbers(n).map(|i| "heap string number ${i.to_str()} padded out")
	dropped = strs.drop_swap(n - 1)
	echo!("drop_swap ${Str.inspect(strs)} ${Str.inspect(dropped)}\n")
	Ok({})
}
