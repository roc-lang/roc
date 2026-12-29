# `List.append_sublist` copies the requested range even when the destination
# and the source are views into one allocation with different starts or lengths.
# The source is borrowed, so it must come back unchanged.
# The lists are built from the argument count so no stage can fold them.

numbers : U64 -> List(U64)
numbers = |n| {
	var $out = List.with_capacity(n)
	for i in (0.U64).until(n) {
		$out = $out.append(100 + i)
	}
	$out
}

heap_str : U64 -> Str
heap_str = |i| "heap string number ${i.to_str()} padded out"

window : List(a), U64, U64 -> List(a)
window = |list, start, len| list.sublist({ start, len })

main! = |args| {
	n = if List.len(args) > 100 0 else 64

	x = numbers(n)
	bytes = x.map(|i| i.to_u8_wrap())
	strs = x.map(heap_str)

	# The destination is the start of the source, and ends before the range.
	echo!("prefix ${Str.inspect(x.take_first(2).append_sublist(x, { start: 40, len: 8 }))}\n")
	echo!("prefix bytes ${Str.inspect(bytes.take_first(2).append_sublist(bytes, { start: 40, len: 8 }))}\n")
	echo!("prefix strs ${Str.inspect(strs.take_first(1).append_sublist(strs, { start: 40, len: 2 }) == [heap_str(100), heap_str(140), heap_str(141)])}\n")

	# Both are slices, which start at different items.
	echo!("siblings ${Str.inspect(window(x, 10, 3).append_sublist(window(x, 30, 20), { start: 5, len: 4 }))}\n")
	echo!("siblings strs ${Str.inspect(window(strs, 10, 1).append_sublist(window(strs, 30, 20), { start: 5, len: 2 }) == [heap_str(110), heap_str(135), heap_str(136)])}\n")
	echo!("overlapping ${Str.inspect(window(x, 10, 4).append_sublist(window(x, 12, 4), { start: 0, len: 4 }))}\n")

	# The destination is the whole list and the source is a slice of it.
	whole = x.append_sublist(window(x, 30, 20), { start: 5, len: 4 })
	echo!("whole ${Str.inspect(whole.len())} ${Str.inspect(whole.take_last(5))}\n")
	whole_strs = strs.append_sublist(window(strs, 30, 20), { start: 5, len: 2 })
	echo!("whole strs ${Str.inspect(whole_strs.take_last(3) == [heap_str(163), heap_str(135), heap_str(136)])}\n")

	echo!("unchanged ${Str.inspect(x == numbers(n))} ${Str.inspect(bytes == numbers(n).map(|i| i.to_u8_wrap()))} ${Str.inspect(strs == numbers(n).map(heap_str))}\n")

	# Nothing reads the list again. ARC can wrongly claim it is unique here at
	# `--opt=speed`, which shortens it in place while the source still shows the
	# items past its new end. The range must be read from the source even then.
	last_use = numbers(n)
	tail = last_use.drop_first(12)
	echo!("shortened ${Str.inspect(last_use.take_first(3).append_sublist(tail, { start: 2, len: 2 }))} ${Str.inspect(tail.len())}\n")
	Ok({})
}
