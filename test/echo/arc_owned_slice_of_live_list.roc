# A slice that is read after the last use of its list owns a reference to the
# list's allocation. Each case below takes such a slice and then uses the
# list once more, with an operation that changes a list in place when it
# holds the only reference. The slice must keep showing the items it was cut
# from. So must a string decoded from a list's bytes, which holds the list's
# allocation in the same way.

numbers : U64 -> List(U64)
numbers = |n| {
	var $out = List.with_capacity(n)
	for i in (0.U64).until(n) {
		$out = $out.append(100 + i)
	}
	$out
}

strs : U64 -> List(Str)
strs = |n| {
	var $out = List.with_capacity(n)
	for i in (0.U64).until(n) {
		$out = $out.append("heap string number ${i.to_str()} padded out long")
	}
	$out
}

letters : U64 -> List(U8)
letters = |n| {
	var $out = List.with_capacity(n)
	for i in (0.U64).until(n) {
		$out = $out.append(97 + i.to_u8_wrap())
	}
	$out
}

main! = |args| {
	n = if List.len(args) > 100 0 else 24

	a = numbers(n)
	set_view = a.take_first(4)
	set_len = a.set(0, 999).map_ok(|list| list.len())
	echo!("set ${Str.inspect(set_len)} ${Str.inspect(set_view)}\n")

	b = numbers(n)
	swap_view = b.take_first(4)
	swap_len = b.swap(0, 1).map_ok(|list| list.len())
	echo!("swap ${Str.inspect(swap_len)} ${Str.inspect(swap_view)}\n")

	c = numbers(n)
	reserve_view = c.take_first(24)
	reserved = c.reserve(500 + List.len(args) * 0)
	echo!("reserve ${Str.inspect(reserved.len())} ${Str.inspect(reserve_view)}\n")

	d = strs(n)
	tail = d.drop_first(22)
	head = d.take_first(2)
	echo!("head ${Str.inspect(head)}\n")
	echo!("tail ${Str.inspect(tail)}\n")

	# A string decoded from a list's bytes holds the list's allocation.
	e = letters(n)
	decoded = Str.from_utf8(e)
	decoded_set = e.set(0, 65).map_ok(|list| list.take_first(4))
	echo!("from_utf8 ${Str.inspect(decoded_set)} ${Str.inspect(decoded)}\n")

	f = letters(n)
	lossy = Str.from_utf8_lossy(f)
	lossy_set = f.set(0, 65).map_ok(|list| list.take_first(4))
	echo!("from_utf8_lossy ${Str.inspect(lossy_set)} ${Str.inspect(lossy)}\n")

	g = numbers(n)
	shortened = g.drop_at(n - 1)
	shortened_set = g.set(0, 999).map_ok(|list| list.len())
	echo!("drop_at ${Str.inspect(shortened_set)} ${Str.inspect(shortened.take_first(4))}\n")
	Ok({})
}
