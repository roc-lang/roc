# `go!` counts `cur` down to zero, appending once per step. On its last step
# it appends once more and then runs a loop that never returns to the loop
# head or leaves it, so the spare capacity measured at the head has to cover
# that extra append too. When it does not, the extra item is written past
# the end of `xs`'s allocation. The endless loop ends the program by
# overflowing its counter.
Wide : (U64, U64, U64, U64, U64, U64, U64, U64, U64, U64, U64)

go! : List(Wide), U64, List(Wide) => List(Wide)
go! = |xs, cur, other| {
	if cur == 0 {
		xs
	} else {
		stepped = List.append(xs, (1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1))
		next = cur.minus_wrap(1)
		last = if next != 0 {
			return go!(stepped, next, other)
		} else {
			List.append(stepped, (9, 9, 9, 9, 9, 9, 9, 9, 1, 777, 888))
		}
		echo!(Str.inspect(List.len(last)))
		echo!(Str.inspect(other))
		var $z = 0.U8
		while True {
			$z = $z + 1
		}
		last
	}
}

main! = |args| {
	arg = args.first() ?? "hello"
	n = Str.count_utf8_bytes(arg)
	xs = List.with_capacity(n)
	other = List.repeat((5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5), n)
	result = go!(xs, n, other)
	echo!(Str.inspect(List.len(result)))
	Ok({})
}
