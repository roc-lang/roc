# A tail-recursive function over a record becomes a loop whose variables are
# the record's fields. A call that passes a field along unchanged leaves that
# variable in place, so a copy of it made for another field in the same call
# is a second reference to the value the next round still reads. Each case
# below makes such a copy on one round, and on the last round changes the
# field with an operation that works in place when it holds the only
# reference. The copy must keep what it showed before the change.

text : U64 -> Str
text = |n| {
	var $out = Str.with_capacity(n * 16)
	for i in (0.U64).until(n) {
		$out = $out.concat("word${i.to_str()} lower case, ")
	}
	$out
}

numbers : U64 -> List(U64)
numbers = |n| {
	var $out = List.with_capacity(n)
	for i in (0.U64).until(n) {
		$out = $out.append(100 + i)
	}
	$out
}

# The copy is the whole string.
walk : { state : Str, kept : Str }, U64 -> Str
walk = |r, rounds| {
	if rounds == 0 {
		upper = r.state.with_ascii_uppercased()
		upper.concat(r.kept)
	} else {
		walk({ state: r.state, kept: r.state }, rounds - 1)
	}
}

# The copy is the whole list.
walk_list : { state : List(U64), kept : List(U64) }, U64 -> Str
walk_list = |r, rounds| {
	if rounds == 0 {
		set_len = r.state.set(0, 999).map_ok(|list| list.len())
		"${Str.inspect(set_len)} ${Str.inspect(r.kept)}"
	} else {
		walk_list({ state: r.state, kept: r.state }, rounds - 1)
	}
}

# Only every other round makes the copy.
walk_alternating : { state : Str, kept : Str }, U64 -> Str
walk_alternating = |r, rounds| {
	if rounds == 0 {
		upper = r.state.with_ascii_uppercased()
		upper.concat(r.kept)
	} else if rounds % 2 == 0 {
		walk_alternating({ state: r.state, kept: r.state }, rounds - 1)
	} else {
		walk_alternating(r, rounds - 1)
	}
}

# The copy is a slice of the list.
walk_slice : { state : List(U64), kept : List(U64) }, U64 -> Str
walk_slice = |r, rounds| {
	if rounds == 0 {
		set_len = r.state.set(0, 999).map_ok(|list| list.len())
		"${Str.inspect(set_len)} ${Str.inspect(r.kept)}"
	} else {
		walk_slice({ state: r.state, kept: r.state.take_first(2) }, rounds - 1)
	}
}

# The copy is a field of the record passed along.
walk_field : { state : { name : Str, size : U64 }, kept : Str }, U64 -> Str
walk_field = |r, rounds| {
	if rounds == 0 {
		upper = r.state.name.with_ascii_uppercased()
		upper.concat(r.kept)
	} else {
		walk_field({ state: r.state, kept: r.state.name }, rounds - 1)
	}
}

# The copy is stored in a record, and the last round changes the stored copy.
walk_stored : { state : Str, kept : { inner : Str } }, U64 -> Str
walk_stored = |r, rounds| {
	if rounds == 0 {
		upper = r.kept.inner.with_ascii_uppercased()
		upper.concat(r.state)
	} else {
		walk_stored({ state: r.state, kept: { inner: r.state } }, rounds - 1)
	}
}

main! = |args| {
	k = List.len(args)
	n = if k > 100 0 else 2
	echo!("string ${walk({ state: text(n), kept: text(1) }, 1 + k)}\n")
	echo!("list ${walk_list({ state: numbers(n), kept: numbers(1) }, 1 + k)}\n")
	echo!("alternating ${walk_alternating({ state: text(n), kept: text(1) }, 2 + k)}\n")
	echo!("slice ${walk_slice({ state: numbers(n + 1), kept: numbers(1) }, 1 + k)}\n")
	echo!("field ${walk_field({ state: { name: text(n), size: n }, kept: text(1) }, 1 + k)}\n")
	echo!("stored ${walk_stored({ state: text(n), kept: { inner: text(1) } }, 1 + k)}\n")
	Ok({})
}
