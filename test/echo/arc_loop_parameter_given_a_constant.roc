# A function that calls itself in tail position is compiled to a loop, and
# its parameters become the loop's variables. Each function below passes a
# constant for one parameter on one path, so the loop's variable can hold
# either that constant or what the caller passed. What the caller passed is
# counted like any other value: a copy stored in the list must stay as it was
# when the original is changed in place afterwards, and both must be released
# exactly once. The first three never take the constant path; the last two
# do, after storing a copy of what the caller passed.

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
	var $out = List.with_capacity(n * 4)
	for i in (0.U64).until(n * 4) {
		$out = $out.append(i + 10)
	}
	$out
}

Rec : { name : Str, size : U64 }

named : U64 -> Rec
named = |n| { name: text(n), size: n }

keep_record_name : Rec, U64, List(Str) -> (Str, List(Str))
keep_record_name = |rec, k, acc| {
	if k == 0 {
		(rec.name.with_ascii_uppercased(), acc)
	} else if k == 2 {
		keep_record_name(rec, k - 1, acc.append(rec.name))
	} else if k > 100 {
		keep_record_name(named(1), k - 1, acc)
	} else {
		keep_record_name(rec, k - 1, acc)
	}
}

keep_str : Str, U64, List(Str) -> (Str, List(Str))
keep_str = |s, k, acc| {
	if k == 0 {
		(s.with_ascii_uppercased(), acc)
	} else if k == 2 {
		keep_str(s, k - 1, acc.append(s))
	} else if k > 100 {
		keep_str("a constant too long to be held in place", k - 1, acc)
	} else {
		keep_str(s, k - 1, acc)
	}
}

keep_list : List(U64), U64, List(List(U64)) -> (List(U64), List(List(U64)))
keep_list = |l, k, acc| {
	if k == 0 {
		(l.set(0, 999) ?? [], acc)
	} else if k == 2 {
		keep_list(l, k - 1, acc.append(l))
	} else if k > 100 {
		keep_list([1, 2, 3, 4], k - 1, acc)
	} else {
		keep_list(l, k - 1, acc)
	}
}

# The constant path is taken on the second round. The first round stores a
# copy of the caller's string, and the second changes that string, which the
# list still holds, before the constant replaces it.
swap_in_constant : Str, U64, List(Str) -> (Str, List(Str))
swap_in_constant = |s, k, acc| {
	if k == 0 {
		(s.with_ascii_uppercased(), acc)
	} else if k == 2 {
		swap_in_constant("a constant too long to be held in place", k - 1, acc.append(s.with_ascii_uppercased()))
	} else {
		swap_in_constant(s, k - 1, acc.append(s))
	}
}

swap_in_constant_list : List(U64), U64, List(List(U64)) -> (List(U64), List(List(U64)))
swap_in_constant_list = |l, k, acc| {
	if k == 0 {
		(l.append(7), acc)
	} else if k == 2 {
		swap_in_constant_list([1, 2, 3, 4], k - 1, acc.append(l.set(0, 999) ?? []))
	} else {
		swap_in_constant_list(l, k - 1, acc.append(l))
	}
}

main! = |args| {
	n = if List.len(args) > 100 0 else 3

	(r_upper, r_kept) = keep_record_name(named(n), n, [])
	echo!("record field ${r_upper}\n${Str.inspect(r_kept)}\n")

	(s_upper, s_kept) = keep_str(text(n), n, [])
	echo!("string ${s_upper}\n${Str.inspect(s_kept)}\n")

	(l_set, l_kept) = keep_list(numbers(n), n, [])
	echo!("list ${Str.inspect(l_set)}\n${Str.inspect(l_kept)}\n")

	(c_upper, c_kept) = swap_in_constant(text(n), n, [])
	echo!("constant taken ${c_upper}\n${Str.inspect(c_kept)}\n")

	(d_list, d_kept) = swap_in_constant_list(numbers(n), n, [])
	echo!("constant list taken ${Str.inspect(d_list)}\n${Str.inspect(d_kept)}\n")

	Ok({})
}
