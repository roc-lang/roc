# Every iteration of a loop appends to a list read out of nested records, so
# each append must leave the records' own list unchanged. The outermost
# record's number is read after the loop.

multiples : U64 -> List(U64)
multiples = |count| {
	var $out = []
	for item in 0.U64..<count {
		$out = $out.append(item * 3 + 1)
	}
	$out
}

Pair : { inner : { pair : { first : List(U64), second : List(U64) }, third : List(U64) }, n : U64 }

make_pair : U64 -> Pair
make_pair = |n| { inner: { pair: { first: multiples(n), second: multiples(1) }, third: multiples(2) }, n }

append_to_pair : U64 -> List(List(U64))
append_to_pair = |n| {
	record = make_pair(n)
	inner = record.inner
	pair = inner.pair
	var $out = []
	for item in 0.U64..<3 {
		$out = $out.append(pair.first.append(item))
	}
	$out.append([record.n])
}

expect append_to_pair(5) == [[1, 4, 7, 10, 13, 0], [1, 4, 7, 10, 13, 1], [1, 4, 7, 10, 13, 2], [5]]

Matched : { inner : { found : [Items(List(U64)), Empty(Str)], other : List(U64) }, n : U64 }

make_matched : U64 -> Matched
make_matched = |n| { inner: { found: if (n > 100) Empty("none") else Items(multiples(n)), other: multiples(1) }, n }

append_to_payload : U64 -> List(List(U64))
append_to_payload = |n| {
	record = make_matched(n)
	inner = record.inner
	found = inner.found
	var $out = []
	for item in 0.U64..<3 {
		items = match found {
			Items(list) => list
			Empty(_) => []
		}
		$out = $out.append(items.append(item))
	}
	$out.append([record.n])
}

expect append_to_payload(5) == [[1, 4, 7, 10, 13, 0], [1, 4, 7, 10, 13, 1], [1, 4, 7, 10, 13, 2], [5]]

Deep : { a : { b : { c : { list : List(U64), y : List(U64) }, x : List(U64) } }, n : U64 }

make_deep : U64 -> Deep
make_deep = |n| { a: { b: { c: { list: multiples(n), y: multiples(1) }, x: multiples(2) } }, n }

append_to_deep : U64 -> List(List(U64))
append_to_deep = |n| {
	record = make_deep(n)
	a = record.a
	b = a.b
	c = b.c
	var $out = []
	for item in 0.U64..<3 {
		$out = $out.append(c.list.append(item))
	}
	$out.append([record.n])
}

expect append_to_deep(5) == [[1, 4, 7, 10, 13, 0], [1, 4, 7, 10, 13, 1], [1, 4, 7, 10, 13, 2], [5]]
