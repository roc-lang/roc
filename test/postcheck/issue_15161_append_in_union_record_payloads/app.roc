app [probe] { pf: platform "./platform/main.roc" }

# https://github.com/roc-lang/roc/issues/15161
# Each form's `push` appends to a list inside a record that is a tag union's
# payload, in a record that also holds `log`. The caller never uses that record
# again, so every append happens in place and the bytes `count` steps allocate
# grow linearly in `count`.
One : { tree : [Has({ items : List(U64), size : U64 }), Gone], log : List(U64) }

Two : { tree : [Has({ items : List(U64), other : List(U64) }), Gone], log : List(U64) }

Nested : { tree : [Has([Has({ items : List(U64), other : List(U64) }), Gone]), Gone], log : List(U64) }

Between : { tree : [Has({ inner : [Has({ items : List(U64), other : List(U64) }), Gone], size : U64 }), Gone], log : List(U64) }

# Every `push` is recursive, so that it stays a separate function under every
# lowering policy.
push_one : One, U64, U64 -> List(U64)
push_one = |s, item, k|
	if k == 0 {
		match s.tree {
			Has({ items, size }) => if (s.log.len() > size + 1000) [] else items.append(item)
			Gone => []
		}
	} else {
		push_one(s, item, k - 1)
	}

push_two : Two, U64, U64 -> List(U64)
push_two = |s, item, k|
	if k == 0 {
		match s.tree {
			Has({ items, other }) => if (s.log.len() > other.len() + 1000) [] else items.append(item)
			Gone => []
		}
	} else {
		push_two(s, item, k - 1)
	}

push_nested : Nested, U64, U64 -> List(U64)
push_nested = |s, item, k|
	if k == 0 {
		match s.tree {
			Has(Has({ items, other })) => if (s.log.len() > other.len() + 1000) [] else items.append(item)
			_ => []
		}
	} else {
		push_nested(s, item, k - 1)
	}

push_between : Between, U64, U64 -> List(U64)
push_between = |s, item, k|
	if k == 0 {
		match s.tree {
			Has({ inner: Has({ items, other }), size }) => if (s.log.len() > size + other.len() + 1000) [] else items.append(item)
			_ => []
		}
	} else {
		push_between(s, item, k - 1)
	}

# Another arm uses the whole record, so the union cannot leave it before the
# match.
push_whole : Two, U64, U64 -> List(U64)
push_whole = |s, item, k|
	if k == 0 {
		match s.tree {
			Has({ items, other }) => if (s.log.len() > other.len() + 1000) [] else items.append(item)
			Gone => if (weigh(s, 1) > 1000) s.log else []
		}
	} else {
		push_whole(s, item, k - 1)
	}

weigh : Two, U64 -> U64
weigh = |s, k|
	if k == 0 {
		match s.tree {
			Has({ items, other }) => items.len() + other.len() + s.log.len()
			Gone => s.log.len()
		}
	} else {
		weigh(s, k - 1)
	}

# A match on the union inside a match on the same union reads the record again,
# and the outer match's payload is still read afterwards, so nothing leaves the
# record before that.
rebuild : Two, U64 -> Two
rebuild = |s, k|
	if k == 0 {
		{
			log: s.log,
			tree: match s.tree {
				Has(outer) => {
					total = match s.tree {
						Has(inner) => inner.items.len() + inner.other.len()
						Gone => 0
					}
					Has({ items: outer.items.append(total), other: outer.other })
				}
				Gone => Gone
			},
		}
	} else {
		rebuild(s, k - 1)
	}

run_one : List(U64), U64 -> List(U64)
run_one = |items, n|
	if (n == 0) items else run_one(push_one({ tree: Has({ items, size: n }), log: [n] }, n, 1), n - 1)

run_two : List(U64), U64 -> List(U64)
run_two = |items, n|
	if (n == 0) items else run_two(push_two({ tree: Has({ items, other: [n] }), log: [n] }, n, 1), n - 1)

run_nested : List(U64), U64 -> List(U64)
run_nested = |items, n|
	if (n == 0) items else run_nested(push_nested({ tree: Has(Has({ items, other: [n] })), log: [n] }, n, 1), n - 1)

run_between : List(U64), U64 -> List(U64)
run_between = |items, n|
	if (n == 0) items else run_between(push_between({ tree: Has({ inner: Has({ items, other: [n] }), size: n }), log: [n] }, n, 1), n - 1)

run_whole : List(U64), U64 -> List(U64)
run_whole = |items, n|
	if (n == 0) items else run_whole(push_whole({ tree: Has({ items, other: [n] }), log: [n] }, n, 1), n - 1)

run_rebuild : Two, U64 -> List(U64)
run_rebuild = |s, n|
	if n == 0 {
		match s.tree {
			Has({ items, other }) => if (other.len() == 1) items else []
			Gone => []
		}
	} else {
		run_rebuild(rebuild(s, 1), n - 1)
	}

probe : { count : U64, form : U64 } -> U64
probe = |{ count, form }|
	match form {
		0 => run_one([], count).len()
		1 => run_two([], count).len()
		2 => run_nested([], count).len()
		3 => run_between([], count).len()
		4 => run_whole([], count).len()
		_ => run_rebuild({ tree: Has({ items: [], other: [count] }), log: [count] }, count).len()
	}
