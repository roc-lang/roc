app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Each loop's state holds a tag with several parts, and a round adds to one list
# in it while the others stay as they are. A round that fails gives back the
# state as it was, or puts it together again from the parts it named. Each case
# reports the allocations its rounds made, then a number computed from every item
# of every list its state holds.
Pair : { named : [Pair(List(U64), List(U64)), Neither], log : List(U64) }

Boxed : { named : [One({ a : List(U64), b : List(U64) }), Neither], log : List(U64) }

Sized : { log : List(U64), named : [Sized({ a : U64, b : List(U64), c : List(U64) }), Neither] }

Within : [Within(List(U64), [Both(List(U64), List(U64)), Done]), Neither]

Counted : { named : [Counted(List(U64), U64), Neither], log : List(U64) }

Triple : [Triple(List(U64), U64, List(U64), List(U64)), Neither]

Nested : { outer : [Outer([Inner([Lists(List(U64), List(U64)), Done]), Done], { a : List(U64), b : List(U64) }), Neither], log : List(U64) }

items : U64 -> List(U64)
items = |n| List.with_capacity(64).append(n).append(n + 1)

mixed : List(U64), U64 -> U64
mixed = |xs, start| List.fold(xs, start, |acc, x| (acc * 31 + x + 1) % 1000003)

add : List(U64), U64 -> Try(List(U64), [Bad])
add = |list, k| if (k > 900) add(list, k - 900) else if (k % 7 == 0) Err(Bad) else Ok(list.append(k))

add_both : { a : List(U64), b : List(U64) }, U64 -> Try({ a : List(U64), b : List(U64) }, [Bad])
add_both = |r, k| if (k > 900) add_both(r, k - 900) else if (k % 7 == 0) Err(Bad) else Ok({ a: r.a.append(k), b: r.b.append(k + 1) })

add_sized : { a : U64, b : List(U64), c : List(U64) }, U64 -> Try({ a : U64, b : List(U64), c : List(U64) }, [Bad])
add_sized = |r, k| if (k % 7 == 0) Err(Bad) else Ok({ a: r.a, b: r.b, c: r.c.append(k) })

add_once : List(U64), U64 -> Try(List(U64), [Bad])
add_once = |list, k| if (k % 7 == 0) Err(Bad) else Ok(list.append(k))

push : List(U64), U64 -> List(U64)
push = |list, k| if (k > 900) push(list, k - 900) else list.append(k)

# The state is needed whole when the helper fails.
one_of_pair : Pair, U64 -> Pair
one_of_pair = |s, k| if (k == 0) s else one_of_pair(
	match s.named {
		Pair(a, b) => match add(b, k) {
			Ok(new) => { ..s, named: Pair(a, new) }
			Err(_) => s
		}
		Neither => s
	},
	k - 1,
)

# A second helper takes the other part once the first one is done.
one_by_one : Pair, U64 -> Pair
one_by_one = |s, k| if (k == 0) s else one_by_one(
	match s.named {
		Pair(a, b) => match add(b, k) {
			Ok(second) => match add(a, k + 1) {
				Ok(first) => { ..s, named: Pair(first, second) }
				Err(_) => { ..s, named: Pair(a, second) }
			}
			Err(_) => s
		}
		Neither => s
	},
	k - 1,
)

# One helper takes both parts.
both_of_pair : Pair, U64 -> Pair
both_of_pair = |s, k| if (k == 0) s else both_of_pair(
	match s.named {
		Pair(a, b) => match add_both({ a, b }, k) {
			Ok(new) => { ..s, named: Pair(new.b, new.a) }
			Err(_) => s
		}
		Neither => s
	},
	k - 1,
)

# No helper can fail, and the rounds that match nothing give back the state.
pushed : Boxed, U64 -> Boxed
pushed = |s, k| if (k == 0) s else pushed(
	match s.named {
		One(r) => { ..s, named: One({ ..r, b: push(r.b, k) }) }
		Neither => s
	},
	k - 1,
)

both_pushed : Boxed, U64 -> Boxed
both_pushed = |s, k| if (k == 0) s else both_pushed(
	match s.named {
		One(r) => { ..s, named: One({ a: r.a.append(k), b: r.b.append(k) }) }
		Neither => s
	},
	k - 1,
)

# A record inside the tag, with the state, the tag's record, or neither of its
# lists given back on failure.
in_record : Boxed, U64 -> Boxed
in_record = |s, k| if (k == 0) s else in_record(
	match s.named {
		One(r) => match add(r.b, k) {
			Ok(new) => { ..s, named: One({ ..r, b: new }) }
			Err(_) => s
		}
		Neither => s
	},
	k - 1,
)

put_back : Boxed, U64 -> Boxed
put_back = |s, k| if (k == 0) s else put_back(
	match s.named {
		One(r) => match add(r.b, k) {
			Ok(new) => { ..s, named: One({ ..r, b: new }) }
			Err(_) => { ..s, named: One(r) }
		}
		Neither => s
	},
	k - 1,
)

given_up : Boxed, U64 -> Boxed
given_up = |s, k| if (k == 0) s else given_up(
	match s.named {
		One(r) => match add(r.b, k) {
			Ok(new) => { ..s, named: One({ ..r, b: new }) }
			Err(_) => { ..s, named: Neither }
		}
		Neither => s
	},
	k - 1,
)

# A number beside the list.
beside_number : Counted, U64 -> Counted
beside_number = |s, k| if (k == 0) s else beside_number(
	match s.named {
		Counted(list, count) => match add(list, k) {
			Ok(new) => { ..s, named: Counted(new, count + 1) }
			Err(_) => s
		}
		Neither => s
	},
	k - 1,
)

# The state is the tag.
of_three : Triple, U64 -> Triple
of_three = |s, k| if (k == 0) s else of_three(
	match s {
		Triple(a, n, b, c) => match add(b, k) {
			Ok(new) => Triple(a, n + 1, new, c)
			Err(_) => Triple(a, n, b, c)
		}
		Neither => s
	},
	k - 1,
)

# Tags inside a tag, any of which is given back.
nested : Nested, U64 -> Nested
nested = |s, k| if (k == 0) s else nested(
	match s.outer {
		Outer(first, second) => match first {
			Inner(lists) => match lists {
				Lists(a, b) => match add(a, k) {
					Ok(new) => { ..s, outer: Outer(Inner(Lists(new, b)), second) }
					Err(_) => if (k % 2 == 0) s else { ..s, outer: Outer(first, second) }
				}
				Done => { ..s, outer: Outer(Inner(lists), second) }
			}
			Done => { ..s, outer: Outer(first, second) }
		}
		Neither => s
	},
	k - 1,
)

# The helper is small enough to take the place of its call, and puts the tag's
# record together again itself.
sized : Sized, U64 -> Sized
sized = |s, k| if (k == 0) s else sized(
	match s.named {
		Sized(r) => match add_sized(r, k) {
			Ok(new) => { log: s.log, named: Sized(new) }
			Err(_) => s
		}
		Neither => s
	},
	k - 1,
)

# As above for the first of two helpers, with the lists in a tag inside the tag.
within : Within, U64 -> Within
within = |s, k| if (k == 0) s else within(
	match s {
		Within(log, inner) => match inner {
			Both(a, b) => match add_once(b, k) {
				Ok(second) => match add(a, k + 1) {
					Ok(first) => Within(log, Both(first, second))
					Err(_) => Within(log, Both(a, second))
				}
				Err(_) => Within(log, inner)
			}
			Done => Within(log, inner)
		}
		Neither => s
	},
	k - 1,
)

in_pair : Pair -> U64
in_pair = |s| match s.named {
	Pair(a, b) => mixed(s.log, mixed(b, mixed(a, 7)))
	Neither => mixed(s.log, 1)
}

in_boxed : Boxed -> U64
in_boxed = |s| match s.named {
	One(r) => mixed(s.log, mixed(r.b, mixed(r.a, 7)))
	Neither => mixed(s.log, 1)
}

pair! : Str, (Pair, U64 -> Pair), U64 => Str
pair! = |name, rounds, n| {
	s = { named: if (n > 900) Neither else Pair(items(n), items(n + 10)), log: items(n + 20) }
	before = Host.alloc_count!()
	end = rounds(s, 20)
	allocs = Host.alloc_count!() - before
	result(name, allocs, in_pair(end))
}

boxed! : Str, (Boxed, U64 -> Boxed), U64 => Str
boxed! = |name, rounds, n| {
	s = { named: if (n > 900) Neither else One({ a: items(n), b: items(n + 10) }), log: items(n + 20) }
	before = Host.alloc_count!()
	end = rounds(s, 20)
	allocs = Host.alloc_count!() - before
	result(name, allocs, in_boxed(end))
}

counted! : U64 => Str
counted! = |n| {
	s = { named: if (n > 900) Neither else Counted(items(n), n), log: items(n + 20) }
	before = Host.alloc_count!()
	end = beside_number(s, 20)
	allocs = Host.alloc_count!() - before
	contents = match end.named {
		Counted(list, count) => mixed(end.log, mixed(list, count))
		Neither => 0
	}
	result("beside number", allocs, contents)
}

three! : U64 => Str
three! = |n| {
	s = if (n > 900) Neither else Triple(items(n), n, items(n + 10), items(n + 20))
	before = Host.alloc_count!()
	end = of_three(s, 20)
	allocs = Host.alloc_count!() - before
	contents = match end {
		Triple(a, count, b, c) => mixed(c, mixed(b, mixed(a, count)))
		Neither => 0
	}
	result("of three", allocs, contents)
}

nested! : U64 => Str
nested! = |n| {
	first = if (n > 900) Done else Inner(if (n > 800) Done else Lists(items(n), items(n + 1)))
	s = { outer: if (n > 700) Neither else Outer(first, { a: items(n + 2), b: items(n + 3) }), log: items(n + 20) }
	before = Host.alloc_count!()
	end = nested(s, 20)
	allocs = Host.alloc_count!() - before
	contents = match end.outer {
		Outer(Inner(Lists(a, b)), r) => mixed(end.log, mixed(r.b, mixed(r.a, mixed(b, mixed(a, 7)))))
		_ => 0
	}
	result("nested", allocs, contents)
}

sized! : U64 => Str
sized! = |n| {
	s = { log: items(n + 20), named: if (n > 900) Neither else Sized({ a: n, b: items(n), c: items(n + 10) }) }
	before = Host.alloc_count!()
	end = sized(s, 20)
	allocs = Host.alloc_count!() - before
	contents = match end.named {
		Sized(r) => mixed(end.log, mixed(r.c, mixed(r.b, r.a)))
		Neither => 0
	}
	result("sized", allocs, contents)
}

within! : U64 => Str
within! = |n| {
	s = if (n > 900) Neither else Within(items(n + 20), if (n > 800) Done else Both(items(n), items(n + 10)))
	before = Host.alloc_count!()
	end = within(s, 20)
	allocs = Host.alloc_count!() - before
	contents = match end {
		Within(log, Both(a, b)) => mixed(log, mixed(b, mixed(a, 7)))
		_ => 0
	}
	result("within", allocs, contents)
}

result : Str, U64, U64 -> Str
result = |name, allocs, contents| "${name} ${allocs.to_str()}/${contents.to_str()}"

run! : Str => Str
run! = |input| {
	n = Str.count_utf8_bytes(input)
	cases = [
		pair!("one of pair", one_of_pair, n),
		pair!("one by one", one_by_one, n),
		pair!("both of pair", both_of_pair, n),
		boxed!("pushed", pushed, n),
		boxed!("both pushed", both_pushed, n),
		boxed!("in record", in_record, n),
		boxed!("put back", put_back, n),
		boxed!("given up", given_up, n),
		counted!(n),
		three!(n),
		nested!(n),
		sized!(n),
		within!(n),
	]
	Str.join_with(cases, ", ")
}
