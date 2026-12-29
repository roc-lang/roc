app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Each loop updates one list of a record nested in its state every round, while
# helpers get the nested record, or a record holding it, and read or update some
# of its lists. The updated list is uniquely owned every round, so no round
# allocates. Each case reports the allocations its 20 rounds made, then the
# lengths of its lists.
Pair : { a : List(U64), b : List(U64) }

Outer : { pair : Pair, other : List(U64) }

# The nested record holds every list.
Only : { pair : Pair, n : U64 }

# Two records around the lists, neither with a list of its own.
Inside : { only : Only, m : U64 }

Deep : { outer : Outer, last : List(U64) }

# Recursive, so no optimization level inlines these.
push_a : Pair, U64 -> List(U64)
push_a = |p, k| if (k == 0) p.a.append(k) else push_a(p, k - 1)

count_b : Pair, U64 -> U64
count_b = |p, k| if (k == 0) List.len(p.b) else count_b(p, k - 1)

push_wrapped : [Wrap(Pair, U64), Nothing], U64 -> List(U64)
push_wrapped = |w, k| match w {
	Wrap(p, n) => if (k == 0) p.a.append(n) else push_wrapped(w, k - 1)
	Nothing => []
}

push_with : Pair, List(U64), U64 -> List(U64)
push_with = |p, b, k| if (k == 0) p.a.append(List.len(b)) else push_with(p, b, k - 1)

# Each of these only passes the nested record on.
outer_count : Outer, U64 -> U64
outer_count = |o, k| if (k == 0) count_b(o.pair, 1) else outer_count(o, k - 1)

outer_push : Outer, U64 -> List(U64)
outer_push = |o, k| if (k == 0) push_a(o.pair, 1) else outer_push(o, k - 1)

only_count : Only, U64 -> U64
only_count = |o, k| if (k == 0) count_b(o.pair, 1) + o.n else only_count(o, k - 1)

only_push : Only, U64 -> List(U64)
only_push = |o, k| if (k == 0) push_a(o.pair, 1) else only_push(o, k - 1)

inside_push : Inside, U64 -> List(U64)
inside_push = |i, k| if (k == 0) push_a(i.only.pair, 1) else inside_push(i, k - 1)

# Reads the record around the pair before every round, and the pair's other list
# after the call that takes the first.
inside_push_held : Inside, U64 -> List(U64)
inside_push_held = |i, k| {
	only = i.only
	if (k == 0) {
		a = push_a(only.pair, 1)
		if List.len(only.pair.b) > 1000 [] else a
	} else inside_push_held(i, k - 1)
}

deep_count : Deep, U64 -> U64
deep_count = |d, k| if (k == 0) outer_count(d.outer, 1) else deep_count(d, k - 1)

deep_push : Deep, U64 -> List(U64)
deep_push = |d, k| if (k == 0) outer_push(d.outer, 1) else deep_push(d, k - 1)

# These leave their argument alone when they fail.
try_whole : Pair, U64 -> Try(Pair, [Full])
try_whole = |p, k| if (k > 1000) Err(Full) else if (k == 999) try_whole(p, k + 1) else Ok({ ..p, a: p.a.append(k) })

try_part : Outer, U64 -> Try(List(U64), [Full])
try_part = |o, k| if (k > 1000) Err(Full) else if (k == 999) try_part(o, k + 1) else Ok(o.pair.a.append(k))

# Read no field of the pair, and only pass it on: first to a helper that takes
# one list, then to one that reads the other.
both : Pair, U64 -> List(U64)
both = |p, k| if (k > 0) both(p, k - 1) else {
	a = push_a(p, 1)
	if count_b(p, 1) > 1000 [] else a
}

both_wrapped : Pair, U64 -> List(U64)
both_wrapped = |p, k| if (k > 0) both_wrapped(p, k - 1) else {
	a = push_wrapped(if (k > 1000) Nothing else Wrap(p, 1), 1)
	if count_b(p, 1) > 1000 [] else a
}

# One branch gives away the record in the state whole, the other updates a list
# two records deeper.
advance : Inside, U64 -> [Done(Only), More(Inside)]
advance = |i, k| if (k > 1000) Done(i.only) else {
	only = i.only
	a = only_push(only, 1)
	More({ ..i, only: { ..only, pair: { ..only.pair, a } } })
}

nested : Outer, U64 -> Outer
nested = |s, k| if (k == 0) s else {
	pair = s.pair
	a = push_a(pair, 1)
	nested({ pair: { a, b: s.pair.b }, other: s.other }, k - 1)
}

tagged : [Full(Outer), Empty(U64)], U64 -> [Full(Outer), Empty(U64)]
tagged = |t, k| if (k == 0) t else match t {
	Full(s) => {
		pair = s.pair
		a = push_a(pair, 1)
		tagged(Full({ pair: { a, b: s.pair.b }, other: s.other }), k - 1)
	}
	Empty(n) => tagged(Empty(n + 1), k - 1)
}

wrapped : Outer, U64 -> Outer
wrapped = |s, k| if (k == 0) s else {
	a = push_wrapped(if (k > 1000) Nothing else Wrap(s.pair, k), 1)
	wrapped({ pair: { a, b: s.pair.b }, other: s.other }, k - 1)
}

beside : Outer, U64 -> Outer
beside = |s, k| if (k == 0) s else {
	pair = s.pair
	a = push_with(pair, s.pair.b, 1)
	beside({ pair: { a, b: s.pair.b }, other: s.other }, k - 1)
}

later : Outer, U64 -> Outer
later = |s, k| if (k == 0) s else {
	pair = s.pair
	a = push_wrapped(Wrap(pair, 1), 1)
	n = count_b(pair, 1)
	later({ ..s, pair: { ..pair, a: if (n > 1000) [] else a } }, k - 1)
}

passed_read : Outer, U64 -> Outer
passed_read = |s, k| if (k == 0) s else {
	a = s.pair.a.append(k)
	n = outer_count(s, 1)
	passed_read({ ..s, pair: { a: if (n > 1000) [] else a, b: s.pair.b } }, k - 1)
}

passed_push : Outer, U64 -> Outer
passed_push = |s, k| if (k == 0) s else {
	b = s.pair.b.append(k)
	a = outer_push(s, 1)
	passed_push({ ..s, pair: { a, b } }, k - 1)
}

only_passed : Only, U64 -> Only
only_passed = |s, k| if (k == 0) s else if k % 2 == 0 {
	a = only_push(s, 1)
	b = s.pair.b.append(only_count(s, 1))
	only_passed({ pair: { a, b }, n: k }, k - 1)
} else {
	b = s.pair.b.append(k)
	a = only_push(s, 1)
	only_passed({ pair: { a, b }, n: k }, k - 1)
}

pair_passed : Outer, U64 -> Outer
pair_passed = |s, k| if (k == 0) s else {
	a = if k % 2 == 0 both(s.pair, 1) else both_wrapped(s.pair, 1)
	pair_passed({ ..s, pair: { ..s.pair, a } }, k - 1)
}

advanced : Inside, U64 -> Inside
advanced = |s, k| if (k == 0) s else match advance(s, k) {
	Done(only) => { only, m: k }
	More(next) => advanced(next, k - 1)
}

inside_passed : Inside, U64 -> Inside
inside_passed = |s, k| if (k == 0) s else {
	a = if k % 2 == 0 inside_push(s, 1) else inside_push_held(s, 1)
	b = s.only.pair.b.append(k)
	inside_passed({ ..s, only: { ..s.only, pair: { a, b } } }, k - 1)
}

deep_passed : Deep, U64 -> Deep
deep_passed = |s, k| if (k == 0) s else {
	last = s.last.append(k)
	n = deep_count(s, 1)
	b = s.outer.pair.b.append(n)
	a = deep_push(s, 1)
	deep_passed({ outer: { pair: { a, b }, other: s.outer.other }, last }, k - 1)
}

failed_whole : Outer, U64 -> Outer
failed_whole = |s, k| if (k == 0) s else {
	next = match try_whole(s.pair, k) {
		Ok(pair) => { ..s, pair }
		Err(_) => s
	}
	failed_whole(next, k - 1)
}

failed_part : Outer, U64 -> Outer
failed_part = |s, k| if (k == 0) s else {
	next = match try_part(s, k) {
		Ok(a) => { ..s, pair: { ..s.pair, a } }
		Err(_) => { ..s, pair: { a: [], b: s.pair.b } }
	}
	failed_part(next, k - 1)
}

list : U64 -> List(U64)
list = |n| List.with_capacity(64).append(n)

start : U64 -> Outer
start = |n| { pair: { a: list(n), b: list(n + 1) }, other: list(n + 2) }

report : Str, U64, U64, Pair, List(U64) -> Str
report = |name, before, after, end, other| "${name} ${(after - before).to_str()}/${List.len(end.a).to_str()}/${List.len(end.b).to_str()}/${List.len(other).to_str()}"

outer! : Str, U64, U64 => Str
outer! = |name, case, n| {
	s = start(n)
	before = Host.alloc_count!()
	end = match case {
		0 => nested(s, 20)
		1 => wrapped(s, 20)
		2 => beside(s, 20)
		3 => later(s, 20)
		4 => passed_read(s, 20)
		5 => passed_push(s, 20)
		6 => failed_whole(s, 20)
		7 => failed_part(s, 20)
		_ => pair_passed(s, 20)
	}
	report(name, before, Host.alloc_count!(), end.pair, end.other)
}

tagged! : U64 => Str
tagged! = |n| {
	s = if (n > 1000) Empty(n) else Full(start(n))
	before = Host.alloc_count!()
	end = tagged(s, 20)
	after = Host.alloc_count!()
	match end {
		Full(o) => report("tagged", before, after, o.pair, o.other)
		Empty(_) => "tagged empty"
	}
}

only! : U64 => Str
only! = |n| {
	s = { pair: start(n).pair, n }
	before = Host.alloc_count!()
	end = only_passed(s, 20)
	report("only", before, Host.alloc_count!(), end.pair, [])
}

inside! : Str, U64, U64 => Str
inside! = |name, case, n| {
	s = { only: { pair: start(n).pair, n }, m: n }
	before = Host.alloc_count!()
	end = if (case == 0) inside_passed(s, 20) else advanced(s, 20)
	report(name, before, Host.alloc_count!(), end.only.pair, [])
}

deep! : U64 => Str
deep! = |n| {
	s = { outer: start(n), last: list(n) }
	before = Host.alloc_count!()
	end = deep_passed(s, 20)
	report("deep", before, Host.alloc_count!(), end.outer.pair, end.last)
}

run! : Str => Str
run! = |input| {
	n = Str.count_utf8_bytes(input)
	cases = [
		outer!("nested", 0, n),
		outer!("wrapped", 1, n),
		outer!("beside", 2, n),
		outer!("later", 3, n),
		outer!("passed read", 4, n),
		outer!("passed push", 5, n),
		outer!("failed whole", 6, n),
		outer!("failed part", 7, n),
		outer!("only passed", 8, n),
		tagged!(n),
		only!(n),
		inside!("inside", 0, n),
		inside!("advanced", 1, n),
		deep!(n),
	]
	Str.join_with(cases, ", ")
}
