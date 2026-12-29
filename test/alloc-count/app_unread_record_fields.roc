app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Each loop builds a record for a helper that reads only some of its fields, and
# updates the lists the helper does not read. Those lists are uniquely owned
# every round, so no round allocates; only the text case allocates once, when its
# string literal first grows. Each case reports the allocations its 20 rounds
# made, then the lengths of its lists.
Pair : { a : List(U64), b : List(U64), n : U64 }

Outer : { pair : Pair, n : U64 }

Tagged : { cur : [Empty(U64), Full(List(U64))], b : List(U64), n : U64 }

Text : { a : Str, b : List(U64), n : U64 }

# Recursive, so no optimization level inlines these.
push_a : Pair, U64 -> List(U64)
push_a = |p, k| if (k == 0) p.a.append(k) else push_a(p, k - 1)

count_b : Pair, U64 -> U64
count_b = |p, k| if (k == 0) p.b.len() + p.n else count_b(p, k - 1)

sum_b : Pair, U64 -> U64
sum_b = |p, k| if (k == 0) p.b.fold(0, |x, y| x + y % 7) + p.n % 5 else sum_b(p, k - 1)

outer_count : Outer, U64 -> U64
outer_count = |o, k| if (k == 0) count_b(o.pair, 1) + o.n else outer_count(o, k - 1)

outer_push : Outer, U64 -> List(U64)
outer_push = |o, k| if (k == 0) push_a(o.pair, 1) else outer_push(o, k - 1)

# Each builds the other's argument, and neither reads the first list.
even_count : Outer, U64 -> U64
even_count = |o, k| if (k == 0) o.n else odd_count(o.pair, k - 1)

odd_count : Pair, U64 -> U64
odd_count = |p, k| if (k == 0) p.b.len() else even_count({ pair: p, n: k }, k - 1)

tagged_count : Tagged, U64 -> U64
tagged_count = |s, k| if (k == 0) s.b.len() + s.n else tagged_count(s, k - 1)

text_count : Text, U64 -> U64
text_count = |s, k| if (k == 0) s.b.len() + s.n else text_count(s, k - 1)

list_count : List(U64), U64 -> U64
list_count = |l, k| if (k == 0) l.len() else list_count(l, k - 1)

# Leaves its argument alone when it fails.
try_push : Outer, U64 -> Try(List(U64), [Full])
try_push = |o, k| if (k > 1000) Err(Full) else if (k == 999) try_push(o, k + 1) else Ok(o.pair.a.append(k))

# The rebuilt record's second list is read by one helper and grown afterwards.
rebuilt : Pair, U64 -> Pair
rebuilt = |s, k| if (k == 0) s else {
	b = s.b.append(k)
	next = { a: s.a, b, n: count_b(s, 1) }
	b2 = next.b.append(k)
	a = push_a(next, 1)
	rebuilt({ a, b: b2, n: k }, k - 1)
}

updated : Pair, U64 -> Pair
updated = |s, k| if (k == 0) s else {
	next = { ..s, n: k }
	b = next.b.append(k)
	a = push_a(next, 1)
	updated({ a, b, n: k }, k - 1)
}

# The helper reads the old list's length after the list has grown.
measured : Pair, U64 -> Pair
measured = |s, k| if (k == 0) s else {
	b = s.b.append(k)
	n = count_b(s, 1)
	measured({ ..s, b, n }, k - 1)
}

twice : Pair, U64 -> Pair
twice = |s, k| if (k == 0) s else {
	b = s.b.append(k)
	a = push_a(s, 1)
	next = { ..s, a, n: k }
	b2 = b.append(count_b({ ..next, n: 3 }, 1))
	twice({ ..next, b: b2 }, k - 1)
}

# The helper reads the elements of the list it is given.
folded : Pair, U64 -> Pair
folded = |s, k| if (k == 0) s else {
	a = s.a.append(k)
	n = sum_b({ ..s, n: k }, 1)
	folded({ a, b: s.b, n }, k - 1)
}

nested : Outer, U64 -> Outer
nested = |s, k| if (k == 0) s else {
	b = s.pair.b.append(k)
	n = outer_count({ pair: { a: [], b, n: k }, n: k }, 1)
	next = { pair: { a: s.pair.a, b, n }, n }
	b2 = next.pair.b.append(k)
	a = outer_push(next, 1)
	nested({ pair: { a, b: b2, n: k }, n: k }, k - 1)
}

mutual : Outer, U64 -> Outer
mutual = |s, k| if (k == 0) s else {
	a = s.pair.a.append(k)
	n = even_count(s, 3)
	mutual({ pair: { ..s.pair, a }, n }, k - 1)
}

failed : Outer, U64 -> Outer
failed = |s, k| if (k == 0) s else {
	next = match try_push(s, k) {
		Ok(a) => { ..s, pair: { ..s.pair, a, n: s.pair.n + 1 } }
		Err(_) => { ..s, pair: { ..s.pair, a: [] } }
	}
	failed(next, k - 1)
}

tagged : Tagged, U64 -> Tagged
tagged = |s, k| if (k == 0) s else match s.cur {
	Empty(_) => s
	Full(l) => {
		l2 = l.append(k)
		n = tagged_count({ ..s, n: k }, 1)
		tagged({ cur: Full(l2), b: s.b, n }, k - 1)
	}
}

# One branch keeps the tag as it was, so both branches meet before the next round.
kept : Tagged, U64 -> Tagged
kept = |s, k| if (k == 0) s else {
	cur = if (k % 3 == 0) s.cur else match s.cur {
		Empty(x) => Empty(x + 1)
		Full(l) => Full(l.append(k))
	}
	kept({ cur, b: s.b.append(k), n: k }, k - 1)
}

text : Text, U64 -> Text
text = |s, k| if (k == 0) s else {
	a = s.a.concat("xy")
	n = text_count({ ..s, n: k }, 1)
	text({ a, b: s.b, n }, k - 1)
}

bare : List(U64), U64 -> List(U64)
bare = |l, k| if (k == 0) l else {
	l2 = l.append(k)
	bare(l2.append(list_count(l, 1)), k - 1)
}

list : U64 -> List(U64)
list = |n| List.with_capacity(64).append(n)

report : Str, U64, U64, U64, U64 -> Str
report = |name, before, after, a, b| "${name} ${(after - before).to_str()}/${a.to_str()}/${b.to_str()}"

pair! : Str, U64, U64 => Str
pair! = |name, case, n| {
	s = { a: list(n), b: list(n + 1), n }
	before = Host.alloc_count!()
	end = match case {
		0 => rebuilt(s, 20)
		1 => updated(s, 20)
		2 => measured(s, 20)
		3 => twice(s, 20)
		_ => folded(s, 20)
	}
	report(name, before, Host.alloc_count!(), end.a.len(), end.b.len())
}

outer! : Str, U64, U64 => Str
outer! = |name, case, n| {
	s = { pair: { a: list(n), b: list(n + 1), n }, n }
	before = Host.alloc_count!()
	end = match case {
		0 => nested(s, 20)
		1 => mutual(s, 20)
		_ => failed(s, 20)
	}
	report(name, before, Host.alloc_count!(), end.pair.a.len(), end.pair.b.len())
}

tagged! : Str, U64, U64 => Str
tagged! = |name, case, n| {
	s = { cur: if (n > 1000) Empty(n) else Full(list(n)), b: list(n + 1), n }
	before = Host.alloc_count!()
	end = if (case == 0) tagged(s, 20) else kept(s, 20)
	after = Host.alloc_count!()
	size = match end.cur {
		Empty(x) => x
		Full(l) => l.len()
	}
	report(name, before, after, size, end.b.len())
}

text! : U64 => Str
text! = |n| {
	s = { a: Str.with_capacity(500).concat("a string too long to be stored inline"), b: list(n), n }
	before = Host.alloc_count!()
	end = text(s, 20)
	report("text", before, Host.alloc_count!(), end.a.count_utf8_bytes(), end.b.len())
}

bare! : U64 => Str
bare! = |n| {
	l = list(n)
	before = Host.alloc_count!()
	end = bare(l, 20)
	report("bare", before, Host.alloc_count!(), end.len(), 0)
}

run! : Str => Str
run! = |input| {
	n = Str.count_utf8_bytes(input)
	cases = [
		pair!("rebuilt", 0, n),
		pair!("updated", 1, n),
		pair!("measured", 2, n),
		pair!("twice", 3, n),
		pair!("folded", 4, n),
		outer!("nested", 0, n),
		outer!("mutual", 1, n),
		outer!("failed", 2, n),
		tagged!("tagged", 0, n),
		tagged!("kept", 1, n),
		text!(n),
		bare!(n),
	]
	Str.join_with(cases, ", ")
}
