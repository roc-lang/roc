app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# A function updates a list it reads out of its argument, and the caller is
# done with that list but still reads another part of the value holding it.
# Every such list reaches the update uniquely owned, whatever the value is
# wrapped in and whichever functions it passes through, so nothing allocates.
# Each case reports the allocations its calls made, then what they returned.
Pair : { a : List(U64), b : List(U64) }

Outer : { p : Pair, c : List(U64) }

Slot : [Full(List(U64)), Empty]

Slots : { x : Slot, y : List(U64) }

# Recursive, so no optimization level inlines these.
push_part : { m : U64, q : Pair }, U64 -> List(U64)
push_part = |w, k| if k == 0 w.q.a.append(w.m) else push_part(w, k - 1)

push_tag : [Has(Pair), Gone], U64 -> List(U64)
push_tag = |t, k| if k == 0 (match t { Has(p) => p.a.append(7), Gone => [] }) else push_tag(t, k - 1)

push_slot : { m : U64, q : Slots }, U64 -> List(U64)
push_slot = |w, k| if k == 0 (match w.q.x { Full(xs) => xs.append(w.m), Empty => [] }) else push_slot(w, k - 1)

push_first : { m : U64, q : List(List(U64)) }, U64 -> List(U64)
push_first = |w, k| if k == 0 (match w.q.first() { Ok(xs) => xs.append(w.m), Err(_) => [] }) else push_first(w, k - 1)

push : List(U64), U64 -> List(U64)
push = |xs, k| if k == 0 xs.append(3) else push(xs, k - 1)

# Some paths return a list read out of the argument, others a new one.
get_or_new : { m : U64, q : Slots }, U64 -> List(U64)
get_or_new = |w, k| if k > 50 [] else if k == 0 (match w.q.x { Full(xs) => xs, Empty => crash "empty" }) else get_or_new(w, k - 1)

get_a : Pair, U64 -> List(U64)
get_a = |p, k| if k == 0 p.a else get_a(p, k - 1)

keep : Pair, U64 -> Pair
keep = |p, k| if k == 0 p else keep(p, k - 1)

rebuild : Pair, U64 -> Pair
rebuild = |p, k| if k == 0 { a: p.a, b: p.b } else rebuild(p, k - 1)

# Reads its argument and gives nothing back, so its caller keeps every list.
count : Pair, U64 -> U64
count = |p, k| if k == 0 List.len(p.b) else count(p, k - 1)

list : U64 -> List(U64)
list = |n| List.with_capacity(16).append(n)

pair : U64 -> Pair
pair = |n| { a: list(n), b: list(n + 1) }

outer : U64 -> Outer
outer = |n| { p: pair(n), c: list(n + 2) }

report : Str, U64, U64, List(U64), U64 -> Str
report = |name, before, after, result, other| "${name} ${(after - before).to_str()}/${List.len(result).to_str()}/${other.to_str()}"

part! : Outer => Str
part! = |s| {
	before = Host.alloc_count!()
	r = push_part({ m: 4, q: s.p }, 2)
	report("part", before, Host.alloc_count!(), r, List.len(s.p.b) + List.len(s.c))
}

tag! : Outer => Str
tag! = |s| {
	before = Host.alloc_count!()
	r = push_tag(Has(s.p), 2)
	report("tag", before, Host.alloc_count!(), r, List.len(s.p.b) + List.len(s.c))
}

slot! : Slots => Str
slot! = |s| {
	before = Host.alloc_count!()
	r = push_slot({ m: 4, q: s }, 2)
	report("slot", before, Host.alloc_count!(), r, List.len(s.y))
}

chosen! : Slots => Str
chosen! = |s| {
	before = Host.alloc_count!()
	r = push(get_or_new({ m: 4, q: s }, 1), 2)
	report("chosen", before, Host.alloc_count!(), r, List.len(s.y))
}

getter! : Outer => Str
getter! = |s| {
	before = Host.alloc_count!()
	r = push(get_a(s.p, 1), 2)
	report("getter", before, Host.alloc_count!(), r, List.len(s.p.b) + List.len(s.c))
}

kept! : Outer => Str
kept! = |s| {
	before = Host.alloc_count!()
	r = push(keep(s.p, 1).a, 2)
	report("kept", before, Host.alloc_count!(), r, List.len(s.c))
}

rebuilt! : Outer => Str
rebuilt! = |s| {
	before = Host.alloc_count!()
	r = push(rebuild(s.p, 1).a, 2)
	report("rebuilt", before, Host.alloc_count!(), r, List.len(s.c))
}

# The callee only reads the record, whose list the caller then updates.
read! : Pair => Str
read! = |p| {
	before = Host.alloc_count!()
	n = count(p, 2)
	r = p.a.append(n)
	report("read", before, Host.alloc_count!(), r, count({ ..p, a: r }, 1))
}

# The list is an item of a list, which its last reader frees first.
item! : { m : U64, q : List(List(U64)) } => Str
item! = |s| {
	before = Host.alloc_count!()
	r = push_first(s, 2)
	report("item", before, Host.alloc_count!(), r, s.m)
}

run! : Str => Str
run! = |input| {
	n = Str.count_utf8_bytes(input)
	cases = [
		part!(outer(n)),
		tag!(outer(n)),
		slot!({ x: Full(list(n)), y: list(n) }),
		chosen!({ x: Full(list(n)), y: list(n) }),
		getter!(outer(n)),
		kept!(outer(n)),
		rebuilt!(outer(n)),
		read!(pair(n)),
		item!({ m: n, q: List.with_capacity(4).append(list(n)) }),
	]
	Str.join_with(cases, ", ")
}
