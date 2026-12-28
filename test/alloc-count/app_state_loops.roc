app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Each loop keeps its state in a record and gives one list of it to an update
# every round, with the record's other lists read before, during or after that
# update. The list reaches every update uniquely owned, so no round allocates.
# Each case reports the allocations its rounds made, then what they computed.
Lists : { xs : List(U64), ys : List(U64) }

# The nested record holds every list of the state.
Whole : { lists : Lists, n : U64 }

# The state has a counted value beside the nested record.
Named : { lists : Lists, name : Str }

# A new record holding one record of the state as it is.
Packed : { lists : Lists, k : U64 }

# One list behind two tag unions, two records deep.
Wrapped : { k : U64, inner : { k : U64, lists : [Has([Has(List(U64)), Gone]), Gone] } }

Tagged : { name : Str, inner : { name : Str, lists : [Has(Lists), Gone] } }

# Recursive, so no optimization level inlines these.
push_whole : Whole, U64 -> List(U64)
push_whole = |s, k| if k == 0 s.lists.xs.append(s.n) else push_whole(s, k - 1)

push_named : Named, U64 -> List(U64)
push_named = |s, k| if k == 0 s.lists.xs.append(7) else push_named(s, k - 1)

push_packed : Packed, U64 -> List(U64)
push_packed = |s, k| if k == 0 s.lists.xs.append(s.k) else push_packed(s, k - 1)

push_wrapped : Wrapped, U64 -> List(U64)
push_wrapped = |s, k| if k == 0 (match s.inner.lists { Has(Has(xs)) => xs.append(s.k), _ => [] }) else push_wrapped(s, k - 1)

push_list : List(U64), U64 -> List(U64)
push_list = |xs, k| if k == 0 xs.append(7) else push_list(xs, k - 1)

push_tagged : Tagged, U64 -> List(U64)
push_tagged = |s, k| if k == 0 (match s.inner.lists { Has(l) => if List.len(l.ys) > 900 [] else l.xs.append(7), Gone => [] }) else push_tagged(s, k - 1)

count_ys : Whole, U64 -> U64
count_ys = |s, k| if k == 0 List.len(s.lists.ys) else count_ys(s, k - 1)

# Returns one list of the state, which the caller keeps across an update of
# another.
get_ys : Lists, U64 -> List(U64)
get_ys = |s, k| if k == 0 s.ys else get_ys(s, k - 1)

step : Lists, U64 -> Lists
step = |s, k| if k == 0 { ..s, xs: s.xs.append(7) } else step(s, k - 1)

list : U64 -> List(U64)
list = |n| List.with_capacity(64).append(n)

lists : U64 -> Lists
lists = |n| { xs: list(n), ys: list(n + 1) }

report : Str, U64, U64, Lists, U64 -> Str
report = |name, before, after, end, other| "${name} ${(after - before).to_str()}/${List.len(end.xs).to_str()}/${(List.len(end.ys) + other).to_str()}"

helper! : Whole => Str
helper! = |s| {
	var $s = s
	before = Host.alloc_count!()
	for i in 0..<20 {
		$s = { ..$s, lists: { ..$s.lists, xs: push_whole($s, i % 2) } }
	}
	report("helper", before, Host.alloc_count!(), $s.lists, 0)
}

reader! : Whole => Str
reader! = |s| {
	var $s = s
	var $n = 0
	before = Host.alloc_count!()
	for i in 0..<20 {
		$n = $n + count_ys($s, 1)
		$s = { ..$s, lists: { ..$s.lists, xs: push_whole($s, i % 2) } }
	}
	report("reader", before, Host.alloc_count!(), $s.lists, $n)
}

twice! : Whole => Str
twice! = |s| {
	var $s = s
	before = Host.alloc_count!()
	for i in 0..<20 {
		$s = { ..$s, lists: { ..$s.lists, ys: $s.lists.ys.append(i) } }
		$s = { ..$s, lists: { ..$s.lists, xs: push_whole($s, i % 2) } }
	}
	report("twice", before, Host.alloc_count!(), $s.lists, 0)
}

beside! : Named => Str
beside! = |s| {
	var $s = s
	before = Host.alloc_count!()
	for i in 0..<20 {
		$s = { ..$s, lists: { ..$s.lists, xs: push_named($s, i % 2) } }
	}
	report("beside", before, Host.alloc_count!(), $s.lists, Str.count_utf8_bytes($s.name))
}

lent! : Lists => Str
lent! = |s| {
	var $s = s
	var $n = 0
	before = Host.alloc_count!()
	for i in 0..<20 {
		kept = get_ys($s, 1)
		$s = { ..$s, xs: $s.xs.append(i) }
		$n = $n + List.len(kept)
	}
	report("lent", before, Host.alloc_count!(), $s, $n)
}

stepped! : Lists => Str
stepped! = |s| {
	var $s = s
	var $n = 0
	before = Host.alloc_count!()
	for i in 0..<20 {
		kept = get_ys($s, 1)
		$s = step($s, i % 2)
		$n = $n + List.len(kept)
	}
	report("stepped", before, Host.alloc_count!(), $s, $n)
}

packed! : Named => Str
packed! = |s| {
	before = Host.alloc_count!()
	xs = push_packed({ lists: s.lists, k: 4 }, 2)
	after = Host.alloc_count!()
	report("packed", before, after, { xs, ys: s.lists.ys }, 0)
}

handed! : Named => Str
handed! = |s| {
	before = Host.alloc_count!()
	ys = push_list(get_ys(s.lists, 1), 2)
	after = Host.alloc_count!()
	report("handed", before, after, { xs: s.lists.xs, ys }, 0)
}

wrapped! : Wrapped => Str
wrapped! = |s| {
	before = Host.alloc_count!()
	xs = push_wrapped(s, 2)
	report("wrapped", before, Host.alloc_count!(), { xs, ys: [] }, 0)
}

tagged! : Tagged => Str
tagged! = |s| {
	before = Host.alloc_count!()
	xs = push_tagged(s, 2)
	report("tagged", before, Host.alloc_count!(), { xs, ys: [] }, 0)
}

run! : Str => Str
run! = |input| {
	n = Str.count_utf8_bytes(input)
	name = Str.repeat("name", 20 + n)
	cases = [
		helper!({ lists: lists(n), n }),
		reader!({ lists: lists(n), n }),
		twice!({ lists: lists(n), n }),
		beside!({ lists: lists(n), name }),
		lent!(lists(n)),
		stepped!(lists(n)),
		packed!({ lists: lists(n), name }),
		handed!({ lists: lists(n), name }),
		wrapped!({ k: n, inner: { k: n, lists: Has(Has(list(n))) } }),
		tagged!({ name, inner: { name, lists: Has(lists(n)) } }),
	]
	Str.join_with(cases, ", ")
}
