app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Each loop hands part of its state to helpers that may fail, and goes on with
# the state as it was when they do. The list a round updates is uniquely owned,
# and a failure gives everything back, so no round allocates. Rounds whose
# number is a multiple of seven fail. Each case reports the allocations its 20
# rounds made, then the lengths of the state's lists: the 18 rounds that succeed
# each add one item.
Pair : { a : List(U64), b : List(U64) }

State : { pair : Pair, log : List(U64) }

Held : { held : [Has(List(U64)), Gone], b : List(U64) }

# Recursive helpers, so no optimization level inlines them. Each leaves its
# argument alone when it fails.
push : Pair, U64 -> Try(List(U64), [Full])
push = |p, k| if (k % 7 == 0) Err(Full) else if (k > 900) push(p, k - 900) else Ok(p.a.append(k))

push_pair : Pair, U64 -> Try(Pair, [Full])
push_pair = |p, k| if (k % 7 == 0) Err(Full) else if (k > 900) push_pair(p, k - 900) else Ok({ ..p, a: p.a.append(k) })

push_noted : Pair, U64 -> Try(List(U64), [Full, Bad(U64)])
push_noted = |p, k| if (k % 7 == 0) Err(Bad(k)) else if (k > 900) push_noted(p, k - 900) else Ok(p.a.append(k))

push_parts : List(U64), List(U64), U64 -> Try(List(U64), [Full])
push_parts = |a, b, k| if (k % 7 == 0) Err(Full) else if (k > 900) push_parts(a, b, k - 900) else Ok(a.append(List.len(b)))

# Never fails for the rounds here.
push_always : Pair, U64 -> Try(Pair, [Full])
push_always = |p, k| if (k > 1900) Err(Full) else if (k > 900) push_always(p, k + 900) else Ok({ ..p, a: p.a.append(k) })

size : Pair, U64 -> U64
size = |p, k| if (k > 900) size(p, k - 900) else List.len(p.b)

# Helpers that hand their argument, or its parts, on to others.
on_question : Pair, U64 -> Try(Pair, [Full])
on_question = |p, k| {
	a = push(p, k)?
	Ok({ ..p, a })
}

on_match : Pair, U64 -> Try(List(U64), [Failed(U64)])
on_match = |p, k| match push_pair(p, k) {
	Ok(new) => Ok(new.a)
	Err(_) => Err(Failed(k))
}

on_wider : Pair, U64 -> Try(List(U64), [Full, Other(U64)])
on_wider = |p, k| {
	if (k > 900) Err(Other(k)) else {
		a = push(p, k)?
		Ok(a)
	}
}

on_unannotated = |p, k| {
	a = push(p, k)?
	Ok(a.append(k).drop_last(1))
}

on_returned : Pair, U64 -> Try(List(U64), [Full, Bad(U64), Worse])
on_returned = |p, k| match k {
	1000 => Err(Worse)
	_ => Ok(push_noted(p, k)?)
}

on_dispatch : Pair, U64 -> Try(List(U64), [Full])
on_dispatch = |p, k| if (k % 2 == 0) push(p, k) else push_parts(p.a, p.b, k)

on_slow_path : Pair, U64 -> Try(Pair, [Full])
on_slow_path = |p, k| if List.len(p.b) > 900 Err(Full) else if (k > 10) on_question(p, k) else push_pair(p, k)

on_second_try : Pair, U64 -> Try(Pair, [Full])
on_second_try = |p, k| match push_pair(p, k + 902) {
	Ok(new) => Ok(new)
	Err(_) => if (k % 7 == 0) Err(Full) else push_always(p, k)
}

on_own_retry : Pair, U64 -> Try(List(U64), [Full])
on_own_retry = |p, k| match push(p, k) {
	Ok(a) => Ok(a)
	Err(_) => if (k > 900) on_own_retry(p, k - 900) else Err(Full)
}

on_boxed_parts : List(U64), List(U64), U64 -> Try(Pair, [Full])
on_boxed_parts = |a, b, k| push_pair({ a, b }, k)

on_repacked : State, U64 -> Try(List(U64), [Full])
on_repacked = |s, k| push({ a: s.pair.a, b: [] }, k)

on_swapped : Pair, U64 -> Try(List(U64), [Failed])
on_swapped = |p, k| match push({ a: p.b, b: p.a }, k) {
	Ok(b) => Ok(b)
	Err(_) => Err(Failed)
}

push_held : Held, U64 -> Try(List(U64), [Full])
push_held = |h, k| if (k % 7 == 0) Err(Full) else if (k > 900) push_held(h, k - 900) else match h.held {
	Has(l) => Ok(l.append(k))
	Gone => Ok([])
}

push_wrapped : [Wrap(Pair, U64), Nothing], U64 -> Try(List(U64), [Full])
push_wrapped = |w, k| match w {
	Wrap(p, n) => if (n % 7 == 0) Err(Full) else if (k > 900) push_wrapped(w, k - 900) else Ok(p.a.append(n))
	Nothing => Ok([])
}

# Over any item type, where some modes compile one body for all of them.
push_any : { a : List(x), b : List(x) }, x, U64 -> Try(List(x), [Full])
push_any = |p, x, k| if (k % 7 == 0) Err(Full) else if (k > 900) push_any(p, x, k - 900) else Ok(p.a.append(x))

on_any : { a : List(x), b : List(x) }, x, U64 -> Try({ a : List(x), b : List(x) }, [Full])
on_any = |p, x, k| match push_any(p, x, k) {
	Ok(a) => Ok({ ..p, a })
	Err(e) => Err(e)
}

# Helpers that only build a record, or read one field.
pair_of : List(U64), List(U64) -> Pair
pair_of = |a, b| { a, b }

with_a : Pair, List(U64) -> Pair
with_a = |p, a| { ..p, a }

pair_in : State -> Pair
pair_in = |s| s.pair

# The loops. Each differs in how it uses its state around the calls.
kept_whole : State, U64 -> State
kept_whole = |s, k| if (k == 0) s else kept_whole(match push(s.pair, k) { Ok(a) => { ..s, pair: { ..s.pair, a } }, Err(_) => s }, k - 1)

kept_inside : State, U64 -> State
kept_inside = |s, k| if (k == 0) s else {
	pair = match on_question(s.pair, k) {
		Ok(new) => new
		Err(_) => s.pair
	}
	kept_inside({ ..s, pair }, k - 1)
}

kept_name : State, U64 -> State
kept_name = |s, k| if (k == 0) s else {
	name = s
	next = match on_match(name.pair, k) {
		Ok(a) => { ..s, pair: { ..s.pair, a } }
		Err(_) => name
	}
	kept_name(next, k - 1)
}

kept_looked_at : State, U64 -> State
kept_looked_at = |s, k| if (k == 0) s else {
	pair = s.pair
	n = size(pair, k)
	next = match on_wider(pair, if (n > 900) n else k) {
		Ok(a) => { ..s, pair: { a, b: s.pair.b } }
		Err(_) => s
	}
	kept_looked_at(next, k - 1)
}

kept_rebuilt : State, U64 -> State
kept_rebuilt = |s, k| if (k == 0) s else {
	next = match on_unannotated({ a: s.pair.a, b: s.pair.b }, k) {
		Ok(a) => { ..s, pair: { ..s.pair, a } }
		Err(_) => { pair: { a: s.pair.a, b: s.pair.b }, log: s.log }
	}
	kept_rebuilt(next, k - 1)
}

kept_loop : State, U64 -> State
kept_loop = |s, rounds| {
	var $s = s
	var $k = rounds
	while $k > 0 {
		$s = match on_returned($s.pair, $k) {
			Ok(a) => { ..$s, pair: { ..$s.pair, a } }
			Err(_) => $s
		}
		$k = $k - 1
	}
	$s
}

kept_dispatched : State, U64 -> State
kept_dispatched = |s, k| if (k == 0) s else kept_dispatched(match on_dispatch(s.pair, k) { Ok(a) => { ..s, pair: { ..s.pair, a } }, Err(_) => s }, k - 1)

kept_slow_path : State, U64 -> State
kept_slow_path = |s, k| if (k == 0) s else kept_slow_path(match on_slow_path(s.pair, k) { Ok(pair) => { ..s, pair }, Err(_) => s }, k - 1)

kept_second_try : State, U64 -> State
kept_second_try = |s, k| if (k == 0) s else kept_second_try(match on_second_try(s.pair, k) { Ok(pair) => { ..s, pair }, Err(_) => s }, k - 1)

kept_own_retry : State, U64 -> State
kept_own_retry = |s, k| if (k == 0) s else kept_own_retry(match on_own_retry(s.pair, k) { Ok(a) => { ..s, pair: { ..s.pair, a } }, Err(_) => s }, k - 1)

kept_chosen : State, U64 -> State
kept_chosen = |s, k| if (k == 0) s else {
	result = if (k % 2 == 0) push_pair(s.pair, k) else on_question(s.pair, k)
	kept_chosen(match result { Ok(pair) => { ..s, pair }, Err(_) => s }, k - 1)
}

kept_twice : State, U64 -> State
kept_twice = |s, k| if (k == 0) s else {
	middle = match push(s.pair, k) {
		Ok(a) => { ..s, pair: { ..s.pair, a } }
		Err(_) => s
	}
	next = match push({ a: middle.pair.b, b: middle.pair.a }, k) {
		Ok(b) => { ..middle, pair: { ..middle.pair, b } }
		Err(_) => middle
	}
	kept_twice(next, k - 1)
}

parts_boxed : State, U64 -> State
parts_boxed = |s, k| if (k == 0) s else parts_boxed(match on_boxed_parts(s.pair.a, s.pair.b, k) { Ok(pair) => { ..s, pair }, Err(_) => s }, k - 1)

parts_repacked : State, U64 -> State
parts_repacked = |s, k| if (k == 0) s else parts_repacked(match on_repacked(s, k) { Ok(a) => { ..s, pair: { ..s.pair, a } }, Err(_) => s }, k - 1)

parts_swapped : State, U64 -> State
parts_swapped = |s, k| if (k == 0) s else parts_swapped(match on_swapped(s.pair, k) { Ok(b) => { ..s, pair: { ..s.pair, b } }, Err(_) => s }, k - 1)

wrapped : State, U64 -> State
wrapped = |s, k| if (k == 0) s else wrapped(match push_wrapped(Wrap(s.pair, k), 1) { Ok(a) => { ..s, pair: { ..s.pair, a } }, Err(_) => s }, k - 1)

any_item : State, U64 -> State
any_item = |s, k| if (k == 0) s else any_item(match on_any(s.pair, k, k) { Ok(pair) => { ..s, pair }, Err(_) => s }, k - 1)

built : State, U64 -> State
built = |s, k| if (k == 0) s else {
	next = match push(pair_of(pair_in(s).a, pair_in(s).b), k) {
		Ok(a) => { ..s, pair: with_a(pair_in(s), a) }
		Err(_) => s
	}
	built(next, k - 1)
}

in_tag : [Open(State), Closed(U64)], U64 -> [Open(State), Closed(U64)]
in_tag = |t, k| if (k == 0) t else match t {
	Open(s) => in_tag(Open(match on_question(s.pair, k) { Ok(pair) => { ..s, pair }, Err(_) => s }), k - 1)
	Closed(n) => in_tag(Closed(n + 1), k - 1)
}

held_in_tag : Held, U64 -> Held
held_in_tag = |h, k| if (k == 0) h else held_in_tag(match push_held(h, k) { Ok(l) => { ..h, held: Has(l) }, Err(_) => h }, k - 1)

list : U64 -> List(U64)
list = |n| List.with_capacity(64).append(n)

start : U64 -> State
start = |n| { pair: { a: list(n), b: list(n + 1) }, log: list(n + 2) }

report : Str, U64, State -> Str
report = |name, allocs, s| "${name} ${allocs.to_str()}/${List.len(s.pair.a).to_str()}/${List.len(s.pair.b).to_str()}/${List.len(s.log).to_str()}"

state! : Str, U64, U64 => Str
state! = |name, case, n| {
	s = start(n)
	before = Host.alloc_count!()
	end = match case {
		0 => kept_whole(s, 20)
		1 => kept_inside(s, 20)
		2 => kept_name(s, 20)
		3 => kept_looked_at(s, 20)
		4 => kept_rebuilt(s, 20)
		5 => kept_loop(s, 20)
		6 => kept_dispatched(s, 20)
		7 => kept_slow_path(s, 20)
		8 => kept_second_try(s, 20)
		9 => kept_own_retry(s, 20)
		10 => kept_chosen(s, 20)
		11 => kept_twice(s, 20)
		12 => parts_boxed(s, 20)
		13 => parts_repacked(s, 20)
		14 => parts_swapped(s, 20)
		15 => wrapped(s, 20)
		16 => any_item(s, 20)
		_ => built(s, 20)
	}
	report(name, Host.alloc_count!() - before, end)
}

in_tag! : U64 => Str
in_tag! = |n| {
	t = if (n > 1000) Closed(n) else Open(start(n))
	before = Host.alloc_count!()
	end = in_tag(t, 20)
	allocs = Host.alloc_count!() - before
	match end {
		Open(s) => report("in tag", allocs, s)
		Closed(_) => "closed"
	}
}

held_in_tag! : U64 => Str
held_in_tag! = |n| {
	h = { held: if (n > 1000) Gone else Has(list(n)), b: list(n) }
	before = Host.alloc_count!()
	end = held_in_tag(h, 20)
	allocs = Host.alloc_count!() - before
	len = match end.held {
		Has(l) => List.len(l)
		Gone => 0
	}
	"held in tag ${allocs.to_str()}/${len.to_str()}/${List.len(end.b).to_str()}"
}

run! : Str => Str
run! = |input| {
	n = Str.count_utf8_bytes(input)
	cases = [
		state!("whole", 0, n),
		state!("inside", 1, n),
		state!("name", 2, n),
		state!("looked at", 3, n),
		state!("rebuilt", 4, n),
		state!("loop", 5, n),
		state!("dispatched", 6, n),
		state!("slow path", 7, n),
		state!("second try", 8, n),
		state!("own retry", 9, n),
		state!("chosen", 10, n),
		state!("twice", 11, n),
		state!("boxed parts", 12, n),
		state!("repacked", 13, n),
		state!("swapped", 14, n),
		state!("wrapped", 15, n),
		state!("any item", 16, n),
		state!("built", 17, n),
		in_tag!(n),
		held_in_tag!(n),
	]
	Str.join_with(cases, ", ")
}
