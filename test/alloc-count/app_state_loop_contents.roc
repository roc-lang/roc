app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Each loop hands part of its state to helpers that may fail, and keeps the
# state as it was when they do. The helpers reach the list they add to over
# several steps, as whole records, as parts, or as parts put back together, and
# only some of those steps read the state's other lists. Each case reports the
# allocations its rounds made, then a number computed from every item of every
# list its state holds.
Parts : { a : List(U64), b : List(U64), n : U64 }

Holder : { parts : Parts, log : List(U64) }

State : { holder : Holder, other : List(U64) }

Kept : { parts : Parts, held : [Has(List(U64)), Gone], log : List(U64) }

items : U64 -> List(U64)
items = |n| List.with_capacity(64).append(n).append(n + 1)

mixed : List(U64), U64 -> U64
mixed = |xs, start| List.fold(xs, start, |acc, x| (acc * 31 + x + 1) % 1000003)

in_parts : Parts, U64 -> U64
in_parts = |p, start| mixed(p.b, mixed(p.a, start + p.n))

in_state : State -> U64
in_state = |s| mixed(s.other, mixed(s.holder.log, in_parts(s.holder.parts, 7)))

in_kept : Kept -> U64
in_kept = |s| {
	held = match s.held {
		Has(list) => mixed(list, 5)
		Gone => 0
	}
	mixed(s.log, in_parts(s.parts, held))
}

parts : U64 -> Parts
parts = |n| { a: items(n), b: items(n + 10), n }

state : U64 -> State
state = |n| { holder: { parts: parts(n), log: items(n + 20) }, other: items(n + 30) }

kept : U64 -> Kept
kept = |n| { parts: parts(n), held: Has(items(n + 40)), log: items(n + 50) }

result : Str, U64, U64 -> Str
result = |name, allocs, contents| "${name} ${allocs.to_str()}/${contents.to_str()}"

# Reads one list of what it gets.
read_b : Parts, U64 -> U64
read_b = |p, k| if (k == 0) mixed(p.b, 1) else read_b(p, k - 1)

read_log : Holder, U64 -> U64
read_log = |h, k| if (k == 0) List.len(h.log) else read_log(h, k - 1)

# Adds to a list of a record it gets whole, or fails and leaves it alone.
add_a : Parts, U64 -> Try(List(U64), [Full])
add_a = |p, k| if (k % 7 == 0) Err(Full) else if (k > 900) add_a(p, k - 900) else Ok(p.a.append(k))

add_a_noted : Parts, U64 -> Try(List(U64), [Noted(Str)])
add_a_noted = |p, k| if (k % 7 == 0) Err(Noted("a message long enough to be on the heap")) else if (k > 900) add_a_noted(p, k - 900) else Ok(p.a.append(k))

add_to_parts : Parts, U64 -> Try(Parts, [Full, Bad(U64)])
add_to_parts = |p, k| if List.len(p.a) > 900 Err(Bad(k)) else if (k % 7 == 0) Err(Full) else Ok({ ..p, a: p.a.append(k) })

# One of two helpers, by round: one gets the parts and puts them together, and
# the other gets a record.
by_round : List(U64), List(U64), U64, U64 -> Try(List(U64), [Full, Bad(U64)])
by_round = |a, b, n, k| if (k % 2 == 0) from_parts(a, b, n, k) else add_or_bad({ a, b, n }, k)

from_parts : List(U64), List(U64), U64, U64 -> Try(List(U64), [Full, Bad(U64)])
from_parts = |a, b, n, k| match add_to_parts({ a, b, n }, k) {
	Ok(new) => Ok(new.a)
	Err(_) => Err(Bad(7))
}

add_or_bad : Parts, U64 -> Try(List(U64), [Full, Bad(U64)])
add_or_bad = |p, k| if (k % 7 == 0) Err(Bad(7)) else Ok(p.a.append(k))

split_by_round : State, U64 -> State
split_by_round = |s, rounds| {
	var $s = s
	var $k = rounds
	while $k > 0 {
		p = $s.holder.parts
		$s = match by_round(p.a, p.b, p.n, $k) {
			Ok(a) => { ..$s, holder: { ..$s.holder, parts: { ..$s.holder.parts, a } } }
			Err(_) => $s
		}
		$k = $k - 1
	}
	$s
}

# Both ways take the parts of the record, one step or three steps from the
# helper that adds to the list.
either_way : Holder, U64 -> Try(List(U64), {})
either_way = |h, k| if (k % 2 == 0) three_steps(h.parts, h.log, k) else one_step(h.parts, h.log, k)

one_step : Parts, List(U64), U64 -> Try(List(U64), {})
one_step = |p, log, k| if (k > 1500) Err({}) else add_in_holder({ parts: p, log }, k)

three_steps : Parts, List(U64), U64 -> Try(List(U64), {})
three_steps = |p, log, k| two_steps(p, log, k)

two_steps : Parts, List(U64), U64 -> Try(List(U64), {})
two_steps = |p, log, k| {
	h = { parts: p, log }
	new = add_in_holder(h, k)?
	Ok(new)
}

add_in_holder : Holder, U64 -> Try(List(U64), {})
add_in_holder = |h, k| if (k % 7 == 0) Err({}) else if (k > 900) add_in_holder(h, k - 900) else Ok(h.parts.a.append(k))

# A state only a closure holds, given back when it is asked for.
Step := [Step((U64 -> Step)), Done(State)]

no_step : () -> Step
no_step = || Step.Step(|_| no_step())

stepping : State -> Step
stepping = |s| {
	held = s
	Step.Step(
		|k| if (k > 900) {
			Step.Done(held)
		} else {
			h = held.holder
			n = read_log(h, 1)
			next = match either_way(h, if (n > 900) 7 else k) {
				Ok(a) => { ..held, holder: { ..held.holder, parts: { ..held.holder.parts, a } } }
				Err(_) => held
			}
			stepping(next)
		},
	)
}

# Asks a second helper when the first fails, and a third when that one does.
first_of_three : Parts, List(U64), U64 -> Try(List(U64), [Full])
first_of_three = |p, log, k| match add_to_log(p, log, k) {
	Ok(new) => Ok(new)
	Err(_) => last_of_three({ parts: p, log }, k + 1)
}

add_to_log : Parts, List(U64), U64 -> Try(List(U64), {})
add_to_log = |p, log, k| if (k % 2 == 0) add_even({ parts: p, log }, k) else add_odd({ parts: p, log }, k)

add_even : Holder, U64 -> Try(List(U64), {})
add_even = |h, k| if (k % 7 == 0) Err({}) else if (k > 900) add_even(h, k - 900) else Ok(h.log.append(k))

add_odd : Holder, U64 -> Try(List(U64), {})
add_odd = |h, k| if List.len(h.log) > 900 Err({}) else if (k % 5 == 0) Err({}) else Ok(h.log.append(k))

last_of_three : Holder, U64 -> Try(List(U64), [Full])
last_of_three = |h, k| if (k % 3 == 0) Err(Full) else if (k > 900) last_of_three(h, k - 900) else Ok(h.log.append(k))

three_tries : State, U64 -> State
three_tries = |s, k| if (k == 0) s else {
	{ holder, .. } = s
	n = read_b(holder.parts, 1)
	next = match first_of_three(holder.parts, holder.log, if (n > 1000000000) 7 else k) {
		Ok(log) => { ..s, holder: { ..holder, log } }
		Err(_) => s
	}
	three_tries(next, k - 1)
}

# A list inside a tag, which the failing round replaces with another.
add_held : Kept, U64 -> Try(List(U64), [Noted(Str)])
add_held = |s, k| if (k % 7 == 0) Err(Noted("a message long enough to be on the heap")) else if (k > 900) add_held(s, k - 900) else match s.held {
	Has(list) => Ok(list.append(k))
	Gone => Ok([])
}

add_held_parts : Parts, [Has(List(U64)), Gone], List(U64), U64 -> Try(List(U64), [Full])
add_held_parts = |p, held, log, k| match add_held({ parts: p, held, log }, k) {
	Ok(list) => Ok(list)
	Err(Noted(_)) => Err(Full)
}

held_list : Kept, U64 -> Kept
held_list = |s, k| if (k == 0) s else {
	n = read_b(s.parts, 1)
	next = match add_held_parts(s.parts, s.held, s.log, if (n > 1000000000) 7 else k) {
		Ok(list) => { ..s, held: Has(list) }
		Err(_) => { ..s, held: Has(s.log), log: s.log }
	}
	held_list(next, k - 1)
}

# A record inside a tag, where a helper gets the record inside another tag.
set_wrapped : [Wrap(Parts, U64), Nothing], U64 -> List(U64)
set_wrapped = |w, k| match w {
	Wrap(p, n) => if (k == 0) (p.a.set(0, n) ?? p.a) else set_wrapped(w, k - 1)
	Nothing => []
}

tagged : [Open(State), Closed(U64)], U64 -> [Open(State), Closed(U64)]
tagged = |t, k| if (k == 0) t else match t {
	Open(s) => {
		p = s.holder.parts
		before = read_b(p, 1)
		a = set_wrapped(if List.len(p.b) > 900 Nothing else Wrap(p, k), 1)
		after = read_b(p, 1)
		new = if (before + after > 1000000000) [] else a
		tagged(Open({ ..s, holder: { ..s.holder, parts: { ..s.holder.parts, a: new } } }), k - 1)
	}
	Closed(n) => tagged(Closed(n + 1), k - 1)
}

# Changes the state once with a helper that always succeeds, then with one that
# may fail.
add_always : Parts, U64 -> List(U64)
add_always = |p, k| if (k == 0) (if List.len(p.a) > 900 [] else p.a.append(3)) else add_always(p, k - 1)

add_two_steps = |h, k| if (k == 998) add_two_steps(h, k + 1) else add_in_holder(h, k)

twice : State, U64 -> State
twice = |s, rounds| {
	var $s = s
	var $k = rounds
	while $k > 0 {
		more = add_always($s.holder.parts, 1)
		$s = { ..$s, holder: { ..$s.holder, parts: { ..$s.holder.parts, a: more } } }
		$s = match add_two_steps($s.holder, $k) {
			Ok(a) => { ..$s, holder: { ..$s.holder, parts: { ..$s.holder.parts, a } } }
			Err(_) => $s
		}
		$k = $k - 1
	}
	$s
}

# Takes the state's parts apart before deciding to fail.
taken_apart : State, U64 -> Try(State, [Full])
taken_apart = |s, k| {
	{ a, b, n } = s.holder.parts
	if (k > 900) taken_apart(s, k - 900) else if (k % 5 == 0) Err(Full) else match add_a({ a, b, n }, k) {
		Ok(new) => Ok({ ..s, holder: { ..s.holder, parts: { a: new, b, n } } })
		Err(_) => Err(Full)
	}
}

apart : State, U64 -> State
apart = |s, k| if (k == 0) s else apart(match taken_apart(s, k) { Ok(new) => new, Err(_) => s }, k - 1)

# Calls no helper in some rounds.
skipping : State, U64 -> State
skipping = |s, k| if (k == 0) s else {
	p = s.holder.parts
	next = if (k % 3 == 0) s else match add_a_noted(p, k) {
		Ok(a) => { ..s, holder: { ..s.holder, parts: { ..p, a } } }
		Err(_) => s
	}
	skipping(next, k - 1)
}

# Replaces a list in the rounds that succeed, which allocates, and adds to it in
# the rounds that fail.
replacing : State, U64 -> State
replacing = |s, k| if (k == 0) s else {
	next = match add_a(s.holder.parts, k) {
		Ok(a) => { ..s, holder: { ..s.holder, parts: { a, b: List.with_capacity(30).append(k), n: k } } }
		Err(_) => { ..s, holder: { ..s.holder, parts: { ..s.holder.parts, b: s.holder.parts.b.append(k) } } }
	}
	replacing(next, k - 1)
}

replacing_rebuilt : State, U64 -> State
replacing_rebuilt = |s, k| if (k == 0) s else {
	p = s.holder.parts
	next = match add_a({ a: p.a, b: p.b, n: k }, k) {
		Ok(a) => { ..s, holder: { ..s.holder, parts: { a, b: List.with_capacity(30).append(k), n: k } } }
		Err(_) => { ..s, holder: { ..s.holder, parts: { a: p.a, b: p.b.append(k), n: p.n } } }
	}
	replacing_rebuilt(next, k - 1)
}

loop! : Str, U64, U64 => Str
loop! = |name, case, n| {
	s = state(n)
	before = Host.alloc_count!()
	end = match case {
		0 => split_by_round(s, 20)
		1 => three_tries(s, 20)
		2 => twice(s, 20)
		3 => apart(s, 20)
		4 => skipping(s, 20)
		5 => replacing(s, 20)
		_ => replacing_rebuilt(s, 20)
	}
	allocs = Host.alloc_count!() - before
	result(name, allocs, in_state(end))
}

held! : U64 => Str
held! = |n| {
	s = kept(n)
	before = Host.alloc_count!()
	end = held_list(s, 20)
	allocs = Host.alloc_count!() - before
	result("held", allocs, in_kept(end))
}

tagged! : U64 => Str
tagged! = |n| {
	t = if (n > 900) Closed(n) else Open(state(n))
	before = Host.alloc_count!()
	end = tagged(t, 20)
	allocs = Host.alloc_count!() - before
	contents = match end {
		Open(s) => in_state(s)
		Closed(count) => count
	}
	result("tagged", allocs, contents)
}

# Takes some steps, and counts what they allocate.
steps! : U64, U64 => { allocs : U64, contents : U64 }
steps! = |n, count| {
	var $steps = [stepping(state(n))]
	var $k = count
	before = Host.alloc_count!()
	while $k > 0 {
		{ list, prev } = $steps.replace(0, no_step()) ?? crash "no step"
		$steps = match prev {
			Step.Step(call) => list.set(0, call($k)) ?? crash "no step"
			Step.Done(_) => list
		}
		$k = $k - 1
	}
	allocs = Host.alloc_count!() - before
	end = match $steps.get(0) ?? crash "no step" {
		Step.Step(call) => match call(901) {
			Step.Done(s) => s
			Step.Step(_) => crash "not done"
		}
		Step.Done(s) => s
	}
	{ allocs, contents: in_state(end) }
}

# Reports what each step allocates, apart from what the first ones do.
stepping! : U64 => Str
stepping! = |n| {
	ten = steps!(n, 10)
	twenty = steps!(n, 20)
	result("closure", (twenty.allocs - ten.allocs) / 10, twenty.contents)
}

run! : Str => Str
run! = |input| {
	n = Str.count_utf8_bytes(input)
	cases = [
		loop!("by round", 0, n),
		loop!("three tries", 1, n),
		loop!("twice", 2, n),
		loop!("apart", 3, n),
		loop!("skipping", 4, n),
		loop!("replacing", 5, n),
		loop!("rebuilt", 6, n),
		held!(n),
		tagged!(n),
		stepping!(n),
	]
	Str.join_with(cases, ", ")
}
