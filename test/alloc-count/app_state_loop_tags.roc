app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Each loop adds to a list its state holds inside a tag or a nested record, by
# way of helpers that read the list out, hand it on, and may fail, in which case
# the state stays as it was. Each case reports the allocations its rounds made,
# then a number computed from every item of every list its state holds.
Held : [Has(List(U64)), Gone]

Named : [Pair(List(U64), List(U64)), Neither]

Inner : { a : List(U64), held : Held }

State : { inner : Inner, log : List(U64), n : U64 }

items : U64 -> List(U64)
items = |n| List.with_capacity(64).append(n).append(n + 1)

mixed : List(U64), U64 -> U64
mixed = |xs, start| List.fold(xs, start, |acc, x| (acc * 31 + x + 1) % 1000003)

in_held : Held, U64 -> U64
in_held = |held, start| match held {
	Has(list) => mixed(list, start)
	Gone => start
}

in_state : State -> U64
in_state = |s| mixed(s.log, in_held(s.inner.held, mixed(s.inner.a, s.n)))

state : U64 -> State
state = |n| { inner: { a: items(n), held: Has(items(n + 10)) }, log: items(n + 20), n }

result : Str, U64, U64 -> Str
result = |name, allocs, contents| "${name} ${allocs.to_str()}/${contents.to_str()}"

# Reads the list out of a tag.
held_or_empty : Held -> List(U64)
held_or_empty = |held| match held {
	Has(list) => list
	Gone => []
}

held_or_crash : Held -> List(U64)
held_or_crash = |held| match held {
	Has(list) => list
	Gone => crash "gone"
}

held_inside : Inner -> List(U64)
held_inside = |inner| match inner.held {
	Has(list) => list
	Gone => crash "gone ${List.len(inner.a).to_str()}"
}

add : List(U64), U64 -> Try(List(U64), [Bad])
add = |list, k| if (k % 7 == 0) Err(Bad) else Ok(list.append(k))

# Each of these gets the record and adds to the list inside its tag.
getter : Inner, U64 -> Try(List(U64), [Full])
getter = |inner, k| if (k % 7 == 0) Err(Full) else Ok(held_or_empty(inner.held).append(k))

getter_passed : Inner, U64 -> Try(List(U64), [Full])
getter_passed = |inner, k| match add(held_or_crash(inner.held), k) {
	Ok(new) => Ok(new)
	Err(_) => Err(Full)
}

getter_of_record : Inner, U64 -> Try(List(U64), [Full])
getter_of_record = |inner, k| match add(held_inside(inner), k) {
	Ok(new) => Ok(new)
	Err(_) => Err(Full)
}

matched_inline : Inner, U64 -> Try(List(U64), [Full])
matched_inline = |inner, k| if (k % 7 == 0) Err(Full) else Ok(
	(
		match inner.held {
			Has(list) => list
			Gone => []
		},
	).append(k),
)

# Asks a second helper when the first one fails.
retried : Inner, U64 -> Try(List(U64), [Full])
retried = |inner, k| match first_try(inner, k) {
	Ok(new) => Ok(new)
	Err(_) => second_try(inner, k + 1)
}

first_try : Inner, U64 -> Try(List(U64), [Noted(Str)])
first_try = |inner, k| if (List.len(held_or_crash(inner.held)) > 900) Err(Noted("a message long enough to be on the heap")) else if (k % 3 == 0) Err(Noted("another message long enough to be on the heap")) else Ok(held_or_crash(inner.held).append(k))

second_try : Inner, U64 -> Try(List(U64), [Full])
second_try = |inner, k| if (k % 7 == 0) Err(Full) else if (k > 900) second_try(inner, k - 900) else Ok(held_or_crash(inner.held).append(k))

# Several failures leave by the same end of the procedure.
step_by_step : Inner, U64 -> Try(List(U64), [Full])
step_by_step = |inner, k| {
	new = rebuilt(inner.a, inner.held, k)?
	Ok(held_or_crash(new.held))
}

rebuilt : List(U64), Held, U64 -> Try(Inner, [Full])
rebuilt = |a, held, k| if (k > 900) rebuilt(a, held, k - 900) else rebuilt_once(a, held, k)

rebuilt_once : List(U64), Held, U64 -> Try(Inner, [Full])
rebuilt_once = |a, held, k| {
	inner = { a, held }
	match added_once(inner.a, inner.held, k) {
		Ok(new) => Ok({ ..inner, held: Has(new) })
		Err(e) => Err(e)
	}
}

added_once : List(U64), Held, U64 -> Try(List(U64), [Full])
added_once = |_a, held, k| if (k % 7 == 0) Err(Full) else Ok(held_or_crash(held).append(k))

shared_exit : Inner, U64 -> Try(List(U64), [Full])
shared_exit = |inner, k| if (k > 900) shared_exit(inner, k - 900) else {
	new = first_or_parts(inner, k)?
	Ok(new)
}

first_or_parts : Inner, U64 -> Try(List(U64), [Full])
first_or_parts = |inner, k| match first_try(inner, k) {
	Ok(new) => Ok(new)
	Err(_) => from_parts(inner.a, inner.held, k + 1)
}

from_parts : List(U64), Held, U64 -> Try(List(U64), [Full])
from_parts = |a, held, k| {
	inner = { a, held }
	if (k % 7 == 0) Err(Full) else if (k > 900) from_parts(inner.a, inner.held, k - 900) else Ok(held_or_crash(inner.held).append(k))
}

with_helper : State, U64, U64 -> State
with_helper = |s, which, k| if (k == 0) s else {
	added = match which {
		0 => getter(s.inner, k)
		1 => getter_passed(s.inner, k)
		2 => getter_of_record(s.inner, k)
		3 => matched_inline(s.inner, k)
		4 => retried(s.inner, k)
		5 => step_by_step(s.inner, k)
		_ => shared_exit(s.inner, k)
	}
	next = match added {
		Ok(list) => { ..s, inner: { ..s.inner, held: Has(list) } }
		Err(_) => s
	}
	with_helper(next, which, k - 1)
}

# The same with the call of each helper written out in its own loop.
getter_loop : State, U64 -> State
getter_loop = |s, k| if (k == 0) s else getter_loop(
	match getter(s.inner, k) {
		Ok(list) => { ..s, inner: { ..s.inner, held: Has(list) } }
		Err(_) => s
	},
	k - 1,
)

passed_loop : State, U64 -> State
passed_loop = |s, k| if (k == 0) s else passed_loop(
	match getter_passed(s.inner, k) {
		Ok(list) => { ..s, inner: { ..s.inner, held: Has(list) } }
		Err(_) => s
	},
	k - 1,
)

record_loop : State, U64 -> State
record_loop = |s, k| if (k == 0) s else record_loop(
	match getter_of_record(s.inner, k) {
		Ok(list) => { ..s, inner: { ..s.inner, held: Has(list) } }
		Err(_) => s
	},
	k - 1,
)

inline_loop : State, U64 -> State
inline_loop = |s, k| if (k == 0) s else inline_loop(
	match matched_inline(s.inner, k) {
		Ok(list) => { ..s, inner: { ..s.inner, held: Has(list) } }
		Err(_) => s
	},
	k - 1,
)

retried_loop : State, U64 -> State
retried_loop = |s, k| if (k == 0) s else retried_loop(
	match retried(s.inner, k) {
		Ok(list) => { ..s, inner: { ..s.inner, held: Has(list) } }
		Err(_) => s
	},
	k - 1,
)

steps_loop : State, U64 -> State
steps_loop = |s, k| if (k == 0) s else steps_loop(
	match step_by_step(s.inner, k) {
		Ok(list) => { ..s, inner: { ..s.inner, held: Has(list) } }
		Err(_) => s
	},
	k - 1,
)

exit_loop : State, U64 -> State
exit_loop = |s, k| if (k == 0) s else exit_loop(
	match shared_exit(s.inner, k) {
		Ok(list) => { ..s, inner: { ..s.inner, held: Has(list) } }
		Err(_) => s
	},
	k - 1,
)

# Something else happens between the call and the match on what it returned.
number_between : State, U64 -> State
number_between = |s, k| if (k == 0) s else {
	added = getter(s.inner, k)
	n = List.len(s.log) + k
	next = match added {
		Ok(list) => { ..s, inner: { ..s.inner, held: Has(list) }, n }
		Err(_) => s
	}
	number_between(next, k - 1)
}

loop_between : State, U64 -> State
loop_between = |s, k| if (k == 0) s else {
	added = getter(s.inner, k)
	var $n = 0
	for i in [1, 2, 3] {
		$n = $n + i * k
	}
	next = match added {
		Ok(list) => { ..s, inner: { ..s.inner, held: Has(list) }, n: $n }
		Err(_) => s
	}
	loop_between(next, k - 1)
}

in_tuple : State, U64 -> State
in_tuple = |s, k| if (k == 0) s else {
	next = match (getter(s.inner, k), k % 2 == 0) {
		(Ok(list), True) => { ..s, inner: { ..s.inner, held: Has(list) }, n: s.n + 1 }
		(Ok(list), False) => { ..s, inner: { ..s.inner, held: Has(list) } }
		(Err(_), _) => s
	}
	in_tuple(next, k - 1)
}

# A tag with two lists, of which a round adds to one. Reading the other list out
# of the old state after the helper took the first one needs both, so that loop
# copies. Matching the tag before the call reads both while nothing has been
# taken.
add_second : { named : Named, log : List(U64) }, U64 -> Try(List(U64), [Full])
add_second = |s, k| if (k % 7 == 0) Err(Full) else if (k > 900) add_second(s, k - 900) else match s.named {
	Pair(_, second) => Ok(second.append(k))
	Neither => Ok([])
}

two_lists : { named : Named, log : List(U64) }, U64 -> { named : Named, log : List(U64) }
two_lists = |s, k| if (k == 0) s else {
	next = match add_second(s, k) {
		Ok(second) => match s.named {
			Pair(first, _) => { ..s, named: Pair(first, second) }
			Neither => s
		}
		Err(_) => s
	}
	two_lists(next, k - 1)
}

matched_first : { named : Named, log : List(U64) }, U64 -> { named : Named, log : List(U64) }
matched_first = |s, k| if (k == 0) s else {
	next = match s.named {
		Pair(first, second) => match add(second, k) {
			Ok(new) => { ..s, named: Pair(first, new) }
			Err(_) => { ..s, named: Pair(first, second) }
		}
		Neither => s
	}
	matched_first(next, k - 1)
}

two_lists! : Str, Bool, U64 => Str
two_lists! = |name, first_matched, n| {
	s = { named: if (n > 900) Neither else Pair(items(n), items(n + 10)), log: items(n + 20) }
	before = Host.alloc_count!()
	end = if (first_matched) matched_first(s, 20) else two_lists(s, 20)
	allocs = Host.alloc_count!() - before
	contents = match end.named {
		Pair(first, second) => mixed(end.log, mixed(second, mixed(first, 7)))
		Neither => 0
	}
	result(name, allocs, contents)
}

loop! : Str, U64, U64 => Str
loop! = |name, case, n| {
	s = state(n)
	before = Host.alloc_count!()
	end = match case {
		0 => getter_loop(s, 20)
		1 => passed_loop(s, 20)
		2 => record_loop(s, 20)
		3 => inline_loop(s, 20)
		4 => retried_loop(s, 20)
		5 => steps_loop(s, 20)
		6 => exit_loop(s, 20)
		7 => number_between(s, 20)
		8 => loop_between(s, 20)
		9 => in_tuple(s, 20)
		_ => with_helper(s, n % 7, 20)
	}
	allocs = Host.alloc_count!() - before
	result(name, allocs, in_state(end))
}

run! : Str => Str
run! = |input| {
	n = Str.count_utf8_bytes(input)
	cases = [
		loop!("getter", 0, n),
		loop!("passed", 1, n),
		loop!("record", 2, n),
		loop!("inline", 3, n),
		loop!("retried", 4, n),
		loop!("steps", 5, n),
		loop!("one exit", 6, n),
		loop!("number between", 7, n),
		loop!("loop between", 8, n),
		loop!("in tuple", 9, n),
		loop!("any helper", 10, n),
		two_lists!("two lists", Bool.False, n),
		two_lists!("matched first", Bool.True, n),
	]
	Str.join_with(cases, ", ")
}
