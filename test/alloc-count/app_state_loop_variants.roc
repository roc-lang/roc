app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Each loop adds to a list that its state holds inside a tag union, where every
# tag of the union holds lists. Each case reports the allocations its rounds
# made, then a number computed from every item of every list its state holds.
Shape : [Full(List(U64), List(U64)), Two(List(U64), List(U64)), Lone(List(U64))]

Inner : { q : List(U64), r : List(U64) }

State : { a : List(U64), shape : Shape, inner : Inner, n : U64 }

items : U64 -> List(U64)
items = |n| List.with_capacity(64).append(n).append(n + 1)

mixed : List(U64), U64 -> U64
mixed = |xs, start| List.fold(xs, start, |acc, x| (acc * 31 + x + 1) % 1000003)

in_shape : Shape, U64 -> U64
in_shape = |shape, start| match shape {
	Full(first, second) => mixed(first, mixed(second, start))
	Two(first, second) => mixed(second, mixed(first, start + 1))
	Lone(only) => mixed(only, start + 2)
}

in_state : State -> U64
in_state = |s| mixed(s.a, in_shape(s.shape, mixed(s.inner.q, mixed(s.inner.r, s.n))))

state : U64, U64 -> State
state = |n, tag| {
	shape = match tag {
		0 => Full(items(n + 10), items(n + 20))
		1 => Two(items(n + 10), items(n + 20))
		_ => Lone(items(n + 10))
	}
	{ a: items(n), shape, inner: { q: items(n + 30), r: items(n + 40) }, n }
}

add : List(U64), U64 -> Try(List(U64), [Bad])
add = |list, k| if (k % 7 == 0) Err(Bad) else Ok(list.append(k))

# Each of these adds to one list of whichever tag it is given.
added : Shape, U64 -> Shape
added = |shape, k| match shape {
	Full(first, second) => Full(first.append(k), second)
	Two(first, second) => Two(first, second.append(k))
	Lone(only) => Lone(only.append(k))
}

try_added : Shape, U64 -> Try(Shape, [Bad])
try_added = |shape, k| match shape {
	Full(first, second) => match add(first, k) {
		Ok(new) => Ok(Full(new, second))
		Err(e) => Err(e)
	}
	Two(first, second) => match add(second, k) {
		Ok(new) => Ok(Two(first, new))
		Err(e) => Err(e)
	}
	Lone(only) => match add(only, k) {
		Ok(new) => Ok(Lone(new))
		Err(e) => Err(e)
	}
}

inner_added : Inner, U64 -> Inner
inner_added = |inner, k| { ..inner, q: inner.q.append(k) }

both_added : State, U64 -> State
both_added = |s, k| { ..s, shape: added(s.shape, k), inner: inner_added(s.inner, k) }

try_both : State, U64 -> Try(State, [Bad])
try_both = |s, k| if (k % 7 == 0) Err(Bad) else Ok(both_added(s, k))

lengths : Shape -> U64
lengths = |shape| match shape {
	Full(first, second) => List.len(first) + List.len(second)
	Two(first, second) => List.len(first) * 2 + List.len(second)
	Lone(only) => List.len(only)
}

in_place : State, U64 -> State
in_place = |s, k| if (k == 0) s else in_place(
	{
		..s,
		shape: match s.shape {
			Full(first, second) => Full(first.append(k), second)
			Two(first, second) => Two(first, second.append(k))
			Lone(only) => Lone(only.append(k))
		},
	},
	k - 1,
)

helper_may_fail : State, U64 -> State
helper_may_fail = |s, k| if (k == 0) s else helper_may_fail(
	{
		..s,
		shape: match try_added(s.shape, k) {
			Ok(shape) => shape
			Err(_) => s.shape
		},
	},
	k - 1,
)

arms_may_fail : State, U64 -> State
arms_may_fail = |s, k| if (k == 0) s else arms_may_fail(
	{
		..s,
		shape: match s.shape {
			Full(first, second) => match add(first, k) {
				Ok(new) => Full(new, second)
				Err(_) => s.shape
			}
			Two(first, second) => match add(second, k) {
				Ok(new) => Two(first, new)
				Err(_) => s.shape
			}
			Lone(only) => match add(only, k) {
				Ok(new) => Lone(new)
				Err(_) => s.shape
			}
		},
	},
	k - 1,
)

state_in_arms : State, U64 -> State
state_in_arms = |s, k| if (k == 0) s else {
	next = match s.shape {
		Full(first, second) => match add(first, k) {
			Ok(new) => { ..s, shape: Full(new, second) }
			Err(_) => s
		}
		Two(first, second) => match add(second, k) {
			Ok(new) => { ..s, shape: Two(first, new) }
			Err(_) => s
		}
		Lone(only) => match add(only, k) {
			Ok(new) => { ..s, shape: Lone(new) }
			Err(_) => s
		}
	}
	state_in_arms(next, k - 1)
}

beside_a_record : State, U64 -> State
beside_a_record = |s, k| if (k == 0) s else beside_a_record(both_added(s, k), k - 1)

whole_state : State, U64 -> State
whole_state = |s, k| if (k == 0) s else whole_state(
	match try_both(s, k) {
		Ok(next) => next
		Err(_) => s
	},
	k - 1,
)

looked_at_first : State, U64 -> State
looked_at_first = |s, k| if (k == 0) s else {
	n = lengths(s.shape)
	looked_at_first({ ..s, shape: added(s.shape, k), n: s.n + n }, k - 1)
}

# These hand the whole state on, and then change another of its parts.
fails_late : State, U64 -> Try(State, [Bad])
fails_late = |s, k| if (k % 7 == 0) Err(Bad) else Ok({ ..s, a: s.a.append(k) })

then_shape : State, U64 -> State
then_shape = |s, k| if (k == 0) s else then_shape(
	match fails_late(s, k) {
		Ok(next) => {
			..next,
			shape: match next.shape {
				Full(first, second) => Full(first.append(k), second)
				Two(first, second) => Two(first, second.append(k))
				Lone(only) => Lone(only.append(k))
			},
		}
		Err(_) => s
	},
	k - 1,
)

then_inner : State, U64 -> Try(State, [Bad])
then_inner = |s, k| {
	next = fails_late(s, k)?
	Ok({ ..next, inner: inner_added(next.inner, k) })
}

twice : State, U64 -> State
twice = |s, k| if (k == 0) s else twice(
	match then_inner(s, k) {
		Ok(once) => match then_inner(once, k + 1) {
			Ok(again) => again
			Err(_) => once
		}
		Err(_) => s
	},
	k - 1,
)

loop! : Str, U64, U64, U64 => Str
loop! = |name, case, n, tag| {
	s = state(n, tag)
	before = Host.alloc_count!()
	end = match case {
		0 => in_place(s, 20)
		1 => helper_may_fail(s, 20)
		2 => arms_may_fail(s, 20)
		3 => state_in_arms(s, 20)
		4 => beside_a_record(s, 20)
		5 => whole_state(s, 20)
		6 => looked_at_first(s, 20)
		7 => then_shape(s, 20)
		_ => twice(s, 20)
	}
	allocs = Host.alloc_count!() - before
	"${name} ${allocs.to_str()}/${in_state(end).to_str()}"
}

every_tag! : Str, U64, U64 => Str
every_tag! = |name, case, n| Str.join_with([loop!(name, case, n, 0), loop!(name, case, n, 1), loop!(name, case, n, 2)], ", ")

run! : Str => Str
run! = |input| {
	n = Str.count_utf8_bytes(input)
	cases = [
		every_tag!("in place", 0, n),
		every_tag!("helper may fail", 1, n),
		every_tag!("arms may fail", 2, n),
		every_tag!("state in arms", 3, n),
		every_tag!("beside a record", 4, n),
		every_tag!("whole state", 5, n),
		every_tag!("looked at first", 6, n),
		every_tag!("then the shape", 7, n),
		every_tag!("twice", 8, n),
	]
	Str.join_with(cases, ", ")
}
