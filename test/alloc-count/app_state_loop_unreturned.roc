app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Each loop hands a list that its state holds to a helper whose type names a
# result the helper never returns, and uses the old state again on that result.
# Each case reports the allocations its rounds made, then a number computed from
# every item of every list its state holds.
Shape : [Full(List(U64), List(U64)), Two(List(U64), List(U64))]

State : { a : List(U64), b : List(U64), shape : Shape, n : U64 }

items : U64 -> List(U64)
items = |n| List.with_capacity(64).append(n).append(n + 1)

mixed : List(U64), U64 -> U64
mixed = |xs, start| List.fold(xs, start, |acc, x| (acc * 31 + x + 1) % 1000003)

in_state : State -> U64
in_state = |s| {
	shape = match s.shape {
		Full(first, second) => mixed(first, mixed(second, 1))
		Two(first, second) => mixed(second, mixed(first, 2))
	}
	mixed(s.a, mixed(s.b, shape + s.n))
}

state : U64 -> State
state = |n| {
	a: items(n),
	b: items(n + 2),
	shape: if n % 2 == 0 Full(items(n + 4), items(n + 6)) else Two(items(n + 4), items(n + 6)),
	n,
}

add_always : List(U64), U64 -> Try(List(U64), [Odd])
add_always = |xs, x| Ok(xs.append(x))

one_list : State, U64 -> State
one_list = |s, k| if k == 0 s else one_list(match add_always(s.a, k) { Ok(a) => { ..s, a }, Err(_) => s }, k - 1)

add_from_state : State, U64 -> Try(List(U64), [Odd])
add_from_state = |s, x| Ok(s.a.append(x + s.b.len()))

given_state : State, U64 -> State
given_state = |s, k| if k == 0 s else given_state(
	match add_from_state(s, k) {
		Ok(a) => { ..s, a, b: s.b.append(k) }
		Err(_) => s
	},
	k - 1,
)

add_to_shape : Shape, U64 -> Try(Shape, [Odd])
add_to_shape = |shape, x| match shape {
	Full(first, second) => Ok(Full(first.append(x), second))
	Two(first, second) => Ok(Two(first, second.append(x)))
}

in_shape : State, U64 -> State
in_shape = |s, k| if k == 0 s else in_shape({ ..s, shape: match add_to_shape(s.shape, k) { Ok(shape) => shape, Err(_) => s.shape } }, k - 1)

add_or_stop : State, U64 -> [Done(State), Odd, Big(U64)]
add_or_stop = |s, x| if x % 5 == 0 Odd else Done({ ..s, a: s.a.append(x), b: s.b.append(x) })

third_result : State, U64 -> State
third_result = |s, k| if k == 0 s else third_result(
	match add_or_stop(s, k) {
		Done(next) => next
		Odd => s
		Big(x) => { ..s, a: s.a.append(x) }
	},
	k - 1,
)

add_any : List(a), a, U64 -> [Done(List(a)), Odd]
add_any = |xs, item, x| if x % 5 == 0 Odd else Done(xs.append(item))

generic : State, U64 -> State
generic = |s, k| if k == 0 s else generic(match add_any(s.a, k, k) { Done(a) => { ..s, a }, Odd => s }, k - 1)

add_once_or_twice : List(a), a, U64 -> [Once(List(a)), Twice(List(a)), Big(a)]
add_once_or_twice = |xs, item, x| match x % 5 {
	0 => Twice(xs.append(item).append(item))
	_ => Once(xs.append(item))
}

generic_third_result : State, U64 -> State
generic_third_result = |s, k| if k == 0 s else generic_third_result(
	match add_once_or_twice(s.a, k, k) {
		Once(a) => { ..s, a }
		Twice(a) => { ..s, a }
		Big(x) => { ..s, a: s.a.append(x) }
	},
	k - 1,
)

loop! : Str, U64, U64 => Str
loop! = |name, case, n| {
	s = state(n)
	before = Host.alloc_count!()
	end = match case {
		0 => one_list(s, 20)
		1 => given_state(s, 20)
		2 => in_shape(s, 20)
		3 => third_result(s, 20)
		4 => generic(s, 20)
		_ => generic_third_result(s, 20)
	}
	allocs = Host.alloc_count!() - before
	"${name} ${allocs.to_str()}/${in_state(end).to_str()}"
}

run! : Str => Str
run! = |input| {
	n = Str.count_utf8_bytes(input)
	cases = [
		loop!("one list", 0, n),
		loop!("given the state", 1, n),
		loop!("in a tag", 2, n),
		loop!("third result", 3, n),
		loop!("generic", 4, n),
		loop!("generic third result", 5, n),
	]
	Str.join_with(cases, ", ")
}
