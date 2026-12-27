## A recursive function's literals take the type each use of it chooses, however
## the recursion is written: between functions, through a helper declared inside
## the function, or directly with a constant argument.

label = |n| if is_big(n) "big" else "small"

is_big = |n| n > 1.U64 and label(n - 1) == "small"

# Neither function's type mentions the other's literal.
weight = |n| if is_heavy(n) 10 else 3

is_heavy = |n| n > 1.U64 and weight(n - 1) == 3

lines : List(Str) -> List(Str)
lines = |words| match words {
	[] => []
	[first, .. as rest] => fill(rest, first, 1)
}

fill = |words, line, count| match words {
	[next, .. as rest] if count < 3 => fill(rest, "${line} ${next}", count + 1)
	_ => lines(words).prepend(line)
}

# Whether the condition holds depends on the type each use chooses.
show = |n| if n == 0.U64 7 else if Str.inspect(show(0)) == "7.0" 1 else 2

helper_between = |count| {
	text = |n| {
		big = |m| m > 1.U64 and text(m - 1) == "small"
		if big(n) "big" else "small"
	}
	text(count)
}

helpers_in_a_row = |count| {
	text = |n| {
		small = |k| text(k) == "small"
		big = |m| m > 1.U64 and small(m - 1)
		if big(n) "big" else "small"
	}
	text(count)
}

helpers_nested = |count| {
	text = |n| {
		big = |m| {
			small = |k| text(k) == "small"
			m > 1.U64 and small(m - 1)
		}
		if big(n) "big" else "small"
	}
	text(count)
}

two_types = |count| {
	size = |n| {
		heavy = |m| m > 1.U64 and size(m - 1) == 3
		if heavy(n) 10 else 3
	}
	narrow : U8
	narrow = size(count)
	"${narrow.to_str()} ${Str.inspect(size(count))}"
}

helper_encodes = |count| {
	size = |n| {
		text = |m| Json.to_str({ v: size(m) })
		if n > 0.U64 and text(n - 1) == "{\"v\":7}" 8 else 7
	}
	narrow : U8
	narrow = size(count)
	"${narrow.to_str()} ${Str.inspect(size(count))}"
}

helper_calls_with_constant = |count| {
	text = |n| {
		zero_is_small = |_| text(0) == "small"
		if n == 0.U64 "small" else if zero_is_small({}) "big" else "odd"
	}
	text(count)
}

calls_itself_with_constant = |count| {
	size = |n| if n == 0.U64 7 else if Str.inspect(size(0)) == "7.0" 1 else 2
	narrow : U8
	narrow = size(count)
	"${narrow.to_str()} ${Str.inspect(size(count))}"
}

helper_in_method = |count| {
	Local := [L(U64)].{
		text = |x| match x {
			L(n) => {
				big = |m| m > 1 and Local.L(m - 1).text() == "small"
				if big(n) "big" else "small"
			}
		}
	}
	Local.L(count).text()
}

# Evaluated at compile time.
constant = helper_between(2)

main! = |args| {
	two = args.len() + 2
	echo!("${label(two)} ${Str.inspect(is_big(two))}")
	light : U8
	light = weight(two)
	echo!("${light.to_str()} ${Str.inspect(weight(two))} ${Str.inspect(is_heavy(two))}")
	echo!(Str.inspect(lines(args.concat(["a", "b", "c", "d"]))))
	echo!(Str.inspect(lines(["a", "b", "c", "d"])))
	shown : U8
	shown = show(two)
	echo!("${shown.to_str()} ${Str.inspect(show(two))}")
	echo!("${helper_between(two)} ${helpers_in_a_row(two)} ${helpers_nested(two)}")
	echo!(two_types(two))
	echo!(helper_encodes(two))
	echo!(helper_calls_with_constant(two))
	echo!(calls_itself_with_constant(two))
	echo!(helper_in_method(two))
	echo!(constant)
	Ok({})
}
