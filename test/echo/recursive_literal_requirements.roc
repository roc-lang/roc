## A recursive function's literals and codecs take the types each use of it
## chooses, however the recursion is written: between functions, through a helper
## declared inside the function, or directly with a constant argument.

label = |n| if (is_big(n)) "big" else "small"

is_big = |n| n > 1.U64 and label(n - 1) == "small"

# Neither function's type mentions the other's literal.
weight = |n| if (is_heavy(n)) 10 else 3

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
show = |n| if (n == 0.U64) 7 else if (Str.inspect(show(0)) == "7.0") 1 else 2

helper_between = |count| {
	text = |n| {
		big = |m| m > 1.U64 and text(m - 1) == "small"
		if (big(n)) "big" else "small"
	}
	text(count)
}

helpers_in_a_row = |count| {
	text = |n| {
		small = |k| text(k) == "small"
		big = |m| m > 1.U64 and small(m - 1)
		if (big(n)) "big" else "small"
	}
	text(count)
}

helpers_nested = |count| {
	text = |n| {
		big = |m| {
			small = |k| text(k) == "small"
			m > 1.U64 and small(m - 1)
		}
		if (big(n)) "big" else "small"
	}
	text(count)
}

two_types = |count| {
	size = |n| {
		heavy = |m| m > 1.U64 and size(m - 1) == 3
		if (heavy(n)) 10 else 3
	}
	narrow : U8
	narrow = size(count)
	"${narrow.to_str()} ${Str.inspect(size(count))}"
}

helper_encodes = |count| {
	size = |n| {
		text = |m| Json.to_str({ v: size(m) })
		if (n > 0.U64 and text(n - 1) == "{\"v\":7}") 8 else 7
	}
	narrow : U8
	narrow = size(count)
	"${narrow.to_str()} ${Str.inspect(size(count))}"
}

# The helpers' types don't mention what `encode` encodes.
helper_of_encoder = |items, count| {
	encode = |n, xs| {
		empty = |m| encode(m - 1, [])
		if (n == 0.U64) Json.to_str({ xs, tag: 1.U8 }) else empty(n)
	}
	encode(count, items)
}

nested_helper_of_encoder = |items, count| {
	encode = |n, xs| {
		outer = |m| {
			empty = |k| encode(k - 1, [])
			empty(m)
		}
		if (n == 0.U64) Json.to_str({ xs, tag: 2.U8 }) else outer(n)
	}
	encode(count, items)
}

method_of_encoder = |items, count| {
	encode = |n, xs| {
		Local := [L(U64)].{
			empty = |L(m)| encode(m - 1, [])
		}
		if (n == 0.U64) Json.to_str({ xs, tag: 3.U8 }) else Local.L(n).empty()
	}
	encode(count, items)
}

helper_of_parser = |items, text, count| {
	parse = |n, xs| {
		found = |m| !parse(m - 1, []).is_empty()
		if n == 0.U64 {
			match Json.parse(text) {
				Ok(x) => xs.append(x)
				Err(_) => xs
			}
		} else if (found(n)) xs.concat(xs) else xs
	}
	parse(count, items)
}

encoder_calls_itself_with_constant = |items, count| {
	encode = |n, xs| if (n == 0.U64) Json.to_str({ xs, tag: 4.U8 }) else encode(0, [])
	encode(count, items)
}

helper_calls_with_constant = |count| {
	text = |n| {
		zero_is_small = |_| text(0) == "small"
		if (n == 0.U64) "small" else if (zero_is_small({})) "big" else "odd"
	}
	text(count)
}

calls_itself_with_constant = |count| {
	size = |n| if (n == 0.U64) 7 else if (Str.inspect(size(0)) == "7.0") 1 else 2
	narrow : U8
	narrow = size(count)
	"${narrow.to_str()} ${Str.inspect(size(count))}"
}

helper_in_method = |count| {
	Local := [L(U64)].{
		text = |x| match x {
			L(n) => {
				big = |m| m > 1 and Local.L(m - 1).text() == "small"
				if (big(n)) "big" else "small"
			}
		}
	}
	Local.L(count).text()
}

helper_of_annotated_hole = |count| {
	text : U64 -> _
	text = |n| {
		big = |m| m > 1 and text(m - 1) == "small"
		if (big(n)) "big" else "small"
	}
	text(count)
}

helper_of_two_functions = |count| {
	outer = |n| {
		inner = |k| {
			check = |m| m > 1.U64 and outer(m - 1) == "small" and inner(m - 2) == 1
			if (check(k)) 2 else 1
		}
		if (inner(n) == 2) "big" else "small"
	}
	outer(count)
}

annotated_helper = |items| {
	sum : List(U64), U64 -> U64
	sum = |rest, acc| match rest {
		[] => acc
		[first, .. as others] => sum(others, acc + first)
	}
	sum(items, 0)
}

# Evaluated at compile time.
constant = helper_between(2)

main! = |args| {
	two = args.len() + 2
	echo!("${label(two)} ${Str.inspect(is_big(two))}\n")
	light : U8
	light = weight(two)
	echo!("${light.to_str()} ${Str.inspect(weight(two))} ${Str.inspect(is_heavy(two))}\n")
	at_run_time = lines(args.concat(["a", "b", "c", "d"]))
	at_compile_time = lines(["a", "b", "c", "d"])
	echo!("${Str.inspect(at_run_time)}\n${Str.inspect(at_compile_time)}\n")
	shown : U8
	shown = show(two)
	echo!("${shown.to_str()} ${Str.inspect(show(two))}\n")
	echo!("${helper_between(two)} ${helpers_in_a_row(two)} ${helpers_nested(two)}\n")
	echo!("${two_types(two)}\n")
	echo!("${helper_encodes(two)}\n")
	echo!("${helper_of_encoder(["a"], two)} ${helper_of_encoder([5.U8], two - 2)}\n")
	echo!("${nested_helper_of_encoder(["a"], two)} ${nested_helper_of_encoder([5.U8], two - 2)}\n")
	echo!("${method_of_encoder(["a"], two)} ${method_of_encoder([5.U8], two - 2)}\n")
	echo!("${Str.inspect(helper_of_parser([9.U8], "5", two - 1))} ${Str.inspect(helper_of_parser(["a"], "5", two - 1))}\n")
	echo!("${encoder_calls_itself_with_constant(["a"], two)}\n")
	echo!("${helper_calls_with_constant(two)}\n")
	echo!("${calls_itself_with_constant(two)}\n")
	echo!("${helper_in_method(two)}\n")
	echo!("${helper_of_annotated_hole(two)} ${helper_of_two_functions(two)}\n")
	echo!("${annotated_helper([1, 2, two]).to_str()}\n")
	echo!("${constant}\n")
	Ok({})
}
