## Methods that read an annotated constant, each called through a where clause
## at a union with one more tag. The constant is evaluated at the method's own
## row, and the call returns it at the caller's (design.md "Closed Result Rows
## At Template Boundaries").
WidenConstantImpl := {}

value : [Ok(Str), Err(Str)]
value = Ok("constant")

nested : [Outer([A(Str)]), Plain(U64)]
nested = Outer(A("nested"))

keep : a -> (b -> a)
keep = |kept| |_| kept

helper : a -> [Ok(Str), Err(Str)]
helper = |_| value

first_or_empty : List([Ok(Str), Err(Str)]) -> [Ok(Str), Err(Str)]
first_or_empty = |values| match values.first() {
	Ok(first) => first
	Err(_) => Err("empty")
}

Read := [Read].{
	status : Read -> [Ok(Str), Err(Str)]
	status = |_| value
}

# The method is a function value a call computes, not a lambda.
Computed := [Computed].{
	status : Computed -> [Ok(Str), Err(Str)]
	status = keep(value)
}

# The method is another function's name.
Aliased := [Aliased].{
	status : Aliased -> [Ok(Str), Err(Str)]
	status = helper
}

# The constant reaches the method's result through a list.
Listed := [Listed].{
	status : Listed -> [Ok(Str), Err(Str)]
	status = |_| first_or_empty([value])
}

# One return is the constant and another is built in place.
Early := [Early(Str)].{
	status : Early -> [Ok(Str), Err(Str)]
	status = |Early(text)| {
		if text == "" {
			return value
		}
		Err(text)
	}
}

# The method's own implementation is another type's method.
Wrap(a) := [Wrap(a)].{
	status : Wrap(a) -> [Ok(Str), Err(Str)] where [a.status : a -> [Ok(Str), Err(Str)]]
	status = |Wrap(inner)| inner.status()
}

# Its recursive call is matched at its own row, not the caller's.
Counted := [Counted].{
	count_down : Counted, U64 -> [Ok(Str), Err(Str)]
	count_down = |counted, n| if n == 0 {
		value
	} else {
		match counted.count_down(n - 1) {
			Ok(text) => Err(text)
			Err(text) => Ok(text)
		}
	}
}

Nested := [Nested, Flat].{
	nest : Nested -> [Outer([A(Str)]), Plain(U64)]
	nest = |choice| match choice {
		Nested => nested
		Flat => Plain(7)
	}
}

describe : a -> [Ok(Str), Err(Str), Extra] where [a.status : a -> [Ok(Str), Err(Str)]]
describe = |x| x.status()

forward : a -> [Ok(Str), Err(Str), Extra] where [a.status : a -> [Ok(Str), Err(Str)]]
forward = |x| describe(x)

describe_str : a -> [Ok(Str), Err(Str), More(Str)] where [a.status : a -> [Ok(Str), Err(Str)]]
describe_str = |x| x.status()

describe_num : a -> [Ok(Str), Err(Str), More(U64)] where [a.status : a -> [Ok(Str), Err(Str)]]
describe_num = |x| x.status()

describe_count : a, U64 -> [Ok(Str), Err(Str), Extra] where [a.count_down : a, U64 -> [Ok(Str), Err(Str)]]
describe_count = |x, n| x.count_down(n)

describe_nested : a -> [Outer([A(Str), B]), Plain(U64), Extra] where [a.nest : a -> [Outer([A(Str)]), Plain(U64)]]
describe_nested = |x| x.nest()

show : [Ok(Str), Err(Str), Extra] -> Str
show = |status| match status {
	Ok(text) => "Ok(${text})"
	Err(text) => "Err(${text})"
	Extra => "Extra"
}

show_str : [Ok(Str), Err(Str), More(Str)] -> Str
show_str = |status| match status {
	Ok(text) => "Ok(${text})"
	Err(text) => "Err(${text})"
	More(text) => "More(${text})"
}

show_num : [Ok(Str), Err(Str), More(U64)] -> Str
show_num = |status| match status {
	Ok(text) => "Ok(${text})"
	Err(text) => "Err(${text})"
	More(n) => "More(${n.to_str()})"
}

show_nested : [Outer([A(Str), B]), Plain(U64), Extra] -> Str
show_nested = |status| match status {
	Outer(A(text)) => "A(${text})"
	Outer(B) => "B"
	Plain(n) => "Plain(${n.to_str()})"
	Extra => "Extra"
}

# Two callers whose extra tag has one name and two payload types.
both_ways = |x| "${show_str(describe_str(x))} ${show_num(describe_num(x))}"

# A type declared inside a function.
local_status = |{}| {
	Local := [Local].{
		status : Local -> [Ok(Str), Err(Str)]
		status = |_| value
	}
	show(describe(Local.Local))
}

expect show(describe(Read.Read)) == "Ok(constant)"

expect show(forward(Read.Read)) == "Ok(constant)"

expect show(describe(Computed.Computed)) == "Ok(constant)"

expect show(describe(Aliased.Aliased)) == "Ok(constant)"

expect show(describe(Listed.Listed)) == "Ok(constant)"

expect show(describe(Early.Early(""))) == "Ok(constant)"

expect show(describe(Early.Early("built"))) == "Err(built)"

expect show(describe(Wrap.Wrap(Read.Read))) == "Ok(constant)"

expect show(describe_count(Counted.Counted, 3)) == "Err(constant)"

expect show_nested(describe_nested(Nested.Nested)) == "A(nested)"

expect show_nested(describe_nested(Nested.Flat)) == "Plain(7)"

expect both_ways(Read.Read) == "Ok(constant) Ok(constant)"

expect both_ways(Computed.Computed) == "Ok(constant) Ok(constant)"

expect local_status({}) == "Ok(constant)"
