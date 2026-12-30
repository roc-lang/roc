LocalMethodAliasOwnWhere :: [].{}

# Methods of types declared in a generic function, each bound by name to a
# function with a `where` clause of its own. A call of the method supplies what
# the alias requires, and the alias's lookup what the function it names does.

Job := [Pending].{
	status : Job -> Str
	status = |_| "status"

	tag : Job -> Str
	tag = |_| "jobtag"
}

Format := [Default].{
	tag : Format -> Str
	tag = |_| "tag"

	status : Format -> Str
	status = |_| "fstatus"
}

# The alias takes the enclosing function's type, which has both methods.
enclosing_variable : a -> Str where [a.status : a -> Str, a.tag : a -> Str]
enclosing_variable = |x| {
	Inner := [In(a)].{
		show : Inner, a -> Str
		show = show_with

		show_with : Inner, f -> Str where [f.tag : f -> Str]
		show_with = |In(v), format| Str.concat(format.tag(), v.status())
	}
	Inner.In(x).show(x)
}

# The alias has the same `where` clause as the function it names.
same_where : a -> Str where [a.status : a -> Str]
same_where = |x| {
	Inner := [In(a)].{
		show : Inner, f -> Str where [f.tag : f -> Str]
		show = show_with

		show_with : Inner, f -> Str where [f.tag : f -> Str]
		show_with = |In(v), format| Str.concat(format.tag(), v.status())
	}
	Inner.In(x).show(Format.Default)
}

# The alias requires more than the function it names, in another order.
wider_where : a -> Str where [a.status : a -> Str]
wider_where = |x| {
	Inner := [In(a)].{
		show : Inner, g -> Str where [g.tag : g -> Str, g.status : g -> Str]
		show = show_with

		show_with : Inner, f -> Str where [f.tag : f -> Str]
		show_with = |In(v), format| Str.concat(format.tag(), v.status())
	}
	i = Inner.In(x)
	Str.concat(i.show(Format.Default), i.show(Job.Pending))
}

# Only the alias has a `where` clause.
unused_where : a -> Str where [a.status : a -> Str]
unused_where = |x| {
	Label := [Label(a)].{
		show : Label, b -> Str where [b.tag : b -> Str]
		show = show_any

		show_any : Label, b -> Str
		show_any = |Label(value), _| value.status()
	}
	Label.Label(x).show(Format.Default)
}

# Two aliases, one naming the other.
chain : a -> Str where [a.status : a -> Str]
chain = |x| {
	Inner := [In(a)].{
		show_with : Inner, f -> Str where [f.status : f -> Str, f.tag : f -> Str]
		show_with = |In(v), format| Str.concat(format.tag(), Str.concat(v.status(), format.status()))
		show_mid : Inner, g -> Str where [g.tag : g -> Str, g.status : g -> Str]
		show_mid = show_with
		show : Inner, Format -> Str
		show = show_mid
	}
	Inner.In(x).show(Format.Default)
}

# The function is a method of another type of the same body.
other_type : a -> Str where [a.status : a -> Str]
other_type = |x| {
	Other := [Wrapped(a)].{
		show_with : Other, f -> Str where [f.tag : f -> Str]
		show_with = |Wrapped(v), format| Str.concat(format.tag(), v.status())
	}
	Inner := [In(a)].{
		show : Other, Format -> Str
		show = Other.show_with
		from : Inner -> Str
		from = |In(v)| show(Other.Wrapped(v), Format.Default)
	}
	Inner.In(x).from()
}

# The type is declared in a generic function inside a generic function.
nested_function : a -> Str where [a.status : a -> Str]
nested_function = |x| {
	inner : b, a -> Str where [b.tag : b -> Str]
	inner = |y, z| {
		Inner := [In(a, b)].{
			show : Inner, Format -> Str
			show = show_with

			show_with : Inner, f -> Str where [f.tag : f -> Str]
			show_with = |In(v, w), format| Str.concat(format.tag(), Str.concat(v.status(), w.tag()))
		}
		Inner.In(z, y).show(Format.Default)
	}
	Str.concat(inner(Job.Pending, x), inner(Format.Default, x))
}

# Two aliases fix one function at two types.
two_aliases : a -> Str where [a.status : a -> Str]
two_aliases = |x| {
	Inner := [In(a)].{
		show : Inner, Format -> Str
		show = |i, f| show_with(i, f)
		show2 : Inner, Format -> Str
		show2 = show_with
		show3 : Inner, Job -> Str
		show3 = show_with

		show_with : Inner, f -> Str where [f.tag : f -> Str]
		show_with = |In(v), format| Str.concat(format.tag(), v.status())
	}
	i = Inner.In(x)
	Str.concat(i.show2(Format.Default), i.show3(Job.Pending))
}

# Methods that inspection and equality of a list call.
derived_calls : a -> Str where [a.status : a -> Str]
derived_calls = |x| {
	Inner := [In(a)].{
		to_inspect : Inner -> Str
		to_inspect = render

		render : Inner -> Str
		render = |In(v)| v.status()
		is_eq : Inner, Inner -> Bool
		is_eq = same
		same : Inner, Inner -> Bool
		same = |In(v), In(w)| v.status() == w.status()
	}
	i = Inner.In(x)
	if [i] == [i] {
		Str.inspect([i])
	} else {
		"neq"
	}
}

# The function converts a number at the type the alias fixes.
literal : a -> Str where [a.status : a -> Str]
literal = |x| {
	Inner := [In(a)].{
		show : Inner, U8 -> Str
		show = show_with

		show_with : Inner, f -> Str where [f.plus : f, f -> f, f.to_str : f -> Str, f.from_numeral : Numeral -> Try(f, [InvalidNumeral(Str)])]
		show_with = |In(v), n| Str.concat((n + 3).to_str(), v.status())
	}
	Inner.In(x).show(4)
}

# The alias hands the number's type on to its callers.
generic_literal : a -> Str where [a.status : a -> Str]
generic_literal = |x| {
	Inner := [In(a)].{
		show : Inner, b -> Str where [b.plus : b, b -> b, b.to_str : b -> Str, b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)])]
		show = show_with
		show_with : Inner, f -> Str where [f.plus : f, f -> f, f.to_str : f -> Str, f.from_numeral : Numeral -> Try(f, [InvalidNumeral(Str)])]
		show_with = |In(v), n| Str.concat((n + 3).to_str(), v.status())
	}
	i = Inner.In(x)
	Str.concat(i.show(4.U8), i.show(5.I64))
}

show_it : v -> Str where [v.show : v, Format -> Str]
show_it = |v| v.show(Format.Default)

# The method is reached through a `where` clause.
through_where : a -> Str where [a.status : a -> Str]
through_where = |x| {
	Inner := [In(a)].{
		show : Inner, Format -> Str
		show = show_with

		show_with : Inner, f -> Str where [f.tag : f -> Str]
		show_with = |In(v), format| Str.concat(format.tag(), v.status())
	}
	show_it(Inner.In(x))
}

tag_status : v -> Str where [v.status : v -> Str]
tag_status = |v| Str.concat("top", v.status())

# A top-level function whose requirement a method of the local type meets.
top_level_target : a -> Str where [a.status : a -> Str]
top_level_target = |x| {
	Inner := [In(a)].{
		status : Inner -> Str
		status = |In(v)| v.status()

		show : Inner -> Str
		show = tag_status
	}
	Inner.In(x).show()
}

# The method is called after the function that declares its type returned.
escaping : a -> (Format -> Str) where [a.status : a -> Str]
escaping = |x| {
	Inner := [In(a)].{
		show : Inner, Format -> Str
		show = show_with

		show_with : Inner, f -> Str where [f.tag : f -> Str]
		show_with = |In(v), format| Str.concat(format.tag(), v.status())
	}
	inner = Inner.In(x)
	|format| inner.show(format)
}

expect enclosing_variable(Job.Pending) == "jobtagstatus"
expect same_where(Job.Pending) == "tagstatus"
expect wider_where(Job.Pending) == "tagstatusjobtagstatus"
expect unused_where(Job.Pending) == "status"
expect chain(Job.Pending) == "tagstatusfstatus"
expect other_type(Job.Pending) == "tagstatus"
expect nested_function(Job.Pending) == "tagstatusjobtagtagstatustag"
expect two_aliases(Job.Pending) == "tagstatusjobtagstatus"
expect derived_calls(Job.Pending) == "[In(Pending)]"
expect literal(Job.Pending) == "7status"
expect generic_literal(Job.Pending) == "7status8status"
expect through_where(Job.Pending) == "tagstatus"
expect top_level_target(Job.Pending) == "topstatus"
expect top_level_target(Format.Default) == "topfstatus"
expect escaping(Job.Pending)(Format.Default) == "tagstatus"
