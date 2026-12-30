## A `?` row can end in the error row of a method the function requires, so a
## caller can give that row a tag the function's own row names too. The method
## writes its result with every tag of that row, whether the caller's row is
## closed or still ends in a variable of the caller's own.
BoxyRepeatedRowTag := [].{}

lookup : Str -> Try(Str, [Missing(Str)])
lookup = |name| if (name == "missing") Err(Missing("no value has this name in the table")) else Ok(name)

## Requires `map_err` of its argument, whose error row its result ends in.
checked = |value| {
	found = value.map_err(|_| Refused)?
	if (found == "refused") Err(Refused) else Ok(found)
}

same = |value| {
	_ = checked(value)?
	value
}

expect same(lookup("kept as it is, long enough for the heap")) == Ok("kept as it is, long enough for the heap")
expect same(lookup("refused")) == Err(Refused)
expect same(lookup("missing")) == Err(Refused)

## Two functions pass the row on.
twice = |value| {
	_ = same(value)?
	value
}

expect twice(lookup("kept")) == Ok("kept")
expect twice(lookup("refused")) == Err(Refused)

## The argument is stored beside the call's result.
both = |value| {
	result = checked(value)
	(result, value)
}

expect both(lookup("missing")) == (Err(Refused), Err(Missing("no value has this name in the table")))
expect both(lookup("kept")) == (Ok("kept"), Ok("kept"))

## A generalized local function, called directly and used as a value.
through_local = |value| {
	local = |given| {
		found = given.map_err(|_| Refused)?
		if (found == "refused") Err(Refused) else Ok(found)
	}
	_ = local(value)?
	value
}

expect through_local(lookup("kept")) == Ok("kept")
expect through_local(lookup("refused")) == Err(Refused)

through_local_value = |value| {
	local = |given| {
		found = given.map_err(|_| Refused)?
		if (found == "refused") Err(Refused) else Ok(found)
	}
	results = [value].map(local)
	if (results.len() == 0) Err(Refused) else value
}

expect through_local_value(lookup("kept")) == Ok("kept")
expect through_local_value(lookup("missing")) == Err(Missing("no value has this name in the table"))

## A procedure alias and a function value.
alias = checked

through_alias = |value| {
	_ = alias(value)?
	value
}

expect through_alias(lookup("kept")) == Ok("kept")

through_value = |value| {
	results = [value].map(checked)
	if (results.len() == 0) Err(Refused) else value
}

expect through_value(lookup("kept")) == Ok("kept")

## The repeated tag holds a payload larger than the rest of the row.
described = |value| {
	found = value.map_err(|_| Because({ code: 7.U64, line: 8.U64, column: 9.U64, reason: "the value was refused outright" }))?
	if (found == "refused") Err(Because({ code: 1.U64, line: 2.U64, column: 3.U64, reason: "the name itself is refused here" })) else Ok(found)
}

same_described = |value| {
	_ = described(value)?
	value
}

expect same_described(lookup("kept")) == Ok("kept")
expect same_described(lookup("missing")) == Err(Because({ code: 7, line: 8, column: 9, reason: "the value was refused outright" }))
expect same_described(lookup("refused")) == Err(Because({ code: 1, line: 2, column: 3, reason: "the name itself is refused here" }))

## The result holds the method's own error row beside the row that ends in it,
## in either order.
outer_first = |value| {
	inner = value.map_err(|_| Refused)
	outer = || {
		found = inner?
		if (found == "refused") Err(Refused) else Ok(found)
	}
	(outer(), inner)
}

inner_first = |value| {
	(outer, inner) = outer_first(value)
	(inner, outer)
}

## A use of a name a destructuring binds, called directly and used as a value.
through_destructured = |value| {
	(first, _) = (outer_first, 1.U64)
	{ second, .. } = { second: inner_first, count: 2.U64 }
	(first(value), [value].map(second), value)
}

expect through_destructured(lookup("kept")) == ((Ok("kept"), Ok("kept")), [(Ok("kept"), Ok("kept"))], Ok("kept"))
expect through_destructured(lookup("refused")) == ((Err(Refused), Ok("refused")), [(Ok("refused"), Err(Refused))], Ok("refused"))
expect through_destructured(lookup("missing")) == ((Err(Refused), Err(Refused)), [(Err(Refused), Err(Refused))], Err(Missing("no value has this name in the table")))

## A destructuring of a name another destructuring binds.
through_destructured_twice = |value| {
	(first, _) = (outer_first, 1.U64)
	(second, _) = (first, 2.U64)
	(second(value), value)
}

expect through_destructured_twice(lookup("kept")) == ((Ok("kept"), Ok("kept")), Ok("kept"))
expect through_destructured_twice(lookup("missing")) == ((Err(Refused), Err(Refused)), Err(Missing("no value has this name in the table")))

## The requiring function returns its argument itself, and its caller passes one
## value both to it and through its own `?`.
kept = |value| {
	_ = value.map_err(|_| Refused)?
	value
}

after_both = |first, second| {
	_ = second?
	_ = kept(first)?
	Ok("both were found")
}

shared = |value| after_both(value, value)

expect shared(lookup("kept")) == Ok("both were found")
expect shared(lookup("missing")) == Err(Missing("no value has this name in the table"))

## The rows pass through a local function that another function returns, and
## through a method that is called on a type variable.
find : Str -> Try(Str, [Missing(Str), Locked(Str)])
find = |name| if (name == "missing") Err(Missing("no value has this name in the table")) else if (name == "locked") Err(Locked("the value of this name is locked")) else Ok(name)

make_kept = |_| {
	run = |value| {
		outer = || {
			_ = value.map_err(|_| Refused)?
			inner = || value
			inner()
		}
		outer()
	}
	run
}

through_made = |value| {
	run = make_kept({})
	run(value)
}

Store := { name : Str }.{
	load = |store, first, second| {
		outer = || {
			_ = second?
			inner = || {
				_ = through_made(first)?
				if (store.name == "locked") Err(Locked("the store itself is locked")) else Ok("the store was read")
			}
			inner()
		}
		outer()
	}
}

load_from = |store, first, second| store.load(first, second)

through_method = |value| {
	store : Store
	store = { name: "open" }
	_ = load_from(store, value, value)?
	value
}

expect through_method(find("kept")) == Ok("kept")
expect through_method(find("missing")) == Err(Missing("no value has this name in the table"))
expect through_method(find("locked")) == Err(Locked("the value of this name is locked"))
