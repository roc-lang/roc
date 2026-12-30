## A `?` row can end in the error row of a method the function requires, so a
## caller can give that row a tag the function's own row names too. The method
## writes its result with every tag of that row, whether the caller's row is
## closed or still ends in a variable of the caller's own.
BoxyRepeatedRowTag := [].{}

lookup : Str -> Try(Str, [Missing(Str)])
lookup = |name| if name == "missing" Err(Missing("no value has this name in the table")) else Ok(name)

## Requires `map_err` of its argument, whose error row its result ends in.
checked = |value| {
	found = value.map_err(|_| Refused)?
	if found == "refused" Err(Refused) else Ok(found)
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
		if found == "refused" Err(Refused) else Ok(found)
	}
	_ = local(value)?
	value
}

expect through_local(lookup("kept")) == Ok("kept")
expect through_local(lookup("refused")) == Err(Refused)

through_local_value = |value| {
	local = |given| {
		found = given.map_err(|_| Refused)?
		if found == "refused" Err(Refused) else Ok(found)
	}
	results = [value].map(local)
	if results.len() == 0 Err(Refused) else value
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
	if results.len() == 0 Err(Refused) else value
}

expect through_value(lookup("kept")) == Ok("kept")

## The repeated tag holds a payload larger than the rest of the row.
described = |value| {
	found = value.map_err(|_| Because({ code: 7.U64, line: 8.U64, column: 9.U64, reason: "the value was refused outright" }))?
	if found == "refused" Err(Because({ code: 1.U64, line: 2.U64, column: 3.U64, reason: "the name itself is refused here" })) else Ok(found)
}

same_described = |value| {
	_ = described(value)?
	value
}

expect same_described(lookup("kept")) == Ok("kept")
expect same_described(lookup("missing")) == Err(Because({ code: 7, line: 8, column: 9, reason: "the value was refused outright" }))
expect same_described(lookup("refused")) == Err(Because({ code: 1, line: 2, column: 3, reason: "the name itself is refused here" }))
