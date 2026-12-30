# Functions that use `?` on a `Try` argument share the argument's error row
# with their own, and the caller's row already names the errors they add.
context : Str -> Try(Str, _)
context = |name| if (name == "none") Err(NoContext) else Ok(name)

evaluate : Str -> Try(Str, _)
evaluate = |ctx| if (ctx == "bad") Err(BadSpec) else Ok(ctx)

both = |name| {
	found = context(name)
	loaded = match found {
		Ok(ctx) => evaluate(ctx)
		Err(err) => Err(err)
	}
	(loaded, found)
}

# An ordinary call to a function that contains a local function.
host : Str -> Try({}, [NoHost])
host = |name| if (name == "h") Err(NoHost) else Ok({})

check : Try(Str, _), Str -> Try({}, _)
check = |loaded, ctx| {
	_ = loaded?
	host(ctx).map_err(|_| Failed(ctx))
}

run = |loaded, prepared| {
	ctx = prepared?
	_ = loaded?
	check(loaded, ctx)
}

# A closure stored in a constant.
make = |loaded, prepared| {
	|text| {
		ctx = prepared?
		_ = loaded?
		inner = |t| check(loaded, "${ctx}${t}")
		inner(text)
	}
}

stored = {
	(loaded, found) = both("")
	make(loaded, found)
}

# Methods, whose result adds an error to the row of an argument.
Runner := { tag : Str }.{
	check_with = |r, loaded, ctx| {
		_ = loaded?
		if (ctx == r.tag) Err(Failed(ctx)) else Ok({})
	}
	run_with = |r, loaded, prepared| {
		ctx = prepared?
		_ = loaded?
		later = |t| r.check_with(loaded, t)
		later(ctx)
	}
	first_err = |_, a, b| {
		value = b?
		_ = a?
		if (value == "h") Err(NoContext) else Ok({})
	}
}

run_method = |r, (loaded, found)| r.run_with(loaded, found)

first_of = |r, a, b| r.first_err(a, b)

# A local function inside a local function, whose result shares the row of the
# outermost function's argument.
also = |loaded| {
	_ = loaded.map_err(|_| Skipped("also"))?
	_ = loaded?
	loaded
}

nested = |loaded, prepared| {
	_ = prepared?
	outer = || {
		_ = loaded.map_err(|_| Failed("outer"))?
		inner = || {
			_ = also(loaded)?
			ctx = loaded?
			if (ctx == "h") Err(NoHost(ctx)) else Ok({})
		}
		inner()
	}
	outer()
}

report! = |label, result| match result {
	Ok({}) => echo!("${label}: ok\n")
	Err(err) => echo!("${label}: ${Str.inspect(err)}\n")
}

main! = |args| {
	suffix = if (args.len() > 50) "x" else ""
	runner : Runner
	runner = { tag: "h" }
	for base in ["good", "none", "bad", "h"] {
		name = "${base}${suffix}"
		(loaded, found) = both(name)
		report!("call", run(loaded, found))
		report!("stored", stored(name))
		report!("method", run_method(runner, both(name)))
		report!("same row", first_of(runner, context(name), context(name)))
		report!("nested", nested(context(name), context(name)))
	}
	Ok({})
}
