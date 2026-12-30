# `check!`'s parameter `loaded` has an error row that ends in a type variable
# and names labels of its own, and the row this call gives that variable names
# some of the same labels (design.md "Row Union Normalization"). Each lambda in
# `check!` reads that variable's whole row, not only the labels `loaded`'s type
# leaves to it.
load : I64 -> Try(I64, [Shared(Str), OnlyLoad(I64), OwnError(Str), NoContext])
load = |n| if (n > 5) Err(Shared("big")) else if (n < 0) Err(OnlyLoad(n)) else if (n > 40) Err(OwnError("x")) else if (n > 50) Err(NoContext) else Ok(n)

step : I64 -> Try(I64, [Inner(Str)])
step = |n| if (n > 3) Err(Inner("no")) else Ok(n)

check! : Try(I64, _), I64 => Try({}, _)
check! = |loaded, n| {
	_ = step(n).map_err(|err| Shared(Str.inspect(err)))?
	value = loaded?
	_ = step(value).map_err(|_| OwnError("value ${value.to_str()}"))?
	echo!("ok ${value.to_str()}\n")
	Ok({})
}

run! = |which, loaded, context| {
	match which {
		0 => check!(loaded, context?)
		1 => {
			ctx = context?
			value = loaded?
			match which {
				7 => { echo!("seven ${value.to_str()}")
					Ok({}) }
				_ => check!(loaded, ctx)
			}
		}
		_ => Err(Unknown)
	}
}

main! = |args| {
	n = args.len().to_i64_wrap()
	context = if (n > 9) Err(NoContext) else Ok(n)
	loaded = match context {
		Ok(c) => load(c)
		Err(e) => Err(e)
	}
	match run!(1, loaded, context) {
		Ok({}) => echo!("fine\n")
		Err(err) => echo!(Str.inspect(err))
	}
	Ok({})
}
