# Each lambda passes on an error with `?`, and can also return that error itself.
# The error of the input has to stay what it was.
parse = |text| U64.from_str(text).map_err(|_| Invalid("${text} is no number"))

check_all = |results| results.map(
	|result| {
		n = result?
		if (n == 0) Err(Empty) else Ok(n)
	},
)

main! = |_| {
	limit = 120
	check = |result| {
		age = result?
		if (age > limit) Err(Invalid("too old")) else Ok(age)
	}
	echo!("${Str.inspect(check(parse("x")))}\n")

	results : List(Try(U64, [Empty, Locked]))
	results = [Err(Locked), Ok(0), Ok(1)]
	echo!("${Str.inspect(check_all(results))}\n")
	Ok({})
}
