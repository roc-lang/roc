## The type of what a function parameter returns belongs to the function that
## takes the parameter, so a codec a local function makes of it is chosen by the
## outer function's callers.

once = |h| {
	encode = |_| {
		y = h(0.U8)
		Json.to_str({ y: y })
	}
	encode({})
}

# The local function is generic in its own argument.
twice = |h| {
	encode = |_| {
		y = h(0.U8)
		Json.to_str({ y: y })
	}
	"${encode({})}${encode("x")}"
}

parsed = |text, use| {
	decode = |_| match Json.parse(text) {
		Ok({ y }) => use(y)
		Err(_) => "bad"
	}
	decode({})
}

main! = |_| {
	echo!("${once(|n| n)} ${once(|_| "s")}\n")
	echo!("${twice(|_| { a: 1.U8 })} ${twice(|_| ["s"])}\n")
	number : U8 -> Str
	number = |n| n.to_str()
	string : Str -> Str
	string = |s| s
	echo!("${parsed("{\"y\":7}", number)} ${parsed("{\"y\":\"s\"}", string)}\n")
	Ok({})
}
