RecursiveFormatMethod :: [].{}

# A format whose string encoder encodes a string with the format itself, so the
# derived encoder calls a method that requires that same encoder.
TopEncode := [Default].{
	encode_str : Str, s -> Try(s, [])
	encode_str = |text, state| {
		Shape : Str
		if text == "" Ok(state) else (Shape.encoder_for(TopEncode.Default))("", state)
	}
}

# The parsing counterpart.
TopParse := [Default, Done].{
	parse_str : TopParse, s -> Try({ value : Str, rest : s }, [])
	parse_str = |format, state| {
		Shape : Str
		match format {
			Default => (Shape.parser_for(TopParse.Done))(state)
			Done => Ok({ value: "done", rest: state })
		}
	}
}

# The same encoder declared in a function body, with the caller's value as the
# state it threads through.
through_local : a -> a
through_local = |x| {
	LocalEncode := [Default].{
		encode_str : Str, s -> Try(s, [])
		encode_str = |text, state| {
			Shape : Str
			if text == "" Ok(state) else (Shape.encoder_for(LocalEncode.Default))("", state)
		}
	}
	Shape : Str
	match (Shape.encoder_for(LocalEncode.Default))("a", x) {
		Ok(out) => out
		Err(_) => { crash "the format never fails" }
	}
}

# A method that also names the enclosing function's type variable.
count_through_local : a, List(a) -> U64
count_through_local = |x, xs| {
	LocalNamesOuter := [Default].{
		encode_str : Str, s -> Try(s, [])
		encode_str = |text, state| {
			empty : List(a)
			empty = []
			Shape : Str
			if Str.is_empty(Str.concat(text, Str.repeat("!", List.len(empty)))) {
				Ok(state)
			} else {
				(Shape.encoder_for(LocalNamesOuter.Default))("", state)
			}
		}
	}
	Shape : Str
	match (Shape.encoder_for(LocalNamesOuter.Default))("a", [x]) {
		Ok(out) => List.len(out) + List.len(xs)
		Err(_) => { crash "the format never fails" }
	}
}

# A format that leaves the function declaring it, so its method is reached only
# by callers.
returned_format = |x| {
	Returned := [Default].{
		encode_str : Str, s -> Try(s, [])
		encode_str = |text, state| {
			Shape : Str
			if text == "" Ok(state) else (Shape.encoder_for(Returned.Default))("", state)
		}
	}
	_ = x
	Returned.Default
}

encode_with = |format, state| {
	Shape : Str
	(Shape.encoder_for(format))("a", state)
}

expect TopEncode.encode_str("a", {}) == Ok({})

expect TopEncode.encode_str("a", "state") == Ok("state")

expect TopParse.parse_str(TopParse.Default, 7.U64) == Ok({ value: "done", rest: 7.U64 })

expect through_local(1.U8) == 1

expect through_local("a string long enough to live on the heap") == "a string long enough to live on the heap"

expect count_through_local(1.U8, [2.U8]) == 2

expect count_through_local("a", ["b", "c"]) == 3

expect encode_with(returned_format(1.U8), 2.U8) == Ok(2.U8)

expect encode_with(returned_format("a"), "state") == Ok("state")
