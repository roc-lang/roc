## Functions whose outcomes come to one return, give up part of a value, or
## read a value again past the match on it, print the same in every mode.

# A codec for bytes. Every value but a field name follows a byte it skips, and
# running out of steps is an error of its own.
Marks := [Marks].{
	State : { bytes : List(U8), steps : U64 }

	missing_field : Marks, Str -> [Malformed, Spent]
	missing_field = |_, _| Malformed

	rename_field : Marks, Str -> Str
	rename_field = |_, name| name

	parse_u64 : Marks, State -> Try({ value : U64, rest : State }, [Malformed, Spent])
	parse_u64 = |_, state| {
		read = byte(step(state)?)?
		Ok({ value: read.value, rest: read.rest })
	}

	parse_list_start : Marks, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Malformed, Spent])
	parse_list_start = |_, state| {
		read = length(step(state)?)?
		Ok(Counted({ len: read.value, rest: read.rest }))
	}

	parse_list_next : Marks, State -> Try([Item(State), Done(State)], [Malformed, Spent])
	parse_list_next = |_, _| Err(Malformed)

	parse_list_after_item : Marks, State -> Try([Continue(State), Done(State)], [Malformed, Spent])
	parse_list_after_item = |_, _| Err(Malformed)

	parse_record_start : Marks, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Malformed, Spent])
	parse_record_start = |_, state| {
		read = length(step(state)?)?
		Ok(Counted({ len: read.value, rest: read.rest }))
	}

	parse_record_field : Marks, Encoding.FieldName.FieldNames(_shape), State -> Try([Field({ field : Encoding.FieldName(_shape), rest : State }), TryField({ name : Str, rest : State }), TryFieldCaseless({ name : Str, rest : State }), Continue(State), Done(State)], [Malformed, Spent])
	parse_record_field = |_, _, state| {
		read = length(state)?
		Ok(TryField({ name: if (read.value == 1) "p" else if (read.value == 2) "q" else "pairs", rest: read.rest }))
	}

	parse_record_after_field : Marks, State -> Try([Continue(State), Done(State)], [Malformed, Spent])
	parse_record_after_field = |_, _| Err(Malformed)

	skip_record_field : Marks, State -> Try(State, [Malformed, Spent])
	skip_record_field = |_, state| step(state)
}

step : Marks.State -> Try(Marks.State, [Malformed, Spent])
step = |state| {
	if state.steps == 0 {
		return Err(Spent)
	}
	match state.bytes {
		[_, .. as bytes] => Ok({ bytes, steps: state.steps - 1 })
		_ => Err(Malformed)
	}
}

byte : Marks.State -> Try({ value : U64, rest : Marks.State }, [Malformed])
byte = |state|
	match state.bytes {
		[value, .. as bytes] => Ok({ value: value.to_u64(), rest: { bytes, steps: state.steps } })
		_ => Err(Malformed)
	}

length : Marks.State -> Try({ value : U64, rest : Marks.State }, [Malformed, Spent])
length = |state| {
	read = byte(state)?
	if read.value > read.rest.steps {
		return Err(Spent)
	}
	Ok({ value: read.value, rest: read.rest })
}

decode : List(U8) -> Try(a, [Malformed, Spent]) where [a.parser_for : Marks -> (Marks.State -> Try({ value : a, rest : Marks.State }, [Malformed, Spent]))]
decode = |bytes| {
	Shape : a
	parse = Shape.parser_for(Marks.Marks)
	read = parse({ bytes, steps: 12 })?
	if (read.rest.bytes.is_empty()) Ok(read.value) else Err(Malformed)
}

decoded : List(U8) -> Try({ pairs : List({ p : U64, q : U64 }) }, [Malformed, Spent])
decoded = |bytes| decode(bytes)

# A tag that holds a function, whole in two calls.
Naming(a) : [Anonymous, Named(a -> Str)]
Options(a) : { extra : List(U64), naming : Naming(a) }
Config(a) : { log : List(U64), options : Options(a) }

name_of : Naming(a), a -> { name : Str, value : a }
name_of = |naming, value|
	match naming {
		Anonymous => { name: "?", value }
		Named(name) => { name: name(value), value }
	}

names : Config(a), a, a -> List(Str)
names = |config, first, second| {
	naming = config.options.naming
	a = name_of(naming, first)
	b = name_of(naming, second)
	[a.name, b.name, config.log.len().to_str(), config.options.extra.len().to_str()]
}

# What two parses give, compared and then written out.
compared : Str, Str -> Str
compared = |left, right| {
	wanted = if (left.is_empty()) Err("nothing in it") else Ok(left)
	got = if (right.is_empty()) Err("nothing in it") else Ok(right)
	same = match (wanted, got) {
		(Ok(a), Ok(b)) => a == b
		(Err(a), Err(b)) => a == b
		_ => Bool.False
	}
	if (same) "same ${Str.inspect(wanted)}" else "${Str.inspect(wanted)} is not ${Str.inspect(got)}"
}

main! = |args| {
	n = args.len()
	k = n.to_u8_wrap()
	echo!("${Str.inspect(decoded([k, 1, 3, 0, 2, 0, 2, 1, 0, 7, 2, 0, 8, 0, 2, 2, 0, 5, 1, 0, 6]))}\n")
	echo!("${Str.inspect(decoded([k, 1, 3, 0, 2, 0, 2, 1, 0, 7, 2, 0, 8, 0, 2, 2, 0]))}\n")
	echo!("${Str.inspect(decoded([k, 1, 3, 0, 1, 0, 1, 1, 0, 7]))}\n")
	echo!("${Str.inspect(decoded([k, 1, 3, 0, 40]))}\n")

	suffix = Str.repeat("!", n + 1)
	strs = { log: [n, 3], options: { extra: [n], naming: Named(|x| Str.concat(x, suffix)) } }
	echo!("${Str.inspect(names(strs, "a", "b"))}\n")
	lists = { log: [n, 3], options: { extra: [n], naming: Named(|x| x.len().to_str().concat(suffix)) } }
	echo!("${Str.inspect(names(lists, [1.U64], [n]))}\n")

	text = Str.repeat("a string long enough for the heap ", n + 1)
	echo!("${compared(text, text)}\n")
	echo!("${compared(text, "")}\n")
	echo!("${compared("", text)}\n")
	echo!("${compared("", "")}\n")
	number : Try(U8, [Bad])
	number = if (n < 9) Ok(k + 3) else Err(Bad)
	string : Try(Str, [Bad])
	string = if (text.is_empty()) Err(Bad) else Ok(text)
	echo!("${Str.inspect(number)} ${Str.inspect(string)}\n")
	Ok({})
}
