# Each parser is derived through a type alias inside a function whose parser
# state is generic or whose type variable the alias names. The parser's result
# is a `Try` holding the alias's type through the derived method's signature.
State := [Tag(Str), FieldValue(Str), Extra, Done]

Fmt := [Default].{
	rename_field : Fmt, Str -> Str
	rename_field = |_, name| name.concat("!")
	missing_field : Fmt, Str -> [Missing]
	missing_field = |_, _| Missing
	parse_str : Fmt, State -> Try({ value : Str, rest : State }, [Missing])
	parse_str = |_, state| match state {
		FieldValue(value) => Ok({ value, rest: Done })
		_ => Err(Missing)
	}
	parse_record_start : Fmt, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Missing])
	parse_record_start = |_, state| Ok(Uncounted(state))
	parse_record_field : Fmt, Encoding.FieldName.FieldNames(_shape), State -> Try([Field({ field : Encoding.FieldName(_shape), rest : State }), TryField({ name : Str, rest : State }), TryFieldCaseless({ name : Str, rest : State }), Continue(State), Done(State)], [Missing])
	parse_record_field = |_, _, state| match state {
		FieldValue(_) => Ok(TryField({ name: "foo!", rest: state }))
		Done => Ok(Done(state))
		Tag(_) => Err(Missing)
		Extra => Ok(TryField({ name: "extra", rest: state }))
	}
	parse_record_after_field : Fmt, State -> Try([Continue(State), Done(State)], [Missing])
	parse_record_after_field = |_, state| Ok(Continue(state))
	skip_record_field : Fmt, State -> Try(State, [Missing])
	skip_record_field = |_, _| Ok(Done)
}

record = |state| {
	Rec : { foo : Str }
	parse_rec = Rec.parser_for(Fmt.Default)
	match parse_rec(state) {
		Ok(p) => Str.inspect(p.value)
		Err(e) => Str.inspect(e)
	}
}

empty_record = |state| {
	Rec : {}
	parse_rec = Rec.parser_for(Fmt.Default)
	match parse_rec(state) {
		Ok(p) => Str.inspect(p.value)
		Err(e) => Str.inspect(e)
	}
}

matched_then_called = |state| {
	Rec : { foo : Str }
	parse_rec = Rec.parser_for(Fmt.Default)
	r = parse_rec(state)
	text = match r {
		Ok(_) => "ok"
		Err(_) => "err"
	}
	"${text} ${Str.inspect(r.is_ok())}"
}

stored = |state| {
	Name : Str
	Rec : { foo : Str }
	parse_name = Name.parser_for(Fmt.Default)
	parse_rec = Rec.parser_for(Fmt.Default)
	match (parse_name(state), parse_rec(state)) {
		(Ok(p), Ok(r)) => Ok({ first: p.value, items: [r.value], second: r.value.foo })
		(Err(e), _) => Err(e)
		(_, Err(e)) => Err(e)
	}
}

# The alias names the function's own type variable, which each call decides.
with_type_variable : a, State -> Try({ foo : a }, [Missing]) where [a.parser_for : Fmt -> (State -> Try({ value : a, rest : State }, [Missing]))]
with_type_variable = |_, state| {
	Rec : { foo : a }
	parse_rec = Rec.parser_for(Fmt.Default)
	match parse_rec(state) {
		Ok(p) => Ok(p.value)
		Err(e) => Err(e)
	}
}

main! = |_args| {
	echo!("${record(State.FieldValue("v"))}\n")
	echo!("${record(State.Tag("v"))}\n")
	echo!("${empty_record(State.Done)}\n")
	echo!("${matched_then_called(State.FieldValue("v"))}\n")
	echo!("${Str.inspect(stored(State.FieldValue("v")))}\n")
	echo!("${Str.inspect(with_type_variable("x", State.FieldValue("v")))}\n")
	Ok({})
}
