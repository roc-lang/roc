# Each parser is derived for an anonymous shape inside a function whose parser
# state is generic, and `match` is the only use of the parser's result, so the
# result is a `Try` only through the derived method's own signature.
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

main! = |_args| {
	echo!("${record(State.FieldValue("v"))}\n")
	echo!("${record(State.Tag("v"))}\n")
	echo!("${empty_record(State.Done)}\n")
	echo!("${matched_then_called(State.FieldValue("v"))}\n")
	Ok({})
}
