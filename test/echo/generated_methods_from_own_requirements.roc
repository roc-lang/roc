# Every method the compiler generates, over values holding types whose own
# methods are unannotated and whose types come only from those methods' own
# requirements: `foo` returns whatever its field's `deep` returns, and a hash
# passes on the hasher a generated `to_hash` returns.
Stop := [S].{
	val : Stop -> U64
	val = |_| 7
}

A := [A].{
	deep : A -> Stop
	deep = |_| Stop.S
}

Inner(b) := [I(b)].{
	foo = |Inner.I(x)| x.deep()
	times = |i, n| if (n == 0.U8) 0 else i.foo().val() + i.times(n - 1)
}

# Every method here takes its types through `times`, which calls itself.
Twice(a) := [Tw(a)].{
	is_eq = |Twice.Tw(x), Twice.Tw(y)| x.times(2) == y.times(2)
	to_hash = |Twice.Tw(x), hasher| hasher.write_u64(x.times(2))
	encoder_for = |encoding| |Twice.Tw(x), state| U64.encoder_for(encoding)(x.times(2), state)
}

Same(a) := [E(a)].{
	is_eq = |Same.E(x), Same.E(y)| x.foo().val() == y.foo().val()
}

Hashed(a) := [H(a)].{
	is_eq : Hashed(a), Hashed(a) -> Bool
	is_eq = |_, _| True
	to_hash = |Hashed.H(x), hasher| hasher.write_u64(x.foo().val())
}

# The hasher each call passes on is what a generated `to_hash` returns.
Point := { across : [Left, Right], up : [Up, Down] }.{
	is_eq : _
	to_hash = |p, hasher| p.up.to_hash(p.across.to_hash(hasher)).write_u64(5)
}

Repeated(a) := [Rep(a)].{
	is_eq : _
	to_hash = |r, hasher| r.go(hasher, 2)
	go = |Repeated.Rep(x), hasher, n| if (n == 0.U8) hasher else Repeated.Rep(x).go(x.to_hash(hasher).write_u64(1), n - 1)
}

Shown := [Sh(Inner(A))].{
	to_inspect = |Shown.Sh(x)| "shown ${x.foo().val().to_str()}"
}

Encoded(a) := [En(a)].{
	encoder_for = |encoding| |Encoded.En(x), state| U64.encoder_for(encoding)(x.foo().val(), state)
}

State := [Present(Str), Done]

Reader := [R].{
	read : Reader, State -> Try({ value : Str, rest : State }, [FormatError])
	read = |_, state| match state {
		Present(value) => Ok({ value, rest: Done })
		Done => Err(FormatError)
	}
}

Source := [Q].{
	deep : Source -> Reader
	deep = |_| Reader.R
}

Format(b) := [F(b)].{
	reader = |Format.F(x)| x.deep()

	missing_field : Format(b), Str -> [FormatError]
	missing_field = |_, _| FormatError

	rename_field : Format(b), Str -> Str
	rename_field = |_, name| name

	parse_record_start : Format(b), State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
	parse_record_start = |_, state| Ok(Uncounted(state))

	parse_record_field : Format(b), Encoding.FieldName.FieldNames(_shape), State -> Try([Field({ field : Encoding.FieldName(_shape), rest : State }), TryField({ name : Str, rest : State }), TryFieldCaseless({ name : Str, rest : State }), Continue(State), Done(State)], [FormatError])
	parse_record_field = |_, _, state| match state {
		Present(_) => Ok(TryField({ name: "token", rest: state }))
		Done => Ok(Done(state))
	}

	parse_record_after_field : Format(b), State -> Try([Continue(State), Done(State)], [FormatError])
	parse_record_after_field = |_, state| Ok(Continue(state))

	skip_record_field : Format(b), State -> Try(State, [FormatError])
	skip_record_field = |_, _| Ok(Done)
}

Token := [T(Str)].{
	parser_for = |format| |state| {
		parsed = format.reader().read(state)?
		Ok({ value: Token.T(parsed.value), rest: parsed.rest })
	}
}

parse : State -> Try(a, [FormatError])
	where [a.parser_for : Format(Source) -> (State -> Try({ value : a, rest : State }, [FormatError]))]
parse = |input| {
	Shape : a
	Ok((Shape.parser_for(Format.F(Source.Q))(input)?).value)
}

total = |v, n| if (n == 0.U8) 0 else match v.map(|i| i.foo().val()) {
	Some(k) => k + total(v, n - 1)
	Nothing => 0
}

total! = |v, n| if (n == 0.U8) 0 else match v.map!(
	|i| {
		echo!("visit\n")
		i.foo().val()
	},
) {
	Some(k) => k + total!(v, n - 1)
	Nothing => 0
}

main! = |args| {
	n = args.len()
	inner = Inner.I(A.A)
	same = Same.E(inner)
	echo!("is_eq ${Str.inspect({ same, n } == { same, n: args.len() })} ${Str.inspect(Holds(same, n) == Holds(same, args.len()))}\n")
	hashed = Hashed.H(inner)
	echo!("to_hash ${Set.from_list([{ hashed, n }, { hashed, n: args.len() }]).len().to_str()} ${Set.from_list([Holds(hashed, n), Holds(hashed, args.len())]).len().to_str()}\n")
	point = Point.{ across: Left, up: Down }
	echo!("generated to_hash ${Set.from_list([(n, point), (args.len(), point)]).len().to_str()} ${Dict.from_list([({ point, n }, 1.U8), ({ point, n: args.len() }, 2)]).len().to_str()}\n")
	repeated = Repeated.Rep({ n, id: 1.U8 })
	echo!("recursive to_hash ${Set.from_list([{ repeated, n }, { repeated, n: args.len() }]).len().to_str()}\n")
	shown = Shown.Sh(inner)
	echo!("to_inspect ${Str.inspect({ shown, size: 1.U8 })} ${Str.inspect(Holds(shown))}\n")
	encoded = Encoded.En(inner)
	echo!("encoder_for ${Json.to_str({ encoded, size: 1.U8 })} ${Json.to_str(Holds(encoded))}\n")
	parsed : Try({ token : Token }, [FormatError])
	parsed = parse(State.Present("wire"))
	echo!("parser_for ${Str.inspect(parsed)}\n")
	some : [Some(Inner(A)), Nothing]
	some = Some(inner)
	twice = Twice.Tw(inner)
	echo!("through recursion ${Str.inspect({ twice, n } == { twice, n: args.len() })} ${Set.from_list([(twice, n), (twice, args.len())]).len().to_str()} ${Json.to_str({ twice, size: 1.U8 })} ${Str.inspect(some.map(|i| i.times(2)))} ${Str.inspect(some.map!(|i| i.times(2)))}\n")
	echo!("map ${total(some, 2).to_str()}\n")
	echo!("map! ${total!(some, 1).to_str()}\n")
	Ok({})
}
