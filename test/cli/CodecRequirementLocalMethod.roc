# Codecs of structural types whose field or element type has a codec that
# requires a method, where a type declared in a function body supplies the
# method. The method's function value holds that body's context, so it is built
# where the codec is used, whatever procedures lead to it.
CodecRequirementLocalMethod := [].{}

Fmt := [Default].{
	rename_field : Fmt, Str -> Str
	rename_field = |_, name| name

	encode_record : s, U64, (s, (s, Str, (s -> Try(s, [])) -> Try(s, [])) -> Try(s, [])) -> Try(s, [])
	encode_record = |state, _, write_fields| write_fields(state, |field_state, _name, write_value| write_value(field_state))
}

run : value -> Try(Str, []) where [value.encoder_for : Fmt -> (value, Str -> Try(Str, []))]
run = |value| encoder_of(value, Fmt.Default)(value, "")

encoder_of : value, Fmt -> (value, Str -> Try(Str, [])) where [value.encoder_for : Fmt -> (value, Str -> Try(Str, []))]
encoder_of = |_, fmt| {
	Shape : value
	Shape.encoder_for(fmt)
}

# Its codec requires a method of the type it holds.
Holder(v) := [H(v)].{
	encoder_for : Fmt -> (Holder(v), Str -> Try(Str, [])) where [v.text : v -> Str]
	encoder_for = |_| |H(v), state| Ok(Str.concat(state, v.text()))
}

# Its codec requires a method of each type it holds.
Both(v, w) := [Both(v, w)].{
	encoder_for : Fmt -> (Both(v, w), Str -> Try(Str, [])) where [v.text : v -> Str, w.status : w -> Str]
	encoder_for = |_| |Both(v, w), state| Ok("${state}${v.text()}+${w.status()}")
}

# Its codec requires the codec of the type it holds.
Outer(v) := [O(v)].{
	encoder_for : Fmt -> (Outer(v), Str -> Try(Str, [])) where [v.encoder_for : Fmt -> (v, Str -> Try(Str, []))]
	encoder_for = |fmt| {
		V : v
		inner = V.encoder_for(fmt)
		|O(v), state| inner(v, Str.concat(state, "<"))
	}
}

# Its codec requires the codec of the elements it holds.
Kids(v) := [K(List(v))].{
	encoder_for : Fmt -> (Kids(v), Str -> Try(Str, [])) where [v.encoder_for : Fmt -> (v, Str -> Try(Str, []))]
	encoder_for = |fmt| {
		V : v
		one = V.encoder_for(fmt)
		|K(vs), state| {
			var $state = state
			for v in vs {
				match one(v, $state) {
					Ok(next) => {
						$state = next
					}
				}
			}
			Ok($state)
		}
	}
}

Name := [Name(Str)].{
	status : Name -> Str
	status = |Name(s)| "name ${s};"
}

Pair := { a : U64, b : U64 }.{
	status : Pair -> Str
	status = |p| "pair ${p.a.to_str()} ${p.b.to_str()};"
}

# The local method reads the enclosing function's type variable.
in_fields : a -> Try(Str, []) where [a.status : a -> Str]
in_fields = |x| {
	Local := [L(a)].{
		text : Local -> Str
		text = |L(v)| v.status()
	}
	run({ one: Holder.H(Local.L(x)), two: Holder.H(Local.L(x)) })
}

expect in_fields(Name.Name("long enough to live on the heap")) == Ok("name long enough to live on the heap;name long enough to live on the heap;")
expect in_fields(Pair.{ a: 1, b: 2 }) == Ok("pair 1 2;pair 1 2;")

# Two uses of one codec at different types.
at_two_types : a, b -> (Try(Str, []), Try(Str, [])) where [a.status : a -> Str, b.status : b -> Str]
at_two_types = |x, y| {
	Local(t) := [L(t, Str)].{
		text : Local(t) -> Str
		text = |L(_, s)| {
			empty : List(a)
			empty = []
			"${s}${List.len(empty).to_str()}"
		}
	}
	(run({ one: Holder.H(Local.L(x, "x")) }), run({ one: Holder.H(Local.L(y, "y")) }))
}

expect at_two_types(Pair.{ a: 1, b: 2 }, Name.Name("n")) == (Ok("x0"), Ok("y0"))
expect at_two_types(Name.Name("n"), Pair.{ a: 1, b: 2 }) == (Ok("x0"), Ok("y0"))

# Sibling records of one shape at different types, in each order.
in_siblings : a, b -> (Try(Str, []), Try(Str, []), Try(Str, [])) where [a.status : a -> Str, b.status : b -> Str]
in_siblings = |x, y| {
	Local(t) := [L(t)].{
		text : Local(t) -> Str where [t.status : t -> Str]
		text = |L(v)| {
			empty : List(a)
			empty = []
			"${v.status()}${List.len(empty).to_str()}"
		}
	}
	(
		run({ one: { sub: Holder.H(Local.L(x)) }, two: { sub: Holder.H(Local.L(y)) } }),
		run({ one: { sub: Holder.H(Local.L(y)) }, two: { sub: Holder.H(Local.L(x)) } }),
		run({ one: { sub: Holder.H(Local.L(x)) }, two: { sub: Holder.H(Local.L(x)) } }),
	)
}

expect in_siblings(Pair.{ a: 1, b: 2 }, Name.Name("n")) == (Ok("pair 1 2;0name n;0"), Ok("name n;0pair 1 2;0"), Ok("pair 1 2;0pair 1 2;0"))
expect in_siblings(Name.Name("n"), Pair.{ a: 1, b: 2 }) == (Ok("name n;0pair 1 2;0"), Ok("pair 1 2;0name n;0"), Ok("name n;0name n;0"))

# One requirement a local method supplies beside one the caller supplies.
beside_caller : a, b -> Try(Str, []) where [a.status : a -> Str, b.status : b -> Str]
beside_caller = |x, y| {
	Local := [L(a)].{
		text : Local -> Str
		text = |L(v)| v.status()
	}
	run({ one: Both.Both(Local.L(x), y), three: Both.Both(Local.L(x), x), two: Holder.H(Local.L(x)) })
}

expect beside_caller(Pair.{ a: 1, b: 2 }, Name.Name("n")) == Ok("pair 1 2;+name n;pair 1 2;+pair 1 2;pair 1 2;")
expect beside_caller(Name.Name("n"), Pair.{ a: 1, b: 2 }) == Ok("name n;+pair 1 2;name n;+name n;name n;")

via_label : v -> Str where [v.label : v -> Str]
via_label = |v| v.label()

# The required method is another name for a function that calls a local one.
through_alias : a -> Try(Str, []) where [a.status : a -> Str]
through_alias = |x| {
	Local := [L(a)].{
		label : Local -> Str
		label = |L(v)| v.status()

		text : Local -> Str
		text = via_label
	}
	run({ one: Holder.H(Local.L(x)) })
}

expect through_alias(Pair.{ a: 1, b: 2 }) == Ok("pair 1 2;")

# Codecs nested in codecs.
nested : a -> Try(Str, []) where [a.status : a -> Str]
nested = |x| {
	Local := [L(a)].{
		text : Local -> Str
		text = |L(v)| v.status()
	}
	run({ one: Outer.O({ three: Outer.O({ four: Holder.H(Local.L(x)) }), two: Holder.H(Local.L(x)) }) })
}

expect nested(Pair.{ a: 1, b: 2 }) == Ok("<<pair 1 2;pair 1 2;")

# A local codec method that uses a codec requiring that same method.
recursive : a -> Try(Str, []) where [a.status : a -> Str]
recursive = |x| {
	Tree := [Tree(a, Kids(Tree))].{
		encoder_for : Fmt -> (Tree, Str -> Try(Str, []))
		encoder_for = |fmt| |Tree(v, kids), state| {
			shape = {
				kids
			}
			encoder_of(shape, fmt)(shape, Str.concat(state, v.status()))
		}
	}
	run({ root: Kids.K([Tree.Tree(x, Kids.K([Tree.Tree(x, Kids.K([]))]))]) })
}

expect recursive(Pair.{ a: 1, b: 2 }) == Ok("pair 1 2;pair 1 2;")

# A codec a returned function holds.
make : a -> ({ n : Str }, Str -> Try(Str, [])) where [a.status : a -> Str]
make = |x| {
	Local := [L(a)].{
		text : Local -> Str
		text = |L(v)| v.status()
	}
	encoder = encoder_of({ one: Holder.H(Local.L(x)) }, Fmt.Default)
	|{ n }, state| encoder({ one: Holder.H(Local.L(x)) }, Str.concat(state, n))
}

# Computed at compile time.
stored = make(Name.Name("s"))

expect stored({ n: "a" }, "z") == Ok("zaname s;")
expect make(Pair.{ a: 1, b: 2 })({ n: "b" }, "") == Ok("bpair 1 2;")

# Its parser requires the parser of the type it holds.
Read(v) := [R(v)].{
	parser_for : enc -> (state -> Try({ value : Read(v), rest : state }, err)) where [v.parser_for : enc -> (state -> Try({ value : v, rest : state }, err))]
	parser_for = |enc| {
		V : v
		inner = V.parser_for(enc)
		|state| match inner(state) {
			Ok({ value, rest }) => Ok({ value: R(value), rest })
			Err(e) => Err(e)
		}
	}

	get : Read(v) -> v
	get = |R(v)| v
}

# The local method is a parser.
parsed_local : a -> Str where [a.status : a -> Str]
parsed_local = |x| {
	Local := [L(Str, List(a))].{
		parser_for : enc -> (state -> Try({ value : Local, rest : state }, err)) where [enc.parse_str : enc, state -> Try({ value : Str, rest : state }, err)]
		parser_for = |enc| {
			Enc : enc
			|state| match Enc.parse_str(enc, state) {
				Ok({ value, rest }) => Ok({ value: L(value, []), rest })
				Err(e) => Err(e)
			}
		}

		show : Local, a -> Str
		show = |L(s, _), v| "${s} ${v.status()}"
	}
	parsed : Try({ one : Read(Local) }, _)
	parsed = Json.parse("{\"one\":\"hey\"}")
	match parsed {
		Ok({ one }) => one.get().show(x)
		Err(_) => "bad"
	}
}

expect parsed_local(Pair.{ a: 1, b: 2 }) == "hey pair 1 2;"
