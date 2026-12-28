JsonOptionalFieldKinds :: [].{}

Counted := { name : Str, count : U8 ?? 10 }.{
	parser_for : _
	encoder_for : _
	is_eq : _
}

CountOnly := { count : U8 ?? 10 }.{
	parser_for : _
	is_eq : _
}

SelfFill := { count : U8 ?? 10, opt ?: Str }.{
	parser_for : _
	is_eq : _
}

Twenty := { count : U8 ?? 20 }.{
	parser_for : _
	is_eq : _
}

# An absent `?:` field parses to the missing state: `.?` reads it as
# Err(MissingField), so the `??` default fires.
expect {
	result : Try({ name : Str, count ?: U8 }, [InvalidJson(Str)])
	result = Json.parse("{\"name\":\"a\"}")
	result == Ok({ name: "a" })
}

# A present `?:` field parses at its payload type into the present state.
expect {
	result : Try({ name : Str, count ?: U8 }, [InvalidJson(Str)])
	result = Json.parse("{\"name\":\"a\",\"count\":7}")
	result == Ok({ name: "a", count: 7 })
}

# The parsed present slot reads back through `.?`.
expect {
	result : Try({ name : Str, count ?: U8 }, [InvalidJson(Str)])
	result = Json.parse("{\"count\":7,\"name\":\"a\"}")
	count = match result {
		Ok(rec) => rec.?count ?? 99
		Err(_) => 0
	}
	count == 7
}

# Encoding a missing `?:` slot omits the field entirely.
expect {
	value : { name : Str, count ?: U8 }
	value = { name: "a" }

	Json.to_str(value) == "{\"name\":\"a\"}"
}

# Encoding a present `?:` slot emits the field with its payload encoder.
expect {
	value : { name : Str, count ?: U8 }
	value = { name: "a", count: 7 }

	Json.to_str(value) == "{\"count\":7,\"name\":\"a\"}"
}

# Round trip: encode of a parsed value reproduces the original text, and
# the optional field survives nesting.
expect {
	parsed : Try({ inner : { flag ?: U8 }, name : Str }, [InvalidJson(Str)])
	parsed = Json.parse("{\"inner\":{},\"name\":\"n\"}")
	match parsed {
		Ok(rec) => Json.to_str(rec) == "{\"inner\":{},\"name\":\"n\"}"
		Err(_) => "" == "x"
	}
}

# An absent `??` key materializes the archived default—the same
# construction-site omission semantics `{}` literals get.
expect {
	result : Try(Counted, [InvalidJson(Str)])
	result = Json.parse("{\"name\":\"a\"}")
	result == Ok(Counted.{ name: "a" })
}

# A present `??` key parses at the field's inline type and wins over the
# default.
expect {
	result : Try(Counted, [InvalidJson(Str)])
	result = Json.parse("{\"name\":\"a\",\"count\":7}")
	result == Ok(Counted.{ name: "a", count: 7 })
}

# An explicit null is NOT absence: it stays a parse error for a defaulted
# field, exactly as for required and `?:` fields.
expect {
	result : Try(CountOnly, [InvalidJson(Str)])
	result = Json.parse("{\"count\":null}")
	result == Err(InvalidJson("Expected a number, but found null"))
}

# A record whose fields can all self-fill succeeds on absent fields:
# no missing-field error is produced.
expect {
	result : Try(SelfFill, [InvalidJson(Str)])
	result = Json.parse("{}")
	result == Ok(SelfFill.{})
}

# Encode always emits a defaulted field, including the default itself.
expect {
	value : Counted
	value = Counted.{ name: "a" }

	Json.to_str(value) == "{\"count\":10,\"name\":\"a\"}"
}

# An all-self-filling record INSIDE A TAG-UNION PAYLOAD also succeeds:
# the lowering mirrors of the checker's self-fill analysis must not report
# a missing-field error or route the payload to the invalid-value arm.
expect {
	result : Try([Wrap(SelfFill), Nothing], [InvalidJson(Str)])
	result = Json.parse("{\"Wrap\":{}}")
	result == Ok(Wrap(SelfFill.{}))
}

# Present keys inside the tag payload parse at their inline/payload types.
expect {
	result : Try([Wrap(SelfFill), Nothing], [InvalidJson(Str)])
	result = Json.parse("{\"Wrap\":{\"count\":7,\"opt\":\"x\"}}")
	result == Ok(Wrap(SelfFill.{ count: 7, opt: "x" }))
}

# A required row with the same SHAPE as a `??` row above is a DIFFERENT
# monotype (`Type.FieldDefault` rides on the row): the required twin's
# parser must still report the missing field, never fill the other
# row's default.
expect {
	result : Try({ count : U8 }, [InvalidJson(Str)])
	result = Json.parse("{}")
	result == Err(InvalidJson("Missing field: count"))
}

# Same shape, different default: distinct monotypes, and each derived
# parser fills its own row's default.
expect {
	result : Try(Twenty, [InvalidJson(Str)])
	result = Json.parse("{}")
	result == Ok(Twenty.{})
}

# A NON-LITERAL `??` default reaches the derived parser through Phase-A
# preparation: the checked default expression is lowered while the
# specialization graph still accepts relations, and frozen Phase-B emission
# consumes the prepared value instead of lowering it after the freeze.
Computed := { name : Str, count : U8 ?? computed_base + 3 }.{
	parser_for : _
	is_eq : _
}

computed_base : U8
computed_base = 10

expect {
	result : Try(Computed, [InvalidJson(Str)])
	result = Json.parse("{\"name\":\"a\"}")
	result == Ok(Computed.{ name: "a", count: 13 })
}

# Same through a call in the default expression.
Called := { name : Str, count : U8 ?? triple_plus_one(4) }.{
	parser_for : _
	is_eq : _
}

triple_plus_one : U8 -> U8
triple_plus_one = |n| n * 3 + 1

expect {
	result : Try(Called, [InvalidJson(Str)])
	result = Json.parse("{\"name\":\"a\"}")
	result == Ok(Called.{ name: "a", count: 13 })
}

# A present key still wins over a non-literal default.
expect {
	result : Try(Called, [InvalidJson(Str)])
	result = Json.parse("{\"name\":\"a\",\"count\":7}")
	result == Ok(Called.{ name: "a", count: 7 })
}

# The default's callee may be an UNANNOTATED generic procedure: the
# checker publishes the default expression's call-site evidence from the
# default-root walk, so the derived parser materializes it per
# specialization like any other default.
UntypedCalled := { name : Str, count : U8 ?? untyped_triple(4) }.{
	parser_for : _
	is_eq : _
}

untyped_triple = |n| n * 3 + 1

expect {
	result : Try(UntypedCalled, [InvalidJson(Str)])
	result = Json.parse("{\"name\":\"a\"}")
	result == Ok(UntypedCalled.{ name: "a", count: 13 })
}

# A `?:` field parses and encodes at the value it holds whatever that value's
# type is: a record with fields of its own, a type whose codec is declared
# elsewhere, and a container of either.
Point := { x : I64, tag ?: { name : Str } }.{
	parser_for : _
	encoder_for : _
}

Nested : {
	rec ?: { n : I64 },
	twin : { n : I64 },
	point ?: Point,
	pair ?: (I64, { k ?: Str }),
	choice ?: [T({ v : U8 }), U],
	dict ?: Dict(Str, { q : Bool }),
	nullable ?: Try({ w : I64 }, [Null]),
	points ?: List({ p ?: Point }),
}

nested_round_trips : Str -> Bool
nested_round_trips = |json| {
	parsed : Try(Nested, [InvalidJson(Str)])
	parsed = Json.parse(json)
	match parsed {
		Ok(rec) => Json.to_str(rec) == json
		Err(_) => Bool.False
	}
}

expect nested_round_trips("{\"choice\":{\"T\":{\"v\":3}},\"dict\":{\"z\":{\"q\":true}},\"nullable\":{\"w\":4},\"pair\":[1,{\"k\":\"x\"}],\"point\":{\"tag\":{\"name\":\"a\"},\"x\":1},\"points\":[{\"p\":{\"x\":2}},{}],\"rec\":{\"n\":1},\"twin\":{\"n\":5}}")
expect nested_round_trips("{\"nullable\":null,\"twin\":{\"n\":5}}")
expect nested_round_trips("{\"twin\":{\"n\":5}}")

# A field required by the record a `?:` field holds is still required.
expect {
	result : Try(Nested, [InvalidJson(Str)])
	result = Json.parse("{\"rec\":{},\"twin\":{\"n\":5}}")
	match result {
		Err(InvalidJson(message)) => message == "Missing field: n"
		Ok(_) => Bool.False
	}
}
