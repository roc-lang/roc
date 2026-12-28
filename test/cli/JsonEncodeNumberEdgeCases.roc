JsonEncodeNumberEdgeCases :: [].{}

f32_parses_as : Str, F32 -> Bool
f32_parses_as = |json, expected| {
	result : Try(F32, [InvalidJson(Str)])
	result = Json.parse(json)
	F32.is_float_eq(result.ok_or(0.0), expected)
}

f64_parses_as : Str, F64 -> Bool
f64_parses_as = |json, expected| {
	result : Try(F64, [InvalidJson(Str)])
	result = Json.parse(json)
	F64.is_float_eq(result.ok_or(0.0), expected)
}

f32_round_trips : F32 -> Bool
f32_round_trips = |value| {
	encoded_result : Try(Str, [Infinity, NaN, NegativeInfinity])
	encoded_result = Json.to_str_try(value)
	encoded = encoded_result.ok_or("")

	parsed : Try(F32, [InvalidJson(Str)])
	parsed = Json.parse(encoded)

	F32.is_float_eq(parsed.ok_or(0.0), value)
}

f64_round_trips : F64 -> Bool
f64_round_trips = |value| {
	encoded_result : Try(Str, [Infinity, NaN, NegativeInfinity])
	encoded_result = Json.to_str_try(value)
	encoded = encoded_result.ok_or("")

	parsed : Try(F64, [InvalidJson(Str)])
	parsed = Json.parse(encoded)

	F64.is_float_eq(parsed.ok_or(0.0), value)
}

expect {
	result : Try(Dec, [InvalidJson(Str)])
	result = Json.parse("1.25e2")
	result == Ok(125)
}

expect {
	result : Try(Dec, [InvalidJson(Str)])
	result = Json.parse("0.01e21")
	result == Ok(10000000000000000000)
}

expect {
	value : Dec
	value = 12.5

	encoded = Json.to_str(value)

	parsed : Try(Dec, [InvalidJson(Str)])
	parsed = Json.parse(encoded)
	parsed == Ok(value)
}

expect {
	result : Try(Dec, [InvalidJson(Str)])
	result = Json.parse("1e999999")
	result == Err(InvalidJson("Expected a Dec, but found the number 1e999999"))
}

expect f32_parses_as("1.5", 1.5)
expect f32_round_trips(1.5)

expect {
	result : Try(F32, [InvalidJson(Str)])
	result = Json.parse("1e999999")
	result == Err(InvalidJson("Expected an F32, but found the number 1e999999"))
}

expect f64_parses_as("-2.25", -2.25)
expect f64_round_trips(-2.25)

expect {
	too_large : Try(F64, [InvalidJson(Str)])
	too_large = Json.parse("1e999999")

	not_json : Try(F64, [InvalidJson(Str)])
	not_json = Json.parse("NaN")

	too_large == Err(InvalidJson("Expected an F64, but found the number 1e999999")) and not_json == Err(Json.invalid_json({}))
}

expect {
	result : Try(Str, [Infinity, NaN, NegativeInfinity])
	result = Json.to_str_try(F32.nan)

	result == Err(NaN)
}

expect {
	result : Try(Str, [Infinity, NaN, NegativeInfinity])
	result = Json.to_str_try(F32.infinity)

	result == Err(Infinity)
}

expect {
	result : Try(Str, [Infinity, NaN, NegativeInfinity])
	result = Json.to_str_try(F64.negate(F64.infinity))

	result == Err(NegativeInfinity)
}
