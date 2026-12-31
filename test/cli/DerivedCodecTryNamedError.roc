DerivedCodecTryNamedError :: [].{}

# The `[Null]` and `[Missing]` codec conventions belong to those bare tag
# unions. A builtin `Try` whose error is a nominal or opaque type is an ordinary
# tag union to its derived codecs, even when that type wraps the same one tag.

NominalNull := [Null].{
	encoder_for : _
	parser_for : _
}

OpaqueNull :: [Null].{
	encoder_for : _
	parser_for : _
}

NominalMissing := [Missing].{
	encoder_for : _
	parser_for : _
}

OpaqueMissing :: [Missing].{
	encoder_for : _
	parser_for : _
}

# An alias is another name for the bare tag union, so it keeps the convention.
AliasNull : [Null]
AliasMissing : [Missing]

Nominal : { ok : Try(U64, NominalNull), null : Try(U64, NominalNull), missing : Try(U64, NominalMissing) }
Opaque : { ok : Try(U64, OpaqueNull), null : Try(U64, OpaqueNull), missing : Try(U64, OpaqueMissing) }
Alias : { ok : Try(U64, AliasNull), null : Try(U64, AliasNull), missing : Try(U64, AliasMissing) }

nominal : Nominal
nominal = { ok: Ok(1), null: Err(Null), missing: Err(Missing) }

opaque_errors : Opaque
opaque_errors = { ok: Ok(1), null: Err(Null), missing: Err(Missing) }

alias : Alias
alias = { ok: Ok(1), null: Err(Null), missing: Err(Missing) }

tagged_json : Str
tagged_json = "{\"missing\":{\"Err\":\"Missing\"},\"null\":{\"Err\":\"Null\"},\"ok\":{\"Ok\":1}}"

alias_json : Str
alias_json = "{\"null\":null,\"ok\":1}"

expect Json.to_str(nominal) == tagged_json
expect Json.to_str(opaque_errors) == tagged_json
expect Json.to_str(alias) == alias_json

expect {
	parsed : Try(Nominal, _)
	parsed = Json.parse(tagged_json)
	match parsed {
		Ok(value) => Json.to_str(value) == tagged_json
		Err(_) => False
	}
}

expect {
	parsed : Try(Opaque, _)
	parsed = Json.parse(tagged_json)
	match parsed {
		Ok(value) => Json.to_str(value) == tagged_json
		Err(_) => False
	}
}

expect {
	parsed : Try(Alias, _)
	parsed = Json.parse(alias_json)
	match parsed {
		Ok(value) => Json.to_str(value) == alias_json
		Err(_) => False
	}
}

# A field whose error only wraps `Missing` is required.
expect {
	parsed : Try({ x : U64, y : Try(U64, NominalMissing) }, _)
	parsed = Json.parse("{\"x\":1}")
	parsed.is_err()
}

expect {
	parsed : Try({ x : U64, y : Try(U64, OpaqueMissing) }, _)
	parsed = Json.parse("{\"x\":1}")
	parsed.is_err()
}
