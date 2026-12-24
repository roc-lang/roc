## A dict keyed by a type variable of the definition that derives its codec.
## The checker reads such a key through the variable's forwarded codec behind
## the format's key-start gate, so the key keeps that route at every
## specialization, even when the variable becomes a type the format renders
## as a key string. Each method adds a distinct amount to the state, so the
## sum names the route every key took.
Format := [Default].{
	rename_field : Format, Str -> Str
	rename_field = |_, name| name

	encode_u8 : U8, U64 -> Try(U64, [])
	encode_u8 = |value, state| Ok(state + value.to_u64())

	encode_str : Str, U64 -> Try(U64, [])
	encode_str = |value, state| Ok(state + value.count_utf8_bytes())

	encode_tuple_start : U64, U64 -> Try({ container : {}, rest : U64 }, [])
	encode_tuple_start = |state, _count| Ok({ container: {}, rest: state })

	encode_tuple_item : {}, U64 -> Try({ container : {}, rest : U64 }, [])
	encode_tuple_item = |_, state| Ok({ container: {}, rest: state })

	encode_tuple_end : {}, U64 -> Try(U64, [])
	encode_tuple_end = |_, state| Ok(state)

	encode_record_start : U64, U64 -> Try({ container : {}, rest : U64 }, [])
	encode_record_start = |state, _count| Ok({ container: {}, rest: state })

	encode_record_field : {}, U64, Str -> Try({ container : {}, rest : U64 }, [])
	encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })

	encode_record_end : {}, U64 -> Try(U64, [])
	encode_record_end = |_, state| Ok(state)

	encode_tag_start : U64, Str, U64 -> Try({ container : {}, rest : U64 }, [])
	encode_tag_start = |state, tag, _count| Ok({ container: {}, rest: state + 10000 + tag.count_utf8_bytes() })

	encode_tag_payload : {}, U64 -> Try({ container : {}, rest : U64 }, [])
	encode_tag_payload = |_, state| Ok({ container: {}, rest: state })

	encode_tag_end : {}, U64 -> Try(U64, [])
	encode_tag_end = |_, state| Ok(state)

	encode_dict_start : U64, U64 -> Try({ container : {}, rest : U64 }, [])
	encode_dict_start = |state, _count| Ok({ container: {}, rest: state })

	encode_dict_entry : {}, U64 -> Try({ container : {}, rest : U64 }, [])
	encode_dict_entry = |_, state| Ok({ container: {}, rest: state })

	encode_dict_after_key : {}, U64 -> Try({ container : {}, rest : U64 }, [])
	encode_dict_after_key = |_, state| Ok({ container: {}, rest: state })

	encode_dict_end : {}, U64 -> Try(U64, [])
	encode_dict_end = |_, state| Ok(state)

	encode_key_start : Format, U64 -> Try(U64, [])
	encode_key_start = |_, state| Ok(state + 100)

	encode_key_str : Format, Str, U64 -> Try(U64, [])
	encode_key_str = |_, text, state| Ok(state + 1000 + text.count_utf8_bytes())

	encode_key_u8 : Format, U8, U64 -> Try(U64, [])
	encode_key_u8 = |_, number, state| Ok(state + 1000 + number.to_u64())
}

run : a -> Try(U64, [])
	where [a.encoder_for : Format -> (a, U64 -> Try(U64, []))]
run = |value| {
	Shape : a
	Shape.encoder_for(Format.Default)(value, 0)
}

keyed : Dict(k, U8) -> Try(U64, [])
	where [k.encoder_for : Format -> (k, U64 -> Try(U64, []))]
keyed = |dict| run(dict)

nested : Dict(Str, Dict(k, U8)) -> Try(U64, [])
	where [k.encoder_for : Format -> (k, U64 -> Try(U64, []))]
nested = |dict| run(dict)

keyed_twice : Dict(k, Dict(k, U8)) -> Try(U64, [])
	where [k.encoder_for : Format -> (k, U64 -> Try(U64, []))]
keyed_twice = |dict| run(dict)

concrete : Dict(Str, U8) -> Try(U64, [])
concrete = |dict| run(dict)

Enum : [Ab, Cd]

enum_key : Enum
enum_key = Ab

# A concrete Str key is a key string: 1000 + 2 for "ab", then 3.
expect concrete(Dict.single("ab", 3)) == Ok(1005)

# A forwarded Str key opens the key position: 100, then encode_str's 2, then 3.
expect keyed(Dict.single("ab", 3)) == Ok(105)

# A forwarded U8 key: 100, then encode_u8's 7, then 3.
expect keyed(Dict.single(7.U8, 3)) == Ok(110)

# A forwarded payload-free tag union key is written by its own tag encoder.
expect keyed(Dict.single(enum_key, 3)) == Ok(10105)

# A forwarded composite key takes the same route.
expect keyed(Dict.single(("ab", 1.U8), 3)) == Ok(106)

# The outer key is concrete and the inner key is forwarded, at the same type.
expect nested(Dict.single("x", Dict.single("ab", 3))) == Ok(1001 + 105)

# Both keys are forwarded.
expect keyed_twice(Dict.single("x", Dict.single("ab", 3))) == Ok(101 + 105)
