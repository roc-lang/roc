Format := [Default].{
	encode_u64 : U64, U64 -> Try(U64, [])
	encode_u64 = |value, state| Ok(state + value)

	encode_str : Str, U64 -> Try(U64, [])
	encode_str = |value, state| Ok(state + value.count_utf8_bytes())

	encode_tuple_start : U64, U64 -> Try({ container : {}, rest : U64 }, [])
	encode_tuple_start = |state, _count| Ok({ container: {}, rest: state })

	encode_tuple_item : {}, U64 -> Try({ container : {}, rest : U64 }, [])
	encode_tuple_item = |_, state| Ok({ container: {}, rest: state })

	encode_tuple_end : {}, U64 -> Try(U64, [])
	encode_tuple_end = |_, state| Ok(state)

	encode_dict_start : U64, U64 -> Try({ container : {}, rest : U64 }, [])
	encode_dict_start = |state, _count| Ok({ container: {}, rest: state })

	encode_dict_entry : {}, U64 -> Try({ container : {}, rest : U64 }, [])
	encode_dict_entry = |_, state| Ok({ container: {}, rest: state })

	encode_dict_after_key : {}, U64 -> Try({ container : {}, rest : U64 }, [])
	encode_dict_after_key = |_, state| Ok({ container: {}, rest: state })

	encode_dict_end : {}, U64 -> Try(U64, [])
	encode_dict_end = |_, state| Ok(state)

	encode_key_start : Format, U64 -> Try(U64, [])
	encode_key_start = |_, state| Ok(state)
}

# https://github.com/roc-lang/roc/issues/12919
expect {
	Shape : Dict((U64, Str), Str)
	Shape.encoder_for(Format.Default)(Dict.from_list([((1.U64, "a"), "one"), ((2.U64, "b"), "two")]), 0.U64) == Ok(11)
}
