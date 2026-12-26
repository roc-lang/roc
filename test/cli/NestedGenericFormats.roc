NestedGenericFormats :: [].{}

# A record whose fields have type variables of several nested generic functions
# is encoded inside them. Each function's `where` clause supplies the encoder
# of its own variable.
Fmt := [Default].{
	rename_field : Fmt, Str -> Str
	rename_field = |_, name| name

	encode_record_start = |state, _| Ok({ container: {}, rest: state })

	encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })

	encode_record_end = |_, state| Ok(state)

	encode_str : Str, Str -> Try(Str, [])
	encode_str = |value, state| Ok(Str.concat(state, value))

	encode_u64 : U64, Str -> Try(Str, [])
	encode_u64 = |value, state| Ok(Str.concat(state, value.to_str()))
}

encode : v, Str -> Try(Str, []) where [v.encoder_for : Fmt -> (v, Str -> Try(Str, []))]
encode = |v, st| {
	V : v
	V.encoder_for(Fmt.Default)(v, st)
}

in_nested : a, Str -> Str where [a.encoder_for : Fmt -> (a, Str -> Try(Str, []))]
in_nested = |x, text| {
	middle : b -> Str where [b.encoder_for : Fmt -> (b, Str -> Try(Str, []))]
	middle = |y| encode({ x, y }, "") ?? "none"
	Str.concat(middle(text), middle(3.U64))
}

in_unannotated : a, Str -> Str where [a.encoder_for : Fmt -> (a, Str -> Try(Str, []))]
in_unannotated = |x, text| {
	middle : b -> Str where [b.encoder_for : Fmt -> (b, Str -> Try(Str, []))]
	middle = |y| {
		inner = |_c| encode({ x, y }, "") ?? "none"
		inner(1.U64)
	}
	middle(text)
}

in_three : a, Str -> Str where [a.encoder_for : Fmt -> (a, Str -> Try(Str, []))]
in_three = |x, text| {
	middle : b -> Str where [b.encoder_for : Fmt -> (b, Str -> Try(Str, []))]
	middle = |y| {
		inner : c -> Str where [c.encoder_for : Fmt -> (c, Str -> Try(Str, []))]
		inner = |z| encode({ x, y, z }, "") ?? "none"
		inner(9.U64)
	}
	middle(text)
}

expect in_nested(7.U64, "m") == "7m73"
expect in_nested("n", "m") == "nmn3"
expect in_unannotated(7.U64, "m") == "7m"
expect in_unannotated("n", "m") == "nm"
expect in_three(7.U64, "m") == "7m9"
expect in_three("n", "m") == "nm9"
