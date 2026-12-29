DeadLocalCodecRequirementLib :: [].{
	Fmt(p) := [Fmt].{
		rename_field : Fmt, Str -> Str
		rename_field = |_, name| name

		encode_record : s, U64, (s, (s, Str, (s -> Try(s, [])) -> Try(s, [])) -> Try(s, [])) -> Try(s, [])
		encode_record = |state, _, write_fields| write_fields(state, |field_state, _name, write_value| write_value(field_state))
	}

	encode : value -> Try(Str, [])
		where [value.encoder_for : Fmt -> (value, Str -> Try(Str, []))]
	encode = |v| {
		Shape : value
		Shape.encoder_for(Fmt.Fmt)(v, "")
	}

	# The record's encoder calls a method of a type this body declares, and the
	# format's type parameter is undetermined.
	encode_wrapped : a -> Try(Str, [])
		where [a.to_str : a -> Str]
	encode_wrapped = |x| {
		Inner := [In(a)].{
			encoder_for : Fmt -> (Inner, Str -> Try(Str, []))
			encoder_for = |_format| |In(v), state| Ok(state.concat(v.to_str()))
		}

		encode({ inner: Inner.In(x) })
	}

	called : a -> Try(Str, [])
		where [a.to_str : a -> Str]
	called = |x| {
		go = |_| encode_wrapped(x)
		go({})
	}

	uncalled : a -> U64
		where [a.to_str : a -> Str]
	uncalled = |x| {
		_go = |_| encode_wrapped(x)
		1
	}
}
