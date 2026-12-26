import LocalFormatPunctuation

LocalFormatImportingLib :: [].{
	# A format whose methods read the body's type variable and call a module
	# this one imports.
	encode_name : a, Str -> Try(Str, [])
		where [a.label : a -> Str]
	encode_name = |x, name| {
		LocalFormat := [Default(a)].{
			rename_field : LocalFormat, Str -> Str
			rename_field = |_, field| field

			encode_record_start : Str, U64 -> Try({ container : {}, rest : Str }, [])
			encode_record_start = |state, _| Ok({ container: {}, rest: state })

			encode_record_field : {}, Str, Str -> Try({ container : {}, rest : Str }, [])
			encode_record_field = |_, state, field| Ok({ container: {}, rest: Str.concat(state, "${field}=") })

			encode_record_end : {}, Str -> Try(Str, [])
			encode_record_end = |_, state| Ok(state)

			encode_str : Str, Str -> Try(Str, [])
			encode_str = |value, state| {
				empty : List(a)
				empty = []
				Ok(Str.concat(state, "${value}${LocalFormatPunctuation.bang}${List.len(empty).to_str()}"))
			}
		}
		encode_with : value -> Try(Str, [])
			where [value.encoder_for : LocalFormat -> (value, Str -> Try(Str, []))]
		encode_with = |value| {
			Shape : value
			Shape.encoder_for(LocalFormat.Default(x))(value, x.label())
		}
		encode_with({ name: name })
	}

	# A caller of the function above in the importing module builds this
	# type's encoder, which calls the type's own method.
	encode_wrapped : a -> (Str -> Try(Str, []))
		where [a.label : a -> Str]
	encode_wrapped = |x| {
		TopFormat := [Default].{
			rename_field : TopFormat, Str -> Str
			rename_field = |_, field| field

			encode_record_start : s, U64 -> Try({ container : {}, rest : s }, [])
			encode_record_start = |state, _| Ok({ container: {}, rest: state })

			encode_record_field : {}, s, Str -> Try({ container : {}, rest : s }, [])
			encode_record_field = |_, state, _field| Ok({ container: {}, rest: state })

			encode_record_end : {}, s -> Try(s, [])
			encode_record_end = |_, state| Ok(state)
		}
		Wrapped := [Wrap(a)].{
			encoder_for : TopFormat -> (Wrapped, Str -> Try(Str, []))
			encoder_for = |_format| |Wrap(v), state| Ok("${state}${v.label()}${LocalFormatPunctuation.bang}")
		}
		encoder_of : value -> (value, Str -> Try(Str, []))
			where [value.encoder_for : TopFormat -> (value, Str -> Try(Str, []))]
		encoder_of = |_sample| {
			Shape : value
			|v, st| Shape.encoder_for(TopFormat.Default)(v, st)
		}
		encoder = encoder_of({ inner: Wrapped.Wrap(x) })
		|state| encoder({ inner: Wrapped.Wrap(x) }, state)
	}
}
