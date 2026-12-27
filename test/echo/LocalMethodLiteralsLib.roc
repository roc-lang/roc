# A format declared in a generic function, whose methods read the function's
# type variable and convert their literals at the types of the state each
# encoder is built for
LocalMethodLiteralsLib :: [].{
	size_with : a -> ({ count : U64, name : Str }, s -> Try(s, []))
		where [s.plus : s, s -> s, s.from_numeral : Numeral -> Try(s, [InvalidNumeral(Str)])]
	size_with = |_x| {
		Format := [Default].{
			rename_field : Format, Str -> Str
			rename_field = |_, name| name

			encode_record_start : t, U64 -> Try({ container : {}, rest : t }, [])
				where [t.plus : t, t -> t, t.from_numeral : Numeral -> Try(t, [InvalidNumeral(Str)])]
			encode_record_start = |state, _| Ok({ container: {}, rest: state + 100 })

			encode_record_field : {}, t, Str -> Try({ container : {}, rest : t }, [])
				where [t.plus : t, t -> t, t.from_numeral : Numeral -> Try(t, [InvalidNumeral(Str)])]
			encode_record_field = |_, state, _name| Ok({ container: {}, rest: state + 10 })

			encode_record_end : {}, t -> Try(t, [])
				where [t.plus : t, t -> t, t.from_numeral : Numeral -> Try(t, [InvalidNumeral(Str)])]
			encode_record_end = |_, state| Ok(state + 1)

			encode_str : Str, t -> Try(t, [])
				where [t.plus : t, t -> t, t.from_numeral : Numeral -> Try(t, [InvalidNumeral(Str)])]
			encode_str = |value, state| {
				empty : List(a)
				empty = []
				if (Str.is_empty(Str.concat(value, Str.repeat("!", List.len(empty))))) Ok(state) else Ok(state + 3)
			}

			encode_u64 : U64, t -> Try(t, [])
				where [t.plus : t, t -> t, t.from_numeral : Numeral -> Try(t, [InvalidNumeral(Str)])]
			encode_u64 = |value, state| if (value == 0) Ok(state) else Ok(state + 5)
		}
		encoder_of : value -> (value, s -> Try(s, []))
			where [value.encoder_for : Format -> (value, s -> Try(s, []))]
		encoder_of = |_sample| {
			Shape : value
			Shape.encoder_for(Format.Default)
		}
		encoder_of({ count: 0.U64, name: "" })
	}
}
