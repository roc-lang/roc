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

			encode_record : t, U64, (t, (t, Str, (t -> Try(t, [])) -> Try(t, [])) -> Try(t, [])) -> Try(t, [])
				where [t.plus : t, t -> t, t.from_numeral : Numeral -> Try(t, [InvalidNumeral(Str)])]
			encode_record = |state, _, write_fields| {
				finished = write_fields(state + 100, |field_state, _name, write_value| write_value(field_state + 10))?
				Ok(finished + 1)
			}

			encode_str : Str, t -> Try(t, [])
				where [t.plus : t, t -> t, t.from_numeral : Numeral -> Try(t, [InvalidNumeral(Str)])]
			encode_str = |value, state| {
				empty : List(a)
				empty = []
				if Str.is_empty(Str.concat(value, Str.repeat("!", List.len(empty)))) Ok(state) else Ok(state + 3)
			}

			encode_u64 : U64, t -> Try(t, [])
				where [t.plus : t, t -> t, t.from_numeral : Numeral -> Try(t, [InvalidNumeral(Str)])]
			encode_u64 = |value, state| if value == 0 Ok(state) else Ok(state + 5)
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
