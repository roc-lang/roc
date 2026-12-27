# Functions that each build a codec from a type declared in their body, whose
# encoder has a requirement of its own and reads one of the function's.
LocalMethodsImportedLib :: [].{
	Format := [Default].{
		tag : Format -> Str
		tag = |_| "T"

		rename_field : Format, Str -> Str
		rename_field = |_, name| name

		encode_record : s, U64, (s, (s, Str, (s -> Try(s, [])) -> Try(s, [])) -> Try(s, [])) -> Try(s, [])
		encode_record = |state, _, write_fields| write_fields(state, |field_state, _name, write_value| write_value(field_state))
	}

	encoder_of : value -> (value, Str -> Try(Str, []))
		where [value.encoder_for : Format -> (value, Str -> Try(Str, []))]
	encoder_of = |_sample| {
		Shape : value
		|v, st| Shape.encoder_for(Format.Default)(v, st)
	}

	# The encoder dispatches on the enclosing function's variable itself.
	direct : a -> (Str -> Try(Str, []))
		where [a.status : a -> Str]
	direct = |x| {
		Inner := [In(a)].{
			encoder_for : f -> (Inner, Str -> Try(Str, [])) where [f.tag : f -> Str]
			encoder_for = |format| |In(v), state| Ok(Str.concat(Str.concat(state, format.tag()), v.status()))
		}
		encoder = encoder_of({ inner: Inner.In(x) })
		|state| encoder({ inner: Inner.In(x) }, state)
	}

	# A local function of the enclosing one does, called with the encoder's own
	# format.
	through_sibling : a -> (Str -> Try(Str, []))
		where [a.status : a -> Str]
	through_sibling = |x| {
		say : a, f -> Str where [f.tag : f -> Str]
		say = |y, format| Str.concat(format.tag(), y.status())
		Inner := [In(a)].{
			encoder_for : f -> (Inner, Str -> Try(Str, [])) where [f.tag : f -> Str]
			encoder_for = |format| |In(v), state| Ok(Str.concat(state, say(v, format)))
		}
		encoder = encoder_of({ inner: Inner.In(x) })
		|state| encoder({ inner: Inner.In(x) }, state)
	}

	# So does a function nested in the encoder, and the encoder reads a second
	# requirement.
	through_nested : a -> (Str -> Try(Str, []))
		where [a.status : a -> Str, a.label : a -> Str]
	through_nested = |x| {
		Inner := [In(a)].{
			encoder_for : f -> (Inner, Str -> Try(Str, [])) where [f.tag : f -> Str]
			encoder_for = |format| |In(v), state| {
				k = |n| Str.concat(n.to_str(), v.status())
				Ok(Str.concat(Str.concat(state, format.tag()), Str.concat(k(1.U8), Str.concat(k("s"), v.label()))))
			}
		}
		encoder = encoder_of({ inner: Inner.In(x) })
		|state| encoder({ inner: Inner.In(x) }, state)
	}

	# The encoder is a name for a function outside, which uses another method of
	# the type.
	through_name : a -> (Str -> Try(Str, []))
		where [a.status : a -> Str]
	through_name = |x| {
		Inner := [In(a)].{
			text : Inner -> Str
			text = |In(v)| v.status()

			encoder_for : Format -> (Inner, Str -> Try(Str, []))
			encoder_for = LocalMethodsImportedLib.encode_text
		}
		encoder = encoder_of(Inner.In(x))
		|state| encoder(Inner.In(x), state)
	}

	# The same, reached through the codec of a record that holds the type.
	through_name_in_record : a -> (Str -> Try(Str, []))
		where [a.status : a -> Str]
	through_name_in_record = |x| {
		Inner := [In(a)].{
			text : Inner -> Str
			text = |In(v)| v.status()

			encoder_for : Format -> (Inner, Str -> Try(Str, []))
			encoder_for = LocalMethodsImportedLib.encode_text
		}
		encoder = encoder_of({ inner: Inner.In(x) })
		|state| encoder({ inner: Inner.In(x) }, state)
	}

	encode_text : f -> (v, Str -> Try(Str, []))
		where [f.tag : f -> Str, v.text : v -> Str]
	encode_text = |format| |v, state| Ok(Str.concat(Str.concat(state, format.tag()), v.text()))
}
