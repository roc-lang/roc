Builder :: [].{
	# Encodes through a format declared here, whose string encoder encodes a
	# string with the format itself, threading the caller's value as the state.
	through_local : a -> a
	through_local = |x| {
		LocalEncode := [Default].{
			encode_str : Str, s -> Try(s, [])
			encode_str = |text, state| {
				Shape : Str
				if text == "" Ok(state) else (Shape.encoder_for(LocalEncode.Default))("", state)
			}
		}
		Shape : Str
		match (Shape.encoder_for(LocalEncode.Default))("a", x) {
			Ok(out) => out
			Err(_) => { crash "the format never fails" }
		}
	}
}
