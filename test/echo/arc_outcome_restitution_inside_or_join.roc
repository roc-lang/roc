# Issue 14023: a function returns its record argument in one tag and gives it
# back to the caller in another, where both returns sit inside the join an
# `or` condition creates.

Reader : { bytes : List(U8), pos : U64, raw : U64 }

at_content : Reader -> [A(Reader), B]
at_content = |state|
	if state.pos != 0 or state.raw > 0 {
		A(state)
	} else if state.pos == 7 {
		B
	} else {
		A({ bytes: state.bytes, pos: 2, raw: 0 })
	}

main! = |args| {
	# The argument count keeps the record unknown at compile time.
	out = match at_content({ bytes: [1, 2, 3], pos: args.len() * 0, raw: 0 }) {
		A(s) => s.pos.to_str()
		B => "b"
	}
	echo!(out)
	Ok({})
}
