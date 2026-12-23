## A method of a type declared in a function body keeps the codecs it requires
## wherever a dispatch selects it, including outside that function.

# A value of the type leaves the function, with its encoder and its methods.
make = |_| {
	Local := [L].{
		encoder_for = |encoding| |_local, state| Str.encoder_for(encoding)("l", state)
		show = |_local, x| Json.to_str({ v: x })
	}
	Local.L
}

# The record's encoder waits for `v`, so each caller derives it.
beside = |v| {
	Local := [L].{
		encoder_for = |encoding| |_local, state| Str.encoder_for(encoding)("b", state)
	}
	Json.to_str({ inner: Local.L, v: v })
}

# The encoder's body calls back into the enclosing function's group.
nested = |n, v| {
	Local := [L].{
		encoder_for = |encoding| |_local, state| Str.encoder_for(encoding)(relay(0), state)
	}
	if n == 0 Json.to_str({ v: v }) else Json.to_str({ inner: Local.L, v: v })
}

relay = |n| nested(n, 41)

main! = |_| {
	local = make({})
	echo!("${Json.to_str(local)} ${Json.to_str([local])} ${local.show(3.U8)} ${local.show("s")}\n")
	echo!("${beside(3.U8)} ${beside("s")}\n")
	echo!("${nested(0, 3.U8)} ${nested(1, 3.U8)} ${nested(1, 2.U64)} ${relay(1)}\n")
	Ok({})
}
