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
	if (n == 0) Json.to_str({ v: v }) else Json.to_str({ inner: Local.L, v: v })
}

relay = |n| nested(n, 41)

# A method called inside and outside the function it calls back into.
called = |n, v| {
	Local := [L].{
		go = |_local| called_relay(0)
	}
	if (n == 0) { text: Json.to_str({ v: v }), local: Local.L } else { text: Local.L.go(), local: Local.L }
}

called_relay = |n| called(n, 41).text

# The record's parser waits for the type of `v`, as `beside`'s encoder does.
parsed = |text| {
	Local := [L].{
		parser_for = |encoding| |state| {
			name = Str.parser_for(encoding)(state)?
			Ok({ value: Local.L, rest: name.rest })
		}
	}
	match Json.parse(text) {
		Ok({ inner: Local.L, v }) => Ok(v)
		Err(_) => Err(Bad)
	}
}

# A method that takes turns with a function compares a number they share.
Hop := [Hop].{
	down = |_hop, n, a| if (n == 0) Json.to_str({ a: a }) else bounce(n - 1, a)
}

bounce = |n, a| Hop.Hop.down(n, a)

# An encoder that takes turns with a function through the codec of a record.
Turn := [Turn(U64)].{
	encoder_for = |encoding| |Turn.Turn(n), state| Str.encoder_for(encoding)(turns(n, 41), state)
}

turns = |n, v| if (n == 0) Json.to_str({ v: v }) else Json.to_str({ inner: Turn.Turn(n - 1) })

main! = |_| {
	local = make({})
	echo!("${Json.to_str(local)} ${Json.to_str([local])} ${local.show(3.U8)} ${local.show("s")}\n")
	echo!("${beside(3.U8)} ${beside("s")}\n")
	echo!("${nested(0, 3.U8)} ${nested(1, 3.U8)} ${nested(1, 2.U64)} ${relay(1)}\n")
	echo!("${called(0, 3.U8).text} ${called(1, 3.U8).text} ${called(1, 3.U8).local.go()} ${called_relay(1)}\n")
	number : Try(U8, [Bad])
	number = parsed("{\"inner\":\"l\",\"v\":3}")
	string : Try(Str, [Bad])
	string = parsed("{\"inner\":\"l\",\"v\":\"s\"}")
	echo!("${Str.inspect(number)} ${Str.inspect(string)}\n")
	echo!("${bounce(1.U64, 3.U8)} ${bounce(2.U8, "s")} ${Hop.Hop.down(0.U64, "t")}\n")
	echo!("${turns(0, 3.U8)} ${turns(1, 3.U8)} ${Json.to_str([Turn.Turn(1)])}\n")
	Ok({})
}
