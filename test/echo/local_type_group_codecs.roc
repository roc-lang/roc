## A method of a type declared in a function body needs what the recursive
## functions around it need. A codec, an inspection, and a call that selects
## the method each supply it.

# The codec of `{ inner: Local.L }` waits for nothing in `settled`'s own type.
settled = |n, v| {
	Local := [L].{
		encoder_for = |encoding| |_local, state| Str.encoder_for(encoding)(settled(0, 7), state)
	}
	if (n == 0) Json.to_str({ v: v }) else "${Json.to_str({ inner: Local.L })} ${Json.to_str({ v: v })}"
}

# The method reaches the group through a local function.
through = |n, v| {
	inner = |w| through(0, w)
	Local := [L].{
		encoder_for = |encoding| |_local, state| Str.encoder_for(encoding)(inner(7), state)
	}
	if (n == 0) Json.to_str({ v: v }) else "${Json.to_str({ l: Local.L })} ${Json.to_str({ v: v })}"
}

# One local type's encoder selects another's.
paired = |n, v| {
	Inner := [I].{
		encoder_for = |encoding| |_inner, state| Str.encoder_for(encoding)(paired(0, 7), state)
	}
	Outer := [O(Inner)].{
		encoder_for = |encoding| |Outer.O(inner), state| Str.encoder_for(encoding)(Json.to_str([inner]), state)
	}
	if (n == 0) Json.to_str({ v: v }) else "${Json.to_str({ o: Outer.O(Inner.I) })} ${Json.to_str({ v: v })}"
}

# The parser's body calls back into the group.
parsing = |n, v, input| {
	Local := [L(Str)].{
		parser_for = |encoding| |state| {
			text = Str.parser_for(encoding)(state)?
			Ok({ value: Local.L("${text.value} ${parsing(0, 7, input)}"), rest: text.rest })
		}
	}
	if (n == 0) {
		Json.to_str({ v: v })
	} else {
		match Json.parse(input) {
			Ok({ inner: Local.L(text) }) => "${text} ${Json.to_str({ v: v })}"
			Err(_) => "bad"
		}
	}
}

# The method encodes a number the group's functions share.
sharing = |n, v| {
	Local := [L].{
		encoder_for = |encoding| |_local, state| {
			y = picked(0)
			Str.encoder_for(encoding)(Json.to_str({ y: y }), state)
		}
		text = |_local| {
			y = picked(0)
			Json.to_str({ y: y })
		}
	}
	if (n == 0) { text: Json.to_str({ v: v }), local: Local.L } else { text: Json.to_str({ inner: Local.L, v: v }), local: Local.L }
}

picked = |n| if (sharing(n, 1.U8).text == "") n else n

# Inspection selects the method.
inspected = |n, v| {
	Local := [L(U8)].{
		to_inspect = |_local| inspected(0, 7)
	}
	if (n == 0) Json.to_str({ v: v }) else "${Str.inspect([Local.L(1)])} ${Json.to_str({ v: v })}"
}

# The same, where the method needs a comparison and no codec.
compared = |n, v| {
	Local := [L(U8)].{
		to_inspect = |_local| compared(0, 7)
	}
	if (n == 0) (if (v == 7) "seven" else "other") else Str.inspect({ local: Local.L(1), n: 1.U8 })
}

main! = |_| {
	echo!("${settled(0, 3.U8)} ${settled(1, 3.U8)} ${settled(1, 4.5)}\n")
	echo!("${through(1, 3.U8)} ${through(1, 4.5)}\n")
	echo!("${paired(1, 3.U8)} ${paired(1, 4.5)}\n")
	echo!("${parsing(1, 3.U8, "{\"inner\":\"p\"}")} ${parsing(1, 4.5, "{\"inner\":\"q\"}")}\n")
	echo!("${sharing(1, 3.U8).text} ${Json.to_str([sharing(0, 3.U8).local])} ${sharing(1, 3.U8).local.text()}\n")
	echo!("${inspected(1, 3.U8)} ${inspected(1, 4.5)}\n")
	echo!("${compared(0, 3.U8)} ${compared(1, 3.U8)}\n")
	Ok({})
}
