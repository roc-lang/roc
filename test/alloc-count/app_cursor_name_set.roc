app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

Cursor := { text : List(U8), pos : U64, names : Set(Str) }

Format := [Default].{
	invalid_value : Format, Cursor -> [Bad]
	invalid_value = |_, _| Bad

	parse_dict_start : Format, Cursor -> Try([Counted({ len : U64, rest : Cursor }), Uncounted(Cursor)], [Bad])
	parse_dict_start = |_, state| Ok(Uncounted(advance(state, 1)))

	parse_dict_next : Format, Cursor -> Try([Entry(Cursor), Done(Cursor)], [Bad])
	parse_dict_next = |_, state| if byte_at(state) == 125 { Ok(Done(advance(state, 1))) } else { Ok(Entry(state)) }

	parse_dict_after_key : Format, Cursor -> Try(Cursor, [Bad])
	parse_dict_after_key = |_, state| Ok(advance(state, 1))

	parse_dict_after_entry : Format, Cursor -> Try([Continue(Cursor), Done(Cursor)], [Bad])
	parse_dict_after_entry = |_, state| if byte_at(state) == 125 { Ok(Done(advance(state, 1))) } else { Ok(Continue(advance(state, 1))) }

	parse_key_str : Format, Cursor -> Try({ value : Str, rest : Cursor }, [Bad])
	parse_key_str = |_, state| read_key(state)

	parse_u8 : Format, Cursor -> Try({ value : U8, rest : Cursor }, [Bad])
	parse_u8 = |_, state| Ok({ value: 1.U8, rest: advance(state, 1) })
}

byte_at : Cursor -> U8
byte_at = |state| state.text.get(state.pos) ?? 0

advance : Cursor, U64 -> Cursor
advance = |Cursor.({ text, pos, names }), width| Cursor.{ text, pos: pos + width, names }

move_to : Cursor, U64 -> Cursor
move_to = |Cursor.({ text, pos: _, names }), pos| Cursor.{ text, pos, names }

read_key : Cursor -> Try({ value : Str, rest : Cursor }, [Bad])
read_key = |state| {
	{ value, rest } = read_string(state)?
	Cursor.({ text, pos, names }) = rest
	if names.contains(value) { return Err(Bad) }
	Ok({ value, rest: Cursor.{ text, pos, names: names.insert(value) } })
}

read_string : Cursor -> Try({ value : Str, rest : Cursor }, [Bad])
read_string = |state| {
	text = state.text
	start = state.pos + 1
	var $at = start
	while text.get($at) != Ok(34) {
		if $at >= text.len() { return Err(Bad) }
		$at = $at + 1
	}
	value = Str.from_utf8(text.sublist({ start, len: $at - start })) ? |_| Bad
	Ok({ value, rest: move_to(state, $at + 1) })
}

decode : List(U8) -> Try(Dict(Str, U8), [Bad])
decode = |text| {
	Shape : Dict(Str, U8)
	parser = Shape.parser_for(Format.Default)
	parser(Cursor.{ text, pos: 0, names: Set.empty() }).map_ok(|parsed| parsed.value)
}

source : U64 -> List(U8)
source = |count| {
	var $json = "{".to_utf8()
	for at in (0.U64).until(count) {
		if at > 0 { $json = $json.append(44) }
		$json = $json.concat("\"k${at.to_str()}\":1".to_utf8())
	}
	$json.append(125)
}

run! : Str => Str
run! = |input| {
	count = 2000 + Str.count_utf8_bytes(input).to_u64()
	text = source(count)
	before = Host.alloc_count!()
	decoded = decode(text)
	allocs = Host.alloc_count!() - before
	expect decoded.map_ok(|dict| dict.len()) == Ok(count)
	verdict = if allocs * 2 < count.to_u64() "fewer than half" else "at least half"
	"${count.to_str()} keys: ${allocs.to_str()} allocations, ${verdict} the keys"
}
