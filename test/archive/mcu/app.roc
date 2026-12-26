app [
	add_u128!,
	answer,
	chain!,
	check_data!,
	main!,
	make_box!,
	mixed!,
	round_dec!,
	round_f32!,
	round_f64!,
	round_packet!,
	round_small!,
	sub_i128!,
	take_box!,
] { pf: platform "./platform/main.roc" }

import pf.Host

answer : I64
answer = -0x0123456789ABCDEF

main! = |seed| {
	adjusted = Host.adjust!(seed)
	match Dec.plus_try(I8.to_dec(adjusted), 0.25) {
		Ok(divisor) => if divisor > 0.0 {
			check_parse(seed, Dec.div_by(7.5, divisor))
		} else {
			0
		}
		Err(Overflow) => 0
	}
}

check_parse = |seed, quotient| {
	text = if (seed == 0) "2.5" else "1.25"
	match F32.from_str(text) {
		Ok(number) => if (number > 0.0 and quotient > 0.0) 1 else 0
		Err(_) => 0
	}
}

add_u128! = |left, right| {
	result = match U128.plus_try(left, right) {
		Ok(sum) => sum
		Err(Overflow) => 0
	}
	Host.echo_u128!(result)
}

sub_i128! = |left, right| {
	result = match I128.minus_try(left, right) {
		Ok(difference) => difference
		Err(Overflow) => 0
	}
	Host.echo_i128!(result)
}

check_data! = |seed| {
	short = Host.echo_str!("pico")
	long = Host.echo_str!(Str.concat("archive fixture ", short))
	list = Host.echo_list!(List.append([seed], 0xFEDCBA9876543210))
	boxed = Host.echo_box!(Box.box(list))
	match Box.unbox(boxed) {
		[first, second] => if (short == "pico" and long == "archive fixture pico"
			and first == seed and second == 0xFEDCBA9876543210) 1 else 0
		_ => 0
	}
}

round_f32! = |value| Host.round_f32!(value)

round_f64! = |value| Host.round_f64!(value)

round_dec! = |value| match Dec.plus_try(value, 0.125) {
	Ok(adjusted) => Host.round_dec!(adjusted)
	Err(Overflow) => 0.0
}

round_small! = |value| match U16.plus_try(value.code, 1) {
	Ok(code) => Host.round_small!({ code, delta: value.delta, flags: value.flags })
	Err(Overflow) => { code: 0, delta: 0, flags: 0 }
}

round_packet! = |value| match value {
	Empty => Host.round_packet!(Empty)
	Payload(word) => match U64.plus_try(word, 1) {
		Ok(next) => Host.round_packet!(Payload(next))
		Err(Overflow) => Empty
	}
}

mixed! = |a, b, c, {}, d, e, f, g, h| Host.mixed!(a, b, c, {}, d, e, f, g, h)

make_box! = |seed| Box.box([seed, 0xFEDCBA9876543210])

take_box! = |state, seed| match Box.unbox(state) {
	[first, second] => first == seed and second == 0xFEDCBA9876543210
	_ => Bool.False
}

# Every call below but the nested one is a tail call to another function, so
# the chain runs in constant stack space however long it is. The functions take
# different arguments, some of them past the last argument register.
chain! = |hops| chain_start!(hops, 1, "constant stack")

chain_start! : U64, U64, Str => U64
chain_start! = |hops, total, label| {
	step = Host.chain_step!(total)
	if hops == 0 {
		step + Str.count_utf8_bytes(label)
	} else if step % 3 == 0 {
		chain_wide!(label, step, 7, hops - 1, -2, 0.5)
	} else {
		chain_record!({ code: 5, delta: -6, flags: 7 }, hops - 1, label, step)
	}
}

chain_wide! : Str, U64, U8, U64, I8, Dec => U64
chain_wide! = |label, total, byte, hops, signed, dec| {
	step = Host.chain_step!(total + U8.to_u64(byte))
	bonus = if (signed < 0 and dec > 0.25) 1 else 1_000_000
	if hops == 0 {
		step + bonus
	} else if step % 2 == 0 {
		chain_start!(hops - 1, step + bonus, label)
	} else {
		chain_record!({ code: 1, delta: 2, flags: byte }, hops - 1, label, step)
	}
}

chain_record! : Host.Small, U64, Str, U64 => U64
chain_record! = |small, hops, label, total| {
	# An ordinary call into the chain from inside it.
	nested = if (hops % 100 == 99) chain_start!(5, total, label) else U16.to_u64(small.code)
	step = Host.chain_step!(total + nested + U8.to_u64(small.flags))
	if hops == 0 {
		step
	} else if step % 5 == 0 {
		chain_wide!(label, step, small.flags, hops - 1, -1, 0.75)
	} else {
		chain_start!(hops - 1, step, label)
	}
}
