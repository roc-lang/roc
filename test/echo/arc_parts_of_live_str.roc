# Splitting a string, reading its bytes, dropping its prefix or suffix,
# trimming it, parsing the number it starts with or matching it against a
# pattern gives values that hold slices of the string's allocation.
# Each case below takes such a value, from a string or from a record's field,
# itself or through a function it passes the record to, and then uses the
# string once more, with an operation that changes a string in place when it
# holds the only reference. The parts must keep showing the text they were cut
# from.

text : U64 -> Str
text = |n| {
	var $out = Str.with_capacity(n * 16)
	for i in (0.U64).until(n) {
		$out = $out.concat("word${i.to_str()} lower case, ")
	}
	$out
}

# `text(n)` between two spaces at each end.
padded : U64 -> Str
padded = |n| Str.with_capacity(n * 16 + 8).concat("  ").concat(text(n)).concat(" ")

# `text(n)` after a number.
numbered : U64 -> Str
numbered = |n| Str.with_capacity(n * 16 + 8).concat((n * 41).to_str()).concat(text(n))

named : U64 -> { name : Str, size : U64 }
named = |n| { name: text(n), size: n }

name_bytes : { name : Str, size : U64 } -> List(U8)
name_bytes = |record| record.name.to_utf8()

name_parts : { name : Str, size : U64 } -> Try({ before : Str, after : Str }, [NotFound])
name_parts = |record| record.name.split_first(",")

main! = |args| {
	n = if List.len(args) > 100 0 else 3

	a = text(n)
	first = a.split_first(",")
	first_upper = a.with_ascii_uppercased()
	echo!("split_first ${first_upper}\n${Str.inspect(first)}\n")

	b = text(n)
	parts = b.split_on(",")
	parts_upper = b.with_ascii_uppercased()
	echo!("split_on ${parts_upper}\n${Str.inspect(parts)}\n")

	c = text(n)
	bytes = c.to_utf8()
	bytes_upper = c.with_ascii_uppercased()
	echo!("to_utf8 ${bytes_upper}\n${Str.inspect(bytes.take_first(5))}\n")

	d = text(n)
	grown_parts = d.split_first(",")
	grown = d.concat("a suffix long enough that the string must grow beyond the capacity it reserved")
	echo!("concat ${Str.inspect(grown.count_utf8_bytes())}\n${Str.inspect(grown_parts)}\n")

	e = text(n)
	kept = [e.drop_prefix("word0 ")]
	kept_upper = e.with_ascii_uppercased()
	echo!("drop_prefix ${kept_upper}\n${Str.inspect(kept)}\n")

	f = named(n)
	field_kept = [f.name.drop_prefix("word0 ")]
	field_upper = f.name.with_ascii_uppercased()
	echo!("field drop_prefix ${field_upper}\n${Str.inspect(field_kept)}\n")

	g = named(n)
	field_bytes = g.name.to_utf8()
	field_bytes_upper = g.name.with_ascii_uppercased()
	echo!("field to_utf8 ${field_bytes_upper}\n${Str.inspect(field_bytes.take_first(5))}\n")

	h = text(n)
	captured = match h {
		"word0 ${rest}" => [rest]
		_ => []
	}
	captured_upper = h.with_ascii_uppercased()
	echo!("capture ${captured_upper}\n${Str.inspect(captured)}\n")

	i = named(n)
	field_first = i.name.split_first(",")
	field_first_upper = i.name.with_ascii_uppercased()
	echo!("field split_first ${field_first_upper}\n${Str.inspect(field_first)}\n")

	j = named(n)
	callee_bytes = name_bytes(j)
	callee_bytes_upper = j.name.with_ascii_uppercased()
	echo!("callee to_utf8 ${callee_bytes_upper}\n${Str.inspect(callee_bytes.take_first(5))}\n")

	k = named(n)
	callee_parts = name_parts(k)
	callee_parts_upper = k.name.with_ascii_uppercased()
	echo!("callee split_first ${callee_parts_upper}\n${Str.inspect(callee_parts)}\n")

	l = text(n)
	last = l.split_last(",")
	last_upper = l.with_ascii_uppercased()
	echo!("split_last ${last_upper}\n${Str.inspect(last)}\n")

	m = text(n)
	shorter = [m.drop_suffix("case, ")]
	shorter_upper = m.with_ascii_uppercased()
	echo!("drop_suffix ${shorter_upper}\n${Str.inspect(shorter)}\n")

	o = numbered(n)
	number = U64.from_str_prefix(o)
	number_upper = o.with_ascii_uppercased()
	echo!("from_str_prefix ${number_upper}\n${Str.inspect(number)}\n")

	p = padded(n)
	trimmed = p.trim()
	trimmed_upper = p.with_ascii_uppercased()
	echo!("trim ${trimmed_upper}\n${Str.inspect(trimmed)}\n")

	q = padded(n)
	trimmed_start = q.trim_start()
	trimmed_start_upper = q.with_ascii_uppercased()
	echo!("trim_start ${trimmed_start_upper}\n${Str.inspect(trimmed_start)}\n")

	r = padded(n)
	trimmed_end = r.trim_end()
	trimmed_end_upper = r.with_ascii_uppercased()
	echo!("trim_end ${trimmed_end_upper}\n${Str.inspect(trimmed_end)}\n")

	# The parts are held by a loop's variable, across rounds that each change
	# the string they were split from.
	var $held = []
	var $shown = ""
	for round in (0.U64).until(2) {
		s = text(n + round)
		$held = $held.append(s.split_first(","))
		$shown = s.with_ascii_uppercased()
	}
	echo!("loop ${$shown}\n${Str.inspect($held)}\n")

	# The parts are split on one path only and read after the paths join.
	t = text(n)
	joined = if List.len(args) > 100 [] else t.split_on(",")
	joined_upper = t.with_ascii_uppercased()
	echo!("join ${joined_upper}\n${Str.inspect(joined)}\n")
	Ok({})
}
