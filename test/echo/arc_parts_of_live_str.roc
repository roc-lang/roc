# Splitting a string, reading its bytes, dropping its prefix or matching it
# against a pattern gives values that hold slices of the string's allocation.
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
	Ok({})
}
