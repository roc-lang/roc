# A record destructure whose only destruct is a rest, of the empty record, at
# the top level and as a tuple element.
{ ..rest } = {}

main! = |_args| {
	(word, { ..more }) = ("tail", {})
	echo!("${Str.inspect(rest)} ${Str.inspect(more)} ${word}")
	Ok({})
}
