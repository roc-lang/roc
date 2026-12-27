# Growing a list past the size of its allocation copies it to a larger one. This
# list is far larger than any stack, which the default platform's `memcpy` must
# not recurse through.
main! = |args| {
	first = args.len().to_u8_wrap()
	grown = List.repeat(first, 25165824).append(first + 1)
	echo!("${grown.len().to_str()} ${(grown.first() ?? 9).to_str()} ${(grown.last() ?? 9).to_str()}")
	Ok({})
}
