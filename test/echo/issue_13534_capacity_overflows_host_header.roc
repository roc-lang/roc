# Asking for a string capacity of `U64.highest - 8` bytes leaves room for the
# string's refcount, but no room for a header the host adds to the block, so
# the host cannot satisfy the allocation and the program stops there. The
# capacity depends on the arguments so it is only known at runtime.
main! = |raw_args| {
	echo!("before")
	capacity = U64.highest - 8 + raw_args.len()
	text = Str.with_capacity(capacity)
	echo!("after${text}")
	Ok({})
}
